;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn
  "Reads EDN from text that may come from anywhere, as data and nothing
   else, within bounds the caller sets.

   clojure.edn reads the text, never the Clojure reader, so read-eval,
   reader conditionals, syntax quote, regexes and anonymous functions are
   refused as syntax. On top of that:

     - the input is at most :max-bytes long in UTF-8 and is valid UTF-8;
     - a linear scan runs before the reader and refuses text that nests
       deeper than :max-depth, so a deep form never reaches the recursive
       reader, whose StackOverflowError a `catch Exception` would miss.
       Collections count one level each, and so do the prefixes the reader
       also recurses on: tagged literals, symbolic values (##Inf),
       metadata and discards. A namespaced map counts two, its prefix and
       its map;
     - a number literal is at most :max-number-chars long, because parsing
       a long integer literal takes time quadratic in its length;
     - a tagged literal is read only when :readers names its tag, #inst
       and #uuid included, because a tag reader is code that runs while
       the text is read;
     - the text holds exactly one form unless :one-form? is false, and
       every form satisfies :expect when it is given.

   `write-string` is the other direction: EDN text that read-string reads
   back to an equal value, printed the same whatever print vars the
   calling thread binds, with every hidden code point (briko.json/hidden?)
   escaped, and refusing anything EDN cannot carry. `write-pretty` writes
   the same text laid out over lines at a width, for files people read
   and diff. Both relax a refusal only when the caller asks (see
   `write-defaults`), so a writer that needs records, ratios or
   unreadable names says so at the call.

   Every refusal is an ex-info whose data carries a stable :type, one of
   the keywords in `refusal-types`, so a caller can branch on it without
   parsing the message."
  (:refer-clojure :exclude [read-string])
  (:require [babashka.fs :as fs]
            [briko.json :as json]
            [briko.utf8 :as utf8]
            [clojure.edn :as edn]
            [clojure.instant :as instant]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io IOException InputStream PushbackReader StringReader)
           (java.math BigDecimal BigInteger)
           (java.text SimpleDateFormat)
           (java.util Date Locale TimeZone UUID)
           (java.util.regex Matcher)))

(set! *warn-on-reflection* true)

(def defaults
  "The options a read uses where the caller gives none.

   - :max-bytes, the longest input in UTF-8 bytes: 1 MiB.
   - :max-depth, the deepest nesting of collections and prefixes: 64.
   - :max-number-chars, the longest number literal: 100 characters, which
     holds every long, double and realistic decimal.
   - :readers, a map from tag symbol to reader function: none, so every
     tagged literal is refused.
   - :one-form?, whether the text holds exactly one form: true.
   - :expect, a predicate every form must satisfy, or nil: none. It is
     anything Clojure calls with one argument and that answers for any
     form, such as a function, a set, a map or a keyword; a vector is
     refused, because calling one with a form throws."
  {:max-bytes 1048576
   :max-depth 64
   :max-number-chars 100
   :readers {}
   :one-form? true
   :expect nil})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-input ::too-large ::invalid-utf8 ::too-deep
    ::number-too-long ::tag-refused ::tag-failed ::malformed ::no-form
    ::trailing-form ::unexpected ::not-a-file ::unreadable
    ::not-edn ::unreadable-name})

(defn- refuse!
  "Throws an ex-info with message, whose data is data with :type set to
   type, and cause as its cause."
  ([type message] (refuse! type message {} nil))
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Options

(defn- pos-int-below?
  "Whether x is an integer above zero and below limit."
  [limit x]
  (and (int? x) (pos? (long x)) (< (long x) (long limit))))

(def ^:private option-checks
  ;; :max-bytes stays below Integer/MAX_VALUE because the stream read asks
  ;; for one byte more than the limit in an int.
  {:max-bytes [(partial pos-int-below? Integer/MAX_VALUE) "a positive int below Integer/MAX_VALUE"]
   :max-depth [(partial pos-int-below? Integer/MAX_VALUE) "a positive int"]
   :max-number-chars [(partial pos-int-below? Integer/MAX_VALUE) "a positive int"]
   :readers [(fn [m] (and (map? m) (every? (fn [[k v]] (and (symbol? k) (ifn? v))) m)))
             "a map from tag symbol to function"]
   :one-form? [boolean? "a boolean"]
   :expect [(fn [p] (or (nil? p) (and (ifn? p) (not (vector? p))))) "nil or a predicate other than a vector"]})

(defn- options
  "opts merged over `defaults`. Refuses opts that are not a map, an
   unknown key and a value that fails its check in option-checks."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {:options opts}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [[k [valid? wanted]] option-checks]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k :value (get opts k)})))
    opts))

;; Bytes and characters

(defn- too-large!
  "Refuses input longer than max-bytes."
  [max-bytes]
  (refuse! ::too-large (format "the input is larger than %d bytes" max-bytes) {:limit max-bytes}))

(defn- decode-utf-8
  "The text bs hold in UTF-8 (`briko.utf8/decode`), refusing malformed
   input with ::invalid-utf8."
  ^String [^bytes bs]
  (or (utf8/decode bs)
      (refuse! ::invalid-utf8 "the input is not valid UTF-8" {})))

(defn- utf-8-length
  "The length of s in UTF-8 (`briko.utf8/encoded-length`), refusing a
   string holding an unpaired surrogate, which has no UTF-8 encoding."
  ^long [^String s]
  (let [n (utf8/encoded-length s)]
    (when (neg? n)
      (refuse! ::invalid-utf8 "the input holds an unpaired surrogate and is not valid UTF-8" {}))
    n))

;; The scan
;;
;; The scan mirrors how clojure.edn's EdnReader recurses, so that the
;; frames it counts bound the reader's call depth. It has to be exact up
;; to the first syntax error only: the reader stops there, so nothing
;; after that point is ever read. It may count more frames than the reader
;; uses, never fewer.
;;
;; A frame is a collection, which ends at its closing delimiter, or a
;; prefix the reader handles by reading further forms inside the same call:
;;
;;   #tag x    one form, and the tagged literal is a form itself
;;   ##x       one form (##Inf), and the symbolic value is a form itself
;;   #_ x      one form, and the discard yields no form
;;   ^m x      two forms (the metadata, then the value); also #^m x
;;   #:ns {}   two forms (the namespace symbol, then the map), and the
;;             map is a collection of its own, so it counts two levels
;;
;; These are every prefix in EdnReader's dispatch table (^ { < _ : #) and
;; its macro table; #< is refused outright and reads nothing after it.

(def ^:private collection 1)
(def ^:private form-prefix 2) ; #tag and ##: completing x completes a form
(def ^:private discard 3)
(def ^:private two-forms 4)
(def ^:private one-form 5)

(defn- whitespace?
  "Whether c is whitespace to the reader, which counts the comma."
  [c]
  (let [c (char c)]
    (or (Character/isWhitespace c) (= c \,))))

(defn- terminating?
  "Whether c ends a token: whitespace or one of EdnReader's terminating
   macro characters. # and ' are constituents."
  [c]
  (or (whitespace? c)
      (case (char c)
        (\" \; \^ \( \) \[ \] \{ \} \\) true
        false)))

(defn- token-end
  "The index after the token that starts at i."
  ^long [^String s ^long i]
  (let [n (.length s)]
    (loop [j i]
      (if (and (< j n) (not (terminating? (.charAt s j))))
        (recur (inc j))
        j))))

(defn- string-end
  "The index after the string literal whose opening quote is at i, or the
   length of s when it is unterminated."
  ^long [^String s ^long i]
  (let [n (.length s)]
    (loop [j (inc i)]
      (if (< j n)
        (case (.charAt s j)
          \\ (recur (+ j 2))
          \" (inc j)
          (recur (inc j)))
        n))))

(defn- line-end
  "The index of the line break at or after i, or the length of s, where
   a comment that starts before i ends."
  ^long [^String s ^long i]
  (let [n (.length s)]
    (loop [j i]
      (if (and (< j n) (not= \newline (.charAt s j)) (not= \return (.charAt s j)))
        (recur (inc j))
        j))))

(defn- digit?
  "Whether c is a digit."
  [c]
  (Character/isDigit (char c)))

(defn- number-start?
  "Whether the token at i is a number literal, as EdnReader decides it:
   a digit, or a sign followed by a digit."
  [^String s ^long i]
  (when (< i (.length s))
    (let [c (.charAt s i)]
      (or (digit? c)
          (and (or (= c \+) (= c \-))
               (< (inc i) (.length s))
               (digit? (.charAt s (inc i))))))))

(defn- too-deep!
  "Refuses input that nests deeper than max-depth."
  [max-depth]
  (refuse! ::too-deep (format "the input nests deeper than %d levels" max-depth) {:limit max-depth}))

;; The skip and the screen
;;
;; Between two structural characters, most of a text is whitespace,
;; comments, strings, character literals and tokens. While the frame on
;; top of the stack is a collection, or there is none, such a form
;; completes nothing, so the scan may pass over a whole run of them
;; without looking at each. `skip-pattern` walks that run in one native
;; match: babashka interprets a loop written here at a few microseconds
;; per character, while java.util.regex runs compiled code on both
;; runtimes.
;;
;; The pattern accepts only what the per-character scan passes over
;; without a refusal, and stops at everything else, which the scan then
;; reads one step at a time: a number literal that may be longer than the
;; limit, a string never closed and a backslash at the end. Java's regex
;; reads code points where the scan reads UTF-16 chars, so a number
;; literal holding a surrogate or a character outside the Basic
;; Multilingual Plane is left to the scan, and a digit outside that plane
;; does not count as one, since the scan sees its high surrogate. Every
;; quantifier is possessive and the alternatives start with disjoint
;; characters, so the match never backtracks, its time is linear in what
;; it walks, and its stack does not grow with the length of the text.
;;
;; Most texts never reach the per-character scan at all. A frame is
;; pushed only at one of ( [ { ^ #, so a text holding at most :max-depth
;; of them, wherever they are, cannot nest too deep. When, besides, the
;; skip's alternatives together with the brackets, ^ and the dispatches
;; #{ #_ #^ #: ## walk the whole text, it holds no tag and no number
;; literal over the limit, and the scan would refuse nothing: that is
;; `screened?`, two native passes over the text.

(def ^:private token-char
  "A character inside a token: neither whitespace nor terminating."
  "[^\\p{javaWhitespace},\";^()\\[\\]{}\\\\]")

(def ^:private bmp-digit
  "A digit, as Character/isDigit decides for a UTF-16 char."
  "[\\p{javaDigit}&&[\\x{0}-\\x{FFFF}]]")

(defn- gap-or-atom
  "The alternatives of whitespace, a comment, a closed string, a
   character literal, a token other than a number literal, and a number
   literal of at most max-number-chars chars holding only characters of
   the Basic Multilingual Plane outside the surrogates."
  [^long max-number-chars]
  (str "[\\p{javaWhitespace},]++"
       "|;[^\\n\\r]*+"
       "|\"[^\"\\\\]*+(?:\\\\[\\s\\S][^\"\\\\]*+)*+\""
       "|\\\\[\\s\\S]" token-char "*+"
       ;; A token that is not a number literal, which # cannot start.
       "|(?![+-]?" bmp-digit ")[^\\p{javaWhitespace},\";^()\\[\\]{}\\\\#]" token-char "*+"
       ;; A number literal that ends within the limit.
       "|(?=[+-]?" bmp-digit ")"
       "[^\\p{javaWhitespace},\";^()\\[\\]{}\\\\\\x{D800}-\\x{DFFF}\\x{10000}-\\x{10FFFF}]{1,"
       max-number-chars "}+(?!" token-char ")"))

(defn- patterns
  "The :skip pattern of a run the scan may pass over while a collection
   or nothing is on top of the stack, and the :screen pattern of a text
   the scan refuses nothing of when it holds few enough frames."
  [^long max-number-chars]
  (let [alternatives (gap-or-atom max-number-chars)]
    {:skip (re-pattern (str "(?:" alternatives ")*+"))
     :screen (re-pattern (str "(?:" alternatives "|[()\\[\\]{}^]|#[{_^:#])*+"))}))

(def ^:private default-patterns (patterns (:max-number-chars defaults)))

(defn- patterns-for
  "The patterns for max-number-chars, built once for the default."
  [^long max-number-chars]
  (if (= max-number-chars (long (:max-number-chars defaults)))
    default-patterns
    (patterns max-number-chars)))

(defn- screened?
  "Whether s holds at most max-depth of the characters that push a frame
   and the screen walks it to its end, so the scan refuses nothing."
  [^String s ^long max-depth screen]
  (and (<= (.length (.replaceAll (re-matcher #"[^(\[{^#]++" s) "")) max-depth)
       (let [^Matcher m (re-matcher screen s)]
         (and (.lookingAt m) (= (.end m) (.length s))))))

(defn- scan!
  "Refuses text that nests deeper than :max-depth, holds a number literal
   longer than :max-number-chars or a tag :readers does not name. Linear
   in the length of the text, and never recursive."
  [^String s {:keys [max-depth max-number-chars readers]}]
  (let [max-depth (long max-depth)
        max-number-chars (long max-number-chars)
        {:keys [skip screen]} (patterns-for max-number-chars)]
    (when-not (screened? s max-depth screen)
      (let [n (.length s)
            stack (int-array (inc (min max-depth n)))
            depth (volatile! 0)
            push! (fn [kind]
                    (let [d (long @depth)]
                      (when (>= d max-depth)
                        (too-deep! max-depth))
                      (aset stack d (int kind))
                      (vreset! depth (inc d))))
            ;; A form ended: pop the prefixes it completes.
            complete! (fn []
                        (let [d (long @depth)]
                          (when (pos? d)
                            (let [top (aget stack (dec d))]
                              (cond
                                (= top form-prefix) (do (vreset! depth (dec d)) (recur))
                                (= top discard) (vreset! depth (dec d))
                                (= top two-forms) (aset stack (dec d) (int one-form))
                                (= top one-form) (do (vreset! depth (dec d)) (recur))
                                :else nil)))))
            ;; A closing delimiter: drop the prefixes still waiting for a form
            ;; (the reader refuses those) and the collection it closes.
            close! (fn []
                     (let [d (long @depth)]
                       (when (pos? d)
                         (let [top (aget stack (dec d))]
                           (vreset! depth (dec d))
                           (if (= top collection)
                             (complete!)
                             (recur))))))
            ;; atom! returns the index after the token boxed, so the loop
            ;; below coerces it to keep its index primitive.
            atom! (fn [^long i]
                    (let [end (token-end s i)]
                      (when (and (number-start? s i) (> (- end i) max-number-chars))
                        (refuse! ::number-too-long
                                 (format "a number literal is longer than %d characters" max-number-chars)
                                 {:limit max-number-chars}))
                      (complete!)
                      end))
            ^Matcher m (re-matcher skip s)
            ;; The index after the run `skip` walks from i when a form
            ;; there completes nothing, else i.
            skip-from (fn ^long [^long i]
                        (let [d (long @depth)]
                          (if (or (zero? d) (= collection (aget stack (dec d))))
                            (do (.region m i n)
                                (.lookingAt m)
                                (.end m))
                            i)))]
        (loop [i 0]
          (when (< i n)
            (let [c (.charAt s i)]
              (cond
                (whitespace? c) (recur (let [j (long (skip-from i))] (if (> j i) j (inc i))))
                (= c \;) (recur (line-end s i))
                (= c \") (let [j (long (skip-from i))]
                           (if (> j i)
                             (recur j)
                             (do (complete!) (recur (string-end s i)))))
                ;; A character literal: the character after the backslash,
                ;; whatever it is, then the rest of the token.
                (= c \\) (let [j (long (skip-from i))]
                           (if (> j i)
                             (recur j)
                             (let [end (if (< (inc i) n) (token-end s (+ i 2)) (long n))]
                               (complete!)
                               (recur end))))
                (or (= c \() (= c \[) (= c \{)) (do (push! collection) (recur (inc i)))
                (or (= c \)) (= c \]) (= c \})) (do (close!) (recur (inc i)))
                (= c \^) (do (push! two-forms) (recur (inc i)))
                (= c \#)
                (if (< (inc i) n)
                  (let [d (.charAt s (inc i))]
                    (cond
                      (= d \{) (do (push! collection) (recur (+ i 2)))
                      (= d \_) (do (push! discard) (recur (+ i 2)))
                      (or (= d \^) (= d \:)) (do (push! two-forms) (recur (+ i 2)))
                      (= d \#) (do (push! form-prefix) (recur (+ i 2)))
                      (Character/isLetter d)
                      (let [end (token-end s (inc i))
                            t (symbol (subs s (inc i) end))]
                        (when-not (contains? readers t)
                          (refuse! ::tag-refused (str "the input holds the tagged literal #" t
                                                      ", and no reader is given for it")
                                   {:tag t}))
                        (push! form-prefix)
                        (recur end))
                      ;; The reader refuses any other dispatch character
                      ;; here and reads nothing after it.
                      :else (recur (+ i 2))))
                  (recur (inc i)))
                :else (let [j (long (skip-from i))]
                        (if (> j i)
                          (recur j)
                          (recur (long (atom! i)))))))))))))

;; The read

(defn- refusing-reader
  "A tag reader for the tag t that throws, marking the exception with
   ::tag-refused for classify!."
  [t]
  (fn [_]
    (throw (ex-info (str "the input holds the tagged literal #" t ", and no reader is given for it")
                    {::tag-refused t}))))

(defn- guarded-reader
  "The caller's reader f for the tag t, with any exception it throws
   wrapped and marked with ::tag-failed for classify!."
  [t f]
  (fn [v]
    (try
      (f v)
      (catch Exception e
        (throw (ex-info (str "the reader for #" t " failed: " (or (ex-message e) (str e)))
                        {::tag-failed t}
                        e))))))

(defn- read-options
  "The options for clojure.edn/read: the caller's readers, guarded, and
   every other tag refused, #inst and #uuid included."
  [readers]
  ;; :readers shadows the two tags clojure.edn reads on its own; :default
  ;; refuses every other tag. The scan has refused unnamed tags already,
  ;; so these refusals are a second line.
  {:readers (merge {'inst (refusing-reader 'inst) 'uuid (refusing-reader 'uuid)}
                   (into {} (map (fn [[t f]] [t (guarded-reader t f)])) readers))
   :default (fn [t _] ((refusing-reader t) nil))})

(defn- classify!
  "Rethrows e, an exception of the reader, as a refusal: ::tag-refused
   or ::tag-failed when a tag reader marked its cause chain, else
   ::malformed."
  [e]
  (let [chain (take-while some? (iterate ex-cause e))
        marked (fn [k] (some #(when (contains? (ex-data %) k) %) chain))]
    (if-let [refused (marked ::tag-refused)]
      (refuse! ::tag-refused (ex-message refused) {:tag (::tag-refused (ex-data refused))} e)
      (if-let [failed (marked ::tag-failed)]
        (refuse! ::tag-failed (ex-message failed) {:tag (::tag-failed (ex-data failed))} e)
        (refuse! ::malformed (str "the input is not valid EDN: " (or (ex-message e) (str e))) {} e)))))

(defn- read-forms
  "Every form of text, read up to the second one when only one is wanted."
  [^String text {:keys [readers one-form? max-depth]}]
  (let [eof (Object.)
        in (PushbackReader. (StringReader. text))
        opts (assoc (read-options readers) :eof eof)]
    (try
      (loop [forms []]
        (let [form (edn/read opts in)]
          (cond
            (identical? form eof) forms
            (and one-form? (= 1 (count forms))) (conj forms form)
            :else (recur (conj forms form)))))
      (catch StackOverflowError e
        ;; The scan keeps nesting this deep away from the reader; a stack
        ;; smaller than :max-depth needs is refused the same way.
        (refuse! ::too-deep (format "the input nests too deep to read within %d levels" max-depth)
                 {:limit max-depth} e))
      (catch Exception e
        (classify! e)))))

(defn- describe
  "A short phrase naming the kind of x, such as \"a map\", for refusal
   messages that must not quote the value."
  [x]
  (cond
    (nil? x) "nil"
    ;; type, since babashka gives every record one class
    (record? x) (str "a record " (type x))
    (map? x) "a map"
    (vector? x) "a vector"
    (set? x) "a set"
    (seq? x) "a list"
    (string? x) "a string"
    (keyword? x) "a keyword"
    (symbol? x) "a symbol"
    :else (str "a " (.getName (class x)))))

(defn- expect!
  "form, refused with ::unexpected when expect is given and form does not
   satisfy it."
  [expect form]
  (when (and expect (not (expect form)))
    (refuse! ::unexpected (str "the input holds " (describe form) ", which is not what was expected")
             {:found (describe form)}))
  form)

(defn- read-text
  "The form, or with :one-form? false the vector of forms, text holds,
   after the scan; refuses no form or a trailing one."
  [^String text opts]
  (scan! text opts)
  (let [{:keys [one-form? expect]} opts
        forms (read-forms text opts)]
    (if one-form?
      (case (count forms)
        0 (refuse! ::no-form "the input holds no form")
        1 (expect! expect (first forms))
        (refuse! ::trailing-form "the input holds more than one form"))
      (mapv (partial expect! expect) forms))))

;; Entry points

(defn read-string
  "The form EDN text s holds, read within the bounds of opts (see
   `defaults` for the keys), or with :one-form? false a vector of every
   form. Throws an ex-info whose :type is in `refusal-types` otherwise."
  ([s] (read-string s nil))
  ([s opts]
   (let [opts (options opts)
         max-bytes (long (:max-bytes opts))]
     (when-not (string? s)
       (refuse! ::invalid-input (str "the input must be a string, not " (describe s))))
     ;; Every character takes at least one byte, so a string with more
     ;; characters than the limit is too large without encoding it.
     (when (or (> (.length ^String s) max-bytes) (> (utf-8-length s) max-bytes))
       (too-large! max-bytes))
     (read-text s opts))))

(defn read-bytes
  "The form the UTF-8 bytes bs hold, read like `read-string`."
  ([bs] (read-bytes bs nil))
  ([bs opts]
   (let [opts (options opts)]
     (when-not (bytes? bs)
       (refuse! ::invalid-input (str "the input must be a byte array, not " (describe bs))))
     (when (> (count bs) (long (:max-bytes opts)))
       (too-large! (:max-bytes opts)))
     (read-text (decode-utf-8 bs) opts))))

(defn read-stream
  "The form the UTF-8 stream in holds, read like `read-string`. Reads at
   most one byte past :max-bytes, so an endless stream is refused rather
   than buffered, and leaves in open."
  ([in] (read-stream in nil))
  ([in opts]
   (let [opts (options opts)]
     (when-not (instance? InputStream in)
       (refuse! ::invalid-input (str "the input must be an InputStream, not " (describe in))))
     (let [bs (try
                (.readNBytes ^InputStream in (int (inc (long (:max-bytes opts)))))
                (catch IOException e
                  (refuse! ::unreadable (str "the input cannot be read: " (or (ex-message e) (str e))) {} e)))]
       (read-bytes bs opts)))))

(defn- path-of
  "The path path names, a string, a Path or a File, or an ::invalid-input
   refusal, which never quotes it, for anything else and for a name
   holding NUL or one the platform cannot encode."
  ^java.nio.file.Path [path]
  (when-not (or (string? path) (instance? java.nio.file.Path path) (instance? java.io.File path))
    (refuse! ::invalid-input (str "the path must be a string, a Path or a File, not " (describe path))))
  (try
    (fs/path path)
    ;; InvalidPathException, which babashka does not expose
    (catch IllegalArgumentException e
      (refuse! ::invalid-input "the path is not a valid path name" {} e))))

(defn read-file
  "The form the UTF-8 file at path holds, read like `read-string`. Refuses
   anything but a regular file, so a FIFO cannot block the read, and adds
   the :file to every refusal but ::invalid-input, which refuses a path
   that is not a string, a Path or a File, or not a valid path name."
  ([path] (read-file path nil))
  ([path opts]
   (let [opts (options opts)
         path (path-of path)
         file (str path)]
     (try
       (when-not (fs/regular-file? path)
         (refuse! ::not-a-file (str file " is not a regular file")))
       (with-open [^InputStream in (try
                                     (io/input-stream (fs/file path))
                                     (catch IOException e
                                       (refuse! ::unreadable (str file " cannot be read: " (or (ex-message e) (str e))) {} e)))]
         (read-stream in opts))
       (catch clojure.lang.ExceptionInfo e
         (if (refusal? e)
           (throw (ex-info (str file ": " (ex-message e)) (assoc (ex-data e) :file file) e))
           (throw e)))))))

;; The write

(def ^:private named-chars
  "The characters Clojure prints by name, which EDN reads back."
  {\newline "\\newline" \space "\\space" \tab "\\tab"
   \backspace "\\backspace" \formfeed "\\formfeed" \return "\\return"})

(def ^:private string-escapes
  "The escapes Clojure's printer writes inside a string literal."
  {\" "\\\"" \\ "\\\\" \newline "\\n" \tab "\\t"
   \return "\\r" \formfeed "\\f" \backspace "\\b"})

(defn- not-edn!
  "Refuses x as a value EDN cannot represent, naming its class."
  [x]
  (refuse! ::not-edn (str "EDN cannot represent " (describe x)) {:class (.getName (class x))}))

(defn- frame!
  "Refuses a collection or tagged value that would sit deeper than the
   reader's default :max-depth, given the frames around it."
  [^long depth]
  (let [max-depth (long (:max-depth defaults))]
    (when (>= depth max-depth)
      (refuse! ::too-deep (format "the value nests deeper than %d levels" max-depth) {:limit max-depth}))))

(defn- string-literal
  "s as an EDN string literal: Clojure's escapes, then every remaining
   hidden code point as \\uXXXX, which the string reads back as the same
   character. Tab, newline and return never remain, so briko.json's
   escaper, which leaves those three alone, covers the rest."
  ^String [^String s]
  (str "\"" (json/escape-hidden (str/escape s string-escapes)) "\""))

(defn- char-literal
  "c as an EDN character literal: by name where Clojure has one, as
   \\uXXXX when hidden, and refused when it is half of a surrogate pair,
   which the reader refuses as a character literal."
  ^String [c]
  (let [c (char c)]
    (or (named-chars c)
        (cond
          (Character/isSurrogate c) (refuse! ::not-edn "EDN cannot represent a lone surrogate character"
                                             {:class "java.lang.Character"})
          (json/hidden? (int c)) (format "\\u%04X" (int c))
          :else (str "\\" c)))))

(defn- token-shaped?
  "Whether text reads as one token: no whitespace, comma or character on
   which the reader ends a token, and no # in front, which would start a
   dispatch the reader recurses through."
  [^String text]
  (and (pos? (.length text))
       (not= \# (.charAt text 0))
       (not-any? terminating? text)))

(defn- reads-back?
  "Whether text holds exactly one form and it equals v."
  [^String text v]
  (let [eof (Object.)
        in (PushbackReader. (StringReader. text))
        opts {:eof eof :readers {} :default (fn [_ _] eof)}]
    (try
      (let [x (edn/read opts in)]
        (and (= v x) (identical? eof (edn/read opts in))))
      (catch Exception _ false))))

(defn- readable-name?
  "Whether the keyword or symbol x prints as text the reader reads back as
   x and that holds no hidden code point, for which EDN has no escape.
   known is a volatile set of names already found readable in this write."
  [x known]
  (or (contains? @known x)
      (let [text (str x)]
        (when (and (= text (json/escape-hidden text))
                   (token-shaped? text)
                   (reads-back? text x))
          (vswap! known conj x)
          true))))

(def ^:private name-rebuilders
  "The function rebuilding a keyword or symbol of each kind from the text
   a tagged name carries: the keyword's text without its colon, the
   symbol's text."
  {:keyword keyword :symbol symbol})

(defn- name-node
  "The text of the keyword or symbol x, which sits inside depth frames.
   A name that does not read back is written as the tag :name-tags names
   for its kind over its text as a string, when the caller named one and
   the tag's reader rebuilds exactly x from that string, and refused with
   ::unreadable-name otherwise."
  ^String [x ^long depth {:keys [known name-tags]}]
  (if (readable-name? x known)
    (str x)
    (let [kind (if (keyword? x) :keyword :symbol)
          tag (get name-tags kind)
          text (if (keyword? x) (subs (str x) 1) (str x))]
      (when-not (and tag (= x ((name-rebuilders kind) text)))
        (refuse! ::unreadable-name
                 (str "a " (name kind) " does not print as EDN that reads back as itself")
                 {:kind kind}))
      (frame! depth)
      (str "#" tag " " (string-literal text)))))

(defn- double-text
  "The EDN text of the double d: ##NaN, ##Inf or ##-Inf, each a frame
   at depth, or Double/toString as Clojure prints it."
  ^String [^double d ^long depth]
  (cond
    (Double/isNaN d) (do (frame! depth) "##NaN")
    (= Double/POSITIVE_INFINITY d) (do (frame! depth) "##Inf")
    (= Double/NEGATIVE_INFINITY d) (do (frame! depth) "##-Inf")
    :else (Double/toString d)))

(defn- number-text
  "The EDN text of the number x as Clojure prints it. Refuses floats,
   which EDN cannot carry exactly, ratios unless ratios? is true, and a
   literal longer than the reader's default :max-number-chars."
  ^String [x ^long depth ratios?]
  (let [text (cond
               (or (instance? Long x) (instance? Integer x) (instance? Short x) (instance? Byte x)
                   (instance? BigInteger x)) (str x)
               (instance? clojure.lang.BigInt x) (str x "N")
               (instance? Double x) (double-text x depth)
               (instance? BigDecimal x) (str x "M")
               (and ratios? (ratio? x)) (str x)
               :else (not-edn! x))
        limit (long (:max-number-chars defaults))]
    (when (> (.length ^String text) limit)
      (refuse! ::number-too-long (format "a number literal is longer than %d characters" limit) {:limit limit}))
    text))

(defn- instant-text
  "d as an #inst literal in the form Clojure prints, refused unless
   clojure.instant reads it back to the same moment (a year outside 1 to
   9999 does not)."
  ^String [^Date d ^long depth]
  (frame! depth)
  (let [text (.format (doto (SimpleDateFormat. "yyyy-MM-dd'T'HH:mm:ss.SSS-00:00" Locale/US)
                        (.setTimeZone (TimeZone/getTimeZone "GMT")))
                      d)
        back (try (instant/read-instant-date text) (catch Exception _ nil))]
    (when-not (and back (= (.getTime d) (.getTime ^Date back)))
      (refuse! ::not-edn "an #inst cannot represent this date" {:class "java.util.Date"}))
    (str "#inst \"" text "\"")))

;; A write first turns the value into a tree of nodes: a string is an
;; atom's text, a map with :open, :close, :items and :length is a
;; collection, whose :items are nodes or, when :pairs? is true, [key
;; value] pairs of nodes. Every check runs while the tree is built, so
;; both layouts refuse the same values, and :length lets the pretty
;; layout decide whether a collection fits on the rest of a line without
;; writing it twice.

(defn- node-length
  "The length of node n written on one line."
  ^long [n]
  (if (string? n) (.length ^String n) (long (:length n))))

(defn- separated!
  "Calls (f x) for every x of xs, appending sep to sb between two calls."
  [^StringBuilder sb ^String sep xs f]
  (when-let [s (seq xs)]
    (f (first s))
    (doseq [x (rest s)]
      (.append sb sep)
      (f x))))

(defn- flat!
  "Appends node n to sb on one line, as write-string writes it."
  [^StringBuilder sb n]
  (if (string? n)
    (.append sb ^String n)
    (let [{:keys [^String open ^String close items pairs?]} n]
      (.append sb open)
      (if pairs?
        (separated! sb ", " items (fn [[k v]] (flat! sb k) (.append sb " ") (flat! sb v)))
        (separated! sb " " items (fn [item] (flat! sb item))))
      (.append sb close))))

(defn- flat-text
  "Node n written on one line."
  ^String [n]
  (if (string? n)
    n
    (let [sb (StringBuilder.)]
      (flat! sb n)
      (str sb))))

(defn- distinct-texts!
  "Refuses nodes, of a map's keys or a set's elements, when two of them
   write the same text, which would read back as a duplicate. Only a
   record written as a map writes the same text as another value."
  [nodes]
  (let [texts (map flat-text nodes)]
    (when-not (or (empty? texts) (apply distinct? texts))
      (refuse! ::not-edn "a record written as a map would read back as a duplicate key or element"
               {:class "clojure.lang.IRecord"}))))

(defn- seq-node
  "The node of a collection whose item nodes are items, between open and
   close."
  [^String open ^String close items]
  {:open open :close close :items items
   :length (+ (.length open) (.length close)
              (max 0 (dec (count items)))
              (long (reduce + 0 (map node-length items))))})

(declare node)

(defn- map-node
  "The node of the map entries of x, which sits inside depth frames, in
   their own order, or ordered by the text of their keys when
   :sort-keys? is true."
  [x ^long depth {:keys [sort-keys? records] :as ctx}]
  (frame! depth)
  (let [inner (inc depth)
        pairs (mapv (fn [[k v]] [(node k inner ctx) (node v inner ctx)]) x)
        _ (when (= :as-maps records) (distinct-texts! (map first pairs)))
        pairs (if sort-keys?
                (vec (sort-by (comp flat-text first) pairs))
                pairs)]
    {:open "{" :close "}" :items pairs :pairs? true
     :length (+ 2
                (* 2 (max 0 (dec (count pairs))))
                (long (reduce + 0 (map (fn [[k v]] (+ 1 (node-length k) (node-length v))) pairs))))}))

(defn- node
  "The node of x, which sits inside depth frames, written under the
   options of ctx."
  [x ^long depth ctx]
  (let [items (fn [xs] (frame! depth) (mapv #(node % (inc depth) ctx) xs))]
    (cond
      (nil? x) "nil"
      (boolean? x) (if x "true" "false")
      (string? x) (string-literal x)
      (or (keyword? x) (symbol? x)) (name-node x depth ctx)
      (char? x) (char-literal x)
      (number? x) (number-text x depth (:ratios? ctx))
      (instance? UUID x) (do (frame! depth) (str "#uuid \"" x "\""))
      (= Date (class x)) (instant-text x depth)
      (record? x) (if (= :as-maps (:records ctx)) (map-node x depth ctx) (not-edn! x))
      (map? x) (map-node x depth ctx)
      (vector? x) (seq-node "[" "]" (items x))
      (set? x) (let [elements (items x)]
                 (when (= :as-maps (:records ctx)) (distinct-texts! elements))
                 (seq-node "#{" "}" elements))
      (seq? x) (seq-node "(" ")" (items x))
      :else (not-edn! x))))

(defn- spaces
  "A string of n spaces."
  ^String [^long n]
  (str/join (repeat n " ")))

(defn- layout!
  "Appends node n to sb starting at column col and returns the column
   after it. A node that fits before width is written on one line;
   otherwise each item of a collection goes on its own line, aligned
   after the opening bracket, and a map's value follows its key."
  ^long [^StringBuilder sb n ^long col ^long width]
  (if (or (string? n) (<= (+ col (node-length n)) width))
    (do (flat! sb n)
        (+ col (node-length n)))
    (let [{:keys [^String open ^String close items pairs?]} n
          inner (+ col (.length open))
          indent (spaces inner)]
      (.append sb open)
      (loop [items (seq items)
             first? true
             c inner]
        (if items
          (do (when-not first?
                (.append sb "\n")
                (.append sb indent))
              (let [item (first items)
                    end (if pairs?
                          (let [[k v] item
                                after-key (layout! sb k inner width)]
                            (.append sb " ")
                            (layout! sb v (inc after-key) width))
                          (layout! sb item inner width))]
                (recur (next items) false end)))
          (do (.append sb close)
              (+ c (.length close))))))))

;; Options of the write

(def write-defaults
  "The options a write uses where the caller gives none.

   - :records, what a record becomes: :refuse, or :as-maps to write it
     as the map of its fields, which reads back as a plain map: :refuse.
   - :ratios?, whether a ratio is written as a ratio literal such as
     1/2, which clojure.edn and `read-string` read back exactly but the
     EDN specification does not define: false.
   - :name-tags, a map from :keyword and :symbol to a namespaced tag
     symbol: a keyword or symbol that would not read back as itself is
     written as that tag over its text as a string, read back by the
     readers `name-readers` makes from the same map: nil, so such a name
     is refused.

   `write-pretty` also takes:

   - :width, the column a line should not pass, a positive int: 80.
   - :sort-keys?, whether a map's entries are ordered by the text of
     their keys instead of the map's own order: false."
  {:records :refuse
   :ratios? false
   :name-tags nil
   :width 80
   :sort-keys? false})

(defn- tag-symbol?
  "Whether x is a namespaced symbol that writes as a tag and reads back."
  [x]
  (and (symbol? x)
       (some? (namespace x))
       (readable-name? x (volatile! #{}))))

(def ^:private write-option-checks
  {:records [#{:refuse :as-maps} ":refuse or :as-maps"]
   :ratios? [boolean? "a boolean"]
   :name-tags [(fn [m]
                 (or (nil? m)
                     (and (map? m)
                          (seq m)
                          (every? #{:keyword :symbol} (keys m))
                          (every? tag-symbol? (vals m))
                          (apply distinct? (vals m)))))
               "nil or a map from :keyword and :symbol to distinct namespaced tag symbols"]
   :width [(partial pos-int-below? Integer/MAX_VALUE) "a positive int"]
   :sort-keys? [boolean? "a boolean"]})

(defn- write-options
  "opts merged over `write-defaults`, refusing opts that are not a map, a
   key outside allowed and a value that fails its check."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge write-defaults opts)]
    (doseq [k allowed
            :let [[valid? wanted] (write-option-checks k)]]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    (assoc opts :known (volatile! #{}))))

(defn name-readers
  "The reader functions for the tags of `name-tags`, the :name-tags option
   of a write, as a map for the :readers option of `read-string`: each
   rebuilds the keyword or symbol from the string the write put under its
   tag, and refuses anything but a string. Refuses name-tags that the
   write would refuse with ::invalid-options."
  [name-tags]
  (when-not ((first (write-option-checks :name-tags)) name-tags)
    (refuse! ::invalid-options (str ":name-tags must be " (second (write-option-checks :name-tags))) {:option :name-tags}))
  (into {}
        (map (fn [[kind tag]]
               (let [rebuild (name-rebuilders kind)]
                 [tag (fn [text]
                        (if (string? text)
                          (rebuild text)
                          (throw (ex-info (str "#" tag " takes a string") {}))))])))
        name-tags))

(defn write-string
  "x as EDN text that `read-string` reads back to an equal value, given
   readers for #inst and #uuid when x holds a date or a UUID.

   The text is the same whatever print vars the calling thread binds, and
   equals what pr-str prints with *print-namespace-maps* false when x holds
   no hidden code point: namespaced maps print in full, never as #:ns{}.
   Every hidden code point (briko.json/hidden?) in a string or character
   is written as \\uXXXX.

   Accepts nil, booleans, strings, characters, keywords, symbols, longs
   and the smaller integers, BigInt, BigInteger, doubles, BigDecimal,
   java.util.Date, UUID, and maps, vectors, sets, lists and sequences of
   those; metadata is left out. A lazy sequence is realised in full, so an
   infinite one never returns. Refuses with ::not-edn a record, a ratio,
   a float, a lone surrogate character, a date outside the years 1 to
   9999 and every other object; with ::unreadable-name a keyword or
   symbol that would not read back as itself, such as (keyword \"a b\"),
   or that holds a hidden code point; with ::too-deep a value nesting
   deeper than the reader's default :max-depth; and with
   ::number-too-long a number longer than its default :max-number-chars.
   The text is not held to :max-bytes; a caller reading it back names the
   limit that fits.

   opts relax three refusals, each only when asked (see `write-defaults`):
   :records :as-maps writes a record as the map of its fields, so the text
   reads back equal to x with every record replaced by its map, and
   refuses with ::not-edn a map or set where that would read back as a
   duplicate; :ratios? true writes ratios; :name-tags writes an
   unreadable keyword or symbol under a tag that `name-readers` reads
   back. A name that tag could not rebuild exactly, such as a symbol
   whose namespace holds a slash, stays refused."
  (^String [x] (write-string x nil))
  (^String [x opts]
   (let [sb (StringBuilder.)]
     (flat! sb (node x 0 (write-options opts #{:records :ratios? :name-tags})))
     (str sb))))

(defn write-pretty
  "x as EDN text laid out over lines, ending with one newline, for files
   that people read and diff and programs read back: accepts, escapes and
   refuses exactly what `write-string` does with the same opts, and
   `read-string` reads the text back to the same value.

   The layout depends only on x and opts, never on print vars. A
   collection that fits before :width is written on one line as
   write-string writes it; otherwise each of its items goes on its own
   line, aligned one column after its opening bracket, and each value of
   a map follows its key on the key's line. A line passes :width only
   where a key, string or other atom is too long to fit, since atoms are
   never broken. A map keeps its own entry order (array maps and sorted
   maps write in the order they hold), or with :sort-keys? true is
   ordered by the text of its keys, which orders keys of any type
   without comparing them."
  (^String [x] (write-pretty x nil))
  (^String [x opts]
   (let [opts (write-options opts #{:records :ratios? :name-tags :width :sort-keys?})
         sb (StringBuilder.)]
     (layout! sb (node x 0 opts) 0 (:width opts))
     (.append sb "\n")
     (str sb))))
