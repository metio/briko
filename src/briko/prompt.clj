;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.prompt
  "Asks the operator at the terminal: a line of text, a secret that is not
   echoed, a y/N confirmation, or a typed word.

   An answer means a person answered only when a person is there, so every
   question is refused with ::unattended before anything is shown unless
   `briko.terminal/attended?` holds, and the real `Console` talks to the
   controlling terminal (/dev/tty) rather than stdin, so a pipe feeding the
   program cannot answer for the operator.

   An answer is one line of at most :max-bytes bytes (4096 by default) of
   valid UTF-8 without control characters; the end of input, a longer line
   and any other bytes are refused, never cut or repaired. A confirmation
   and a typed word turn every refusal of the answer into no.

   Every function takes an optional map of options:

     :console    the Console to talk through; `tty` by default
     :terminal   the briko.terminal/Terminal that decides whether an
                 operator is attended; briko.terminal/system by default
     :when-unknown  :unattended (the default) or :console, passed to
                 briko.terminal/attended? for streams whose kind cannot be
                 told
     :max-bytes  the longest answer, from 1 to 65536 bytes

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`. No refusal carries the answer."
  (:require [briko.protocol :as protocol]
            [briko.process :as process]
            [briko.terminal :as terminal]
            [briko.text :as text]
            [briko.utf8 :as utf8]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream FileInputStream FileOutputStream InputStream OutputStream)
           (java.nio.charset StandardCharsets)
           (java.util Locale)))

(set! *warn-on-reflection* true)

(defprotocol Console
  "Where a question is shown and its answer read."
  (show! [console text]
    "Shows text, the question, to the operator, without a line break.")
  (read-answer! [console max-bytes hidden?]
    "Reads one line from the operator: {:bytes b} with the bytes before the
     line break, at most max-bytes of them; {:too-long true} once more than
     max-bytes arrived before the line break, after reading and discarding
     the rest of that line, so it cannot answer the next question; or
     {:eof true} at the end of input. With hidden? the terminal does not
     echo what is typed, and echo is restored before it returns."))

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::unattended ::eof ::too-long ::invalid-answer ::unavailable})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; The real console

(def ^:private tty-path
  "The controlling terminal."
  "/dev/tty")

(defn read-line-bytes
  "Reads one line from in as described by `read-answer!`: {:bytes b},
   {:too-long true} or {:eof true}. A carriage return right before the line
   feed is dropped. Bytes after max-bytes are read and discarded up to the
   line break, so memory stays bounded whatever arrives."
  [^InputStream in max-bytes]
  (let [buffer (ByteArrayOutputStream.)
        max-bytes (long max-bytes)]
    (loop [n 0
           over? false]
      (let [b (.read in)]
        (cond
          (neg? b) (cond
                     (or over? (> n max-bytes)) {:too-long true}
                     (zero? n) {:eof true}
                     :else {:bytes (.toByteArray buffer)})
          (= 10 b) (let [bs (.toByteArray buffer)
                         len (alength bs)
                         bs (if (and (pos? len) (= 13 (aget bs (dec len))))
                              (java.util.Arrays/copyOf bs (int (dec len)))
                              bs)]
                     (if (or over? (> (alength ^bytes bs) max-bytes))
                       {:too-long true}
                       {:bytes bs}))
          ;; one byte past the limit is kept, as it may be the carriage
          ;; return of a CRLF line break
          (> n max-bytes) (recur (inc n) true)
          :else (do (.write buffer (int b)) (recur (inc n) over?)))))))

(defn- stty
  "Runs stty with args against the controlling terminal, returning its
   trimmed output, or nil when it fails."
  [args]
  (let [{:keys [exit out]} (process/run (into ["stty"] args) {:in :tty :timeout-ms 5000})]
    (when (zero? (long exit))
      (str/trim out))))

(defn- with-echo-off
  "Calls f with echo turned off on the controlling terminal, restoring the
   terminal's whole previous state (stty -g) afterwards, also when f throws.
   Refuses with ::unavailable when the state cannot be saved or echo cannot
   be turned off, because a secret must never be echoed."
  [f]
  (let [saved (stty ["-g"])]
    (when (str/blank? saved)
      (refuse! ::unavailable "cannot read the terminal's settings to hide the answer" {}))
    (try
      (when-not (stty ["-echo"])
        (refuse! ::unavailable "cannot turn off echo to hide the answer" {}))
      (f)
      (finally
        (stty [saved])))))

(defrecord TtyConsole []
  Console
  (show! [_ question]
    (with-open [out (FileOutputStream. ^String tty-path)]
      (.write ^OutputStream out (.getBytes ^String question StandardCharsets/UTF_8))
      (.flush out)))
  (read-answer! [_ max-bytes hidden?]
    (let [read-line! (fn []
                       (with-open [in (FileInputStream. ^String tty-path)]
                         (read-line-bytes in max-bytes)))]
      (if hidden?
        (let [answer (with-echo-off read-line!)]
          ;; the line feed the operator typed was not echoed either
          (with-open [out (FileOutputStream. ^String tty-path)]
            (.write ^OutputStream out (int 10))
            (.flush out))
          answer)
        (read-line!)))))

(def tty
  "The Console of the controlling terminal: questions are written to
   /dev/tty and answers read from it, so neither a redirected stderr nor a
   piped stdin takes part. Hidden answers turn echo off with `stty -echo`
   (run through briko.process against the terminal) and restore the saved
   state afterwards."
  (->TtyConsole))

;; Options

(def default-max-bytes
  "The longest answer by default, in bytes."
  4096)

(def max-max-bytes
  "The largest :max-bytes accepted."
  65536)

(def ^:private allowed
  {:console tty
   :terminal terminal/system
   :when-unknown :unattended
   :max-bytes default-max-bytes})

(defn- options
  "opts merged over the defaults, refused when an option is unknown or its
   value invalid."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys allowed)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge allowed opts)]
    (when-not (protocol/implements? Console (:console opts))
      (refuse! ::invalid-options ":console must satisfy briko.prompt/Console" {:option :console}))
    (when-not (protocol/implements? terminal/Terminal (:terminal opts))
      (refuse! ::invalid-options ":terminal must satisfy briko.terminal/Terminal" {:option :terminal}))
    (when-not (#{:unattended :console} (:when-unknown opts))
      (refuse! ::invalid-options ":when-unknown must be :unattended or :console" {:option :when-unknown}))
    (let [n (:max-bytes opts)]
      (when-not (and (int? n) (<= 1 (long n) max-max-bytes))
        (refuse! ::invalid-options (str ":max-bytes must be an int from 1 to " max-max-bytes) {:option :max-bytes})))
    opts))

(defn- check-question!
  "Refuses a question that is not a string."
  [question]
  (when-not (string? question)
    (refuse! ::invalid-options "the question must be a string" {:option :question})))

;; Answers

(defn- control?
  "Whether the UTF-16 unit c is a control character: C0, DEL or C1."
  [c]
  (let [c (long c)]
    (or (< c 0x20) (<= 0x7f c 0x9f))))

(defn answer-text
  "The text a reply of `read-answer!` holds, or a refusal: ::eof at the end
   of input, ::too-long for a longer line, ::invalid-answer for bytes that
   are not UTF-8 or text holding a control character (an arrow key or a
   pasted escape sequence)."
  [reply]
  (cond
    (:eof reply) (refuse! ::eof "the input ended before an answer" {})
    (:too-long reply) (refuse! ::too-long "the answer is too long" {})
    :else (let [text (utf8/decode (:bytes reply))]
            (cond
              (nil? text) (refuse! ::invalid-answer "the answer is not valid UTF-8" {})
              (some control? (map int text))
              (refuse! ::invalid-answer "the answer holds a control character" {})
              :else text))))

(defn- ask*
  "Shows question and reads the answer, refusing first when nobody is
   attended."
  [question opts hidden?]
  (check-question! question)
  (let [{:keys [console max-bytes] :as opts} (options opts)]
    (when-not (terminal/attended? (select-keys opts [:terminal :when-unknown]))
      (refuse! ::unattended "nobody is at a terminal to answer" {}))
    (show! console (str (text/printable question) " "))
    (answer-text (read-answer! console max-bytes hidden?))))

(defn ask
  "Asks question and returns the line the operator typed, as typed (the
   empty string for an empty line). The question is shown as one printable
   line (briko.text/printable) followed by a space, so text from elsewhere
   cannot draw on the terminal or break the line. Refuses with
   ::unattended before showing anything when nobody is attended, and with
   ::eof, ::too-long or ::invalid-answer as `answer-text` does."
  ([question] (ask question nil))
  ([question opts]
   (ask* question opts false)))

(defn ask-secret
  "As `ask`, with the terminal's echo off while the operator types, for a
   passphrase or a token. Refuses with ::unavailable when echo cannot be
   turned off, rather than show the secret. The answer never appears in a
   refusal."
  ([question] (ask-secret question nil))
  ([question opts]
   (ask* question opts true)))

(defn- answered
  "The answer to question, or nil when the answer was refused. Refusals of
   the question itself (::unattended, ::invalid-options, ::unavailable)
   propagate."
  [question opts]
  (try
    (ask* question opts false)
    (catch clojure.lang.ExceptionInfo e
      (when-not (contains? #{::eof ::too-long ::invalid-answer} (:type (ex-data e)))
        (throw e)))))

(defn- folded
  "s trimmed and lower-cased independently of the default locale."
  [^String s]
  ;; str/lower-case folds by the default locale, where a Turkish one turns
  ;; I into a dotless i
  #_{:splint/disable [style/prefer-clj-string]}
  (.toLowerCase (str/trim s) Locale/ROOT))

(defn confirm?
  "Asks question followed by \" [y/N] \" and returns true only when the
   operator answers y or yes, in any case and with surrounding spaces. Every
   other answer, an empty one, the end of input and a refused answer are
   no. Refuses with ::unattended before showing anything when nobody is
   attended: a confirmation nobody could give is the caller's to handle,
   typically with a --yes flag."
  ([question] (confirm? question nil))
  ([question opts]
   (check-question! question)
   (boolean (some-> (answered (str question " [y/N]") opts) folded #{"y" "yes"}))))

(defn- check-word!
  "Refuses a word that is not a non-empty string of printable characters
   without whitespace."
  [word]
  (when-not (and (string? word)
                 (re-matches #"\S+" word)
                 (= word (text/printable word)))
    (refuse! ::invalid-options "the word must be printable text without whitespace" {:option :word})))

(defn typed?
  "Asks question and returns true only when the operator types word, in
   any case and with surrounding spaces, as the deliberate step before an
   action that cannot be undone. Anything else, the end of input and a
   refused answer are false. Refuses a word holding whitespace or hidden
   characters with ::invalid-options, and refuses with ::unattended before
   showing anything when nobody is attended."
  ([question word] (typed? question word nil))
  ([question word opts]
   (check-question! question)
   (check-word! word)
   (= (folded word) (some-> (answered question opts) folded))))
