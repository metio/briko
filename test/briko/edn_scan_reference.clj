;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-scan-reference
  "The depth, number-length and tag scan of briko.edn written as one
   loop over the characters, kept as the oracle `briko.edn/scan!` must
   agree with: the property tests compare the two on generated text, and
   dev/briko/edn_bench.clj times them against each other. Each refusal
   is the ex-info briko.edn throws, with the same message and data.")

(set! *warn-on-reflection* true)

(defn- refuse!
  "Throws the ex-info briko.edn throws for a refusal of type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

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
  (refuse! :briko.edn/too-deep (format "the input nests deeper than %d levels" max-depth) {:limit max-depth}))

(defn scan!
  "Refuses text that nests deeper than :max-depth, holds a number literal
   longer than :max-number-chars or a tag :readers does not name. Linear
   in the length of the text, and never recursive."
  [^String s {:keys [max-depth max-number-chars readers]}]
  (let [max-depth (long max-depth)
        max-number-chars (long max-number-chars)
        n (.length s)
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
                    (refuse! :briko.edn/number-too-long
                             (format "a number literal is longer than %d characters" max-number-chars)
                             {:limit max-number-chars}))
                  (complete!)
                  end))]
    (loop [i 0]
      (when (< i n)
        (let [c (.charAt s i)]
          (cond
            (whitespace? c) (recur (inc i))
            (= c \;) (recur (line-end s i))
            (= c \") (do (complete!) (recur (string-end s i)))
            ;; A character literal: the character after the backslash,
            ;; whatever it is, then the rest of the token.
            (= c \\) (let [end (if (< (inc i) n) (token-end s (+ i 2)) (long n))]
                       (complete!)
                       (recur end))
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
                      (refuse! :briko.edn/tag-refused (str "the input holds the tagged literal #" t
                                                           ", and no reader is given for it")
                               {:tag t}))
                    (push! form-prefix)
                    (recur end))
                  ;; The reader refuses any other dispatch character here
                  ;; and reads nothing after it.
                  :else (recur (+ i 2))))
              (recur (inc i)))
            :else (recur (long (atom! i)))))))))
