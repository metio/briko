;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.utf8
  "Decodes bytes as UTF-8 strictly: malformed input is reported instead
   of being replaced by U+FFFD, so text that reaches a reader is the text
   the bytes hold, and a digest over the bytes describes it. Measures how
   many bytes a string takes in UTF-8 without encoding it on the JVM, and
   reports a string no UTF-8 can carry instead of counting a replacement.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:import (java.nio ByteBuffer CharBuffer)
           (java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-input})

(defn decode
  "The String the byte array `bs` holds in UTF-8, or nil when it is not
   valid UTF-8: a malformed or truncated sequence, an overlong form, an
   encoded surrogate or a code point above U+10FFFF. Anything but a byte
   array is refused with ::invalid-input."
  [bs]
  (when-not (bytes? bs)
    (throw (ex-info "decode takes a byte array" {:type ::invalid-input})))
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap ^bytes bs)))
    (catch CharacterCodingException _ nil)))

(def ^:private babashka?
  "Whether this runs under babashka, which interprets a loop written here
   while the JDK's encoder runs natively; on the JVM a compiled loop over
   the characters is the faster of the two."
  (some? (System/getProperty "babashka.version")))

(defn- counted-length
  "The UTF-8 length of s counted in a loop over its characters, or -1
   when s holds a surrogate standing alone."
  ^long [^String s]
  (let [n (.length s)]
    (loop [i 0
           total 0]
      (if (< i n)
        (let [c (int (.charAt s i))]
          (cond
            (< c 0x80) (recur (inc i) (inc total))
            (< c 0x800) (recur (inc i) (+ total 2))
            (or (< c 0xD800) (> c 0xDFFF)) (recur (inc i) (+ total 3))
            (and (< c 0xDC00) (< (inc i) n) (<= 0xDC00 (int (.charAt s (inc i))) 0xDFFF))
            (recur (+ i 2) (+ total 4))
            :else -1))
        total))))

(defn- encoded-length*
  "The UTF-8 length of s as the JDK's strict encoder finds it, or -1 when
   the encoder reports an unpaired surrogate."
  ^long [^String s]
  (let [encoder (doto (.newEncoder StandardCharsets/UTF_8)
                  (.onMalformedInput CodingErrorAction/REPORT)
                  (.onUnmappableCharacter CodingErrorAction/REPORT))]
    (try
      (long (.remaining ^ByteBuffer (.encode encoder (CharBuffer/wrap s))))
      (catch CharacterCodingException _ -1))))

(defn encoded-length
  "The number of bytes the string s takes in UTF-8, or -1 when s holds a
   surrogate standing alone, which no UTF-8 can carry. A caller that
   bounds input by its size in bytes refuses -1 rather than counting the
   replacement character an encoder would write in its place, so every
   limit in briko measures the same bytes. Anything but a string is
   refused with ::invalid-input."
  ^long [s]
  (when-not (string? s)
    (throw (ex-info "encoded-length takes a string" {:type ::invalid-input})))
  (if babashka?
    (encoded-length* s)
    (counted-length s)))
