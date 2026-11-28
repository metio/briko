;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.utf8
  "Decodes bytes as UTF-8 strictly: malformed input is reported instead
   of being replaced by U+FFFD, so text that reaches a reader is the text
   the bytes hold, and a digest over the bytes describes it.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:import (java.nio ByteBuffer)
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
