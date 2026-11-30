;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.prompt.fake
  "A scripted `briko.prompt/Console` for tests: it answers from a list and
   records what it showed and how it was asked, so a test can drive every
   question without a terminal. Whether anybody is attended is decided by
   the :terminal option, so pair it with a briko.terminal.fake terminal.

     (def c (fake/console [\"yes\"]))
     (def t (briko.terminal.fake/terminal {:tty {:stdin true :stderr true}}))
     (briko.prompt/confirm? \"Proceed?\" {:console c :terminal t})  ;; => true
     (fake/shown c)  ;; => [\"Proceed? [y/N] \"]"
  (:require [briko.prompt :as prompt])
  (:import (java.io ByteArrayInputStream)
           (java.nio.charset StandardCharsets)))

(defprotocol Recorder
  "What a scripted console remembers."
  (shown [fake]
    "The texts the console showed, in order.")
  (reads [fake]
    "Each read, in order, as {:max-bytes n :hidden? bool}."))

(defn- reply
  "The reply of read-answer! for one scripted answer within max-bytes."
  [answer max-bytes]
  (cond
    (= :eof answer) {:eof true}
    (bytes? answer) (prompt/read-line-bytes (ByteArrayInputStream. ^bytes answer) max-bytes)
    :else (prompt/read-line-bytes
           (ByteArrayInputStream. (.getBytes (str answer "\n") StandardCharsets/UTF_8))
           max-bytes)))

(defrecord ScriptedConsole [answers shown-texts read-calls]
  prompt/Console
  (show! [_ text]
    (swap! shown-texts conj text))
  (read-answer! [_ max-bytes hidden?]
    (swap! read-calls conj {:max-bytes max-bytes :hidden? (boolean hidden?)})
    (let [[before] (swap-vals! answers #(vec (rest %)))]
      (if (seq before)
        (reply (first before) max-bytes)
        {:eof true})))
  Recorder
  (shown [_] @shown-texts)
  (reads [_] @read-calls))

(defn console
  "A Console answering each read with the next of answers:

     a string      the operator types it and presses enter (a string
                   holding a line feed answers with the text before it)
     a byte array  raw bytes as read from the terminal, a line feed ending
                   the line, without one the end of input after them
     :eof          the end of input

   Once the answers run out, every read is the end of input. Reads are
   bounded by max-bytes exactly as the real console bounds them. It also
   satisfies `Recorder`. It is a record, because babashka stops counting a
   reify as satisfying a protocol once a record extends that protocol."
  [answers]
  (->ScriptedConsole (atom (vec answers)) (atom []) (atom [])))
