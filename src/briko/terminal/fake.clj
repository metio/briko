;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.terminal.fake
  "A scripted `briko.terminal/Terminal` for tests: it answers from a map
   and records every question it was asked, so a test can give a decision
   any environment, any mix of terminals and any size without a terminal.

     (def t (fake/terminal {:env {\"NO_COLOR\" \"1\"} :tty {:stdout true} :size [24 80]}))
     (briko.terminal/color? :stdout {:terminal t})  ;; => false
     (fake/calls t)  ;; => [[:env \"FORCE_COLOR\"] [:env \"NO_COLOR\"]]"
  (:require [briko.terminal :as terminal]))

(defprotocol Recorder
  "What a scripted terminal remembers."
  (calls [fake]
    "The questions the fake was asked, in order: [:env name], [:tty? stream],
     [:window-size] and [:console?]."))

(defrecord ScriptedTerminal [script asked]
  terminal/Terminal
  (env [_ name]
    (swap! asked conj [:env name])
    (get (:env script) name))
  (tty? [_ stream]
    (swap! asked conj [:tty? stream])
    (get (:tty script) stream false))
  (window-size [_]
    (swap! asked conj [:window-size])
    (:size script))
  (console? [_]
    (swap! asked conj [:console?])
    (true? (:console script)))
  Recorder
  (calls [_] @asked))

(defn terminal
  "A Terminal answering from script:

     :env      a map from variable name to value; a missing name is unset
     :tty      a map from stream (:stdin, :stdout, :stderr) to true, false
               or nil (cannot be told); a missing stream is no terminal
     :size     [rows columns] of the controlling terminal, or nil for none
     :console  whether the runtime reports a console; false when missing

   Every key is optional. It also satisfies `Recorder`. It is a record,
   because babashka stops counting a reify as satisfying a protocol once
   a record extends that protocol."
  [script]
  (->ScriptedTerminal (select-keys script [:env :tty :size :console]) (atom [])))
