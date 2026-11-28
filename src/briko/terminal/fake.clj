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
    "The questions the fake was asked, in order: [:env name], [:tty? stream]
     and [:size]."))

(defn terminal
  "A Terminal answering from script:

     :env   a map from variable name to value; a missing name is unset
     :tty   a map from stream (:stdin, :stdout, :stderr) to true, false or
            nil (cannot be told); a missing stream is no terminal
     :size  [rows columns] of the controlling terminal, or nil for none

   Every key is optional. It also satisfies `Recorder`."
  [{:keys [env tty size]}]
  (let [asked (atom [])]
    (reify
      terminal/Terminal
      (env [_ name]
        (swap! asked conj [:env name])
        (get env name))
      (tty? [_ stream]
        (swap! asked conj [:tty? stream])
        (get tty stream false))
      (size [_]
        (swap! asked conj [:size])
        size)
      Recorder
      (calls [_] @asked))))
