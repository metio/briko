;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.exit.fake
  "Hooks for tests of code that cleans up on exit: `hooks` records the
   thread a registry would install as a JVM shutdown hook, and `exit!`
   runs it as the JVM would on exit, without the JVM exiting.

     (let [hooks (fake/hooks)
           registry (exit/registry {:hooks hooks})]
       (exit/register! #(println \"bye\") {:registry registry})
       (fake/exit! hooks))                 ; prints bye, => 1"
  (:require [briko.exit :as exit]))

(set! *warn-on-reflection* true)

(defrecord RecordingHooks [threads]
  exit/Hooks
  (-install! [_ thread] (swap! threads conj thread)))

(defn hooks
  "Hooks that record the threads installed into them."
  []
  (->RecordingHooks (atom [])))

(defn installed
  "How many threads were installed into hooks."
  [hooks]
  (count @(:threads hooks)))

(defn exit!
  "Runs every thread installed into hooks on the calling thread, as the
   JVM runs its shutdown hooks, and returns how many ran."
  [hooks]
  (let [threads @(:threads hooks)]
    (doseq [^Thread t threads] (.run t))
    (count threads)))
