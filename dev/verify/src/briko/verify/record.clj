;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.record
  "Records the harness's rows anew into dev/verify/rows, after a change
   whose verdicts are meant to change: `bb verify:record` records every
   part, `bb verify:record main mutants` the parts named. The parts are
   main (layer C over src), state and sweep (layers B and A over src) and
   mutants (every mutant root). roots writes the mutant roots under
   target/verify/mutants and records nothing. Read the diff of the rows
   before committing them: a verdict that changed is the finding."
  (:require [babashka.fs :as fs]
            [briko.verify.harness :as h]
            [briko.verify.layers :as layers]))

(defn- record-entry!
  "Runs a registry entry over its root and writes its slim rows to its
   recorded file."
  [registry entry]
  (let [src (if (= "main" (:root entry)) (h/src) (get-in registry [:roots (:root entry)]))
        results (h/run-entry registry entry src (h/solver))]
    (h/write-rows! (:recorded entry) (mapv h/slim results))
    (println "recorded" (:recorded entry) (count results) "results")))

(defn- main!
  "Records the main entries of layer C."
  [registry]
  (doseq [e (:recall registry) :when (= "main" (:root e))]
    (record-entry! registry e)))

(defn- state!
  "Records the state models' rows over src."
  []
  (let [f (str (fs/path h/rows-dir "state-main.edn"))]
    (h/write-rows! f (layers/state-rows "main"))
    (println "recorded" f)))

(defn- sweep!
  "Records the sweep's rows over src."
  []
  (let [f (str (fs/path h/rows-dir "sweep-main.edn"))]
    (h/write-rows! f (layers/sweep-rows "main" (h/src)))
    (println "recorded" f)))

(defn- mutants!
  "Writes every mutant root, then records the rows of each: the registry
   entry of a layer C mutant, and the state model of a layer B one, run in
   a child process with the mutant first on its classpath."
  [registry]
  (doseq [m (h/mutants)]
    (let [root (h/materialize! m)]
      (case (:layer m)
        :C (doseq [e (:recall registry) :when (= (h/root-label m) (:root e))]
             (record-entry! registry e))
        :B (let [f (str (fs/path h/rows-dir (str "state-mut-" (:name m) ".edn")))]
             (h/write-rows! f (h/state-rows-in-child m root))
             (println "recorded" f))))))

(defn- roots!
  "Writes every mutant root."
  []
  (doseq [m (h/mutants)]
    (println "wrote" (h/materialize! m))))

(defn -main
  "Records the parts named in args, every part when none is named."
  [& args]
  (let [parts (set (or (seq args) ["main" "state" "sweep" "mutants"]))
        registry (h/registry)]
    (when (parts "roots") (roots!))
    (when (parts "main") (main! registry))
    (when (parts "state") (state!))
    (when (parts "sweep") (sweep!))
    (when (parts "mutants") (mutants! registry))
    (shutdown-agents)))
