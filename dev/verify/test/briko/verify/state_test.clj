;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.state-test
  "Layer B: the state models of briko.lru and briko.mcp.cancel keep every
   property over src, and each layer B mutant, loaded in a child process
   ahead of briko's own source, breaks the property recorded for it."
  (:require [babashka.fs :as fs]
            [briko.verify.harness :as h]
            [briko.verify.layers :as layers]
            [briko.verify.test-support :as ts]
            [clojure.test :refer [deftest is testing]]
            [pruvo.layers :as pl]))

(defn- same-rows
  "Asserts that fresh rows match the recorded rows key for key."
  [recorded fresh]
  (let [rep (pl/compare-rows recorded fresh)]
    (is (= (count recorded) (count fresh) (:recorded-matched rep)) "fresh rows cover exactly the recorded keys")
    (is (empty? (:diffs rep)))
    (is (= (set recorded) (set fresh)) "every row, invariant and state count included")))

(deftest the-models-hold-over-the-main-root
  (let [recorded (h/read-rows (fs/path h/rows-dir "state-main.edn"))
        fresh (layers/state-rows "main")]
    (same-rows recorded fresh)
    (is (every? #{:clean} (map :verdict fresh)))))

(deftest every-state-mutant-breaks-its-property
  (ts/with-temp-dir
    (fn [dir]
      (doseq [m (h/mutants) :when (= :B (:layer m))]
        (testing (:name m)
          (let [root (h/materialize! m dir (h/src))
                recorded (h/read-rows (fs/path h/rows-dir (str "state-mut-" (:name m) ".edn")))
                fresh (h/state-rows-in-child m root)]
            (same-rows recorded fresh)
            (is (some #{:violated} (map :verdict fresh)))))))))
