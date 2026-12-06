;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.test-support
  "What the harness's tests share: the solver policy and the comparison of
   fresh verdict rows with recorded ones."
  (:require [babashka.fs :as fs]
            [briko.verify.harness :as h]
            [clojure.test :refer [is testing]]
            [pruvo.verdict :as vd]))

(defn with-solver
  "Calls f when the solver is found. Without one the test is skipped with
   a message, and asserts that no solver was found; PRUVO_REQUIRE_SOLVER=1
   turns the skip into a failure, for a CI job that installs one."
  [test-name f]
  (cond (h/solver-found?) (f)
        (= "1" (System/getenv "PRUVO_REQUIRE_SOLVER"))
        (is false (str test-name ": no " (name (h/solver)) " found, and PRUVO_REQUIRE_SOLVER=1"))
        :else (do (println (str "SKIPPED " test-name ": no " (name (h/solver))
                                "; set PRUVO_CVC5 or put cvc5 on the PATH"))
                  (is (not (h/solver-found?)) "the skip happens only when no solver is found"))))

(defn same-verdicts
  "Asserts that fresh verdict rows cover exactly the recorded keys with
   the recorded verdicts."
  [recorded fresh]
  (is (seq recorded) "the recorded rows are not empty")
  (is (= {:both (count recorded) :only-recorded 0 :only-fresh 0}
         (vd/coverage-of recorded fresh))
      "fresh rows cover exactly the recorded keys")
  (doseq [d (vd/compare-rows recorded fresh)]
    (testing (pr-str (:key d))
      (is (= (:recorded d) (:fresh d)) (str "sat goals recorded " (:recorded-sat d) ", fresh " (:fresh-sat d))))))

(defn with-temp-dir
  "Calls f with a new temporary directory, deleted afterwards."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "briko-verify-"})]
    (try (f (str dir))
         (finally (fs/delete-tree dir)))))

(defn check-main-entries
  "Runs the registry's main entries of suite over src and asserts the
   recorded verdicts."
  [suite]
  (let [r (h/registry)]
    (doseq [e (:recall r) :when (and (= "main" (:root e)) (= suite (:suite e)))]
      (testing (:recorded e)
        (same-verdicts (h/recorded-summaries e)
                       (h/summaries suite "main" (h/run-entry r e (h/src) (h/solver))))))))

(defn- main-rows-for
  "The recorded main rows of suite for the targets and boxes of the
   mutant's fresh rows, relabelled to the mutant's root."
  [r suite fresh]
  (let [main (mapcat h/recorded-summaries
                     (filter #(and (= "main" (:root %)) (= suite (:suite %))) (:recall r)))
        ks (set (map (juxt :target :box) fresh))
        root (:root (first fresh))]
    (vec (for [m main :when (ks [(:target m) (:box m)])]
           (assoc m :root root)))))

(defn check-mutants
  "Writes each layer C mutant of suite under a temporary directory, runs
   its registry entry over it, and asserts its recorded verdicts, a
   violated one among them, and that the main root's recorded verdicts
   would not hold for it: the main check fails on the mutant."
  [suite]
  (let [r (h/registry)]
    (with-temp-dir
      (fn [dir]
        (doseq [m (h/mutants) :when (and (= :C (:layer m)) (= suite (:suite m)))
                e (:recall r) :when (= (h/root-label m) (:root e))]
          (testing (:name m)
            (let [root (h/materialize! m dir (h/src))
                  fresh (h/summaries suite (:root e) (h/run-entry r e root (h/solver)))]
              (same-verdicts (h/recorded-summaries e) fresh)
              (is (some #{:violated} (map :verdict fresh)) "the mutant is found")
              (is (seq (vd/compare-rows (main-rows-for r suite fresh) fresh))
                  "the main root's verdicts do not hold for the mutant"))))))))
