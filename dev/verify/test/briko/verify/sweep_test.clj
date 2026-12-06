;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.sweep-test
  "Layer A: the refusal sweep of briko.backoff, briko.clock and their
   fakes keeps its recorded verdicts over src."
  (:require [babashka.fs :as fs]
            [briko.verify.harness :as h]
            [briko.verify.layers :as layers]
            [briko.verify.sweep :as sweep]
            [clojure.test :refer [deftest is testing]]
            [pruvo.layers :as pl]))

(deftest the-sweep-keeps-its-verdicts
  (let [recorded (h/read-rows (fs/path h/rows-dir "sweep-main.edn"))
        fresh (layers/sweep-rows "main" (h/src))
        rep (pl/compare-rows recorded fresh)]
    (is (= 19 (count recorded)))
    (is (= (count recorded) (count fresh) (:recorded-matched rep)))
    (doseq [d (:diffs rep)]
      (testing (pr-str (:key d))
        (is (= (:recorded d) (:fresh d)) (str "classes recorded " (:recorded-classes d) ", fresh " (:fresh-classes d)))))
    (is (= (set recorded) (set fresh)))))

(deftest every-sweep-target-names-a-function-of-briko
  (doseq [{:keys [ns arity] fname :fn} sweep/targets]
    (testing (str ns "/" fname)
      (is (pos? arity))
      (is (re-matches #"briko(\.[a-z0-9-]+)+" (name ns))))))

(deftest the-recorded-sweep-targets-exist-in-src
  (doseq [{:keys [ns kinds] fname :fn} (filter #(re-find (re-pattern layers/sweep-filter) (str (:ns %) "/" (:fn %)))
                                               sweep/targets)]
    (testing (str ns "/" fname)
      (require ns)
      (let [v (ns-resolve ns fname)]
        (is (some? v))
        (is (some #(= (count kinds) (count %)) (:arglists (meta v)))
            "the function takes as many arguments as the target passes")))))
