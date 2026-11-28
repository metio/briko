;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.lru-test
  (:require [briko.lru :as lru]
            [clojure.test :refer [deftest is]]))

(deftest a-cache-holds-at-most-its-bound
  (let [c (lru/cache 3)]
    (doseq [i (range 10)] (lru/put! c i (* i i)))
    (is (= 3 (lru/size c)))
    (is (= [[49] [64] [81]] (map #(lru/lookup c %) [7 8 9])) "the most recent keys stay")
    (is (nil? (lru/lookup c 0)) "the oldest went first")))

(deftest a-lookup-keeps-a-key-from-eviction
  (let [c (lru/cache 2)]
    (lru/put! c :a 1)
    (lru/put! c :b 2)
    (lru/lookup c :a)
    (lru/put! c :c 3)
    (is (= [1] (lru/lookup c :a)) "the key read last is the most recently used")
    (is (nil? (lru/lookup c :b)) "the least recently used key went")))

(deftest put-returns-the-value-and-replaces-a-key
  (let [c (lru/cache 2)]
    (is (= 1 (lru/put! c :a 1)))
    (lru/put! c :a 2)
    (is (= [2] (lru/lookup c :a)))
    (is (= 1 (lru/size c)))))

(deftest a-cached-nil-is-a-hit
  (let [c (lru/cache 2)
        calls (atom 0)]
    (is (nil? (lru/through c :missing #(do (swap! calls inc) nil))))
    (is (nil? (lru/through c :missing #(do (swap! calls inc) nil))))
    (is (= 1 @calls))
    (is (= [nil] (lru/lookup c :missing)))))

(deftest through-computes-once-per-key
  (let [c (lru/cache 10)
        calls (atom 0)
        f #(do (swap! calls inc) :v)]
    (dotimes [_ 5] (is (= :v (lru/through c :k f))))
    (is (= 1 @calls))))

(deftest a-cache-stays-bounded-under-threads
  (let [c (lru/cache 100)]
    (doall (pmap (fn [t] (dotimes [i 1000] (lru/put! c [t i] i) (lru/lookup c [t (quot i 2)]))) (range 8)))
    (is (= 100 (lru/size c)))))

(deftest a-bound-that-is-no-positive-int-is-refused
  (doseq [bad [0 -1 1.5 "3" nil]]
    (is (= ::lru/invalid-arguments (:type (ex-data (try (lru/cache bad) nil (catch clojure.lang.ExceptionInfo e e)))))
        (pr-str bad)))
  (is (contains? lru/refusal-types ::lru/invalid-arguments)))
