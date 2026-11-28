;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.concurrent-property-test
  (:require [briko.concurrent :as concurrent]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

;; An item is [fails? sleep-ms]: whether it throws, and how long it runs
;; first, so items finish in an order unrelated to their position.
(def ^:private items
  (gen/vector (gen/tuple (gen/frequency [[4 (gen/return false)] [1 (gen/return true)]])
                         (gen/choose 0 3))
              0 30))

(deftest a-run-behaves-like-a-sequential-one
  (holds? 150
          (prop/for-all [xs items
                         p (gen/choose 1 8)]
            (let [running (atom 0)
                  peak (atom 0)
                  f (fn [[i [fails? ms]]]
                      (swap! peak max (swap! running inc))
                      (try
                        (Thread/sleep (long ms))
                        (if fails? (throw (ex-info "fail" {:i i})) i)
                        (finally (swap! running dec))))
                  indexed (map-indexed vector xs)
                  first-failure (first (keep (fn [[i [fails?]]] (when fails? i)) indexed))
                  outcome (try {:value (concurrent/map-all f indexed {:parallelism p})}
                               (catch clojure.lang.ExceptionInfo e {:failed (:i (ex-data e))}))]
              (and (<= @peak p)
                   (if first-failure
                     (= {:failed first-failure} outcome)
                     (= {:value (vec (range (count xs)))} outcome)))))))
