;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.random-test
  (:require [briko.random :as random]
            [briko.random.fake :as fake]
            [clojure.test :refer [deftest is testing]]))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

;; The system random

(deftest the-system-random-draws-below-the-bound
  (doseq [bound [1 2 7 1000 Integer/MAX_VALUE]]
    (let [xs (repeatedly 200 #(random/below random/system bound))]
      (is (every? #(and (int? %) (<= 0 % (dec bound))) xs) (str bound))))
  (is (= #{0} (set (repeatedly 50 #(random/below random/system 1)))))
  (is (= #{0 1 2} (set (repeatedly 500 #(random/below random/system 3)))) "every value comes up"))

(deftest a-bound-out-of-range-is-refused
  (doseq [bad [0 -1 1.5 "10" nil (inc (long Integer/MAX_VALUE))]]
    (is (= ::random/invalid-arguments (refusal #(random/below random/system bad))) (pr-str bad))))

(deftest of-resolves-an-option
  (is (identical? random/system (random/of nil)))
  (let [r (fake/random [0.5])]
    (is (identical? r (random/of r))))
  (doseq [bad [0.5 "random" {} (java.util.Random.)]]
    (is (= ::random/invalid-arguments (refusal #(random/of bad))) (pr-str bad))
    (is (= ::random/invalid-arguments (refusal #(random/below bad 10))) (pr-str bad))))

(deftest a-faulty-random-is-refused
  (doseq [faulty [(reify random/Random (-below [_ _] -1))
                  (reify random/Random (-below [_ bound] bound))
                  (reify random/Random (-below [_ _] 0.5))
                  (reify random/Random (-below [_ _] nil))]]
    (is (= ::random/invalid-arguments (refusal #(random/below faulty 10))))))

(deftest a-reified-random-is-a-random
  (let [r (reify random/Random (-below [_ bound] (dec bound)))]
    (is (random/random? r))
    (is (= 9 (random/below r 10)))))

;; The fake

(deftest the-fake-draws-its-fractions-in-order-and-starts-over
  (let [r (fake/random [0.0 0.5 0.9999])]
    (is (= [0 5 9 0 50] [(random/below r 10) (random/below r 10) (random/below r 10)
                         (random/below r 10) (random/below r 100)]))
    (is (= [[10 0] [10 5] [10 9] [10 0] [100 50]] (fake/draws r)))))

(deftest one-script-serves-every-bound
  (let [r (fake/random [0.9999])]
    (is (= [0 1 9999] [(random/below r 1) (random/below r 2) (random/below r 10000)]))))

(deftest two-fakes-share-nothing
  (let [a (fake/random [0.0 0.5])
        b (fake/random [0.0 0.5])]
    (random/below a 10)
    (is (zero? (random/below b 10)))
    (is (= 1 (count (fake/draws b))))))

(deftest the-fake-is-safe-to-share-between-threads
  (let [r (fake/random [0.0 0.25 0.5 0.75])
        draws (doall (pmap (fn [_] (random/below r 4)) (range 400)))]
    (is (= {0 100 1 100 2 100 3 100} (frequencies draws)))
    (is (= 400 (count (fake/draws r))))))

(deftest the-fake-refuses-a-malformed-script
  (testing "fractions"
    (doseq [bad [nil [] [1.0] [-0.1] ["0.5"] [1/2] 0.5 #{0.5}]]
      (is (= ::fake/invalid-script (refusal #(fake/random bad))) (pr-str bad))))
  (testing "draws of something else"
    (is (= ::fake/invalid-script (refusal #(fake/draws random/system))))))
