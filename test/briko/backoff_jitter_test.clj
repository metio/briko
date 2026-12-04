;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.backoff-jitter-test
  (:require [briko.backoff :as backoff]
            [briko.clock.fake :as clock-fake]
            [briko.random :as random]
            [briko.random.fake :as fake]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- holds?
  "Runs property through quick-check num-tests times and asserts it held."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- supervised-waits
  "The waits supervise! sleeps for n runs of a function that keeps
   failing, under opts, on a fake clock."
  [n opts]
  (let [c (clock-fake/clock)
        r (backoff/supervise! (fn [] (throw (ex-info "down" {})))
                              (merge opts {:clock c :stop? (fn [{:keys [runs]}] (= n runs))}))]
    [(clock-fake/sleeps c) r]))

;; The policy

(deftest jitter-is-off-by-default
  (is (zero? (:jitter backoff/defaults)))
  (let [r (fake/random [0.5])]
    (is (= 1000 (backoff/jittered (backoff/policy nil) 1000 r)))
    (is (empty? (fake/draws r)) "nothing is drawn without jitter")))

(deftest jitter-must-be-a-percentage
  (doseq [bad [-1 101 0.5 "10" :full nil]]
    (is (= ::backoff/invalid-options (refusal #(backoff/policy {:jitter bad}))) (pr-str bad)))
  (doseq [ok [0 1 50 100]]
    (is (= ok (:jitter (backoff/policy {:jitter ok}))))))

(deftest a-policy-is-accepted-as-options-again
  (let [p (backoff/policy {:first-ms 10 :jitter 20})]
    (is (= p (backoff/policy p)))
    (let [[sleeps] (supervised-waits 3 (assoc p :random (fake/random [0.0])))]
      (is (= [10 20] sleeps)))))

;; One wait

(deftest jitter-shortens-a-wait-by-at-most-its-share
  (let [p (backoff/policy {:jitter 20})]
    (testing "the smallest draw keeps the whole wait"
      (is (= 1000 (backoff/jittered p 1000 (fake/random [0.0])))))
    (testing "the largest draw cuts the whole share"
      (is (= 800 (backoff/jittered p 1000 (fake/random [0.9999])))))
    (testing "a draw in between cuts that part"
      (let [r (fake/random [0.5])]
        (is (= 900 (backoff/jittered p 1000 r)))
        (is (= [[201 100]] (fake/draws r)) "the cut is drawn from 0 to 200 inclusive")))))

(deftest full-jitter-draws-from-zero-to-the-wait
  (let [p (backoff/policy {:jitter 100})]
    (is (zero? (backoff/jittered p 1000 (fake/random [0.9999]))))
    (is (= 1000 (backoff/jittered p 1000 (fake/random [0.0]))))))

(deftest a-share-under-a-millisecond-draws-nothing
  (let [p (backoff/policy {:jitter 10 :first-ms 0})
        r (fake/random [0.5])]
    (is (= 9 (backoff/jittered p 9 r)))
    (is (zero? (backoff/jittered p 0 r)))
    (is (empty? (fake/draws r)))))

(deftest a-wait-out-of-range-is-refused
  (let [p (backoff/policy {:jitter 10})]
    (doseq [bad [-1 1.5 "1000" nil (inc (long Integer/MAX_VALUE))]]
      (is (= ::backoff/invalid-options (refusal #(backoff/jittered p bad (fake/random [0.0])))) (pr-str bad)))
    (is (= ::random/invalid-arguments (refusal #(backoff/jittered p 1000 "random"))))))

(deftest full-jitter-of-the-longest-wait-draws-from-zero-to-all-of-it
  (let [p (backoff/policy {:jitter 100 :first-ms 0})
        longest Integer/MAX_VALUE]
    (testing "the smallest draw keeps the whole wait"
      (is (= longest (backoff/jittered p longest (fake/random [0.0])))))
    (testing "the largest draws cut the whole wait"
      (is (zero? (backoff/jittered p longest (fake/random [(- 1.0 (/ 1.0 0x40000000)) 0.5])))))
    (testing "the cut is drawn as an even part below 2^31 and a last bit"
      (let [r (fake/random [0.5 0.0])]
        (is (= (- longest 0x40000000) (backoff/jittered p longest r)))
        (is (= [[0x40000000 0x20000000] [2 0]] (fake/draws r)))))
    (testing "the system random stays within the wait"
      (is (every? #(<= 0 % longest) (repeatedly 200 #(backoff/jittered p longest)))))))

(deftest the-system-random-stays-within-the-share
  (let [p (backoff/policy {:jitter 30})
        waits (repeatedly 2000 #(backoff/jittered p 1000))]
    (is (every? #(<= 700 % 1000) waits))
    (is (< 50 (count (distinct waits))) "the system random varies")))

(deftest jittered-waits-stay-within-their-bounds
  (holds? 300
          (prop/for-all [wait (gen/one-of [(gen/large-integer* {:min 0 :max Integer/MAX_VALUE})
                                           (gen/elements [0 1 99 100 (dec Integer/MAX_VALUE) Integer/MAX_VALUE])])
                         jitter (gen/one-of [(gen/large-integer* {:min 0 :max 100})
                                             (gen/elements [0 1 99 100])])
                         fraction (gen/double* {:min 0.0 :max 0.9999 :NaN? false :infinite? false})]
            (let [p (backoff/policy {:jitter jitter :first-ms 0})
                  w (backoff/jittered p wait (fake/random [fraction]))]
              (<= (- wait (quot (* wait jitter) 100)) w wait)))))

;; supervise!

(deftest supervise-sleeps-the-jittered-waits
  (let [r (fake/random [0.0 0.9999 0.5])
        reported (atom [])
        [sleeps] (supervised-waits 5 {:first-ms 1000 :factor 2 :jitter 50 :random r
                                      :on-exit (fn [{:keys [wait-ms]}] (swap! reported conj wait-ms))})]
    ;; computed waits 1000 2000 4000 8000; cuts drawn from 0..500, 0..1000, 0..2000, 0..4000
    (is (= [1000 1000 3000 8000] sleeps))
    (is (= [1000 1000 3000 8000 8000] @reported) "on-exit reports the jittered wait")
    (is (= [[501 0] [1001 1000] [2001 1000] [4001 0] [8001 8000]] (fake/draws r)))))

(deftest the-next-wait-grows-from-the-computed-one
  (let [[sleeps] (supervised-waits 5 {:first-ms 1000 :factor 2 :max-ms 4000 :jitter 100
                                      :random (fake/random [0.9999 0.0])})]
    (is (= [0 2000 0 4000] sleeps))))

(deftest supervise-jitters-the-longest-wait-fully
  (let [[sleeps] (supervised-waits 3 {:first-ms Integer/MAX_VALUE :max-ms Integer/MAX_VALUE :jitter 100
                                      :random (fake/random [0.0])})]
    (is (= [Integer/MAX_VALUE Integer/MAX_VALUE] sleeps)))
  (let [[sleeps] (supervised-waits 3 {:first-ms 3000000 :factor 1000 :max-ms Integer/MAX_VALUE :jitter 100
                                      :random (fake/random [0.5])})]
    (is (= [1500000 (- Integer/MAX_VALUE 0x40000000 1)] sleeps) "a wait capped at :max-ms")))

(deftest supervise-refuses-what-is-not-a-random
  (is (= ::random/invalid-arguments
         (refusal #(backoff/supervise! (fn [] nil) {:jitter 10 :random 0.5 :stop? (constantly true)})))))
