;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.clock-test
  (:require [briko.clock :as clock]
            [briko.clock.fake :as fake]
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

;; The system clock

(deftest the-system-clock-tells-the-time-and-sleeps
  (let [wall (clock/wall-ms clock/system)
        start (clock/mono-ns clock/system)]
    (clock/sleep! clock/system 20)
    (is (<= 20 (clock/elapsed-ms clock/system start)))
    (is (<= (+ wall 20) (clock/wall-ms clock/system)))
    (is (< (Math/abs (- (clock/wall-ms clock/system) (System/currentTimeMillis))) 1000))))

(deftest a-system-deadline-passes-in-real-time
  (let [d (clock/deadline clock/system 30)]
    (is (not (clock/expired? d)))
    (is (<= 1 (clock/remaining-ms d) 30))
    (Thread/sleep 40)
    (is (clock/expired? d))
    (is (zero? (clock/remaining-ms d)))))

(defn- recording-clock
  "A Clock whose sleeps return at once and are conj'd onto the atom
   sleeps."
  [sleeps]
  (reify clock/Clock
    (-wall-ms [_] 0)
    (-mono-ns [_] 0)
    (-sleep-ms [_ ms] (swap! sleeps conj ms))))

(deftest the-longest-sleep-is-whole-nanoseconds-of-a-long
  (is (= 9223372036854 clock/max-sleep-ms))
  (is (= (quot Long/MAX_VALUE 1000000) clock/max-sleep-ms)))

(deftest the-longest-sleep-reaches-the-clock-and-one-more-is-refused
  (let [most 9223372036854
        sleeps (atom [])
        c (recording-clock sleeps)]
    (is (= :no-refusal (refusal #(clock/sleep! c most))))
    (is (= :no-refusal (refusal #(clock/sleep! c (dec most)))))
    (doseq [ms [(inc most) (+ most 2) (* 2 most) (dec Long/MAX_VALUE) Long/MAX_VALUE]]
      (is (= ::clock/invalid-arguments (refusal #(clock/sleep! c ms))) (pr-str ms))
      (is (= ::clock/invalid-arguments (refusal #(clock/sleep! clock/system ms))) (pr-str ms))
      (is (= ::clock/invalid-arguments (refusal #(clock/sleep! (fake/clock) ms))) (pr-str ms)))
    (is (= [most (dec most)] @sleeps) "a refused sleep never reaches the clock")))

(deftest a-sleep-on-the-fake-is-taken-or-refused-with-a-type-of-this-namespace
  (holds? 300
          (prop/for-all [wall (gen/one-of [gen/large-integer
                                           (gen/elements [Long/MIN_VALUE -1 0 1 Long/MAX_VALUE
                                                          (dec Long/MAX_VALUE) (- Long/MAX_VALUE 9223372036854)
                                                          9223363240761753601])])
                         ms (gen/one-of [gen/large-integer
                                         (gen/elements [0 1 9223372036853 9223372036854 9223372036855
                                                        8796093022208 Long/MAX_VALUE])])]
            (let [c (fake/clock {:wall-ms wall})]
              (try (clock/sleep! c ms)
                   (and (<= 0 ms 9223372036854)
                        (= (min Long/MAX_VALUE (+' wall ms)) (clock/wall-ms c)))
                   (catch clojure.lang.ExceptionInfo e
                     (and (clock/refusal? e)
                          (not (<= 0 ms 9223372036854))
                          (= wall (clock/wall-ms c)))))))))

(deftest an-interrupted-sleep-throws-and-keeps-the-flag
  (doseq [c [clock/system (fake/clock)]]
    (.interrupt (Thread/currentThread))
    (let [[thrown? flag] (try (clock/sleep! c 1000)
                              [false (Thread/interrupted)]
                              (catch InterruptedException _ [true (Thread/interrupted)]))]
      (is thrown? (pr-str c))
      (is flag "the flag is set again for the caller"))))

(deftest of-resolves-an-option
  (is (identical? clock/system (clock/of nil)))
  (let [c (fake/clock)]
    (is (identical? c (clock/of c))))
  (is (= ::clock/invalid-arguments (refusal #(clock/of (fn [] 0)))))
  (is (= ::clock/invalid-arguments (refusal #(clock/of :system)))))

;; Deadlines

(deftest remaining-ms-rounds-up
  (let [c (fake/clock)
        d (clock/deadline c 10)]
    (is (= 10 (clock/remaining-ms d)))
    (fake/advance-ns! c 9500000)
    (is (= 1 (clock/remaining-ms d)) "half a millisecond left is time left")
    (is (not (clock/expired? d)))
    (is (= 500000 (clock/remaining-ns d)))
    (fake/advance-ns! c 499999)
    (is (= 1 (clock/remaining-ms d)) "one nanosecond left is time left")
    (fake/advance-ns! c 1)
    (is (zero? (clock/remaining-ms d)))
    (is (clock/expired? d))
    (fake/advance! c 1000)
    (is (zero? (clock/remaining-ms d)) "never negative")
    (is (zero? (clock/remaining-ns d)))))

(deftest no-deadline-never-passes
  (is (nil? (clock/deadline clock/system :none)))
  (is (= Long/MAX_VALUE (clock/remaining-ms nil)))
  (is (= Long/MAX_VALUE (clock/remaining-ns nil)))
  (is (false? (clock/expired? nil)))
  (is (= 50 (clock/wait-ms nil 50))))

(deftest a-zero-timeout-has-passed-already
  (is (clock/expired? (clock/deadline (fake/clock) 0))))

(deftest a-deadline-does-not-move-with-the-wall-clock
  (let [c (fake/clock {:wall-ms 1700000000000})
        d (clock/deadline c 1000)]
    (fake/set-wall! c 0)
    (is (= 1000 (clock/remaining-ms d)) "a step back does not extend it")
    (fake/set-wall! c 1800000000000)
    (is (= 1000 (clock/remaining-ms d)) "a step forward does not fire it")))

(deftest a-deadline-carries-its-clock
  (let [a (fake/clock)
        b (fake/clock)
        d (clock/deadline a 10)]
    (fake/advance! b 1000)
    (is (= 10 (clock/remaining-ms d)) "another clock moving changes nothing")
    (is (identical? a (:clock d)))
    (is (= 10 (:timeout-ms d)))
    (is (clock/deadline? d))
    (is (not (clock/deadline? {:clock a :at-ns 0})))))

(deftest deadlines-survive-the-counter-wrapping
  (let [c (fake/clock {:mono-ns (- Long/MAX_VALUE 5000000)})
        d (clock/deadline c 10)]
    (is (neg? (long (:at-ns d))) "the deadline lies past the wrap")
    (is (= 10 (clock/remaining-ms d)))
    (fake/advance! c 6)
    (is (= 4 (clock/remaining-ms d)) "read across the wrap")
    (fake/advance! c 4)
    (is (clock/expired? d))))

(deftest the-longest-timeout-is-accepted-and-one-more-refused
  (let [c (fake/clock {:mono-ns Long/MAX_VALUE})]
    (is (= clock/max-timeout-ms (clock/remaining-ms (clock/deadline c clock/max-timeout-ms))))
    (is (= ::clock/invalid-arguments (refusal #(clock/deadline c (inc clock/max-timeout-ms)))))))

(deftest wait-ms-is-capped-and-at-least-one
  (let [c (fake/clock)
        d (clock/deadline c 100)]
    (is (= 50 (clock/wait-ms d 50)))
    (fake/advance! c 70)
    (is (= 30 (clock/wait-ms d 50)))
    (fake/advance! c 100)
    (is (= 1 (clock/wait-ms d 50)) "never 0, which a timed wait reads as forever")))

(deftest elapsed-ms-counts-whole-milliseconds
  (let [c (fake/clock {:mono-ns 7})
        start (clock/mono-ns c)]
    (fake/advance-ns! c 2999999)
    (is (= 2 (clock/elapsed-ms c start)))
    (is (zero? (clock/elapsed-ms c (+ start 10000000))) "never negative")))

(deftest remaining-ms-is-the-ceiling-of-remaining-ns
  (holds? 300
          (prop/for-all [timeout (gen/large-integer* {:min 0 :max 100000})
                         start gen/large-integer
                         step (gen/large-integer* {:min 0 :max 200000000000})]
            (let [c (fake/clock {:mono-ns start})
                  d (clock/deadline c timeout)
                  _ (fake/advance-ns! c step)
                  ns (clock/remaining-ns d)
                  ms (clock/remaining-ms d)]
              (and (= ns (max 0 (- (* 1000000 timeout) step)))
                   (<= 0 ms)
                   (<= (* 1000000 (dec ms)) ns (* 1000000 ms))
                   (= (zero? ms) (zero? ns) (clock/expired? d)))))))

(deftest a-deadline-never-passes-early-and-always-passes-on-time
  (holds? 300
          (prop/for-all [timeout (gen/large-integer* {:min 1 :max 1000000})
                         start gen/large-integer]
            (let [c (fake/clock {:mono-ns start})
                  d (clock/deadline c timeout)]
              (fake/advance-ns! c (dec (* 1000000 timeout)))
              (and (not (clock/expired? d))
                   (= 1 (clock/remaining-ms d))
                   (do (fake/advance-ns! c 1) (clock/expired? d)))))))

;; Refusals

(deftest invalid-arguments-are-refused
  (testing "clocks"
    (doseq [x [nil :system (fn [] 0) {} 5]]
      (is (= ::clock/invalid-arguments (refusal #(clock/wall-ms x))) (pr-str x))
      (is (= ::clock/invalid-arguments (refusal #(clock/mono-ns x))) (pr-str x))
      (is (= ::clock/invalid-arguments (refusal #(clock/sleep! x 1))) (pr-str x))
      (is (= ::clock/invalid-arguments (refusal #(clock/deadline x 1))) (pr-str x))))
  (testing "sleeps"
    (doseq [ms [-1 1.5 "1" nil]]
      (is (= ::clock/invalid-arguments (refusal #(clock/sleep! (fake/clock) ms))) (pr-str ms))))
  (testing "timeouts"
    (doseq [ms [-1 1.5 "10" nil :never Long/MAX_VALUE]]
      (is (= ::clock/invalid-arguments (refusal #(clock/deadline (fake/clock) ms))) (pr-str ms))))
  (testing "deadlines"
    (doseq [d [5 {:at-ns 5} :none]]
      (is (= ::clock/invalid-arguments (refusal #(clock/remaining-ns d))) (pr-str d))
      (is (= ::clock/invalid-arguments (refusal #(clock/remaining-ms d))) (pr-str d))
      (is (= ::clock/invalid-arguments (refusal #(clock/expired? d))) (pr-str d))))
  (testing "caps and starts"
    (doseq [cap [0 -1 1.5 nil]]
      (is (= ::clock/invalid-arguments (refusal #(clock/wait-ms nil cap))) (pr-str cap)))
    (doseq [start [nil 1.5]]
      (is (= ::clock/invalid-arguments (refusal #(clock/elapsed-ms (fake/clock) start))) (pr-str start))))
  (is (every? clock/refusal? (map #(ex-info "x" {:type %}) clock/refusal-types)))
  (is (not (clock/refusal? (ex-info "x" {:type ::other})))))
