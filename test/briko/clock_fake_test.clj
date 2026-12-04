;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.clock-fake-test
  (:require [briko.clock :as clock]
            [briko.clock.fake :as fake]
            [briko.concurrent :as concurrent]
            [clojure.test :refer [deftest is]]))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(deftest a-fake-starts-where-it-is-told
  (let [c (fake/clock {:wall-ms 1700000000000 :mono-ns -5})]
    (is (clock/clock? c))
    (is (= 1700000000000 (clock/wall-ms c)))
    (is (= -5 (clock/mono-ns c)))
    (is (= [] (fake/sleeps c))))
  (let [c (fake/clock)]
    (is (zero? (clock/wall-ms c)))
    (is (zero? (clock/mono-ns c)))))

(deftest a-sleep-returns-at-once-and-moves-both-readings
  (let [c (fake/clock)
        real-start (System/nanoTime)]
    (clock/sleep! c 3600000)
    (clock/sleep! c 0)
    (clock/sleep! c 5)
    (is (< (- (System/nanoTime) real-start) 1000000000) "no real waiting")
    (is (= [3600000 0 5] (fake/sleeps c)))
    (is (= 3600005 (clock/wall-ms c)))
    (is (= 3600005000000 (clock/mono-ns c)))))

(deftest on-sleep-sees-the-moved-time
  (let [self (promise)
        seen (atom [])
        c (fake/clock {:wall-ms 100 :on-sleep (fn [ms] (swap! seen conj [ms (clock/wall-ms @self)]))})
        other (fake/clock {:wall-ms 100})]
    (deliver self c)
    (clock/sleep! c 5)
    (is (= [[5 105]] @seen))
    (is (= 100 (clock/wall-ms other)) "another fake shares nothing")))

(deftest on-sleep-can-end-a-loop
  (let [c (fake/clock {:on-sleep (fn [ms] (when (<= 3 (long ms)) (throw (ex-info "stop" {::stop true}))))})
        e (try (doseq [ms [1 2 3 4]] (clock/sleep! c ms)) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (::stop (ex-data e)))
    (is (= [1 2 3] (fake/sleeps c)) "the sleep that threw was recorded first")
    (is (= 6 (clock/wall-ms c)))))

(deftest advancing-moves-both-readings
  (let [c (fake/clock)]
    (fake/advance! c 7)
    (is (= 7 (clock/wall-ms c)))
    (is (= 7000000 (clock/mono-ns c)))
    (fake/advance-ns! c 1500000)
    (is (= 8 (clock/wall-ms c)) "whole milliseconds reach the wall clock")
    (is (= 8500000 (clock/mono-ns c)))
    (is (= [] (fake/sleeps c)) "an advance is no sleep")))

(deftest set-wall-steps-only-the-wall-clock
  (let [c (fake/clock {:wall-ms 1000})]
    (fake/set-wall! c -1)
    (is (= -1 (clock/wall-ms c)))
    (is (zero? (clock/mono-ns c)))))

(deftest tick-ns-moves-the-counter-on-every-reading
  (let [c (fake/clock {:tick-ns 250})]
    (is (= [0 250 500] [(clock/mono-ns c) (clock/mono-ns c) (clock/mono-ns c)]))
    (is (zero? (clock/wall-ms c)) "the wall clock does not tick")))

(deftest a-fake-is-safe-across-threads
  (let [c (fake/clock)]
    (concurrent/map-all (fn [_] (clock/sleep! c 1) (fake/advance! c 1)) (range 400) {:parallelism 8})
    (is (= 400 (count (fake/sleeps c))))
    (is (= 800 (clock/wall-ms c)))
    (is (= 800000000 (clock/mono-ns c)))))

(deftest a-fake-refuses-a-move-past-the-largest-wall-clock-reading
  (let [c (fake/clock {:wall-ms Long/MAX_VALUE :mono-ns 7})]
    (is (= ::fake/invalid-script (refusal #(fake/advance! c 1))))
    (is (= ::fake/invalid-script (refusal #(fake/advance-ns! c 1000000))))
    (is (= Long/MAX_VALUE (clock/wall-ms c)) "a refused move leaves the clock as it was")
    (is (= 7 (clock/mono-ns c)))
    (is (= :no-refusal (refusal #(fake/advance-ns! c 999999))) "less than a millisecond leaves the wall clock where it is"))
  (let [c (fake/clock)
        most (quot Long/MAX_VALUE 1000000)]
    (is (= :no-refusal (refusal #(clock/sleep! c most))) "the longest sleep is taken")
    (is (= [most] (fake/sleeps c)))
    (is (= ::fake/invalid-script (refusal #(fake/advance! (fake/clock {:wall-ms (- Long/MAX_VALUE 5)}) 6))))
    (is (= :no-refusal (refusal #(fake/advance! (fake/clock {:wall-ms (- Long/MAX_VALUE 5)}) 5))))))

(deftest a-sleep-stops-the-wall-clock-at-the-largest-reading
  (doseq [[wall ms wall-after] [[(- Long/MAX_VALUE 5) 4 (dec Long/MAX_VALUE)]
                                [(- Long/MAX_VALUE 5) 5 Long/MAX_VALUE]
                                [(- Long/MAX_VALUE 5) 6 Long/MAX_VALUE]
                                [Long/MAX_VALUE 0 Long/MAX_VALUE]
                                [Long/MAX_VALUE 1 Long/MAX_VALUE]
                                [9223363240761753601 8796093022208 Long/MAX_VALUE]
                                [(- Long/MAX_VALUE 9223372036853) 9223372036854 Long/MAX_VALUE]
                                [(- Long/MAX_VALUE 9223372036854) 9223372036854 Long/MAX_VALUE]
                                [(- Long/MAX_VALUE 9223372036855) 9223372036854 (dec Long/MAX_VALUE)]
                                [Long/MIN_VALUE 9223372036854 (+ Long/MIN_VALUE 9223372036854)]]]
    (let [c (fake/clock {:wall-ms wall :mono-ns 7})]
      (is (= :no-refusal (refusal #(clock/sleep! c ms))) (pr-str [wall ms]))
      (is (= wall-after (clock/wall-ms c)) (pr-str [wall ms]))
      (is (= [ms] (fake/sleeps c)) "the sleep is recorded at the length asked for")
      (is (= (unchecked-add 7 (* 1000000 ms)) (clock/mono-ns c)) "the monotonic counter moves the whole sleep"))))

(deftest a-sleep-past-the-monotonic-range-is-refused-by-briko-clock
  (let [c (fake/clock {:wall-ms 5 :mono-ns 7})
        most (quot Long/MAX_VALUE 1000000)]
    (doseq [ms [(inc most) Long/MAX_VALUE]]
      (is (= ::clock/invalid-arguments (refusal #(clock/sleep! c ms))) (pr-str ms)))
    (is (= [5 7 []] [(clock/wall-ms c) (clock/mono-ns c) (fake/sleeps c)]) "a refused sleep leaves the clock as it was")))

(deftest a-fake-refuses-what-it-cannot-use
  (doseq [opts [[:a] {:other 1} {:wall-ms 1.5} {:mono-ns "0"} {:tick-ns -1} {:on-sleep 5}]]
    (is (= ::fake/invalid-script (refusal #(fake/clock opts))) (pr-str opts)))
  (doseq [[f & args] [[fake/advance! -1] [fake/advance! 1.5] [fake/advance! (quot Long/MAX_VALUE 10)]
                      [fake/advance-ns! -1] [fake/set-wall! nil]]]
    (is (= ::fake/invalid-script (refusal #(apply f (fake/clock) args))) (pr-str args)))
  (doseq [x [clock/system nil {}]]
    (is (= ::fake/invalid-script (refusal #(fake/sleeps x))) (pr-str x))
    (is (= ::fake/invalid-script (refusal #(fake/advance! x 1))) (pr-str x))
    (is (= ::fake/invalid-script (refusal #(fake/set-wall! x 1))) (pr-str x)))
  (is (fake/refusal? (ex-info "x" {:type ::fake/invalid-script}))))
