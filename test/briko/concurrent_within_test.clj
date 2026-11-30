;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.concurrent-within-test
  (:require [briko.concurrent :as concurrent]
            [briko.process :as process]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.util.concurrent CountDownLatch TimeUnit)))

(def ^:dynamic *who* :nobody)

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- holds?
  "Runs property through quick-check num-tests times and asserts it held."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(deftest a-value-in-time-is-returned
  (is (= 42 (concurrent/within (constantly 42) 1000)))
  (is (nil? (concurrent/within (constantly nil) 1000)) "nil is a value, no timeout"))

(deftest the-work-runs-on-another-thread-with-the-callers-bindings
  (let [here (Thread/currentThread)
        [there who] (binding [*who* :caller]
                      (concurrent/within (fn [] [(Thread/currentThread) *who*]) 1000))]
    (is (not= here there))
    (is (= :caller who))))

(deftest a-timeout-interrupts-the-work
  (let [interrupted (promise)
        started (CountDownLatch. 1)
        start (System/nanoTime)
        result (concurrent/within (fn []
                                    (.countDown started)
                                    (try (Thread/sleep 60000)
                                         (catch InterruptedException _ (deliver interrupted true))))
                                  50)]
    (is (= ::concurrent/timed-out result))
    (is (.await started 1 TimeUnit/SECONDS))
    (is (true? (deref interrupted 1000 false)) "the work was interrupted, not abandoned")
    (is (< (- (System/nanoTime) start) 5000000000))))

(deftest on-timeout-names-the-answer
  (is (= :late (concurrent/within #(Thread/sleep 10000) 20 {:on-timeout :late})))
  (is (nil? (concurrent/within #(Thread/sleep 10000) 20 {:on-timeout nil}))))

(deftest the-grace-waits-for-the-interrupted-work-to-end
  (let [ended (atom false)]
    (concurrent/within (fn []
                         (try (Thread/sleep 60000)
                              (catch InterruptedException _
                                ;; cleanup that takes a moment
                                (let [until (+ (System/nanoTime) 30000000)]
                                  (while (< (System/nanoTime) until)))
                                (reset! ended true))))
                       20
                       {:grace-ms 2000})
    (is (true? @ended) "within returned only after the work had cleaned up")))

(deftest a-finish-during-the-grace-is-still-a-timeout
  (is (= ::concurrent/timed-out
         (concurrent/within (fn []
                              (try (Thread/sleep 60000)
                                   (catch InterruptedException _ :finished-late)))
                            20
                            {:grace-ms 1000}))))

(deftest a-thrown-exception-is-rethrown-unwrapped
  (let [e (ex-info "boom" {::x 1})]
    (is (identical? e (try (concurrent/within #(throw e) 1000) nil
                           (catch clojure.lang.ExceptionInfo t t)))))
  (testing "errors too"
    (is (thrown? AssertionError (concurrent/within #(throw (AssertionError. "bug")) 1000)))))

(deftest an-interrupted-caller-interrupts-the-work
  (let [interrupted (promise)
        started (CountDownLatch. 1)
        caller (Thread/currentThread)
        _ (future (.await started 5 TimeUnit/SECONDS) (Thread/sleep 20) (.interrupt caller))
        thrown (try (concurrent/within (fn []
                                         (.countDown started)
                                         (try (Thread/sleep 60000)
                                              (catch InterruptedException _ (deliver interrupted true))))
                                       60000)
                    :returned
                    (catch InterruptedException _ :interrupted))]
    (Thread/interrupted)
    (is (= :interrupted thrown))
    (is (true? (deref interrupted 2000 false)))))

(deftest an-interrupted-caller-starts-nothing
  (let [ran (atom false)]
    (.interrupt (Thread/currentThread))
    (is (thrown? InterruptedException (concurrent/within #(reset! ran true) 1000)))
    (is (false? (Thread/interrupted)) "the flag is cleared, as by a blocking call that throws")
    (is (false? @ran))))

(defn- ended-within?
  "Whether the process pid is gone, or ends within ms milliseconds."
  [pid ms]
  (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
    (or (not (.isPresent h))
        (let [^java.lang.ProcessHandle p (.get h)]
          (try (.get (.onExit p) (long ms) TimeUnit/MILLISECONDS) true
               (catch java.util.concurrent.TimeoutException _ false))))))

(deftest a-real-program-is-killed-at-the-timeout
  (let [pid (promise)
        result (concurrent/within #(process/run ["sleep" "30"] {:timeout-ms :none
                                                                :on-start (fn [h] (deliver pid (:pid h)))})
                                  200)]
    (is (= ::concurrent/timed-out result))
    (is (pos-int? (deref pid 1000 nil)))
    (is (ended-within? @pid 2000) "the interrupted run killed its program")))

(deftest values-in-time-come-back-whatever-they-are
  (holds? 50
          (prop/for-all [v gen/any-equatable]
            (= v (concurrent/within (constantly v) 5000)))))

(deftest within-refuses-what-it-cannot-use
  (doseq [[f ms opts] [[nil 10 nil] [5 10 nil] [(constantly 1) 0 nil] [(constantly 1) -1 nil]
                       [(constantly 1) 1.5 nil] [(constantly 1) (inc Integer/MAX_VALUE) nil]]]
    (is (= ::concurrent/invalid-input (refusal #(concurrent/within f ms opts))) (pr-str [ms opts])))
  (doseq [opts [[:a] {:unknown 1} {:grace-ms -1} {:grace-ms 60001} {:grace-ms 1.5}]]
    (is (= ::concurrent/invalid-options (refusal #(concurrent/within (constantly 1) 10 opts))) (pr-str opts))))
