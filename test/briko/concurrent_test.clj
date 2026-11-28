;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.concurrent-test
  (:require [briko.concurrent :as concurrent]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util.concurrent CountDownLatch TimeUnit)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (concurrent/refusal? e)
        (:type (ex-data e))
        [:foreign (ex-message e)]))))

(defn- thrown-by
  "What (f) throws, or :returned."
  [f]
  (try (f) :returned #_{:splint/disable [lint/catch-throwable]} (catch Throwable t t)))

(defn- gauge
  "A function running (g x) that records in peak the most calls of it in
   flight at once."
  [peak g]
  (let [running (atom 0)]
    (fn [x]
      (let [now (swap! running inc)]
        (swap! peak max now)
        (try (g x) (finally (swap! running dec)))))))

(defn- wait-until
  "Polls (pred) every 5 ms for up to ms milliseconds and returns its last
   value."
  [ms pred]
  (let [deadline (+ (System/currentTimeMillis) (long ms))]
    (loop []
      (or (pred)
          (if (< (System/currentTimeMillis) deadline)
            (do (Thread/sleep 5) (recur))
            (pred))))))

(deftest results-come-back-in-input-order
  (testing "later items finishing first do not reorder the results"
    (is (= (vec (range 20))
           (concurrent/map-all (fn [x] (Thread/sleep (long (- 20 x))) x) (range 20) {:parallelism 5}))))
  (is (= [1 2 3] (concurrent/all [#(do 1) #(do 2) #(do 3)])))
  (is (= [nil 2] (concurrent/all [(constantly nil) (constantly 2)] {:parallelism 2})))
  (is (= {:a 1 :b 2} (concurrent/values {:a #(do 1) :b #(do 2)})))
  (is (= {:a 1} (concurrent/values {:a #(do 1)} {:parallelism 1}))))

(deftest empty-and-single-inputs
  (is (= [] (concurrent/map-all inc [])))
  (is (= [] (concurrent/map-all inc nil)))
  (is (= [] (concurrent/all [])))
  (is (= {} (concurrent/values {})))
  (testing "one item runs in the calling thread"
    (let [caller (Thread/currentThread)]
      (is (= [true] (concurrent/map-all (fn [_] (identical? caller (Thread/currentThread))) [:x]))))))

(deftest a-bound-of-one-runs-in-the-calling-thread
  (let [caller (Thread/currentThread)]
    (is (= [true true true]
           (concurrent/map-all (fn [_] (identical? caller (Thread/currentThread))) (range 3) {:parallelism 1})))))

(deftest the-bound-is-never-exceeded
  (doseq [p [1 2 3 8]]
    (let [peak (atom 0)
          f (gauge peak (fn [x] (Thread/sleep 3) x))]
      (is (= (vec (range 40)) (concurrent/map-all f (range 40) {:parallelism p})))
      (is (<= 1 @peak p) (str "peak " @peak " above bound " p))))
  (testing "the bound is reached when there is enough work"
    (let [peak (atom 0)
          started (CountDownLatch. 4)
          f (gauge peak (fn [_] (.countDown started) (.await started 5 TimeUnit/SECONDS)))]
      (concurrent/map-all f (range 4) {:parallelism 4})
      (is (= 4 @peak)))))

(deftest one-thread-per-slot-not-per-item
  (let [threads (atom #{})]
    (concurrent/map-all (fn [_] (swap! threads conj (Thread/currentThread)) (Thread/sleep 1)) (range 50) {:parallelism 3})
    (is (<= (count @threads) 3))))

(deftest the-default-bound-is-the-pmap-bound
  (is (= (+ 2 (.availableProcessors (Runtime/getRuntime))) concurrent/default-parallelism))
  (let [peak (atom 0)
        f (gauge peak (fn [_] (Thread/sleep 2)))]
    (concurrent/map-all f (range (* 3 concurrent/default-parallelism)))
    (is (<= @peak concurrent/default-parallelism))))

(def ^:dynamic *bound* :unbound)

(deftest workers-carry-the-callers-bindings
  (binding [*bound* :bound]
    (is (= [:bound :bound :bound] (concurrent/all (repeat 3 (fn [] *bound*)) {:parallelism 3})))
    (is (= [:bound :bound] (concurrent/all (repeat 2 (fn [] *bound*)) {:parallelism 1})))))

(deftest the-first-failure-in-input-order-is-rethrown-unwrapped
  (let [first-error (ex-info "first" {:i 3})
        later-error (ex-info "later" {:i 6})
        thrown (thrown-by #(concurrent/map-all (fn [x]
                                                 (case x
                                                   3 (do (Thread/sleep 50) (throw first-error))
                                                   6 (throw later-error)
                                                   x))
                                               (range 10)
                                               {:parallelism 10}))]
    (is (identical? first-error thrown) "the earlier item's exception wins over one thrown sooner"))
  (testing "a failure on the calling thread propagates unchanged"
    (let [e (ex-info "only" {})]
      (is (identical? e (thrown-by #(concurrent/map-all (fn [_] (throw e)) [1] {:parallelism 4}))))
      (is (identical? e (thrown-by #(concurrent/map-all (fn [_] (throw e)) [1 2] {:parallelism 1}))))))
  (testing "no ExecutionException, also for errors"
    (let [e (AssertionError. "boom")]
      (is (identical? e (thrown-by #(concurrent/all [(fn [] 1) (fn [] (throw e))] {:parallelism 2})))))))

(deftest every-started-item-finishes-before-the-failure-is-rethrown
  (let [finished (atom #{})
        thrown (thrown-by #(concurrent/map-all (fn [x]
                                                 (if (= x 1)
                                                   (throw (ex-info "fail" {}))
                                                   (do (Thread/sleep 100) (swap! finished conj x))))
                                               [0 1]
                                               {:parallelism 2}))]
    (is (= "fail" (ex-message thrown)))
    (is (= #{0} @finished))))

(deftest no-item-starts-after-a-failure
  (let [started (atom #{})
        thrown (thrown-by #(concurrent/map-all (fn [x]
                                                 (swap! started conj x)
                                                 (case x
                                                   0 (Thread/sleep 50)
                                                   1 (throw (ex-info "fail" {}))
                                                   nil))
                                               (range 20)
                                               {:parallelism 2}))]
    (is (= "fail" (ex-message thrown)))
    (is (= #{0 1} @started)))
  (testing "sequentially, as a plain loop would"
    (let [started (atom [])]
      (thrown-by #(concurrent/map-all (fn [x] (swap! started conj x) (when (= x 2) (throw (ex-info "x" {}))))
                                      (range 5) {:parallelism 1}))
      (is (= [0 1 2] @started)))))

(deftest outcomes-are-collected-by-catching-in-the-function
  (let [attempt (fn [x]
                  (try {:value (if (odd? x) (throw (ex-info "odd" {:x x})) x)}
                       (catch Exception e {:failed (ex-data e)})))]
    (is (= [{:value 0} {:failed {:x 1}} {:value 2} {:failed {:x 3}} {:value 4}]
           (concurrent/map-all attempt (range 5) {:parallelism 3})))))

(defn- run-in-thread
  "Starts a thread running (f) and returns [thread outcome], outcome an
   atom that receives {:value v} or {:thrown t}."
  [f]
  (let [outcome (atom nil)
        t (Thread. ^Runnable (fn []
                               (reset! outcome (try {:value (f)}
                                                    #_{:splint/disable [lint/catch-throwable]}
                                                    (catch Throwable e {:thrown e})))))]
    (.start t)
    [t outcome]))

(deftest an-interrupted-caller-cancels-the-workers
  (let [started (atom 0)
        workers (atom #{})
        latch (CountDownLatch. 2)
        [caller outcome] (run-in-thread
                          #(concurrent/map-all (fn [_]
                                                 (swap! started inc)
                                                 (swap! workers conj (Thread/currentThread))
                                                 (.countDown latch)
                                                 (Thread/sleep 30000))
                                               (range 10)
                                               {:parallelism 2}))]
    (is (.await latch 5 TimeUnit/SECONDS))
    (.interrupt ^Thread caller)
    (.join ^Thread caller 5000)
    (is (instance? InterruptedException (:thrown @outcome)))
    (is (wait-until 5000 #(not-any? (fn [^Thread t] (.isAlive t)) @workers)) "every worker ended")
    (is (= 2 @started))))

(deftest a-worker-that-swallows-the-interrupt-starts-no-further-item
  (let [started (atom 0)
        workers (atom #{})
        latch (CountDownLatch. 2)
        [caller outcome] (run-in-thread
                          #(concurrent/map-all (fn [_]
                                                 (swap! started inc)
                                                 (swap! workers conj (Thread/currentThread))
                                                 (.countDown latch)
                                                 (try (Thread/sleep 30000) (catch InterruptedException _ :swallowed)))
                                               (range 10)
                                               {:parallelism 2}))]
    (is (.await latch 5 TimeUnit/SECONDS))
    (.interrupt ^Thread caller)
    (.join ^Thread caller 5000)
    (is (instance? InterruptedException (:thrown @outcome)))
    (is (wait-until 5000 #(not-any? (fn [^Thread t] (.isAlive t)) @workers)))
    (is (= 2 @started))))

(deftest an-interrupted-caller-starts-nothing
  (doseq [p [1 4]]
    (let [started (atom 0)
          [_ outcome] (run-in-thread
                       (fn []
                         (.interrupt (Thread/currentThread))
                         (concurrent/map-all (fn [_] (swap! started inc)) (range 5) {:parallelism p})))]
      (is (wait-until 5000 #(some? @outcome)))
      (is (instance? InterruptedException (:thrown @outcome)))
      (is (zero? @started)))))

(deftest a-sequential-run-stops-between-items-when-interrupted
  (let [started (atom [])
        [_ outcome] (run-in-thread
                     #(concurrent/map-all (fn [x]
                                            (swap! started conj x)
                                            (when (= x 1) (.interrupt (Thread/currentThread))))
                                          (range 5)
                                          {:parallelism 1}))]
    (is (wait-until 5000 #(some? @outcome)))
    (is (instance? InterruptedException (:thrown @outcome)))
    (is (= [0 1] @started))))

(deftest refusals
  (is (= ::concurrent/invalid-options (refusal #(concurrent/map-all inc [1] {:parallelism 0}))))
  (is (= ::concurrent/invalid-options (refusal #(concurrent/map-all inc [1] {:parallelism -2}))))
  (is (= ::concurrent/invalid-options (refusal #(concurrent/map-all inc [1] {:parallelism 1.5}))))
  (is (= ::concurrent/invalid-options (refusal #(concurrent/map-all inc [1] {:parallelism nil}))))
  (is (= ::concurrent/invalid-options (refusal #(concurrent/map-all inc [1] {:threads 2}))))
  (is (= ::concurrent/invalid-options (refusal #(concurrent/map-all inc [1] [:parallelism 2]))))
  (is (= :no-refusal (refusal #(concurrent/map-all :k [{:k 1}]))) "a keyword is a function")
  (is (= ::concurrent/invalid-input (refusal #(concurrent/map-all 42 [1]))))
  (is (= ::concurrent/invalid-input (refusal #(concurrent/map-all inc 42))))
  (is (= ::concurrent/invalid-input (refusal #(concurrent/all 42))))
  (is (= ::concurrent/invalid-input (refusal #(concurrent/values [(constantly 1)]))))
  (is (= ::concurrent/invalid-options (refusal #(concurrent/values {:a (constantly 1)} {:parallelism 0}))))
  (is (every? #(= "briko.concurrent" (namespace %)) concurrent/refusal-types)))
