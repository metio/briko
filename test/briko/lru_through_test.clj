;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.lru-through-test
  (:require [briko.clock.fake :as fake]
            [briko.lru :as lru]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util.concurrent CountDownLatch TimeUnit)))

(defn- await!
  "Waits up to 10 s for `latch`, failing the test when it does not open."
  [^CountDownLatch latch]
  (is (.await latch 10 TimeUnit/SECONDS) "latch opened"))

(defn- waiting?
  "Whether thread `t` is blocked waiting."
  [^Thread t]
  (contains? #{"WAITING" "TIMED_WAITING"} (str (.getState t))))

(defn- spawn
  "Starts a thread running `f`, delivering its value or exception to the
   promise it returns with the thread."
  [f]
  (let [p (promise)
        t (Thread. ^Runnable (fn [] (deliver p (try [:value (f)]
                                                    (catch Exception e [:error e])))))]
    (.start t)
    [t p]))

(defn- until-waiting!
  "Waits up to 10 s until thread `t` blocks."
  [t]
  (let [deadline (+ (System/currentTimeMillis) 10000)]
    (loop []
      (cond
        (waiting? t) true
        (< deadline (System/currentTimeMillis)) (is false "the second caller never waited")
        :else (do (Thread/sleep 1) (recur))))))

(defn- second-caller-joins
  "Runs `through` for :k on two threads, the second arriving while the
   first's loader is blocked, and returns both outcomes and the number
   of loader runs. `finish` is the first loader's last step."
  [c opts finish]
  (let [started (CountDownLatch. 1)
        release (CountDownLatch. 1)
        calls (atom 0)
        loader (fn [] (swap! calls inc) (.countDown started) (await! release) (finish))
        [_ a] (spawn #(lru/through c :k loader opts))
        _ (await! started)
        [tb b] (spawn #(lru/through c :k (fn [] (swap! calls inc) :second) opts))]
    (until-waiting! tb)
    (.countDown release)
    {:a (deref a 10000 :timeout) :b (deref b 10000 :timeout) :calls @calls}))

(deftest two-threads-asking-for-one-key-run-one-loader
  (let [c (lru/cache 4)
        {:keys [a b calls]} (second-caller-joins c nil (constantly :first))]
    (is (= [:value :first] a))
    (is (= [:value :first] b) "the waiting thread received the first loader's value")
    (is (= 1 calls))
    (is (= [:first] (lru/lookup c :k)))))

(deftest a-failing-loader-reaches-every-waiter-and-is-not-stored
  (let [c (lru/cache 4)
        {:keys [a b calls]} (second-caller-joins c nil #(throw (ex-info "unreachable" {:x 1})))]
    (is (= :error (first a)))
    (is (= :error (first b)))
    (is (identical? (second a) (second b)) "both callers see the loader's own exception")
    (is (= 1 calls))
    (is (nil? (lru/lookup c :k)))
    (is (= :again (lru/through c :k (constantly :again))) "the next call loads again")))

(deftest a-value-keep-refuses-reaches-the-waiters-and-is-forgotten
  (let [c (lru/cache 4)
        opts {:keep? #(not= :failed %)}
        {:keys [a b calls]} (second-caller-joins c opts (constantly :failed))]
    (is (= [:value :failed] a))
    (is (= [:value :failed] b))
    (is (= 1 calls))
    (is (nil? (lru/lookup c :k)))
    (is (= :ok (lru/through c :k (constantly :ok) opts)))
    (is (= :ok (lru/through c :k (constantly :never) opts)) "a kept value is served")))

(deftest the-ttl-of-a-loaded-entry-may-depend-on-its-value
  (let [now (fake/clock)
        c (lru/cache 4 {:clock now})
        ttl (fn [{:keys [complete?]}] (when-not complete? 60000))
        calls (atom 0)
        load (fn [v] (fn [] (swap! calls inc) v))]
    (lru/through c :partial (load {:complete? false}) {:ttl-ms ttl})
    (lru/through c :full (load {:complete? true}) {:ttl-ms ttl})
    (fake/advance! now 60000)
    (lru/through c :partial (load {:complete? false}) {:ttl-ms ttl})
    (lru/through c :full (load {:complete? true}) {:ttl-ms ttl})
    (is (= 3 @calls) "only the incomplete answer expired")
    (is (= ::lru/invalid-arguments
           (:type (ex-data (try (lru/through c :bad (constantly 1) {:ttl-ms (constantly -1)}) nil
                                (catch clojure.lang.ExceptionInfo e e))))))
    (is (nil? (lru/lookup c :bad)) "a refused lifetime stores nothing")))

(deftest a-loader-asking-for-its-own-key-is-refused
  (let [c (lru/cache 4)
        inner (atom nil)
        outer (try (lru/through c :k (fn []
                                       (try (lru/through c :k (constantly :inner))
                                            (catch clojure.lang.ExceptionInfo e
                                              (reset! inner (:type (ex-data e)))
                                              (throw e)))))
                   nil
                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
    (is (= ::lru/recursive-load @inner))
    (is (= ::lru/recursive-load outer))
    (is (= :fine (lru/through c :k (constantly :fine))) "the key is free again")
    (testing "a loader may ask for other keys"
      (is (= [:other] (lru/through c :x (fn [] [(lru/through c :y (constantly :other))])))))))

(deftest many-threads-share-one-load-per-key
  (let [c (lru/cache 64)
        calls (atom {})
        gate (CountDownLatch. 1)
        load (fn [k] (fn [] (swap! calls update k (fnil inc 0)) (Thread/sleep 20) k))
        futures (mapv (fn [i] (future (await! gate) (lru/through c (mod i 4) (load (mod i 4)))))
                      (range 64))]
    (.countDown gate)
    (is (= (mapv #(mod % 4) (range 64)) (mapv #(deref % 10000 :timeout) futures)))
    (is (= {0 1 1 1 2 1 3 1} @calls) "each key loaded once")))

(deftest a-caller-arriving-after-a-failed-load-finished-loads-again
  ;; A call made while the loader forgets itself, once its exception has
  ;; reached the waiting threads or once it is forgotten, whichever
  ;; comes first, must run a loader of its own.
  (let [c (lru/cache 4)
        release! @#'lru/release!
        later (atom nil)
        call! #(when-not @later
                 (reset! later (deref (future (try [:value (lru/through c :k (constantly :again))]
                                                   (catch Exception e [:error e])))
                                      10000 :timeout)))]
    (with-redefs [lru/release! (fn [cache k mine]
                                 (when (realized? (:promise mine)) (call!))
                                 (release! cache k mine)
                                 (call!))]
      (is (thrown? clojure.lang.ExceptionInfo (lru/through c :k #(throw (ex-info "boom" {}))))))
    (is (= [:value :again] @later) "the later call ran its own loader")))
