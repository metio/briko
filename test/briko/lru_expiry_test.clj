;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.lru-expiry-test
  (:require [briko.lru :as lru]
            [clojure.test :refer [deftest is testing]]))

(defn- refusal
  "The :type of what `f` throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- clock
  "A clock at `start` ms and a function advancing it."
  [start]
  (let [t (atom start)]
    [#(deref t) #(swap! t + %)]))

(deftest an-entry-older-than-the-ttl-is-a-miss
  (let [[now advance!] (clock 1000)
        c (lru/cache 10 {:ttl-ms 100 :clock now})]
    (lru/put! c :a 1)
    (advance! 99)
    (is (= [1] (lru/lookup c :a)) "alive one millisecond before its end")
    (advance! 1)
    (is (nil? (lru/lookup c :a)) "expired at exactly its lifetime")
    (is (zero? (lru/size c)))))

(deftest a-lookup-does-not-extend-a-write-ttl
  (let [[now advance!] (clock 0)
        c (lru/cache 10 {:ttl-ms 100 :clock now})]
    (lru/put! c :a 1)
    (advance! 60)
    (is (= [1] (lru/lookup c :a)))
    (advance! 60)
    (is (nil? (lru/lookup c :a)))))

(deftest an-access-ttl-restarts-on-every-use
  (let [[now advance!] (clock 0)
        c (lru/cache 10 {:ttl-ms 100 :ttl-from :access :clock now})]
    (lru/put! c :a 1)
    (dotimes [_ 5]
      (advance! 60)
      (is (= [1] (lru/lookup c :a))))
    (advance! 60)
    (is (= [2] (lru/update! c :a inc)) "an update is a use")
    (advance! 99)
    (is (= [2] (lru/lookup c :a)))
    (advance! 100)
    (is (nil? (lru/lookup c :a)) "unused for the whole lifetime")))

(deftest an-access-ttl-of-an-entry-restarts-with-its-own-lifetime
  (let [[now advance!] (clock 0)
        c (lru/cache 10 {:ttl-from :access :clock now})]
    (lru/put! c :a 1 {:ttl-ms 10})
    (lru/put! c :b 2)
    (advance! 9)
    (is (= [1] (lru/lookup c :a)))
    (advance! 9)
    (is (= [1] (lru/lookup c :a)))
    (advance! 10)
    (is (nil? (lru/lookup c :a)))
    (advance! 1000000)
    (is (= [2] (lru/lookup c :b)) "an entry without a lifetime never expires")))

(deftest an-entry-ttl-overrides-the-cache-ttl
  (let [[now advance!] (clock 0)
        c (lru/cache 10 {:ttl-ms 100 :clock now})]
    (lru/put! c :short 1 {:ttl-ms 10})
    (lru/put! c :long 2 {:ttl-ms 1000})
    (lru/put! c :default 3)
    (advance! 10)
    (is (= {:long 2 :default 3} (lru/snapshot c)))
    (advance! 90)
    (is (= {:long 2} (lru/snapshot c)))
    (advance! 900)
    (is (= {} (lru/snapshot c)))))

(deftest expired-entries-are-evicted-before-live-ones
  (let [[now advance!] (clock 0)
        evicted (atom [])
        c (lru/cache 3 {:clock now :on-evict (fn [k v cause] (swap! evicted conj [k v cause]))})]
    (lru/put! c :old-live 1)
    (lru/put! c :stale 2 {:ttl-ms 5})
    (lru/put! c :live 3)
    (advance! 5)
    (lru/put! c :new 4)
    (is (= {:old-live 1 :live 3 :new 4} (lru/snapshot c))
        "the least recently used key survives because an expired one went instead")
    (is (= [[:stale 2 :expired]] @evicted))
    (lru/put! c :newer 5)
    (is (= [[:stale 2 :expired] [:old-live 1 :capacity]] @evicted))))

(deftest on-evict-is-called-once-per-dropped-entry
  (let [[now advance!] (clock 0)
        evicted (atom [])
        c (lru/cache 2 {:ttl-ms 50 :clock now :on-evict (fn [k v cause] (swap! evicted conj [k v cause]))})]
    (doseq [i (range 5)] (lru/put! c i (* 10 i)))
    (is (= [[0 0 :capacity] [1 10 :capacity] [2 20 :capacity]] @evicted))
    (advance! 50)
    (is (nil? (lru/lookup c 3)))
    (is (= 5 (count @evicted)))
    (is (= #{[3 30 :expired] [4 40 :expired]} (set (drop 3 @evicted))))
    (testing "replacing and removing a key are no evictions"
      (reset! evicted [])
      (lru/put! c :a 1)
      (lru/put! c :a 2)
      (is (= [2] (lru/remove! c :a)))
      (is (nil? (lru/remove! c :a)))
      (is (= [] @evicted)))))

(deftest an-on-evict-failure-reaches-the-caller-after-the-update
  (let [seen (atom [])
        c (lru/cache 1 {:on-evict (fn [k _ _] (swap! seen conj k) (throw (ex-info "boom" {:k k})))})]
    (lru/put! c :a 1)
    (is (= "boom" (try (lru/put! c :b 2) nil (catch clojure.lang.ExceptionInfo e (ex-message e)))))
    (is (= [:a] @seen))
    (is (= {:b 2} (lru/snapshot c)) "the store happened")))

(deftest put-new-stores-only-a-missing-or-expired-key
  (let [[now advance!] (clock 0)
        c (lru/cache 4 {:ttl-ms 10 :clock now})]
    (is (true? (lru/put-new! c :a 1)))
    (is (false? (lru/put-new! c :a 2)))
    (is (= [1] (lru/lookup c :a)))
    (advance! 10)
    (is (true? (lru/put-new! c :a 3)) "an expired key counts as missing")
    (is (= [3] (lru/lookup c :a)))))

(deftest put-new-lets-exactly-one-of-many-threads-win
  (let [c (lru/cache 4)
        wins (doall (pmap (fn [i] (lru/put-new! c :k i)) (range 32)))]
    (is (= 1 (count (filter true? wins))))
    (is (= 1 (lru/size c)))))

(deftest update-applies-to-a-held-key-only
  (let [c (lru/cache 2)]
    (is (nil? (lru/update! c :a inc)))
    (is (zero? (lru/size c)) "an update of a missing key stores nothing")
    (lru/put! c :a 1)
    (is (= [11] (lru/update! c :a + 10)))
    (lru/put! c :b 2)
    (lru/update! c :a inc)
    (lru/put! c :c 3)
    (is (= {:a 12 :c 3} (lru/snapshot c)) "an update counts as a use")))

(deftest a-snapshot-counts-as-no-use
  (let [c (lru/cache 2)]
    (lru/put! c :a 1)
    (lru/put! c :b 2)
    (lru/snapshot c)
    (lru/put! c :c 3)
    (is (= {:b 2 :c 3} (lru/snapshot c)))))

(deftest the-default-clock-is-monotonic-milliseconds
  (let [a (lru/monotonic-ms)
        b (lru/monotonic-ms)]
    (is (<= a b))
    (let [c (lru/cache 2 {:ttl-ms 60000})]
      (lru/put! c :a 1)
      (is (= [1] (lru/lookup c :a))))))

(deftest invalid-options-are-refused
  (doseq [opts [{:ttl-ms 0} {:ttl-ms -5} {:ttl-ms 1.5} {:ttl-from :read} {:clock 5}
                {:on-evict "x"} {:other 1} [:ttl-ms 5]]]
    (is (= ::lru/invalid-arguments (refusal #(lru/cache 4 opts))) (pr-str opts)))
  (let [c (lru/cache 4)]
    (doseq [opts [{:ttl-ms 0} {:ttl-ms "5"} {:other 1}]]
      (is (= ::lru/invalid-arguments (refusal #(lru/put! c :a 1 opts))) (pr-str opts)))
    (doseq [opts [{:keep? 5} {:ttl-ms -1} {:other 1}]]
      (is (= ::lru/invalid-arguments (refusal #(lru/through c :a (constantly 1) opts))) (pr-str opts)))
    (is (zero? (lru/size c)) "a refused store stores nothing"))
  (testing "a clock that returns no integer"
    (doseq [bad [nil 1.5 "1"]]
      (let [c (lru/cache 4 {:clock (constantly bad)})]
        (is (= ::lru/invalid-arguments (refusal #(lru/put! c :a 1))) (pr-str bad)))))
  (is (= #{::lru/invalid-arguments ::lru/recursive-load} lru/refusal-types)))
