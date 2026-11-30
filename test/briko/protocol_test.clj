;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.protocol-test
  (:require [babashka.fs :as fs]
            [briko.clock :as clock]
            [briko.lru :as lru]
            [briko.protocol :as protocol]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defprotocol Shape
  (-area [shape])
  (-scale [shape factor]))

(defprotocol Other
  (-other [x]))

;; Made before any type implements Shape or Clock below, so under
;; babashka `satisfies?` has stopped recognizing them by the time the
;; tests run.
(def early-shape
  (reify Shape
    (-area [_] 4)
    (-scale [_ factor] (* 4 factor))))

(def early-partial-shape
  #_{:clj-kondo/ignore [:missing-protocol-method]}
  (reify Shape
    (-area [_] 4)))

(def early-other
  (reify Other
    (-other [_] :other)))

(def early-clock
  (reify clock/Clock
    (-wall-ms [_] 1000)
    (-mono-ns [_] 5000000)
    (-sleep-ms [_ _] nil)))

(defrecord Square [side]
  Shape
  (-area [_] (* side side))
  (-scale [_ factor] (->Square (* side factor))))

(deftype Circle [radius])

(extend-protocol Shape
  Circle
  (-area [c] (* 3 (.-radius ^Circle c) (.-radius ^Circle c)))
  (-scale [c factor] (Circle. (* factor (.-radius ^Circle c))))
  String
  (-area [s] (count s))
  (-scale [s factor] (str/join (repeat factor s))))

(defrecord RecordClock []
  clock/Clock
  (-wall-ms [_] 2000)
  (-mono-ns [_] 7000000)
  (-sleep-ms [_ _] nil))

(deftype TypeClock [])

(extend-protocol clock/Clock
  TypeClock
  (-wall-ms [_] 3000)
  (-mono-ns [_] 9000000)
  (-sleep-ms [_ _] nil))

(def late-shape
  (reify Shape
    (-area [_] 9)
    (-scale [_ factor] (* 9 factor))))

(def late-clock
  (reify clock/Clock
    (-wall-ms [_] 4000)
    (-mono-ns [_] 11000000)
    (-sleep-ms [_ _] nil)))

(deftest every-kind-of-implementation-is-recognized
  (testing "a reify made before another type implemented the protocol"
    (is (protocol/implements? Shape early-shape))
    (is (= 8 (-scale early-shape 2))))
  (testing "a reify made after"
    (is (protocol/implements? Shape late-shape)))
  (testing "a record implementing the protocol inline"
    (is (protocol/implements? Shape (->Square 2))))
  (testing "a deftype extended with extend-protocol"
    (is (protocol/implements? Shape (Circle. 1))))
  (testing "a host class extended with extend-protocol"
    (is (protocol/implements? Shape "abc"))))

(deftest what-does-not-implement-the-protocol-is-refused
  (is (not (protocol/implements? Shape nil)))
  (is (not (protocol/implements? Shape 42)))
  (is (not (protocol/implements? Shape {:-area 1 :-scale 2})))
  (is (not (protocol/implements? Shape early-other)))
  (is (not (protocol/implements? Other early-shape)))
  (is (not (protocol/implements? Shape (reify Object (toString [_] "shape")))))
  (is (not (protocol/implements? Other (->Square 1)))))

(deftest a-reify-leaving-out-a-method-is-recognized-while-the-runtime-does
  ;; The JVM's satisfies? accepts a partial reify; under babashka, once
  ;; satisfies? has lost sight of it, the methods are all that is left to
  ;; judge by, and a missing one refuses it.
  (if (System/getProperty "babashka.version")
    (is (not (protocol/implements? Shape early-partial-shape)))
    (is (protocol/implements? Shape early-partial-shape))))

(deftest the-answer-is-a-boolean
  (is (true? (protocol/implements? Shape early-shape)))
  (is (false? (protocol/implements? Shape nil)))
  (is (false? (protocol/implements? Other early-shape))))

(deftest every-kind-of-clock-is-a-clock
  (doseq [[kind c wall] [["a reify made before a record implemented Clock" early-clock 1000]
                         ["a reify made after" late-clock 4000]
                         ["a record" (->RecordClock) 2000]
                         ["a deftype extended with extend-protocol" (TypeClock.) 3000]]]
    (testing kind
      (is (clock/clock? c))
      (is (identical? c (clock/of c)))
      (is (= wall (clock/wall-ms c))))))

(deftest a-cache-takes-every-kind-of-clock
  (doseq [c [early-clock late-clock (->RecordClock) (TypeClock.)]]
    (let [cache (lru/cache 4 {:clock c :ttl-ms 1000})]
      (lru/put! cache :k 1)
      (is (= [1] (lru/lookup cache :k))))))

(deftest a-cache-refuses-what-is-not-a-clock
  (doseq [c [early-shape (->Square 1) "clock"]]
    (is (= :briko.lru/invalid-arguments
           (try (lru/cache 4 {:clock c}) :no-refusal
                (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))

(deftest no-brick-checks-an-implementation-with-satisfies
  ;; Every check of a caller's implementation goes through
  ;; protocol/implements?, so a reify is accepted on both runtimes.
  (let [offenders (for [f (fs/glob "src" "**.clj")
                        :let [path (str f)]
                        :when (not (str/ends-with? path "briko/protocol.clj"))
                        :when (str/includes? (slurp path) "(satisfies? ")]
                    path)]
    (is (empty? offenders))))
