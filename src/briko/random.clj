;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.random
  "Randomness as one seam: a `Random` draws an int uniformly below a
   bound.

   `system` draws from a java.security.SecureRandom, so no caller can
   predict or replay a draw from what it saw before. It makes that
   generator on its first draw, never while the namespace loads. briko.random.fake is
   a scripted one, so a test of something random, such as a jittered
   wait, knows every draw in advance. A brick that draws takes its
   Random as the :random option, `system` when nil, and the caller hands
   a fake to the one call under test.

   Every refusal is an ex-info whose data carries a :type from
   `refusal-types`."
  (:require [briko.protocol :as protocol])
  (:import (java.security SecureRandom)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(defn- refuse!
  "Throws an ex-info with message whose data carries :type
   ::invalid-arguments."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defprotocol Random
  "Where a brick's random draws come from: `system`, the fake of
   briko.random.fake, or a caller's own. Call `below`, not this method."
  (-below [random bound]
    "An int drawn uniformly from 0 to bound - 1, bound an int from 1 to
     Integer/MAX_VALUE."))

(defrecord ^:private SystemRandom [source]
  Random
  (-below [_ bound]
    (let [^SecureRandom generator @source]
      (.nextInt generator (int bound)))))

(def system
  "The `Random` of this machine: one java.security.SecureRandom, which
   is safe to share between threads. It is made on the first draw, so
   loading this namespace makes none. A native image that initialises
   this namespace at build time therefore carries no generator, and
   every binary seeds its own when it first draws: a generator made at
   build time would hand every copy of the binary the same seed."
  (->SystemRandom (delay (SecureRandom.))))

(defn random?
  "Whether x implements `Random`."
  [x]
  (protocol/implements? Random x))

(defn of
  "The random an option names: random itself, or `system` when it is
   nil. Refuses anything else, so a brick can resolve its :random option
   in one call."
  [random]
  (cond
    (nil? random) system
    (random? random) random
    :else (refuse! "expected a briko.random/Random")))

(defn below
  "An int drawn uniformly from 0 to bound - 1 from random, bound an int
   from 1 to Integer/MAX_VALUE. A draw outside that range, which only a
   faulty implementation can give, is refused rather than passed on."
  [random bound]
  (when-not (random? random)
    (refuse! "expected a briko.random/Random"))
  (when-not (and (int? bound) (<= 1 (long bound) Integer/MAX_VALUE))
    (refuse! "the bound must be an int from 1 to Integer/MAX_VALUE"))
  (let [x (-below random bound)]
    (when-not (and (int? x) (<= 0 (long x)) (< (long x) (long bound)))
      (refuse! "the Random drew outside 0 to bound - 1"))
    (long x)))
