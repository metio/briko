;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.random.fake
  "A scripted `briko.random/Random` for tests: each draw answers from a
   list of fractions the test chose, so a jittered wait or any other
   random choice is known in advance.

     (def r (fake/random [0.0 0.5 0.999]))
     (random/below r 10)   ; => 0
     (random/below r 10)   ; => 5
     (random/below r 10)   ; => 9
     (random/below r 10)   ; => 0, the fractions start over
     (fake/draws r)        ; => [[10 0] [10 5] [10 9] [10 0]]

   A fraction f from 0 inclusive to 1 exclusive draws floor(f * bound),
   so one script serves every bound: 0.0 always draws the smallest value
   and 0.999 the largest of small bounds. Once the fractions run out they
   start over. `draws` lists every draw as [bound value].

   The state belongs to the random value: two tests with two fakes share
   nothing. Every function is safe to call from several threads.

   Every refusal is an ex-info whose data carries a :type from
   `refusal-types`."
  (:require [briko.random :as random]
            [clojure.math :as math]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-script})

(defn- refuse!
  "Throws an ex-info with message whose data carries :type
   ::invalid-script."
  [message]
  (throw (ex-info message {:type ::invalid-script})))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defrecord ^:private FakeRandom [fractions state]
  random/Random
  (-below [_ bound]
    (let [draw (fn [{:keys [next] :as s}]
                 (let [x (long (math/floor (* (double (nth fractions next)) (double bound))))]
                   (-> s
                       (assoc :next (mod (inc (long next)) (count fractions)))
                       (update :draws conj [bound x]))))]
      (second (peek (:draws (swap! state draw)))))))

(defn- fraction?
  "Whether x is a number from 0 inclusive to 1 exclusive."
  [x]
  (and (number? x) (not (ratio? x)) (<= 0.0 (double x)) (< (double x) 1.0)))

(defn random
  "A fake `briko.random/Random` drawing from fractions, a non-empty
   sequence of numbers from 0 inclusive to 1 exclusive, in order and
   then again from the start. Refuses with ::invalid-script anything
   else."
  [fractions]
  (when-not (and (sequential? fractions) (seq fractions) (every? fraction? fractions))
    (refuse! "the fractions must be a non-empty sequence of numbers from 0 inclusive to 1 exclusive"))
  (->FakeRandom (vec fractions) (atom {:next 0 :draws []})))

(defn draws
  "Every draw of the fake random r so far, in order, as [bound value]."
  [r]
  (when-not (instance? FakeRandom r)
    (refuse! "not a random built by briko.random.fake/random"))
  (:draws @(:state r)))
