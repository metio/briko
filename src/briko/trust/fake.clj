;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.trust.fake
  "A briko.trust/Store that keeps decisions in memory, for tests of a
   program that consults an allow list:

       (let [store (fake/store)]
         (trust/allow! store [project-file])
         (trust/allowed? store [project-file])   ; => true
         (fake/decisions store))                 ; => [{:path :verdict :fingerprint}]

   The files a decision covers are still read from the file system,
   because their content is what the decision is about."
  (:require [briko.trust :as trust]))

(set! *warn-on-reflection* true)

(defrecord MemoryStore [state fail]
  trust/Store
  (-read [_ key]
    (when fail (fail :read key))
    (get @state key))
  (-write! [_ key decision]
    (when fail (fail :write key))
    (swap! state assoc key decision)
    nil)
  (-remove! [_ key]
    (when fail (fail :remove key))
    (let [[old _] (swap-vals! state dissoc key)]
      (contains? old key))))

(defn store
  "An empty in-memory Store. With :fail in opts, a function called as
   (fail step key) before every step (:read, :write or :remove), which
   throws to make that step fail."
  ([] (store nil))
  ([opts]
   (when-not (or (nil? (:fail opts)) (ifn? (:fail opts)))
     (throw (IllegalArgumentException. ":fail must be a function of step and key")))
   (->MemoryStore (atom {}) (:fail opts))))

(defn decisions
  "Every decision the fake holds, sorted by path, each as
   {:path :verdict :fingerprint}."
  [^MemoryStore s]
  (vec (sort-by :path (vals @(:state s)))))
