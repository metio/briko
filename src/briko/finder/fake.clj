;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.finder.fake
  "A scripted `briko.finder/Finder` for tests: it answers each pick with
   the next of a list of answers and records the rows and options it was
   shown, so a test drives a selection without fzf or a terminal. Whether
   anybody is attended is decided by the :terminal option, so pair it
   with a briko.terminal.fake terminal.

     (def f (fake/finder [[1]]))
     (briko.finder/pick-one [\"a\" \"b\"] {:finder f :terminal attended})  ;; => \"b\"
     (fake/calls f)  ;; => [{:rows [\"a\" \"b\"] :opts {:multi? false}}]"
  (:require [briko.finder :as finder]))

(defprotocol Recorder
  "What a scripted finder remembers."
  (calls [fake]
    "Each pick, in order, as {:rows [...] :opts {...}}."))

(defn- answer
  "The positions the scripted answer a chooses among rows: a vector of
   positions as it is, a function called with the rows, or :first, :last
   or :none."
  [a rows]
  (cond
    (= :first a) (if (seq rows) [0] [])
    (= :last a) (if (seq rows) [(dec (count rows))] [])
    (= :none a) []
    (fn? a) (a rows)
    :else a))

(defrecord ScriptedFinder [answers asked]
  finder/Finder
  (choose [_ rows opts]
    (swap! asked conj {:rows rows :opts opts})
    (let [[before] (swap-vals! answers #(vec (rest %)))]
      (if (seq before)
        (answer (first before) rows)
        []))))

(extend-type ScriptedFinder
  Recorder
  (calls [fake] @(:asked fake)))

(defn finder
  "A Finder answering each pick with the next of answers: a vector of row
   positions, :first, :last, :none, or a function from the rows to
   positions, such as one choosing the row that holds a name. Once the
   answers run out, every pick chooses nothing. It also satisfies
   `Recorder`. It is a record, because babashka stops counting a reify as
   satisfying a protocol once a record extends that protocol."
  [answers]
  (->ScriptedFinder (atom (vec answers)) (atom [])))
