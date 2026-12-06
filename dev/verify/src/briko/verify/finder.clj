;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.finder
  "The finder targets of layer C: briko.finder's pick-one and pick-many
   executed from source with a Finder answering symbolic row positions,
   once per box assignment of the positions. The claim is that a pick
   either answers the candidates at the chosen positions or refuses with
   an ex-info typed in briko.finder: any other outcome is a gap, and an
   answer naming another candidate than the one at its position is an
   alias."
  (:require [briko.finder :as finder]
            [briko.terminal.fake]
            [pruvo.box :as box]
            [pruvo.symbolic :as v]
            [pruvo.target :as t]))

(defrecord FixedFinder [ps]
  finder/Finder
  (choose [_ _ _] ps))

(def ^:private cands
  "The candidates every pick offers."
  [:a :b :c])

(def ^:private term
  "An attended terminal, so a pick asks its finder."
  (briko.terminal.fake/terminal {:tty {:stdin true :stderr true}}))

(def ^:private choose-stub
  "briko.finder/choose answers the positions the FixedFinder holds."
  {'briko.finder/choose (fn [ctx [fixed _ _]] (v/value ctx (:ps fixed)))})

(defn- alias-goals
  "One goal per returning path whose answer could name a candidate other
   than the one at the position it was chosen by."
  [vars paths]
  (vec (keep-indexed
        (fn [i r]
          (when (and (contains? r :val) (not (:out r)) (seq vars))
            (let [res (:val r)
                  res (cond (vector? res) res (nil? res) [] :else [res])]
              (when (seq res)
                {:name (keyword (str "alias-" i)) :class :alias :val (pr-str res) :path i
                 :assert (conj (:pc r)
                               (v/app "not" (apply v/app "and" "true"
                                                   (map (fn [x var] (v/app "=" var (v/lit (long (.indexOf ^java.util.List cands x)))))
                                                        res vars))))}))))
        paths)))

(defn- target
  "The target calling pick, a var of briko.finder, with one symbolic
   position per name in vars."
  [tname pick vars]
  {:name tname :vars vars :own-ns "briko.finder"
   :classify (t/strict-classifier "briko.finder")
   :extra-goals (partial alias-goals vars)
   :reach true
   :stubs choose-stub
   :build (fn [S] {:f pick :args [cands {:finder (->FixedFinder (mapv S vars)) :terminal term}]})
   :replay (fn [m] (@pick cands {:finder (->FixedFinder (mapv m vars)) :terminal term}))})

(def targets
  "The finder targets."
  [(target "finder/pick-many-1" #'finder/pick-many ["P"])
   (target "finder/pick-many-2" #'finder/pick-many ["P" "Q"])
   (target "finder/pick-one-1" #'finder/pick-one ["P"])
   (target "finder/pick-one-2" #'finder/pick-one ["P" "Q"])])

(defn run-suite
  "Checks the targets whose name contains a string of :only (all when nil)
   over the source root :src with :solver, once per assignment of the box
   kinds in :boxes (every kind when nil) to the positions."
  [{:keys [src solver boxes only label]}]
  (t/check-box-assignments targets {:src src :solver solver :only only :label label
                                    :kinds (or boxes box/kinds) :split true}))
