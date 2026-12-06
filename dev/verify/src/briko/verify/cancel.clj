;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.cancel
  "The layer B model of briko.mcp.cancel, checked through its public
   calls. A checker state is the values of a parent's and a child's state
   atoms and the fake clock's reading; a step builds fresh tokens on a
   fresh fake clock at 0 (so their deadlines start there), moves the clock
   to the reading, resets the atoms, runs one real call and reads
   everything back. The transition properties are the claims of the
   namespace docstring."
  (:require [briko.clock.fake :as fake]
            [briko.mcp.cancel :as cancel]
            [pruvo.layers :as layers]
            [pruvo.state :as state]))

(defn- rehydrate
  "Fresh tokens and clock holding the checker state."
  [{:keys [parent-deadline child-deadline]} {:keys [p c t]}]
  (let [clk (fake/clock)
        parent (cancel/token (cond-> {:clock clk} parent-deadline (assoc :deadline-ms parent-deadline)))
        child (cancel/token (cond-> {:clock clk :parent parent} child-deadline (assoc :deadline-ms child-deadline)))]
    (fake/advance! clk t)
    (reset! (:state parent) p)
    (reset! (:state child) c)
    {:clk clk :parent parent :child child}))

(defn- observe
  "The reasons both tokens answer."
  [{:keys [parent child]}]
  {:parent (cancel/reason parent) :child (cancel/reason child)})

(defn spec
  "Tokens parent and child under `cfg` (:parent-deadline, :child-deadline in
   ms or nil), actions cancel! on either with each of `reasons` and advance by
   each of `advances`, time bounded by :max-t."
  [{:keys [reasons advances max-t] :as cfg}]
  (let [step (fn [st a]
               (let [w (rehydrate cfg st)
                     before (observe w)
                     out (case (first a)
                           :cancel (cancel/cancel! (w (second a)) (nth a 2))
                           :advance (fake/advance! (:clk w) (second a)))
                     after (observe w)]
                 {:state {:p @(:state (:parent w)) :c @(:state (:child w))
                          :t (+ (long (:t st)) (if (= :advance (first a)) (long (second a)) 0))}
                  :out {:returned out :before before :after after}}))]
    {:init [{:p nil :c nil :t 0}]
     :actions (vec (concat (for [who [:parent :child] r reasons] [:cancel who r])
                           (for [d advances] [:advance d])))
     :constraint (fn [{:keys [t]}] (< (long t) (long max-t)))
     :step step
     :invariants {}
     :transitions
     {;; "The first reason wins and stays."
      :first-reason-stays
      (fn [_ _ {:keys [out]}]
        (every? (fn [who] (let [b (get-in out [:before who])]
                            (or (nil? b) (= b (get-in out [:after who])))))
                [:parent :child]))
      ;; "Returns whether this call cancelled it": true only when it was not cancelled before
      :cancel-true-only-when-uncancelled
      (fn [_ [kind who] {:keys [out]}]
        (or (not= kind :cancel) (not (:returned out)) (nil? (get-in out [:before who]))))
      ;; a token is cancelled once its parent is (it shares the cancellation)
      :child-follows-parent
      (fn [_ _ {:keys [out]}]
        (or (nil? (get-in out [:after :parent])) (some? (get-in out [:after :child]))))}}))

(def defaults
  "The alphabet every configuration starts from."
  {:reasons [:cancelled :closed] :advances [1] :max-t 4})

(def configs
  "The configurations the harness checks: deadlines on the child, the
   parent or both, and a longer run with two advance steps."
  [{:child-deadline 2}
   {:child-deadline nil}
   {:child-deadline nil :parent-deadline 2}
   {:child-deadline 1 :parent-deadline 2}
   {:child-deadline 3 :max-t 8 :advances [1 2]}])

(def config-keys
  "The keys naming a configuration in a verdict row."
  [:child-deadline :parent-deadline :max-t :advances])

(defn check
  "The checker's result for one configuration, without its trace states."
  [cfg]
  (let [r (state/check (spec (merge defaults cfg)))]
    (cond-> (merge cfg (dissoc r :trace))
      (:trace r) (assoc :trace-len (dec (count (:trace r)))))))

(defn rows
  "The verdict rows of every configuration over the root labelled root."
  [root]
  (mapv #(layers/b-row root :cancel config-keys (check %)) configs))
