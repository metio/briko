;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.lru
  "The layer B model of briko.lru, checked through its public calls. A
   checker state is the value of the cache's state atom plus the fake
   clock's reading in ms; a step builds a fresh cache and fake clock
   holding that state, runs one real public call, and reads the atom and
   the clock back."
  (:require [briko.clock.fake :as fake]
            [briko.lru :as lru]
            [pruvo.layers :as layers]
            [pruvo.state :as state]))

(defn- rehydrate
  "A cache with `bound` and `opts` whose state is `s` and whose clock reads
   `now` ms, and the atom its :on-evict reports into."
  [bound opts s now]
  (let [clk (fake/clock {:mono-ns (* 1000000 (long now))})
        evicted (atom [])
        c (lru/cache bound (assoc opts :clock clk
                                  :on-evict (fn [k v cause] (swap! evicted conj [k v cause]))))]
    (reset! (:state c) s)
    [c clk evicted]))

(defn- reusable
  "One cache and fake clock per spec, whose atoms every step resets: the
   cache's whole mutable state is its :state and :loading atoms and the
   clock's its state atom, so resetting them is the same as building anew."
  [bound opts]
  (let [clk (fake/clock {:mono-ns 0})
        evicted (atom [])
        c (lru/cache bound (assoc opts :clock clk
                                  :on-evict (fn [k v cause] (swap! evicted conj [k v cause]))))]
    (fn [s now]
      (reset! (:state c) s)
      (reset! (:loading c) {})
      (reset! (:state clk) {:wall-ms (long now) :mono-ns (* 1000000 (long now)) :sleeps []})
      (reset! evicted [])
      [c clk evicted])))

(defn- run-op!
  "Runs the public call an action names."
  [c clk [kind k v x]]
  (case kind
    :advance (do (fake/advance! clk k) nil)
    :put (lru/put! c k v (when x {:ttl-ms x}))
    :put-new (lru/put-new! c k v)
    :lookup (lru/lookup c k)
    :update (lru/update! c k (fn [v] (if (number? v) (- 1 (long v)) v)))
    :remove (lru/remove! c k)
    :through (lru/through c k (constantly v) {:keep? (constantly x)})
    :snapshot (lru/snapshot c)
    :size (lru/size c)))

(defn actions
  "The op alphabet of lru_property_test.clj over `ks`, `vs`, `ttls` and
   `advances`, plus snapshot and size, which purge too."
  [{:keys [ks vs ttls advances]}]
  (vec (concat
        (for [k ks v vs t ttls] [:put k v t])
        (for [k ks v vs] [:put-new k v])
        (for [k ks] [:lookup k])
        (for [k ks] [:update k])
        (for [k ks] [:remove k])
        (for [k ks v vs keep? [true false]] [:through k v keep?])
        (for [a advances] [:advance a])
        [[:snapshot] [:size]])))

(defn view
  "The state with ticks renumbered 1..n in order and times made relative to
   now, expired moments ranked 0, -1, ... from the latest. The cache's
   behaviour depends only on the order of ticks, on each expiry's distance
   from now while it is in the future, and on the order of the expired
   ones, so states with equal views answer every call alike."
  [{:keys [s now]}]
  (let [{:keys [entries order]} s
        rank (zipmap (keys order) (range 1 (inc (count order))))
        past (sort > (distinct (keep (fn [[_ [_ _ exp]]] (when (and exp (<= (long exp) (long now))) exp)) entries)))
        prank (zipmap past (range 0 -1000 -1))
        rel (fn [exp] (when exp (if (<= (long exp) (long now)) (prank exp) (- (long exp) (long now)))))]
    (into {} (map (fn [[k [v t exp life]]] [k [v (rank t) (rel exp) life]])) entries)))

(defn- live-keys
  "The keys of entries not expired at now."
  [{:keys [entries]} now]
  (set (keep (fn [[k [_ _ exp]]] (when-not (and exp (<= (long exp) (long now))) k)) entries)))

(defn- expired-keys
  "The keys of entries expired at now."
  [{:keys [entries]} now]
  (set (keep (fn [[k [_ _ exp]]] (when (and exp (<= (long exp) (long now))) k)) entries)))

(defn spec
  "The checker spec of a cache with :bound and :opts over the action
   alphabet of the configuration; :reuse? resets one cache per step
   instead of building one."
  [{:keys [bound opts reuse?] :as cfg}]
  (let [fresh (if reuse? (reusable bound opts) (fn [s now] (rehydrate bound opts s now)))]
    {:init [{:s @(:state (lru/cache bound opts)) :now 0}]
     :actions (actions cfg)
     :view view
     :step (fn [{:keys [s now]} a]
             (let [[c clk evicted] (fresh s now)
                   out (run-op! c clk a)
                   s' @(:state c)
                   now' (quot (long (:mono-ns @(:state clk))) 1000000)]
               {:state {:s s' :now now'} :out {:answer out :evicted @evicted}}))
     :invariants
     {:size<=bound (fn [{:keys [s]}] (<= (count (:entries s)) bound))
      :entries-order-expiry-agree
      (fn [{{:keys [entries order expiry]} :s}]
        (and (= (count order) (count entries))
             (every? (fn [[k [_ t exp]]]
                       (and (= k (get order t))
                            (if exp (= k (get expiry [exp t])) true)))
                     entries)
             (= (count expiry) (count (filter (fn [[_ [_ _ exp]]] exp) entries)))))
      :ticks-below-counter
      (fn [{{:keys [tick order]} :s}] (every? #(<= (long %) (long tick)) (keys order)))}
     :transitions
     {:refusals-are-typed
      (fn [_ _ {:keys [thrown]}]
        (or (nil? thrown) (contains? lru/refusal-types (:type (ex-data thrown)))))
      :counter-never-decreases
      (fn [{:keys [s]} _ {st :state}] (or (nil? st) (>= (long (:tick (:s st))) (long (:tick s)))))
      :nothing-expired-returned
      (fn [{:keys [s]} [kind k] {st :state out :out}]
        (or (nil? st)
            (not (#{:lookup :update :through} kind))
            (let [now (:now st)
                  held? (contains? (live-keys s now) k)]
              (case kind
                (:lookup :update) (or (nil? (:answer out)) held?)
              ;; through answers the loaded value on a miss; on a hit it must be the held one
                :through (or (not held?) (= (:answer out) (first (get (:entries s) k))))))))
      :snapshot-holds-only-live
      (fn [{:keys [s]} [kind] {st :state out :out}]
        (or (nil? st) (not= kind :snapshot)
            (= (set (keys (:answer out))) (live-keys s (:now st)))))
      :each-drop-reported-once
      (fn [{:keys [s]} [kind k] {st :state out :out}]
        (or (nil? st)
            (let [now (:now st)
                  ev (:evicted out)
                  exp-ev (set (map first (filter #(= :expired (nth % 2)) ev)))
                  cap-ev (set (map first (filter #(= :capacity (nth % 2)) ev)))
                  pre-live (live-keys s now)
                  post (set (keys (:entries (:s st))))
                ;; a key held before and absent after, neither removed nor expired
                  vanished (cond-> (set (remove post pre-live)) (= kind :remove) (disj k))]
              (and (= (count ev) (count (distinct (map first ev))))
                   (if (= kind :advance) (empty? ev) true)
                   (or (= kind :advance) (= exp-ev (expired-keys s now)))
                   (= cap-ev vanished)
                 ;; expired drops are reported before capacity drops
                   (= ev (concat (filter #(= :expired (nth % 2)) ev)
                                 (filter #(= :capacity (nth % 2)) ev)))))))
    ;; lookup's docstring: "A hit makes `k` the most recently used."
      :hit-makes-most-recent
      (fn [_ [kind k] {st :state out :out}]
        (or (nil? st) (not (#{:lookup :update} kind)) (nil? (:answer out))
            (let [{:keys [order]} (:s st)] (= k (val (last order))))))
      :lru-drops-least-recent
      (fn [{:keys [s]} [_ k] {st :state out :out}]
        (or (nil? st)
            (let [cap (set (map first (filter #(= :capacity (nth % 2)) (:evicted out))))
                  tick-of (fn [x] (second (get (:entries s) x)))
                  survivors (disj (set (keys (:entries (:s st)))) k)]
              (every? (fn [d] (every? (fn [x] (or (nil? (tick-of x)) (< (long (tick-of d)) (long (tick-of x)))))
                                      survivors))
                      (filter tick-of cap)))))}}))

(def configs
  "The configurations the harness checks: bound, number of keys, and a
   lifetime from writes or from access."
  [{:bound 1 :ks 3}
   {:bound 2 :ks 3}
   {:bound 2 :ks 3 :ttl 5}
   {:bound 2 :ks 3 :ttl 5 :ttl-from :access}
   {:bound 2 :ks 4}])

(def config-keys
  "The keys naming a configuration in a verdict row."
  [:bound :ks :ttl :ttl-from])

(defn check
  "The checker's result for one configuration, without its trace states."
  [{:keys [bound ks ttl ttl-from] :as row}]
  (let [cfg {:bound bound
             :opts (cond-> {} ttl (assoc :ttl-ms ttl) ttl-from (assoc :ttl-from ttl-from))
             :ks (vec (take ks [:a :b :c :d :e :f]))
             :vs (:vs row [0 1])
             :ttls (:ttls row [nil 1 5])
             :advances (:advances row [1 3])
             :reuse? (:reuse? row)}
        r (state/check (spec cfg))]
    (cond-> (merge row (dissoc r :trace))
      (:trace r) (assoc :trace-len (dec (count (:trace r)))
                        :trace (mapv #(dissoc % :state) (:trace r))))))

(defn rows
  "The verdict rows of every configuration over the root labelled root."
  [root]
  (mapv #(layers/b-row root :lru config-keys (check %)) configs))
