;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.lru-property-test
  "briko.lru against a model that keeps every entry in a plain map and
   finds the least recently used and the expired ones by scanning it."
  (:require [briko.clock :as clock]
            [briko.clock.fake :as fake]
            [briko.lru :as lru]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private op
  (let [k (gen/elements [:a :b :c :d :e :f])]
    (gen/one-of [(gen/tuple (gen/return :put) k gen/small-integer (gen/elements [nil 1 5 20]))
                 (gen/tuple (gen/return :put-new) k gen/small-integer)
                 (gen/tuple (gen/return :lookup) k)
                 (gen/tuple (gen/return :update) k)
                 (gen/tuple (gen/return :remove) k)
                 (gen/tuple (gen/return :through) k gen/small-integer gen/boolean)
                 (gen/tuple (gen/return :advance) (gen/choose 0 12))])))

(defn- purge
  "The model without the entries expired at `now`, and what it dropped."
  [{:keys [m] :as model} now]
  (let [gone (sort-by (fn [[_ {:keys [exp t]}]] [exp t])
                      (filter (fn [[_ {:keys [exp]}]] (and exp (<= exp now))) m))]
    [(assoc model :m (apply dissoc m (map first gone)))
     (mapv (fn [[k {:keys [v]}]] [k v :expired]) gone)]))

(defn- stamp
  "The model with `k` stored as the most recently used key."
  [model k v exp life]
  (let [t (inc (:tick model))]
    (-> model (assoc :tick t) (assoc-in [:m k] {:v v :t t :exp exp :life life}))))

(defn- trim
  "The model without its least recently used keys beyond `bound`."
  [model bound]
  (loop [model model dropped []]
    (if (> (count (:m model)) bound)
      (let [[k {:keys [v]}] (apply min-key (comp :t val) (:m model))]
        (recur (update model :m dissoc k) (conj dropped [k v :capacity])))
      [model dropped])))

(defn- touch
  "The model with the held key `k` used at `now`."
  [{:keys [sliding?] :as model} k now]
  (let [{:keys [v exp life]} (get-in model [:m k])]
    (stamp model k v (if (and sliding? life) (+ now life) exp) life)))

(defn- store
  "The model after storing `v` under `k` with lifetime `own`."
  [model k v own now bound]
  (let [life (or own (:ttl model))]
    (trim (stamp model k v (when life (+ now life)) life) bound)))

(defn- step
  "The model after `o`, with the answer the cache must give and the
   evictions it must report."
  [model [kind k v x] now bound]
  (let [[model expired] (purge model now)
        held (get-in model [:m k])]
    (case kind
      :advance [model nil expired]
      :put (let [[m d] (store model k v x now bound)] [m v (into expired d)])
      :put-new (if held
                 [model false expired]
                 (let [[m d] (store model k v nil now bound)] [m true (into expired d)]))
      :lookup (if held [(touch model k now) [(:v held)] expired] [model nil expired])
      :update (if held
                [(touch (assoc-in model [:m k :v] (inc (:v held))) k now) [(inc (:v held))] expired]
                [model nil expired])
      :remove [(update model :m dissoc k) (when held [(:v held)]) expired]
      :through (cond
                 held [(touch model k now) (:v held) expired]
                 (not x) [model v expired]
                 :else (let [[m d] (store model k v nil now bound)] [m v (into expired d)])))))

(defn- run
  "Applies `o` to cache `c`, advancing clock `clk` and its reading `now`
   in ms together."
  [c clk now [kind k v x]]
  (case kind
    :advance (do (swap! now + k) (fake/advance! clk k) nil)
    :put (lru/put! c k v (when x {:ttl-ms x}))
    :put-new (lru/put-new! c k v)
    :lookup (lru/lookup c k)
    :update (lru/update! c k inc)
    :remove (lru/remove! c k)
    :through (lru/through c k (constantly v) {:keep? (constantly x)})))

(defn- agrees?
  "Whether a cache with `bound` and `opts` agrees with the model over `ops`."
  [bound {:keys [ttl-ms ttl-from]} ops]
  (let [now (atom 0)
        clk (fake/clock)
        evicted (atom [])
        c (lru/cache bound (cond-> {:clock clk
                                    :on-evict (fn [k v cause] (swap! evicted conj [k v cause]))}
                             ttl-ms (assoc :ttl-ms ttl-ms)
                             ttl-from (assoc :ttl-from ttl-from)))]
    (loop [model {:tick 0 :m {} :ttl ttl-ms :sliding? (= :access ttl-from)}
           [o & more] ops]
      (if-not o
        true
        (let [_ (reset! evicted [])
              answer (run c clk now o)
              ;; :advance moves the clock first, so the model purges at the new time.
              at @now
              [model' expected dropped] (step model o at bound)
              ;; The snapshot purges too, so the evictions are compared after it.
              held (lru/snapshot c)]
          (if (and (= expected answer)
                   (= (into {} (map (fn [[k {:keys [v]}]] [k v])) (:m model')) held)
                   (= dropped @evicted)
                   (<= (lru/size c) bound))
            (recur model' more)
            false))))))

(deftest the-cache-agrees-with-the-model
  (holds? 300 (prop/for-all [bound (gen/choose 1 4)
                             ops (gen/vector op 0 40)]
                (agrees? bound {} ops))))

(deftest the-cache-agrees-with-the-model-under-a-write-ttl
  (holds? 300 (prop/for-all [bound (gen/choose 1 4)
                             ttl (gen/choose 1 15)
                             ops (gen/vector op 0 40)]
                (agrees? bound {:ttl-ms ttl} ops))))

(deftest the-cache-agrees-with-the-model-under-an-access-ttl
  (holds? 300 (prop/for-all [bound (gen/choose 1 4)
                             ttl (gen/choose 1 15)
                             ops (gen/vector op 0 40)]
                (agrees? bound {:ttl-ms ttl :ttl-from :access} ops))))

(deftest the-size-never-exceeds-the-bound-under-threads
  (holds? 20 (prop/for-all [bound (gen/choose 1 8)
                            keys-per-thread (gen/choose 1 50)]
               (let [c (lru/cache bound {:ttl-ms 5})
                     sizes (doall (pmap (fn [t]
                                          (doall (for [i (range keys-per-thread)]
                                                   (do (lru/put! c [t i] i)
                                                       (lru/through c [t (quot i 2)] (constantly i))
                                                       (lru/size c)))))
                                        (range 4)))]
                 (every? #(<= % bound) (flatten sizes))))))

(deftest any-lifetime-is-stored-or-refused-with-a-refusal
  (holds? 300 (prop/for-all [ttl (gen/one-of [gen/large-integer
                                              (gen/elements [0 1 clock/max-timeout-ms (inc clock/max-timeout-ms)
                                                             Long/MAX_VALUE Long/MIN_VALUE])])
                             start (gen/large-integer* {:min -1000000000000 :max 1000000000000})]
                (let [c (lru/cache 2 {:clock (fake/clock {:mono-ns start})})
                      valid? (<= 1 ttl clock/max-timeout-ms)
                      outcome (try (lru/put! c :a 1 {:ttl-ms ttl}) :stored
                                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
                  (and (= (if valid? :stored ::lru/invalid-arguments) outcome)
                       (= (if valid? {:a 1} {}) (lru/snapshot c)))))))
