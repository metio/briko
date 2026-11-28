;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.lru
  "A bounded map that forgets the least recently used key first, safe to
   share between threads, so a cache keyed by what clients send never
   grows with it.

   The state is one persistent value in an atom: each key with its value
   and the tick of its last use, and the keys ordered by tick. A lookup
   or a store costs a logarithmic update, and needs no class babashka
   lacks (it has no java.util.LinkedHashMap).

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`.")

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(defn cache
  "An empty cache holding at most `bound` keys, a positive int. Any
   other bound is refused with ::invalid-arguments."
  [bound]
  (when-not (and (int? bound) (pos? (long bound)))
    (throw (ex-info "the bound of a cache must be a positive int" {:type ::invalid-arguments})))
  {:bound (long bound) :state (atom {:tick 0 :entries {} :order (sorted-map)})})

(defn- touch
  "The state with `v` stored under `k` as the most recently used key."
  [{:keys [tick entries order] :as state} k v]
  (let [t (inc (long tick))
        previous (second (get entries k))]
    (assoc state
           :tick t
           :entries (assoc entries k [v t])
           :order (assoc (if previous (dissoc order previous) order) t k))))

(defn- trim
  "The state without its least recently used keys beyond `bound`."
  [state ^long bound]
  (loop [{:keys [entries order] :as state} state]
    (if (> (count entries) bound)
      (let [[t k] (first order)]
        (recur (assoc state :entries (dissoc entries k) :order (dissoc order t))))
      state)))

(defn lookup
  "[value] when cache `c` holds `k`, else nil, so a cached nil is told
   apart from a missing key. A hit makes `k` the most recently used."
  [{:keys [state]} k]
  (let [hit (volatile! nil)]
    (swap! state (fn [s]
                   (if-let [[v] (get (:entries s) k)]
                     (do (vreset! hit [v]) (touch s k v))
                     (do (vreset! hit nil) s))))
    @hit))

(defn put!
  "Stores `v` under `k` in cache `c`, forgetting the least recently used
   keys beyond its bound. Returns `v`."
  [{:keys [state bound]} k v]
  (swap! state #(trim (touch % k v) bound))
  v)

(defn through
  "The value cache `c` holds under `k`, else `(f)` stored under `k` and
   returned. `f` runs outside the atom's update, so two threads may both
   compute a missing value; both get a correct one when `f` is a pure
   function of `k`."
  [c k f]
  (if-let [[v] (lookup c k)]
    v
    (put! c k (f))))

(defn size
  "How many keys cache `c` holds."
  [{:keys [state]}]
  (count (:entries @state)))
