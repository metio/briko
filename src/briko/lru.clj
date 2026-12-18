;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.lru
  "A bounded map that forgets the least recently used key first, safe to
   share between threads, so a cache keyed by what clients send never
   grows with it. Entries may also expire by age, and `through` loads a
   missing key once however many threads ask for it at the same moment.

   The state is one persistent value in an atom: each key with its value,
   the tick of its last use and the moment it expires, the keys ordered
   by tick and the expiring keys ordered by that moment. A lookup or a
   store costs a logarithmic update, and needs no class babashka lacks
   (it has no java.util.LinkedHashMap).

   Time comes from the monotonic reading of the cache's :clock, a
   `briko.clock/Clock`, so a step of the wall clock neither expires nor
   revives an entry, and tests advance a `briko.clock.fake` clock instead
   of sleeping.

   The cache drops an entry on its own in two cases: it expired, or a
   store went beyond the bound. Expired entries go first, so a full cache
   forgets a stale entry before a live one. Every drop of either kind is
   reported once to the cache's :on-evict, after the update that made it.
   A caller removing or replacing an entry is no eviction.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.clock :as clock]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::recursive-load})

(defn- invalid!
  "Throws ::invalid-arguments with `message`."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(defn- positive-int?
  "Whether `x` is an int above zero."
  [x]
  (and (int? x) (pos? (long x))))

(defn- lifetime?
  "Whether `x` is a lifetime an entry can have: an int of milliseconds
   from 1 to `briko.clock/max-timeout-ms`, about 146 years. A longer one
   would overflow the moment of expiry, a long of milliseconds on the
   monotonic clock."
  [x]
  (and (int? x) (<= 1 (long x) (long clock/max-timeout-ms))))

(defn cache
  "An empty cache holding at most `bound` keys, a positive int. `opts`:

   - :ttl-ms, an int of milliseconds from 1 to
     `briko.clock/max-timeout-ms` (about 146 years): how long an entry
     lives after it was stored, unless the store names its own lifetime;
     without it entries live until evicted;
   - :ttl-from, :write (the default) or :access: with :access a lookup,
     a `through` hit and an `update!` restart the lifetime of an entry
     that has one, so it expires after it went unused that long;
   - :clock, the `briko.clock/Clock` whose monotonic reading ages
     entries, or nil for `briko.clock/system`;
   - :on-evict, a function of the key, the value and the cause
     (:expired or :capacity), called once for every entry the cache
     drops, on the thread whose call dropped it, after the cache was
     updated. An exception from it reaches that caller once every
     eviction of the call was reported.

   A bound that is no positive int, another option or an option of the
   wrong type is refused with ::invalid-arguments."
  ([bound] (cache bound nil))
  ([bound opts]
   (when-not (positive-int? bound)
     (invalid! "the bound of a cache must be a positive int"))
   (when-not (or (nil? opts) (and (map? opts) (every? #{:ttl-ms :ttl-from :clock :on-evict} (keys opts))))
     (invalid! "a cache takes :ttl-ms, :ttl-from, :clock and :on-evict"))
   (let [{:keys [ttl-ms ttl-from clock on-evict] :or {ttl-from :write}} opts]
     (when-not (or (nil? ttl-ms) (lifetime? ttl-ms))
       (invalid! (str ":ttl-ms must be an int from 1 to " clock/max-timeout-ms)))
     (when-not (#{:write :access} ttl-from)
       (invalid! ":ttl-from must be :write or :access"))
     (when-not (or (nil? clock) (clock/clock? clock))
       (invalid! ":clock must be a briko.clock/Clock"))
     (when-not (or (nil? on-evict) (ifn? on-evict))
       (invalid! ":on-evict must be a function"))
     {:bound (long bound)
      :ttl-ms ttl-ms
      :sliding? (= :access ttl-from)
      :clock (clock/of clock)
      :on-evict on-evict
      :state (atom {:tick 0 :entries {} :order (sorted-map) :expiry (sorted-map)})
      :loading (atom {})})))

(defn- now
  "The monotonic reading of the clock of cache `c`, in milliseconds."
  ^long [{:keys [clock]}]
  ;; Floored, so the reading never steps back where it crosses zero.
  ;; Math/floorDiv is avoided: babashka picks its int overload.
  (let [ns (clock/mono-ns clock)
        q (quot ns 1000000)]
    (if (and (neg? ns) (not (zero? (rem ns 1000000)))) (dec q) q)))

;; An entry is [value tick expires-at lifetime], the last two nil when
;; it never expires. :order maps each tick to its key and :expiry each
;; [expires-at tick] to its key, so both the least recently used and the
;; first expiring key are the first of a sorted map.

(defn- without
  "The state without key `k`."
  [{:keys [entries] :as state} k]
  (if-let [[_ t exp] (get entries k)]
    (cond-> (assoc state :entries (dissoc entries k) :order (dissoc (:order state) t))
      exp (update :expiry dissoc [exp t]))
    state))

(defn- store
  "The state with `v` stored under `k` as the most recently used key,
   expiring at `exp` after a lifetime of `life` (both nil: never)."
  [state k v exp life]
  (let [{:keys [tick] :as state} (without state k)
        t (inc (long tick))]
    (cond-> (assoc state
                   :tick t
                   :entries (assoc (:entries state) k [v t exp life])
                   :order (assoc (:order state) t k))
      exp (update :expiry assoc [exp t] k))))

(defn- purge
  "The state without the entries expired at `at`, each added to the
   volatile `dropped` as [k v :expired]."
  [state ^long at dropped]
  (loop [state state]
    (let [[[exp] k] (first (:expiry state))]
      (if (and exp (<= (long exp) at))
        (do (vswap! dropped conj [k (first (get (:entries state) k)) :expired])
            (recur (without state k)))
        state))))

(defn- trim
  "The state without its least recently used keys beyond `bound`, each
   added to the volatile `dropped` as [k v :capacity]."
  [state ^long bound dropped]
  (loop [state state]
    (if (> (count (:entries state)) bound)
      (let [[_ k] (first (:order state))]
        (vswap! dropped conj [k (first (get (:entries state) k)) :capacity])
        (recur (without state k)))
      state)))

(defn- report!
  "Calls the :on-evict of cache `c` for every [k v cause] in `dropped`,
   then rethrows the first exception one of the calls threw."
  [{:keys [on-evict]} dropped]
  (when (and on-evict (seq dropped))
    (when-let [failure (reduce (fn [failure [k v cause]]
                                 (try (on-evict k v cause) failure
                                      #_{:splint/disable [lint/catch-throwable]}
                                      (catch Throwable t (or failure t))))
                               nil dropped)]
      (throw failure))))

(defn- change!
  "Applies `f` to the state of cache `c` once what expired at `at` is
   purged, reports what was dropped, and returns what `f` put in the
   volatile it receives as its third argument."
  [c ^long at f]
  (let [dropped (volatile! [])
        out (volatile! nil)]
    (swap! (:state c) (fn [s]
                        (vreset! dropped [])
                        (vreset! out nil)
                        (f (purge s at dropped) dropped out)))
    (report! c @dropped)
    @out))

(defn- lifetime
  "The lifetime of an entry stored with `own` (nil: the cache's), nil for
   one that never expires."
  [{:keys [ttl-ms]} own]
  (or own ttl-ms))

(defn- touched
  "The state with the entry [v t exp life] of key `k` made the most
   recently used, its lifetime restarted at `at` when the cache slides.
   A restart never moves the expiry earlier: a thread that read the
   clock before another thread's use may commit after it."
  [{:keys [sliding?]} state k [v _ exp life] at]
  (store state k v (if (and sliding? life) (max (long exp) (+ (long at) (long life))) exp) life))

(defn lookup
  "[value] when cache `c` holds `k` and it has not expired, else nil, so
   a cached nil is told apart from a missing key. A hit makes `k` the
   most recently used."
  [c k]
  (let [at (now c)]
    (change! c at (fn [s _ out]
                    (if-let [e (get (:entries s) k)]
                      (do (vreset! out [(first e)]) (touched c s k e at))
                      s)))))

(defn- check-ttl!
  "Refuses a per-entry lifetime that is neither nil nor `lifetime?`."
  [ttl]
  (when-not (or (nil? ttl) (lifetime? ttl))
    (invalid! (str ":ttl-ms of an entry must be an int from 1 to " clock/max-timeout-ms))))

(defn- put-entry!
  "Stores `v` under `k` in cache `c` with lifetime `ttl` (nil: the
   cache's); when `new?`, only if `k` is not held. Returns whether it
   stored."
  [{:keys [bound] :as c} k v ttl new?]
  (check-ttl! ttl)
  (let [at (now c)
        life (lifetime c ttl)
        exp (when life (+ at (long life)))]
    (change! c at (fn [s dropped out]
                    (if (and new? (contains? (:entries s) k))
                      (do (vreset! out false) s)
                      (do (vreset! out true) (trim (store s k v exp life) bound dropped)))))))

(defn put!
  "Stores `v` under `k` in cache `c`, forgetting expired keys and then
   the least recently used keys beyond its bound. `opts`: :ttl-ms, the
   lifetime of this entry instead of the cache's, an int of milliseconds
   from 1 to `briko.clock/max-timeout-ms`.
   Returns `v`."
  ([c k v] (put! c k v nil))
  ([c k v opts]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:ttl-ms} (keys opts))))
     (invalid! "put! takes :ttl-ms"))
   (put-entry! c k v (:ttl-ms opts) false)
   v))

(defn put-new!
  "Stores `v` under `k` in cache `c` as `put!` does, unless the cache
   holds `k` and it has not expired. Returns whether it stored, so of
   two threads adding one key exactly one succeeds."
  [c k v]
  (put-entry! c k v nil true))

(defn update!
  "Applies `f` and `args` to the value cache `c` holds under `k`.
   Returns [the new value], or nil when the cache does not hold `k`; it
   then stores nothing. The update counts as a use and keeps the entry's
   expiry, restarted when the cache slides. `f` may run more than once
   when threads race, so it must be free of side effects."
  [c k f & args]
  (let [at (now c)]
    (change! c at (fn [s _ out]
                    (if-let [[v & more] (get (:entries s) k)]
                      (let [v' (apply f v args)]
                        (vreset! out [v'])
                        (touched c s k (into [v'] more) at))
                      s)))))

(defn remove!
  "Removes `k` from cache `c`. Returns [the value it held], or nil when
   it held none. A removal is no eviction: :on-evict is not called for
   it."
  [c k]
  (let [at (now c)]
    (change! c at (fn [s _ out]
                    (if-let [[v] (get (:entries s) k)]
                      (do (vreset! out [v]) (without s k))
                      s)))))

(defn snapshot
  "The keys and values cache `c` holds that have not expired, as a map.
   Taking it counts as no use of any key."
  [c]
  (let [at (now c)]
    (change! c at (fn [s _ out]
                    (vreset! out (into {} (map (fn [[k [v]]] [k v])) (:entries s)))
                    s))))

(defn size
  "How many keys cache `c` holds that have not expired."
  [c]
  (let [at (now c)]
    (change! c at (fn [s _ out] (vreset! out (count (:entries s))) s))))

(defn- outcome
  "The value of a [:value v] outcome, or the exception of an
   [:error t] outcome thrown."
  [[kind x]]
  (if (= :value kind) x (throw x)))

(defn- release!
  "Forgets the loader `mine` of `k` in cache `c`, unless another took
   its place."
  [c k mine]
  (swap! (:loading c) (fn [m] (if (identical? mine (get m k)) (dissoc m k) m))))

(defn- load!
  "Runs `f` as the one loader `mine` of `k` in cache `c`, stores its
   value when `keep?` holds for it, and delivers the outcome to the
   threads waiting. Returns the value or throws what `f`, `keep?` or
   `ttl` threw."
  [c k f keep? ttl mine]
  (let [result (try
                 (let [v (f)
                       own (if (fn? ttl) (ttl v) ttl)]
                   (check-ttl! own)
                   (when (keep? v) (put-entry! c k v own false))
                   [:value v])
                 #_{:splint/disable [lint/catch-throwable]}
                 (catch Throwable t [:error t]))]
    ;; Forgotten before the outcome is delivered: a caller arriving once
    ;; it is out loads again instead of receiving an exception or a value
    ;; that was not kept. The threads already waiting hold the promise.
    (release! c k mine)
    (deliver (:promise mine) result)
    (outcome result)))

(defn through
  "The value cache `c` holds under `k`, else `(f)`, stored under `k` and
   returned.

   Loading is single-flight: while `f` runs for `k`, every other thread
   asking `through` for `k` waits for it and receives its value, or the
   exception it threw, instead of running an `f` of its own. A thrown
   exception is never stored, so the next call loads again. A thread
   whose `f` asks `through` for the key it is loading itself is refused
   with ::recursive-load instead of waiting for itself forever.

   `opts`:
   - :keep?, a predicate over the value: only a value it holds for is
     stored, so a result that should be asked for again (a failed read)
     reaches the threads waiting for it and is then forgotten;
   - :ttl-ms, the lifetime of the stored entry: an int of milliseconds
     from 1 to `briko.clock/max-timeout-ms`, or a function of the value
     returning one or nil (nil: the cache's), so
     an incomplete answer can live shorter than a complete one."
  ([c k f] (through c k f nil))
  ([c k f opts]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:keep? :ttl-ms} (keys opts))))
     (invalid! "through takes :keep? and :ttl-ms"))
   (let [{:keys [keep? ttl-ms]} opts]
     (when-not (or (nil? keep?) (ifn? keep?))
       (invalid! ":keep? must be a function"))
     (when-not (fn? ttl-ms) (check-ttl! ttl-ms))
     (if-let [[v] (lookup c k)]
       v
       (let [me (Thread/currentThread)
             mine {:promise (promise) :thread me}
             current (get (swap! (:loading c) (fn [m] (if (contains? m k) m (assoc m k mine)))) k)]
         (cond
           (identical? mine current)
           ;; A loader that finished between the lookup above and the swap
           ;; stored its value already; take it instead of loading again.
           (if-let [[v] (lookup c k)]
             (do (release! c k mine)
                 (deliver (:promise mine) [:value v])
                 v)
             (load! c k f (or keep? (constantly true)) ttl-ms mine))

           (identical? me (:thread current))
           (throw (ex-info "through was asked for the key its own loader is loading"
                           {:type ::recursive-load}))

           :else (outcome @(:promise current))))))))
