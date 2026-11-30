;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.concurrent
  "Runs a function over items, or a collection of thunks, on a bounded
   number of threads, and returns the results in input order.

   At most :parallelism items run at once (`default-parallelism` unless
   the caller names a bound). The call starts that many worker threads,
   never one per item, and each worker takes the next item until none is
   left, so a thousand items with a bound of four occupy four threads. A
   bound of one, or a single item, runs in the calling thread. Workers
   carry the caller's dynamic bindings.

   The first failure in input order is rethrown as the function threw it,
   with no ExecutionException around it, after every item already started
   has finished. Once an item fails, no further item starts, so the items
   that ran are the ones a sequential run would have reached, plus those
   already in flight. A caller that wants every item's outcome instead
   catches inside the function and returns the failure as a value, in
   whatever shape it reports.

   A caller interrupted while it waits starts no further item, interrupts
   the workers and throws InterruptedException without waiting for them;
   a worker finishes the item it is running, or abandons it when the item
   honours the interrupt, and then ends.

   `within` runs one thunk on a thread of its own under a timeout and,
   when the timeout passes first, interrupts that thread instead of
   abandoning it, so work given up on does not keep issuing commands
   after its caller moved on.

   Every refusal is an ex-info whose data carries a :type from
   `refusal-types`."
  (:import (java.util.concurrent.atomic AtomicLong)))

(set! *warn-on-reflection* true)

(def default-parallelism
  "The bound a call uses without :parallelism: two more than the
   processors available, the bound clojure.core/pmap uses."
  (+ 2 (.availableProcessors (Runtime/getRuntime))))

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-input})

(defn- refuse!
  "Throws an ex-info with message, whose data is data with :type set to
   type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- parallelism
  "The bound opts names, or `default-parallelism`. Refuses opts that are
   not a map, an unknown key and a bound that is not a positive integer."
  ^long [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove #{:parallelism} (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [p (get opts :parallelism default-parallelism)]
    (when-not (and (int? p) (pos? (long p)))
      (refuse! ::invalid-options ":parallelism must be a positive integer" {:option :parallelism}))
    (long p)))

(defn- interrupted!
  "Throws InterruptedException, clearing the calling thread's interrupt
   flag as a blocking call that throws it does."
  []
  (Thread/interrupted)
  (throw (InterruptedException. "interrupted while running items")))

(defn- run-here
  "(f x) for every x of xs in the calling thread, as a vector. A throw
   ends the run and propagates unchanged; an interrupt seen between two
   items ends it with InterruptedException."
  [f xs]
  (persistent!
   (reduce (fn [acc x]
             (when (.isInterrupted (Thread/currentThread))
               (interrupted!))
             (conj! acc (f x)))
           (transient [])
           xs)))

(defn- work!
  "The loop of one worker: takes the next index from cursor and stores
   (f x) in values, or the throwable in thrown, until the items run out
   or stop is set. A failure sets stop, so no worker starts another item."
  [f ^objects xs ^objects values ^objects thrown ^AtomicLong cursor stop]
  (loop []
    (when-not @stop
      (let [i (.getAndIncrement cursor)]
        (when (< i (alength xs))
          (try
            (aset values i (f (aget xs i)))
            ;; Errors too: the caller rethrows whatever an item threw.
            #_{:splint/disable [lint/catch-throwable]}
            (catch Throwable t
              (aset thrown i t)
              (vreset! stop true)))
          (recur))))))

(defn- run-threads
  "(f x) for every x of xs on p worker threads, as a vector in the order
   of xs. Rethrows the first failure in that order once every worker has
   ended. An interrupt of the calling thread while it waits sets stop,
   interrupts the workers and throws InterruptedException at once."
  [f ^objects xs ^long p]
  (when (.isInterrupted (Thread/currentThread))
    (interrupted!))
  (let [n (alength xs)
        values (object-array n)
        thrown (object-array n)
        cursor (AtomicLong.)
        stop (volatile! false)
        worker (bound-fn [] (work! f xs values thrown cursor stop))
        threads (mapv (fn [k]
                        (doto (Thread. ^Runnable worker (str "briko-concurrent-" k))
                          (.setDaemon true)))
                      (range p))]
    (run! (fn [^Thread t] (.start t)) threads)
    (try
      (run! (fn [^Thread t] (.join t)) threads)
      (catch InterruptedException e
        (vreset! stop true)
        (run! (fn [^Thread t] (.interrupt t)) threads)
        (throw e)))
    (when-let [t (some #(aget thrown %) (range n))]
      (throw t))
    (vec values)))

(defn map-all
  "(f x) for every x of coll, run on at most :parallelism threads at once
   (see the namespace docstring), as a vector in coll's order.

   Rethrows the first failure in coll's order unwrapped once every item
   in flight has finished; no item starts after a failure. An interrupted
   caller throws InterruptedException and leaves no worker taking further
   items. Refuses with ::invalid-input when f is not a function or coll
   is not seqable, and with ::invalid-options for options other than a
   positive integer :parallelism."
  ([f coll] (map-all f coll nil))
  ([f coll opts]
   (let [p (parallelism opts)]
     (when-not (ifn? f)
       (refuse! ::invalid-input "f must be a function" {}))
     (when-not (seqable? coll)
       (refuse! ::invalid-input "the items must be a seqable collection" {}))
     (let [xs (object-array (vec coll))]
       (if (or (= 1 p) (< (alength xs) 2))
         (run-here f xs)
         (run-threads f xs (min p (alength xs))))))))

(defn all
  "The value of every thunk in thunks, run as with `map-all`, as a vector
   in the order given."
  ([thunks] (all thunks nil))
  ([thunks opts]
   (map-all (fn [thunk] (thunk)) thunks opts)))

(defn values
  "The map m with every value, a thunk, replaced by what it returns, the
   thunks run as with `map-all`."
  ([m] (values m nil))
  ([m opts]
   (when-not (map? m)
     (refuse! ::invalid-input "the thunks must be given as a map" {}))
   (zipmap (keys m) (all (vals m) opts))))

;; One thunk under a timeout

(def within-defaults
  "The options of `within` and their defaults.

   - :on-timeout, what `within` returns when the timeout passes first:
     ::timed-out.
   - :grace-ms, how long `within` waits for the interrupted thread to
     end after the timeout, an int from 0 to 60000: 100."
  {:on-timeout ::timed-out :grace-ms 100})

(defn- within-options
  "opts merged over `within-defaults`, refused when unknown or invalid."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys within-defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [grace-ms] :as o} (merge within-defaults opts)]
    (when-not (and (int? grace-ms) (<= 0 (long grace-ms) 60000))
      (refuse! ::invalid-options ":grace-ms must be an int from 0 to 60000" {:option :grace-ms}))
    o))

(defn within
  "(f) run on a daemon thread of its own that carries the caller's
   dynamic bindings, waited for at most timeout-ms milliseconds, a
   positive int of at most Integer/MAX_VALUE.

   Returns f's value when it returns in time, and rethrows what it threw,
   unwrapped. When the timeout passes first, the thread is interrupted,
   `within` waits up to :grace-ms for it to end and returns :on-timeout
   (see `within-defaults`), also when f finished during the grace: the
   caller asked for an answer by the timeout. A caller interrupted while
   it waits interrupts the thread too and throws InterruptedException.

   Java cannot stop a thread that ignores its interrupt. f must therefore
   let an interrupt end it, as blocking JDK calls and briko.process do; a
   thread that ignores it runs on as a daemon, which never keeps the JVM
   alive. Refuses with ::invalid-input when f is not a function or the
   timeout is out of range, and with ::invalid-options for options
   outside `within-defaults`."
  ([f timeout-ms] (within f timeout-ms nil))
  ([f timeout-ms opts]
   (let [{:keys [on-timeout grace-ms]} (within-options opts)]
     (when-not (ifn? f)
       (refuse! ::invalid-input "f must be a function" {}))
     (when-not (and (int? timeout-ms) (<= 1 (long timeout-ms) Integer/MAX_VALUE))
       (refuse! ::invalid-input "the timeout must be a positive int of at most Integer/MAX_VALUE milliseconds" {}))
     (when (.isInterrupted (Thread/currentThread))
       (interrupted!))
     (let [outcome (promise)
           worker (bound-fn []
                    (deliver outcome
                             (try {:value (f)}
                                  ;; Errors too: the caller rethrows whatever f threw.
                                  #_{:splint/disable [lint/catch-throwable]}
                                  (catch Throwable t {:thrown t}))))
           thread (doto (Thread. ^Runnable worker "briko-within")
                    (.setDaemon true)
                    (.start))
           result (try
                    (deref outcome timeout-ms ::waiting)
                    (catch InterruptedException e
                      (.interrupt thread)
                      (throw e)))]
       (if (= ::waiting result)
         (do (.interrupt thread)
             (when (pos? (long grace-ms))
               (.join thread (long grace-ms)))
             on-timeout)
         (if-let [t (:thrown result)]
           (throw ^Throwable t)
           (:value result)))))))
