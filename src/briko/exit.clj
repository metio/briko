;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.exit
  "Cleanups that run when the JVM exits, through one shutdown hook per
   registry.

   `register!` adds a function to a registry and returns a handle;
   `unregister!` takes it out again once the caller cleaned up on its
   own. When the JVM exits while a cleanup is still registered, the
   registry's single shutdown hook calls it: on `System/exit` from any
   thread, when the last non-daemon thread ends, and on SIGTERM, SIGINT
   or SIGHUP, none of which unwind the threads still running, so no
   `finally` of theirs runs. Nothing runs a cleanup when the process dies
   without running shutdown hooks: SIGKILL, `Runtime/halt`, a crash of
   the JVM or of the machine.

   Cleanups run one after another on the hook's thread, the latest
   registered first, as nested `finally` blocks would, each on its own so
   one that throws does not keep the others from running. The JVM waits
   for every shutdown hook, so a cleanup must be bounded: kill a program
   rather than wait for it, delete rather than copy.

   The registry the JVM's hook drains is the default. A caller passes
   another as :registry, typically one made by `registry` over
   `briko.exit.fake/hooks`, which records the hook instead of installing
   it and runs it on request.

   Once the JVM has begun running its shutdown hooks, no cleanup can be
   registered any more: `register!` refuses with ::exiting, and
   `call-with-cleanup` runs its body and its cleanup without one."
  (:refer-clojure :exclude [run!])
  (:require [briko.protocol :as protocol]))

(set! *warn-on-reflection* true)

(def refusal-types
  "The :type of every ex-info this namespace throws."
  #{::invalid-options ::invalid-input ::exiting})

(defn- refuse!
  "Throws an ex-info with message and data, its :type set to type, and
   cause if given."
  ([type message data]
   (throw (ex-info message (assoc data :type type))))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(def ^:private exiting-message
  "the JVM is shutting down; a cleanup registered now would not run")

(defprotocol Hooks
  "Where a registry installs the one thread that runs its cleanups on
   exit."
  (-install! [hooks thread]
    "Arranges for the unstarted Thread thread to run when the JVM exits."))

(defrecord RuntimeHooks []
  Hooks
  (-install! [_ thread]
    (.addShutdownHook (Runtime/getRuntime) ^Thread thread)))

(def runtime-hooks
  "Hooks that install a JVM shutdown hook."
  (->RuntimeHooks))

(defrecord Registry [hooks cleanups next-id hook])

(defn exiting?
  "Whether this JVM has begun running its shutdown hooks, so that none
   can be added or removed any more. It answers for the JVM, whatever
   registry is in use."
  []
  (try
    (.removeShutdownHook (Runtime/getRuntime) (Thread.))
    false
    (catch IllegalStateException _ true)))

(defn run!
  "Calls every cleanup still in registry, the latest registered first,
   each removed before it is called, and returns how many threw. What the
   shutdown hook runs; a caller may run it earlier, when it shuts down on
   its own."
  [registry]
  (let [[taken _] (swap-vals! (:cleanups registry) empty)]
    (reduce (fn [failures [_ {:keys [f]}]]
              #_{:splint/disable [lint/catch-throwable]}
              (try (f) failures
                   (catch Throwable _ (inc failures))))
            0
            (rseq taken))))

(defn registry
  "A registry whose hook goes to hooks (default `runtime-hooks`) on its
   first registration."
  ([] (registry nil))
  ([{:keys [hooks] :or {hooks runtime-hooks} :as opts}]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:hooks} (keys opts)))]
     (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (when-not (protocol/implements? Hooks hooks)
     (refuse! ::invalid-options ":hooks must implement briko.exit/Hooks" {:option :hooks}))
   (->Registry hooks (atom (sorted-map)) (atom 0) (atom nil))))

(defn- install-hook!
  "Installs the hook of registry r unless it is installed already. A
   failed install leaves none, so the next registration tries again."
  [r]
  (let [hook (:hook r)]
    (locking hook
      (when-not @hook
        (let [t (Thread. ^Runnable (fn [] (run! r)) "briko.exit")]
          (-install! (:hooks r) t)
          (reset! hook t))))))

(defonce ^:private jvm-registry
  ;; The registry of this JVM's shutdown hook, shared by every library
  ;; that cleans up on exit, so the JVM holds one hook for them all.
  (delay (registry)))

(defn default-registry
  "The registry the JVM's own shutdown hook drains."
  []
  @jvm-registry)

(defn- registry-of
  "The :registry of opts, checked, else the default."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove #{:registry :name} (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [r (or (:registry opts) (default-registry))]
    (when-not (instance? Registry r)
      (refuse! ::invalid-options ":registry must be made by briko.exit/registry" {:option :registry}))
    (when-not (or (nil? (:name opts)) (string? (:name opts)))
      (refuse! ::invalid-options ":name must be a string" {:option :name}))
    r))

(defn register!
  "Registers the function of no arguments f to run when the JVM exits,
   installing the registry's hook if this is its first registration, and
   returns a handle for `unregister!`. Options :registry (default
   `default-registry`) and :name, a string kept beside f for `registered`.
   Refuses with ::exiting once the JVM is shutting down, when a cleanup
   registered now would not run."
  ([f] (register! f nil))
  ([f opts]
   (when-not (fn? f)
     (refuse! ::invalid-input "the cleanup must be a function" {}))
   (let [r (registry-of opts)
         id (swap! (:next-id r) inc)]
     (try
       (install-hook! r)
       (catch IllegalStateException e
         (refuse! ::exiting exiting-message {} e)))
     (swap! (:cleanups r) assoc id {:f f :name (:name opts)})
     ;; A hook installed earlier may have begun draining the registry. The
     ;; JVM starts no hook while exiting? answers false, so a cleanup
     ;; added before that answer is seen by the hook. One added after it
     ;; is taken back, unless the hook has taken it already and runs it.
     (when (and (instance? RuntimeHooks (:hooks r)) (exiting?))
       (let [[before _] (swap-vals! (:cleanups r) dissoc id)]
         (when (contains? before id)
           (refuse! ::exiting exiting-message {}))))
     {:registry r :id id})))

(defn unregister!
  "Takes the cleanup of handle out of its registry and returns whether it
   was still there: false once the hook or `run!` has taken it."
  [handle]
  (when-not (and (map? handle) (instance? Registry (:registry handle)) (int? (:id handle)))
    (refuse! ::invalid-input "the handle must be one register! returned" {}))
  (let [{:keys [registry id]} handle
        [before _] (swap-vals! (:cleanups registry) dissoc id)]
    (contains? before id)))

(defn registered
  "The :name of every cleanup still in registry (default
   `default-registry`), the earliest registered first, nil for an
   unnamed one."
  ([] (registered (default-registry)))
  ([registry]
   (mapv :name (vals @(:cleanups registry)))))

(defn call-with-cleanup
  "Calls (f) with cleanup registered as `register!` would with opts, and
   calls (cleanup) once f returns or throws, or when the JVM exits while
   f runs, whichever comes first; never twice. Returns what f returns.
   A cleanup that throws after f returned is thrown; one that throws
   after f threw is added to f's exception as suppressed, so f's stays
   the one thrown. While the JVM is shutting down, f and cleanup run
   without a registration."
  ([cleanup f] (call-with-cleanup cleanup nil f))
  ([cleanup opts f]
   (when-not (fn? cleanup)
     (refuse! ::invalid-input "the cleanup must be a function" {}))
   (when-not (fn? f)
     (refuse! ::invalid-input "the body must be a function" {}))
   (let [once (let [done (atom false)]
                (fn [] (when (compare-and-set! done false true) (cleanup))))
         handle (try
                  (register! once opts)
                  (catch clojure.lang.ExceptionInfo e
                    (when-not (= ::exiting (:type (ex-data e))) (throw e))
                    nil))
         result (try
                  (f)
                  #_{:splint/disable [lint/catch-throwable]}
                  (catch Throwable e
                    (try (once)
                         (catch Throwable c (.addSuppressed e c))
                         (finally (some-> handle unregister!)))
                    (throw e)))]
     (try (once)
          (finally (some-> handle unregister!)))
     result)))
