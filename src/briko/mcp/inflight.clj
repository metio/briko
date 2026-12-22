;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.inflight
  "The requests a briko.mcp server is running, so a client can cancel
   one and none runs without bound.

   A registry is a value the application creates with `registry` and
   hands to its transports and to `feature`. It holds at most
   :max-requests running requests, each under a key `[scope id]` with
   the briko.mcp.cancel token that stops it: id is the request's JSON-RPC
   id, and scope what a client's ids are unique within. A transport
   scopes a request by the legacy session it arrived on, by nil when the
   connection itself is the client (stdio), and by a `private-scope` of
   its own when nothing names the client, as for a request over HTTP
   without a session: two clients that both send id 1 then never share a
   key, and no notification can name, and so cancel, such a request. `start!` runs a request on a thread of its own under a
   token with the registry's deadline and answers the outcome once the
   request ends: its value, :cancelled when it was cancelled, or
   :deadline when the deadline passed first. A request whose deadline
   passes is abandoned: its token is cancelled, its slot is freed, and
   whatever it returns later is dropped, so no answer is written for it
   twice.

   `feature` handles `notifications/cancelled`, as revisions 2025-11-25
   and 2026-07-28 define it (basic/utilities/cancellation,
   basic/patterns/cancellation): it cancels the request the notification
   names on the session it arrived on, and ignores one it does not know,
   as the specification asks. A request under a `private-scope` is never
   cancelled this way: its transport cancels a modern request when its
   client goes, and a legacy one ends only by completion, its deadline or
   `cancel-all!`.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.clock :as clock]
            [briko.mcp.cancel :as cancel]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def defaults
  "The bounds of a registry where the caller gives none: 64 running
   requests, each for at most five minutes, except the methods in
   :no-deadline, which hold a stream open until it is cancelled."
  {:max-requests 64 :deadline-ms 300000 :no-deadline #{"subscriptions/listen"}})

(defrecord Registry [running max-requests deadline-ms clock no-deadline])

(defn registry
  "A registry without running requests. `opts` overrides `defaults` and
   may name a :clock, the briko.clock `Clock` the tokens' deadlines are
   measured on (see briko.mcp.cancel/token). Other
   options, bounds that are no positive ints and a :no-deadline that is
   no set of strings are refused with ::invalid-arguments."
  ([] (registry nil))
  ([opts]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:max-requests :deadline-ms :clock :no-deadline} (keys opts))))
     (throw (ex-info "a registry takes :max-requests, :deadline-ms, :no-deadline and :clock" {:type ::invalid-arguments})))
   (let [{:keys [max-requests deadline-ms clock no-deadline]} (merge defaults opts)]
     (when-not (and (int? max-requests) (pos? (long max-requests)) (int? deadline-ms) (pos? (long deadline-ms)))
       (throw (ex-info ":max-requests and :deadline-ms must be positive ints" {:type ::invalid-arguments})))
     (when-not (and (set? no-deadline) (every? string? no-deadline))
       (throw (ex-info ":no-deadline must be a set of method names" {:type ::invalid-arguments})))
     (when-not (or (nil? clock) (clock/clock? clock))
       (throw (ex-info ":clock must be a briko.clock/Clock" {:type ::invalid-arguments})))
     (->Registry (atom {}) max-requests deadline-ms clock no-deadline))))

(defn private-scope
  "A scope equal to no other, for the key of a request that nothing
   else may name (see the namespace docstring)."
  []
  (Object.))

(defn registry?
  "Whether `x` is a registry from `registry`."
  [x]
  (instance? Registry x))

(defn- check-registry!
  "Refuses `reg` when it did not come from `registry`."
  [reg]
  (when-not (registry? reg)
    (throw (ex-info "expected a registry from briko.mcp.inflight/registry" {:type ::invalid-arguments}))))

(defn running
  "The keys of the requests `reg` holds now. A request leaves this set
   before its :on-outcome runs (see `start!`)."
  [reg]
  (check-registry! reg)
  (set (keys @(:running reg))))

(defn cancel!
  "Cancels the request under `key` for `why`, when `reg` holds it.
   Returns whether it did."
  [reg key why]
  (check-registry! reg)
  (if-let [t (get @(:running reg) key)]
    (cancel/cancel! t why)
    false))

(defn cancel-all!
  "Cancels every request `reg` holds for `why`, as a transport that
   closes does."
  [reg why]
  (check-registry! reg)
  (run! #(cancel/cancel! % why) (vals @(:running reg))))

(defn- spawn!
  "Runs `f` on a new daemon thread with the dynamic bindings of the
   calling thread, as `future` does, delivering its value, or the
   Throwable it threw, to the returned promise."
  [f]
  (let [p (promise)
        f (bound-fn* f)]
    (doto (Thread. ^Runnable (fn []
                               (deliver p (try (f)
                                               ;; Delivered to the waiting transport, which
                                               ;; answers it as briko.mcp answers any failure.
                                               #_{:splint/disable [lint/catch-throwable]}
                                               (catch Throwable e e))))
                   "briko-mcp-request")
      (.setDaemon true)
      (.start))
    p))

(defn start!
  "Runs `(f token)` for the request under `key` on a thread of its own,
   where token is a briko.mcp.cancel token with the registry's deadline
   and the :parent of `opts` (a token) as its parent; a request whose
   :method in `opts` is one of the registry's :no-deadline runs without
   a deadline. Returns :busy when
   the registry holds its :max-requests already, :duplicate when a
   request runs under `key`, and otherwise a promise of the outcome,
   which is also handed to the :on-outcome function of `opts`, when
   given, before the promise is delivered:
   `{:outcome :done :value v}`, `{:outcome :failed :error e}` for a
   Throwable f threw, `{:outcome :cancelled :reason r}` when the token
   was cancelled by `cancel!` or its parent, or `{:outcome :deadline}`
   when the deadline passed before f returned a value. A request
   cancelled before its deadline is abandoned at the deadline when f has
   not returned by then, with the :cancelled outcome. f and :on-outcome
   run on threads of their own with the dynamic bindings of the thread
   that called `start!`. The key is freed before
   :on-outcome is called, so a client that reuses the id once it read
   the answer is admitted, and `running` no longer lists the request
   while :on-outcome runs. A caller that must know the answer is
   written, such as a transport about to close, waits on the promise:
   it is delivered after :on-outcome returns or throws."
  [reg key f {:keys [parent on-outcome method] :as opts}]
  (check-registry! reg)
  (when-not (fn? f) (throw (ex-info "start! runs a function" {:type ::invalid-arguments})))
  (when-not (or (nil? opts) (and (map? opts) (every? #{:parent :on-outcome :method} (keys opts))))
    (throw (ex-info "start! takes :parent, :on-outcome and :method" {:type ::invalid-arguments})))
  (when-not (or (nil? on-outcome) (fn? on-outcome))
    (throw (ex-info ":on-outcome must be a function" {:type ::invalid-arguments})))
  (let [{:keys [running max-requests deadline-ms clock no-deadline]} reg
        t (cancel/token (cond-> {}
                          (not (contains? no-deadline method)) (assoc :deadline-ms deadline-ms)
                          parent (assoc :parent parent)
                          clock (assoc :clock clock)))
        admitted (volatile! nil)]
    (swap! running (fn [m]
                     (cond
                       (contains? m key) (do (vreset! admitted :duplicate) m)
                       (<= (long max-requests) (count m)) (do (vreset! admitted :busy) m)
                       :else (do (vreset! admitted :ok) (assoc m key t)))))
    (if-not (= :ok @admitted)
      @admitted
      ;; f returning after its deadline, such as a handler that noticed
      ;; the deadline before this watcher woke, is a deadline outcome.
      ;; The watcher abandons f once the deadline passed whatever reason
      ;; the token keeps: a token cancelled first never reads :deadline,
      ;; and a handler that ignores its cancellation would otherwise hold
      ;; its slot for good. The wait is at least 1 ms, since remaining-ms
      ;; is 0 from the deadline on.
      (let [result (spawn! #(let [v (f t)] (if (= :deadline (cancel/reason t)) ::deadline v)))
            outcome (promise)]
        (spawn! (fn []
                  (let [v (loop []
                            (let [ms (cancel/remaining-ms t)
                                  v (deref result (max 1 (min 50 (long (or ms 50)))) ::waiting)]
                              (cond
                                (not= ::waiting v) v
                                (or (= :deadline (cancel/reason t)) (some-> (cancel/remaining-ms t) zero?)) ::deadline
                                :else (recur))))]
                    (swap! running #(if (identical? t (get % key)) (dissoc % key) %))
                    (let [o (cond
                              (and (cancel/cancelled? t) (not= :deadline (cancel/reason t)))
                              {:outcome :cancelled :reason (cancel/reason t)}
                              (= ::deadline v) (do (cancel/cancel! t :deadline) {:outcome :deadline})
                              (instance? Throwable v) {:outcome :failed :error v}
                              :else {:outcome :done :value v})]
                      (try (when on-outcome (on-outcome o))
                           (finally (deliver outcome o)))))))
        outcome))))

(defn feature
  "The feature that cancels a request of `reg` when its client sends
   `notifications/cancelled` naming it: the request under the key of the
   notification's session (:session of the request map, nil on a
   transport without sessions) and its requestId, for the reason it
   names. A notification naming no running request is ignored."
  [reg]
  (check-registry! reg)
  {:notifications
   {"notifications/cancelled"
    (fn [params request]
      (let [id (get params "requestId")
            why (get params "reason")]
        (when (or (string? id) (integer? id))
          (cancel! reg [(:session request) id] (if (string? why) why :cancelled)))))}})
