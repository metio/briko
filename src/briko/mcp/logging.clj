;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.logging
  "The logging feature of a briko.mcp server: `notifications/message`
   about the request a handler runs for, at or above the level the
   client asked for, as revisions 2025-11-25 and 2026-07-28 define it
   (server/utilities/logging). Revision 2026-07-28 deprecates logging,
   and both eras still define it.

   The level comes from the era:

   - modern: the request's `_meta` names it under
     `io.modelcontextprotocol/logLevel`. A request without it gets no log
     message, as the specification requires; one naming no level answers
     -32602. `logging/setLevel` is gone in this era and answers -32601.
   - legacy: `logging/setLevel` sets it for the client's session, kept in
     the briko.mcp.session registry given as :sessions. A session that
     never set a level gets no log message. Without a registry,
     setLevel answers -32603, the code the specification names for a
     configuration error.

   `log!` sends a message through the request's transport, at most as
   often as the :limiter allows: a token bucket the application creates
   with `limiter` and may share between servers. A message over the rate
   is dropped, as the specification asks servers to rate limit.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.clock :as clock]
            [briko.mcp :as mcp]
            [briko.mcp.session :as session]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def levels
  "The levels, least severe first, as RFC 5424 orders them."
  ["debug" "info" "notice" "warning" "error" "critical" "alert" "emergency"])

(def ^:private rank
  "Each level's severity, 0 for the least severe."
  (zipmap levels (range)))

(def meta-log-level
  "The `_meta` key a modern request names its log level under."
  "io.modelcontextprotocol/logLevel")

(defrecord Limiter [state per-second burst clock])

(defn limiter
  "A token bucket allowing `:per-second` messages on average and
   `:burst` at once (10 and 20 unless given), refilled on the monotonic
   reading of `:clock`, a briko.clock `Clock` (`briko.clock/system`
   unless given). Other options and
   bounds that are no positive ints are refused with ::invalid-arguments."
  ([] (limiter nil))
  ([opts]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:per-second :burst :clock} (keys opts))))
     (throw (ex-info "a limiter takes :per-second, :burst and :clock" {:type ::invalid-arguments})))
   (let [{:keys [per-second burst clock]} (merge {:per-second 10 :burst 20 :clock clock/system} opts)]
     (when-not (and (int? per-second) (pos? (long per-second)) (int? burst) (pos? (long burst)))
       (throw (ex-info ":per-second and :burst must be positive ints" {:type ::invalid-arguments})))
     (when-not (clock/clock? clock) (throw (ex-info ":clock must be a briko.clock/Clock" {:type ::invalid-arguments})))
     (->Limiter (atom {:tokens (double burst) :at (clock/mono-ns clock)}) per-second burst clock))))

(defn take!
  "Whether limiter `l` lets one more message through now, taking a
   token from its bucket when it does."
  [^Limiter l]
  (let [now (clock/mono-ns (:clock l))
        allowed (volatile! false)]
    (swap! (:state l)
           (fn [{:keys [tokens at]}]
             (let [refilled (min (double (:burst l))
                                 (+ (double tokens) (/ (* (double (unchecked-subtract now (long at))) (double (:per-second l))) 1e9)))]
               (vreset! allowed (<= 1.0 refilled))
               {:tokens (if (<= 1.0 refilled) (dec refilled) refilled) :at now})))
    @allowed))

(defn log!
  "Sends `notifications/message` with `level` (one of `levels`) and
   `data` (any JSON value) about the request a handler runs for, with
   :logger from `opts` when given, when the request's level lets it
   through and the limiter allows. Returns whether it was sent. A level
   outside `levels` is refused with ::invalid-arguments."
  ([request level data] (log! request level data nil))
  ([request level data {:keys [logger]}]
   (when-not (contains? rank level)
     (throw (ex-info (str "no log level " (pr-str level)) {:type ::invalid-arguments})))
   (let [floor (::level request)
         lim (::limiter request)]
     (boolean (and floor
                   (<= (long (rank floor)) (long (rank level)))
                   (or (nil? lim) (take! lim))
                   (mcp/notify! request "notifications/message"
                                (cond-> {:level level :data data} (string? logger) (assoc :logger logger))))))))

(defn feature
  "The logging feature: the `logging` capability, `logging/setLevel`,
   and the :context that gives each request its level (see the namespace
   doc). `opts`: :sessions, a briko.mcp.session registry for the legacy
   levels; :limiter, from `limiter`. Other options and values of another
   kind are refused with ::invalid-arguments."
  ([] (feature nil))
  ([{:keys [sessions] lim :limiter :as opts}]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:sessions :limiter} (keys opts))))
     (throw (ex-info "logging takes :sessions and :limiter" {:type ::invalid-arguments})))
   (when-not (or (nil? lim) (instance? Limiter lim))
     (throw (ex-info ":limiter must come from briko.mcp.logging/limiter" {:type ::invalid-arguments})))
   (when-not (or (nil? sessions) (session/registry? sessions))
     (throw (ex-info ":sessions must come from briko.mcp.session/registry" {:type ::invalid-arguments})))
   {:capabilities {:logging {}}
    :context (fn [request _]
               (let [level (if (= :modern (:era request))
                             (let [v (get (:meta request) meta-log-level ::absent)]
                               (cond
                                 (= ::absent v) nil
                                 (contains? rank v) v
                                 :else (mcp/rpc-error! mcp/invalid-params (str "invalid log level: " (pr-str v))
                                                       {:status 400})))
                             (when (and sessions (some? (:session request)))
                               (:log-level (session/state sessions (:session request)))))]
                 (cond-> request
                   level (assoc ::level level)
                   lim (assoc ::limiter lim))))
    :handlers
    {"logging/setLevel"
     (fn [params request]
       (let [level (get params "level")]
         (cond
           (= :modern (:era request))
           (mcp/rpc-error! mcp/method-not-found "method not found: logging/setLevel" {:status 404})

           (not (contains? rank level))
           (mcp/rpc-error! mcp/invalid-params (str "invalid log level: " (pr-str level)))

           (or (nil? sessions) (nil? (:session request))
               (nil? (session/update! sessions (:session request) assoc :log-level level)))
           (mcp/rpc-error! mcp/internal-error "logging/setLevel needs a session to keep the level in")

           :else {})))}}))
