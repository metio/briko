;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.subscriptions
  "The notifications a briko.mcp server sends without being asked in
   the same request: a resource changed, or a list of tools, prompts or
   resources did.

   The two eras deliver them differently:

   - modern (2026-07-28, basic/patterns/subscriptions): the client opens
     a stream with a `subscriptions/listen` request naming the
     notifications it wants. The server acknowledges with
     `notifications/subscriptions/acknowledged`, naming the subset it
     honours, before anything else on the stream, and every message on
     the stream carries the request's id in `_meta` as
     `io.modelcontextprotocol/subscriptionId`. The client ends it by
     closing the HTTP stream or, on stdio, with `notifications/cancelled`.
     A server ending it sends `notifications/cancelled` naming the listen
     request, as basic/patterns/cancellation requires, and then the
     graceful completion result the subscriptions page asks for.
   - legacy (2025-11-25, server/resources and basic/transports): a client
     subscribes to a resource with `resources/subscribe` and leaves with
     `resources/unsubscribe`, both kept in its briko.mcp.session. Its
     notifications arrive on the session's channel: stdout on stdio, the
     SSE stream of an HTTP GET. Every session with a channel receives the
     list changes, and the updates of the resources it subscribed to.

   A hub is the value the application creates with `hub` and hands to
   `feature`, to its transports, and to whatever learns that something
   changed: `resource-updated!` and `list-changed!` queue the
   notifications for every subscriber that asked for them, and `close!`
   ends every subscriber when the server shuts down. The hub announces
   only what it was built to send: :lists, the lists that can change, and
   :subscribe, whether resources can be watched.

   Everything is bounded: :max-subscribers streams and channels at once,
   :max-uris resources per stream or session, and :max-queue undelivered
   notifications per subscriber. A subscriber whose queue overflows is
   ended, so a client that reads too slowly reconnects and lists again
   instead of missing changes unnoticed.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.mcp :as mcp]
            [briko.mcp.session :as session])
  (:import (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def defaults
  "The bounds of a hub where the caller gives none."
  {:max-subscribers 64 :max-uris 64 :max-queue 256})

(def meta-subscription-id
  "The `_meta` key every message on a modern stream carries."
  "io.modelcontextprotocol/subscriptionId")

(def ^:private list-filters
  "Each list that can change: its filter field and its notification."
  {"tools" {:field "toolsListChanged" :method "notifications/tools/list_changed"}
   "prompts" {:field "promptsListChanged" :method "notifications/prompts/list_changed"}
   "resources" {:field "resourcesListChanged" :method "notifications/resources/list_changed"}})

(defrecord Hub [subscribers lists subscribe? sessions max-subscribers max-uris max-queue])

(defrecord Subscriber [^LinkedBlockingQueue queue state lists uris session listen-id])

(defn hub
  "A hub without subscribers. `opts`: :lists, a set of \"tools\",
   \"prompts\" and \"resources\", the lists whose changes it sends;
   :subscribe, whether resources can be watched; :sessions, the
   briko.mcp.session registry of the legacy sessions; and the bounds of
   `defaults`. Other options and values of another kind are refused with
   ::invalid-arguments."
  [opts]
  (when-not (and (map? opts) (every? #{:lists :subscribe :sessions :max-subscribers :max-uris :max-queue} (keys opts)))
    (throw (ex-info "a hub takes :lists, :subscribe, :sessions, :max-subscribers, :max-uris and :max-queue"
                    {:type ::invalid-arguments})))
  (let [{:keys [lists subscribe sessions max-subscribers max-uris max-queue]} (merge defaults opts)
        lists (or lists #{})]
    (when-not (and (set? lists) (every? list-filters lists))
      (throw (ex-info ":lists must be a set of \"tools\", \"prompts\" and \"resources\"" {:type ::invalid-arguments})))
    (when-not (or (nil? subscribe) (boolean? subscribe))
      (throw (ex-info ":subscribe must be a boolean" {:type ::invalid-arguments})))
    (when-not (or (nil? sessions) (session/registry? sessions))
      (throw (ex-info ":sessions must come from briko.mcp.session/registry" {:type ::invalid-arguments})))
    (when-not (every? #(and (int? %) (pos? (long %))) [max-subscribers max-uris max-queue])
      (throw (ex-info "the bounds must be positive ints" {:type ::invalid-arguments})))
    (->Hub (atom #{}) lists (boolean subscribe) sessions max-subscribers max-uris max-queue)))

(defn hub?
  "Whether `x` is a hub from `hub`."
  [x]
  (instance? Hub x))

(defn- check-hub!
  "Refuses `h` when it did not come from `hub`."
  [h]
  (when-not (hub? h)
    (throw (ex-info "expected a hub from briko.mcp.subscriptions/hub" {:type ::invalid-arguments}))))

(defn attach!
  "Adds a subscriber to hub `h` and returns it; :busy when the hub holds
   its :max-subscribers already, and :taken when the legacy session has a
   channel already. `opts`: :listen-id, the id of the modern
   `subscriptions/listen` request it serves, with :lists and :uris, the
   sets it asked for; or :session, the legacy session whose channel it is
   (nil for a connection without sessions), which receives every list
   change and the updates of the resources the session subscribed to."
  [h {:keys [listen-id lists uris session]}]
  (check-hub! h)
  (let [sub (->Subscriber (LinkedBlockingQueue. (int (:max-queue h))) (atom :open)
                          (set lists) (set uris) session listen-id)
        outcome (volatile! nil)]
    (swap! (:subscribers h)
           (fn [subs]
             (cond
               (and (nil? listen-id) (some? session)
                    (some #(and (nil? (:listen-id %)) (= session (:session %))) subs))
               (do (vreset! outcome :taken) subs)

               (<= (long (:max-subscribers h)) (count subs))
               (do (vreset! outcome :busy) subs)

               :else (do (vreset! outcome sub) (conj subs sub)))))
    @outcome))

(defn detach!
  "Removes subscriber `sub` from hub `h`."
  [h sub]
  (check-hub! h)
  (reset! (:state sub) :detached)
  (swap! (:subscribers h) disj sub)
  nil)

(defn subscribers
  "How many subscribers hub `h` holds now."
  [h]
  (check-hub! h)
  (count @(:subscribers h)))

(defn- offer!
  "Queues notification `msg` for `sub`, ending it when its queue is
   full."
  [sub msg]
  (when (= :open @(:state sub))
    (when-not (.offer ^LinkedBlockingQueue (:queue sub) msg)
      (compare-and-set! (:state sub) :open :overflow))))

(defn- notification
  "The notification `method` with `params` for `sub`, carrying its
   subscription id when it serves a modern stream."
  [sub method params]
  {:jsonrpc "2.0" :method method
   :params (cond-> params
             (some? (:listen-id sub)) (assoc :_meta {meta-subscription-id (:listen-id sub)}))})

(defn- session-uris
  "The resources legacy session `sid` subscribed to, in the hub's
   session registry."
  [h sid]
  (or (when-let [reg (:sessions h)] (:subscriptions (session/state reg sid))) #{}))

(defn resource-updated!
  "Queues `notifications/resources/updated` for `uri` for every
   subscriber watching it. Refused with ::invalid-arguments when the hub
   was not built with :subscribe, or `uri` is no string."
  [h uri]
  (check-hub! h)
  (when-not (:subscribe? h) (throw (ex-info "the hub was built without :subscribe" {:type ::invalid-arguments})))
  (when-not (string? uri) (throw (ex-info "a resource URI is a string" {:type ::invalid-arguments})))
  (doseq [sub @(:subscribers h)]
    (when (if (some? (:listen-id sub))
            (contains? (:uris sub) uri)
            (contains? (session-uris h (:session sub)) uri))
      (offer! sub (notification sub "notifications/resources/updated" {:uri uri}))))
  nil)

(defn list-changed!
  "Queues the list_changed notification of list `kind` (\"tools\",
   \"prompts\" or \"resources\") for every subscriber that asked for it.
   Refused with ::invalid-arguments for a list the hub was not built to
   announce."
  [h kind]
  (check-hub! h)
  (when-not (contains? (:lists h) kind)
    (throw (ex-info (str "the hub announces no changes of " (pr-str kind)) {:type ::invalid-arguments})))
  (let [{:keys [method]} (list-filters kind)]
    (doseq [sub @(:subscribers h)]
      (when (or (nil? (:listen-id sub)) (contains? (:lists sub) kind))
        (offer! sub (notification sub method {})))))
  nil)

(defn close!
  "Ends every subscriber of hub `h`, as a server shutting down does."
  [h]
  (check-hub! h)
  (doseq [sub @(:subscribers h)]
    (compare-and-set! (:state sub) :open :closed))
  nil)

(defn next!
  "The next notification for `sub`, waiting up to `ms` milliseconds:
   a message, nil when none arrived, :overflow once its queue overflowed,
   or :closed once the hub closed it. Queued notifications are handed
   out before :closed."
  [sub ms]
  (let [state @(:state sub)]
    (case state
      :overflow :overflow
      :detached :closed
      (or (.poll ^LinkedBlockingQueue (:queue sub) (long ms) TimeUnit/MILLISECONDS)
          (when (= :closed @(:state sub)) :closed)
          (when (= :overflow @(:state sub)) :overflow)))))

(defn- parse-filter
  "The lists and resources the filter `f` of a `subscriptions/listen`
   asks for, or a -32602 refusal for a filter that is malformed or names
   more than `max-uris` resources."
  [f max-uris]
  (when-not (or (nil? f) (map? f))
    (mcp/rpc-error! mcp/invalid-params "notifications must be an object" {:status 400}))
  (let [uris (get f "resourceSubscriptions")]
    (doseq [[kind {:keys [field]}] list-filters]
      (when-not (or (nil? (get f field)) (boolean? (get f field)))
        (mcp/rpc-error! mcp/invalid-params (str field " must be a boolean") {:status 400 :data {:kind kind}})))
    (when-not (or (nil? uris) (and (sequential? uris) (every? string? uris)))
      (mcp/rpc-error! mcp/invalid-params "resourceSubscriptions must be an array of strings" {:status 400}))
    (when (< (long max-uris) (count (distinct uris)))
      (mcp/rpc-error! mcp/invalid-params (str "at most " max-uris " resources per subscription") {:status 400}))
    {:lists (set (keep (fn [[kind {:keys [field]}]] (when (true? (get f field)) kind)) list-filters))
     :uris (set uris)}))

(defn- acknowledged
  "The filter a listen honours: what it asked for that hub `h` sends."
  [h {:keys [lists uris]}]
  (let [lists (filter (:lists h) lists)]
    (cond-> (into {} (map (fn [kind] [(get-in list-filters [kind :field]) true])) lists)
      (and (:subscribe? h) (seq uris)) (assoc "resourceSubscriptions" (vec (sort uris))))))

(defn- listen
  "Serves one modern `subscriptions/listen` request until it is
   cancelled or the hub ends it."
  [h params request]
  (let [id (:id request)
        f (parse-filter (get params "notifications") (:max-uris h))
        honoured {:lists (set (filter (:lists h) (:lists f)))
                  :uris (if (:subscribe? h) (:uris f) #{})}]
    (when-not (:streams? request)
      (mcp/rpc-error! mcp/internal-error "this transport cannot hold a subscription stream open"))
    (let [sub (attach! h (assoc honoured :listen-id id))
          _ (when (keyword? sub) (mcp/rpc-error! mcp/internal-error "too many subscriptions" {:data {:reason "busy"}}))]
      (try
        (when-not (mcp/notify! request "notifications/subscriptions/acknowledged"
                               {:_meta {meta-subscription-id id} :notifications (acknowledged h f)})
          (mcp/rpc-error! mcp/invalid-request "subscriptions/listen needs a stream: accept text/event-stream" {:status 400}))
        (loop []
          (if (mcp/cancelled? request)
            {}
            (let [m (next! sub 50)]
              (cond
                (map? m) (if (mcp/notify! request (:method m) (:params m)) (recur) {})
                (nil? m) (recur)
                :else (do (mcp/notify! request "notifications/cancelled"
                                       {:_meta {meta-subscription-id id} :requestId id
                                        :reason (if (= :overflow m) "too many undelivered notifications" "the server closed the subscription")})
                          {:_meta {meta-subscription-id id}})))))
        (finally (detach! h sub))))))

(defn- legacy-subscription
  "Answers `resources/subscribe` (`add?`) or `resources/unsubscribe` of a
   legacy session."
  [h add? params request]
  (let [uri (get params "uri")
        reg (:sessions h)
        sid (:session request)]
    (cond
      (= :modern (:era request))
      (mcp/rpc-error! mcp/method-not-found (str "method not found: " (:method request)) {:status 404})

      (not (string? uri))
      (mcp/rpc-error! mcp/invalid-params "uri must be a string")

      (or (nil? reg) (nil? sid) (nil? (session/state reg sid)))
      (mcp/rpc-error! mcp/internal-error (str (:method request) " needs a session to keep the subscription in"))

      ;; The bound is checked inside the update, so concurrent subscribes
      ;; of one session cannot all pass it. The update may run its
      ;; function more than once; refused holds the decision of the run
      ;; that committed whenever the update returns data. A session gone
      ;; meanwhile returns nil and is answered as before.
      :else (let [refused (volatile! false)
                  data (session/update! reg sid
                                        (fn [s]
                                          (let [uris (or (:subscriptions s) #{})]
                                            (vreset! refused (and add? (not (contains? uris uri)) (<= (long (:max-uris h)) (count uris))))
                                            (if @refused s (assoc s :subscriptions ((if add? conj disj) uris uri))))))]
              (when (and data @refused)
                (mcp/rpc-error! mcp/invalid-params (str "at most " (:max-uris h) " resources per session")))
              {}))))

(defn feature
  "The feature of hub `h`: the capabilities of what it sends
   (`listChanged` on each of its :lists, `subscribe` on resources),
   `subscriptions/listen` for modern clients, and `resources/subscribe`
   and `resources/unsubscribe` for legacy ones when it was built with
   :subscribe. In the other era each answers -32601."
  [h]
  (check-hub! h)
  {:capabilities (cond-> (into {} (map (fn [kind] [(keyword kind) {:listChanged true}])) (:lists h))
                   (:subscribe? h) (assoc-in [:resources :subscribe] true))
   :handlers (cond-> {"subscriptions/listen"
                      (fn [params request]
                        (if (= :modern (:era request))
                          (listen h params request)
                          (mcp/rpc-error! mcp/method-not-found "method not found: subscriptions/listen")))}
               (:subscribe? h) (assoc "resources/subscribe" (fn [params request] (legacy-subscription h true params request))
                                      "resources/unsubscribe" (fn [params request] (legacy-subscription h false params request))))})
