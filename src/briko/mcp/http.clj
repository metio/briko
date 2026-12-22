;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.http
  "The Streamable HTTP transport of a Model Context Protocol server, in
   its request-response form, for whatever HTTP server the caller runs:
   `exchange` takes one request on the MCP endpoint as a plain map and
   returns the response as a plain map, so httpkit under babashka and
   com.sun.net.httpserver on the JVM hand over the same data.

   One POST carries one JSON-RPC message and is answered with one JSON
   object; a notification is answered 202 without a body. No event
   stream is offered, so GET and DELETE answer 405, as revision
   2026-07-28 asks of a server without the stream or sessions.

   Who may reach the endpoint is the caller's to decide: `exchange`
   takes a :guard function of the request that returns a refusal
   response or nil, and refuses to run without one. briko.loopback
   supplies the checks a loopback-only server needs; they compose as

     (fn [request] (or (loopback/guard cfg request)
                       (loopback/bearer-refusal token request)))

   where cfg comes from `(loopback/config {:host … :port … :max-body-bytes …})`.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.protocol :as protocol]
            [briko.loopback :as loopback]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.session :as session]
            [briko.mcp.subscriptions :as subscriptions]
            [clojure.string :as str])
  (:import (java.io InputStream)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def method-not-allowed
  "The response to a request on the endpoint that is no POST."
  {:status 405 :headers {"Allow" "POST" "Content-Type" "text/plain; charset=utf-8"} :body ""})

(defn- invalid!
  "Throws the ::invalid-arguments refusal with `message`."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(defn- body-bytes
  "The request body as bytes, or nil when it holds more than
   `max-bytes`: a String in UTF-8, a byte array as it is, an InputStream
   read through briko.loopback/read-body (at most `max-bytes` + 1
   bytes), nil as no bytes."
  [body max-bytes]
  (let [bs (cond
             (nil? body) (byte-array 0)
             (bytes? body) body
             (string? body) (.getBytes ^String body StandardCharsets/UTF_8)
             (instance? InputStream body) (loopback/read-body body max-bytes)
             :else (invalid! "a request :body is a String, bytes, an InputStream or nil"))]
    (when (and bs (<= (alength ^bytes bs) (long max-bytes))) bs)))

(defn- post?
  "Whether the request method `m`, a String or a keyword, is POST."
  [m]
  (= "POST" (some-> m name str/upper-case)))

(defn exchange
  "The response `{:status :headers :body}` to `request`, one request on
   the MCP endpoint of `server` (from briko.mcp/server). `request` is
   `{:method :headers :body}`: the method as a String or keyword, the
   headers with lower-case names, each value a String or a collection of
   Strings, and the body as a String, bytes, an InputStream or nil.

   In order: the refusal `(guard request)` returns, else 405 for a
   method other than POST, else 413 (briko.loopback's response) for a
   body over :max-message-bytes, else the answer briko.mcp gives the
   body's bytes, invalid UTF-8 included, as JSON with the status it
   calls for, or that status without a body for a notification.

   `opts`: :guard, required, a function of the request returning a
   refusal response or nil; :max-message-bytes (briko.mcp/defaults
   unless given); :new-session, a function returning an id the answer to
   a legacy `initialize` carries as Mcp-Session-Id. Other options, a
   missing guard and a body of another type are refused with
   ::invalid-arguments."
  [server request {:keys [guard max-message-bytes new-session] :as opts}]
  (when-let [unknown (seq (remove #{:guard :max-message-bytes :new-session} (keys opts)))]
    (invalid! (str "unknown options " (pr-str (vec unknown)))))
  (when-not (fn? guard)
    (invalid! "exchange needs a :guard function; pass (constantly nil) to admit every request"))
  (when-not (or (nil? new-session) (fn? new-session))
    (invalid! ":new-session must be a function"))
  (let [max-bytes (or max-message-bytes (:max-message-bytes mcp/defaults))]
    (when-not (and (int? max-bytes) (< 0 (long max-bytes) Integer/MAX_VALUE))
      (invalid! ":max-message-bytes must be a positive int below Integer/MAX_VALUE"))
    (or (guard request)
        (when-not (post? (:method request)) method-not-allowed)
        (let [bs (body-bytes (:body request) max-bytes)]
          (if-not bs
            (:too-large loopback/refusals)
            (let [{:keys [response status]} (mcp/handle-line server bs {:headers (:headers request)
                                                                        :max-message-bytes max-bytes})]
              (if response
                {:status status
                 :headers (cond-> {"Content-Type" "application/json"}
                            (and new-session (get-in response [:result :serverInfo]))
                            (assoc "Mcp-Session-Id" (str (new-session))))
                 :body (mcp/write-response response)}
                {:status status :headers {} :body ""})))))))

;; Streaming

(defprotocol Responder
  "How `serve!` answers one HTTP request, over whatever HTTP server the
   caller runs: a whole response, or a stream of Server-Sent Events."
  (respond! [r response]
    "Sends `{:status :headers :body}` as the whole response; at most
     once, and never after open-stream!.")
  (open-stream! [r headers]
    "Sends status 200 with `headers` and keeps the response open for
     events.")
  (send-event! [r data]
    "Writes one event whose data is the String `data` (one line of JSON)
     as `data: <data>` and a blank line, and flushes. Returns true when
     written, false once the client has gone.")
  (close-stream! [r]
    "Ends the stream."))

(def sse-headers
  "The headers of an event stream: no caching, and no buffering in a
   reverse proxy, as revision 2026-07-28 asks."
  {"Content-Type" "text/event-stream" "Cache-Control" "no-cache" "X-Accel-Buffering" "no"})

(defn- json-response
  "A whole response carrying the JSON-RPC message `msg` with `status`,
   and `extra` headers."
  ([status msg] (json-response status msg nil))
  ([status msg extra]
   {:status status :headers (merge {"Content-Type" "application/json"} extra) :body (mcp/write-response msg)}))

(defn- rpc-failure
  "A JSON-RPC error message for `id`."
  [id code message data]
  {:jsonrpc "2.0" :id id :error (cond-> {:code code :message message} data (assoc :data data))})

(defn- accepts-events?
  "Whether the request's Accept header lists text/event-stream."
  [headers]
  (let [v (get headers "accept")
        vs (if (string? v) [v] v)]
    (boolean (some #(and (string? %) (str/includes? (str/lower-case %) "text/event-stream")) vs))))

(defn- one-value
  "The single String value of header `h`, or nil when it is absent or
   sent more than once."
  [headers h]
  (let [v (get headers h)]
    (cond (string? v) v
          (and (coll? v) (= 1 (count v)) (string? (first v))) (first v)
          :else nil)))

(defn- check-serve-opts!
  "Refuses the options of `serve!` it does not take or cannot use."
  [{:keys [guard inflight sessions signal max-message-bytes subscriptions] :as opts}]
  (when-let [unknown (seq (remove #{:guard :max-message-bytes :inflight :sessions :signal :subscriptions} (keys opts)))]
    (invalid! (str "unknown options " (pr-str (vec unknown)))))
  (when-not (fn? guard)
    (invalid! "serve! needs a :guard function; pass (constantly nil) to admit every request"))
  (when-not (or (nil? inflight) (inflight/registry? inflight))
    (invalid! ":inflight must come from briko.mcp.inflight/registry"))
  (when-not (or (nil? sessions) (session/registry? sessions))
    (invalid! ":sessions must come from briko.mcp.session/registry"))
  (when-not (or (nil? subscriptions) (subscriptions/hub? subscriptions))
    (invalid! ":subscriptions must come from briko.mcp.subscriptions/hub"))
  (when-not (or (nil? signal) (cancel/token? signal))
    (invalid! ":signal must be a briko.mcp.cancel token"))
  (when-not (or (nil? max-message-bytes) (and (int? max-message-bytes) (< 0 (long max-message-bytes) Integer/MAX_VALUE)))
    (invalid! ":max-message-bytes must be a positive int below Integer/MAX_VALUE")))

(defn- request-key
  "The briko.mcp.inflight key of request `id`: under its legacy session
   `sid`, where `notifications/cancelled` on that session names it, or
   under a scope of this HTTP request alone when it has no session, so
   two clients sending one id never share a key and no other request's
   notification can cancel it."
  [sid id]
  [(or sid (inflight/private-scope)) id])

(defn- run-request
  "The briko.mcp.inflight outcome of request `id` calling `method` on
   session `sid`: run under `inflight` when given, else on this thread
   under a token whose parent is `signal`. `run` is
   `(fn [token] response-map)`."
  [inflight sid id method signal run]
  (if inflight
    (let [started (inflight/start! inflight (request-key sid id) run (cond-> {:method method} signal (assoc :parent signal)))]
      (if (keyword? started) {:outcome started} @started))
    (let [t (cancel/token (cond-> {} signal (assoc :parent signal)))]
      (try (let [v (run t)]
             (if (cancel/cancelled? t)
               {:outcome :cancelled :reason (cancel/reason t)}
               {:outcome :done :value v}))
           ;; handle-message answers every failure itself; this guards the transport.
           #_{:splint/disable [lint/catch-throwable]}
           (catch Throwable e {:outcome :failed :error e})))))

(defn- serve-post!
  "Answers a POST to the MCP endpoint through `r` (see `serve!`)."
  [server {:keys [headers body]} r {:keys [inflight sessions signal max-message-bytes]}]
  (let [max-bytes (or max-message-bytes (:max-message-bytes mcp/defaults))
        bs (body-bytes body max-bytes)]
    (if-not bs
      (respond! r (:too-large loopback/refusals))
      (let [msg (mcp/read-json bs {:max-message-bytes max-bytes})
            {:keys [kind id method]} (if (= ::mcp/unreadable msg) {:kind :other} (mcp/classify msg))
            legacy? (and (not= :other kind) (not (mcp/modern? msg headers)))
            sid (when (and sessions legacy?) (one-value headers "mcp-session-id"))
            hm-opts {:headers headers :session sid}]
        (cond
          (= :other kind)
          (let [{:keys [response status]} (mcp/handle-line server bs {:headers headers :max-message-bytes max-bytes})]
            (respond! r (if response
                          (json-response status response)
                          {:status status :headers {} :body ""})))

          (and sessions legacy? (not= "initialize" method) (nil? sid))
          (respond! r (json-response 400 (rpc-failure id mcp/invalid-request "invalid request: Mcp-Session-Id is required" nil)))

          (and sessions legacy? (not= "initialize" method) (nil? (session/state sessions sid)))
          (respond! r (json-response 404 (rpc-failure id mcp/invalid-request "invalid request: the session has ended" nil)))

          (= :notification kind)
          (let [{:keys [status]} (mcp/handle-message server msg hm-opts)]
            (respond! r {:status status :headers {} :body ""}))

          :else
          (let [events? (accepts-events? headers)
                lock (Object.)
                stream (volatile! :closed)
                token-box (volatile! nil)
                emit (fn [m]
                       (and events?
                            (locking lock
                              (when (= :closed @stream)
                                (open-stream! r sse-headers)
                                (vreset! stream :open))
                              (and (= :open @stream)
                                   (or (send-event! r (mcp/write-response m))
                                       (do (vreset! stream :gone)
                                           ;; A modern client that closes the stream cancels the request.
                                           (when (and (not legacy?) @token-box) (cancel/cancel! @token-box :disconnected))
                                           false))))))
                o (run-request inflight sid id method (when-not legacy? signal)
                               (fn [t] (vreset! token-box t)
                                 (mcp/handle-message server msg (assoc hm-opts :emit emit :signal t :streams? true))))
                finish (fn [status msg extra]
                         (locking lock
                           (case @stream
                             :closed (respond! r (json-response status msg extra))
                             :open (do (send-event! r (mcp/write-response msg)) (close-stream! r))
                             :gone (close-stream! r))
                           (vreset! stream :done)))]
            (case (:outcome o)
              :done (let [{:keys [response status]} (:value o)
                          new-sid (when (and sessions legacy? (= "initialize" method) (get-in response [:result :serverInfo]))
                                    (session/open! sessions))]
                      (finish status response (when new-sid {"Mcp-Session-Id" new-sid})))
              :cancelled (locking lock
                           (case @stream
                             :closed (if events?
                                       (do (open-stream! r sse-headers) (close-stream! r))
                                       (respond! r {:status 204 :headers {} :body ""}))
                             (:open :gone) (close-stream! r))
                           (vreset! stream :done))
              :deadline (finish 200 (rpc-failure id mcp/internal-error "internal error: the request ran past its deadline" {:reason "deadline"}) nil)
              :failed (finish 200 (rpc-failure id mcp/internal-error "internal error: the request failed" nil) nil)
              :busy (respond! r (json-response 503 (rpc-failure id mcp/internal-error "internal error: too many requests in flight" {:reason "busy"})))
              :duplicate (respond! r (json-response 400 (rpc-failure id mcp/invalid-request "invalid request: a request with this id is in flight" nil))))))))))

(defn- allowed
  "The methods `serve!` answers under `opts`, as an Allow header value."
  [{:keys [sessions subscriptions]}]
  (cond (and sessions subscriptions) "POST, GET, DELETE"
        sessions "POST, DELETE"
        :else "POST"))

(defn- serve-get!
  "Answers a GET to the MCP endpoint through `r`: the SSE stream of a
   legacy session's channel (see `serve!`)."
  [{:keys [headers]} r {:keys [sessions signal] hub :subscriptions :as opts}]
  (let [version (one-value headers "mcp-protocol-version")
        sid (one-value headers "mcp-session-id")
        empty-response (fn [status] {:status status :headers {} :body ""})]
    (cond
      (or (nil? hub) (nil? sessions) (some #{version} mcp/modern-versions))
      (respond! r (assoc-in method-not-allowed [:headers "Allow"] (allowed (dissoc opts :subscriptions))))

      (not (accepts-events? headers)) (respond! r (empty-response 406))
      (nil? sid) (respond! r (empty-response 400))
      (nil? (session/state sessions sid)) (respond! r (empty-response 404))

      :else
      (let [ch (subscriptions/attach! hub {:session sid})]
        (case ch
          :taken (respond! r (empty-response 409))
          :busy (respond! r (empty-response 503))
          (try
            (open-stream! r sse-headers)
            (loop []
              ;; Every pass checks the session, so a queued event never
              ;; outlives its close by more than one send; session/state
              ;; touches the session, so an open stream keeps it in use.
              (when (and (not (and signal (cancel/cancelled? signal)))
                         (session/state sessions sid))
                (let [m (subscriptions/next! ch 200)]
                  (cond
                    (map? m) (when (send-event! r (mcp/write-response m)) (recur))
                    (nil? m) (recur)
                    :else nil))))
            (close-stream! r)
            (finally (subscriptions/detach! hub ch))))))))

(defn serve!
  "Answers `request` (as `exchange` takes it) on the MCP endpoint of
   `server` through the Responder `r`, blocking until the answer is
   written. Unlike `exchange`, a request may be answered with a stream:
   once a handler sends a notification about its request (progress, a
   log message), the answer becomes an event stream carrying those
   notifications and then the response, when the client's Accept header
   lists text/event-stream; otherwise notifications are dropped and the
   response is JSON, as revisions 2025-11-25 and 2026-07-28 let the
   server choose.

   In order: the refusal `(guard request)` returns; 405 for a method
   other than POST, GET and DELETE; for GET, the legacy session's
   notification stream (see :subscriptions); for DELETE, the end of the legacy session
   it names (204, 404 for a session the server does not hold, 400
   without Mcp-Session-Id, 405 without :sessions); 413 for a body over
   :max-message-bytes; then the message.

   `opts`:
   - :guard, required, as `exchange` takes it;
   - :max-message-bytes;
   - :inflight, a briko.mcp.inflight registry the request runs under, so
     its deadline holds and a request beyond the registry's bound answers
     503. A legacy request of a session is keyed by the session, so
     `notifications/cancelled` from another POST of that session cancels
     it; a request without a session is keyed by a private scope of its
     own, so another client's request with the same id neither collides
     with it nor cancels it. A modern one is cancelled through :signal or
     a closed stream; a legacy one ends only by completion, the inflight
     deadline or `cancel-all!`;
   - :sessions, a briko.mcp.session registry: a legacy `initialize`
     opens a session and answers its id as Mcp-Session-Id, and every
     other legacy request must name a session the registry holds (400
     without the header, 404 for one it does not hold). Modern requests
     carry no session, and an Mcp-Session-Id on them is ignored.
   - :subscriptions, a briko.mcp.subscriptions hub, which with
     :sessions opens GET to legacy clients: a GET naming a live session
     and accepting text/event-stream becomes that session's channel, an
     event stream of list changes and updates of the resources it
     subscribed to, until the client goes, the session ends, the hub
     closes it or its queue overflows. A GET answers 405 without a hub or
     sessions and to a modern client (revision 2026-07-28 removed it),
     406 without text/event-stream in Accept, 400 without
     Mcp-Session-Id, 404 for an ended session, 409 when the session has
     a stream open already (a message is never sent on two streams), and
     503 when the hub is full. A modern `subscriptions/listen` is a POST
     like any other request.
   - :signal, a briko.mcp.cancel token the caller cancels when the client
     disconnects; a modern request is cancelled with it, as revision
     2026-07-28 treats a closed stream as cancellation. A stream whose
     send-event! fails cancels a modern request too. A legacy request is
     cancelled only by `notifications/cancelled`, as 2025-11-25 asks.

   A cancelled request is answered nothing: its stream ends without a
   response, or, when no stream was open, an empty stream (when the
   client takes events) or 204. Options are refused as `exchange`
   refuses them."
  [server request r opts]
  (check-serve-opts! opts)
  (when-not (protocol/implements? Responder r)
    (invalid! "serve! answers through a briko.mcp.http/Responder"))
  (let [{:keys [guard sessions]} opts
        m (some-> (:method request) name str/upper-case)]
    (if-let [refusal (guard request)]
      (respond! r refusal)
      (case m
        "POST" (serve-post! server request r opts)
        "GET" (serve-get! request r opts)
        "DELETE" (let [sid (one-value (:headers request) "mcp-session-id")]
                   (respond! r (cond
                                 (nil? sessions) (assoc-in method-not-allowed [:headers "Allow"] (allowed opts))
                                 (nil? sid) {:status 400 :headers {} :body ""}
                                 (session/close! sessions sid) {:status 204 :headers {} :body ""}
                                 :else {:status 404 :headers {} :body ""})))
        (respond! r (assoc-in method-not-allowed [:headers "Allow"] (allowed opts)))))))

;; A whole-response endpoint

(defn whole-responder
  "A `Responder` that answers in one piece, for a server whose handler
   returns a response map: the response is delivered to the promise
   `result`, and a stream of events becomes one text/event-stream body,
   the notifications of the request and then its response, each as
   `data: <json>` and a blank line. Every event is taken, so a request
   answered this way is never cancelled by its client going away."
  [result]
  (let [events (StringBuilder.)
        headers (volatile! nil)]
    (reify Responder
      (respond! [_ response] (deliver result response))
      (open-stream! [_ hs] (vreset! headers hs))
      (send-event! [_ data] (.append events (str "data: " data "\n\n")) true)
      (close-stream! [_] (deliver result {:status 200 :headers @headers :body (str events)})))))

(defn loopback-guard
  "The guard of an MCP endpoint on a loopback server, for `serve!` and
   `handler`: a request carrying an Origin other than the server's own
   (briko.loopback/origin-refusal under the server's :host and :port) is
   refused with 403, so a web page cannot drive the endpoint through DNS
   rebinding, and then one without the bearer :token with 401. The
   Origin check comes first, so a foreign page learns nothing about the
   token. With :check-host? true the whole briko.loopback/guard (Host,
   Origin, and the Content-Length within :max-body-bytes when given)
   runs first instead, for an endpoint whose server checks no Host
   itself.

   :token is the bearer token as briko.loopback/token takes it, checked
   here; :host defaults to 127.0.0.1. Invalid options are refused with
   ::invalid-arguments, or with briko.loopback's refusal for the host,
   port or token."
  [{:keys [host port token check-host? max-body-bytes] :or {host "127.0.0.1"} :as opts}]
  (when-not (map? opts) (invalid! "the guard options must be a map"))
  (when-let [unknown (seq (remove #{:host :port :token :check-host? :max-body-bytes} (keys opts)))]
    (invalid! (str "unknown options " (pr-str (vec unknown)))))
  (let [cfg (loopback/config (cond-> {:host host :port port} max-body-bytes (assoc :max-body-bytes max-body-bytes)))
        token (loopback/token token)]
    (if check-host?
      (fn [request] (or (loopback/guard cfg request) (loopback/bearer-refusal token request)))
      (fn [request] (or (loopback/origin-refusal cfg request) (loopback/bearer-refusal token request))))))

(defn handler
  "A handler of the MCP endpoint of `server` for a server that takes a
   function from request map to response map, such as httpkit or a ring
   adapter: each request is answered through `serve!` with a
   `whole-responder`, on the calling thread. The request is
   `{:method :headers :body}` as `exchange` takes it; a ring
   `:request-method` stands in for a missing :method.

   `opts` are those of `serve!` without :subscriptions, whose stream a
   whole response cannot carry: :guard (required; `loopback-guard`
   builds the loopback one), :max-message-bytes, :inflight, :sessions and
   :signal. They are checked once, here."
  [server {:keys [subscriptions] :as opts}]
  (when subscriptions
    (invalid! "a handler answers whole and cannot carry the :subscriptions stream; use serve! with a streaming Responder"))
  (check-serve-opts! opts)
  (fn [request]
    (let [result (promise)
          request (cond-> request
                    (and (nil? (:method request)) (:request-method request))
                    (assoc :method (:request-method request)))]
      (serve! server request (whole-responder result) opts)
      @result)))
