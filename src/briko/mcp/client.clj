;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.client
  "A client of a Model Context Protocol server over Streamable HTTP, for
   every revision briko.mcp serves: one JSON-RPC message goes out as a
   POST, and its answer comes back as one JSON object or as a stream of
   events, within a deadline and a bound on every message.

     (def c (client {:url \"https://notes.example/mcp\"
                     :client-info {:name \"demo\" :version \"1\"}
                     :headers (fn [_] {\"Authorization\" (str \"Bearer \" (fresh-token))})}))
     (connect! c)
     (request! c \"tools/call\" {:name \"search\" :arguments {:q \"x\"}})
     (close! c)

   A message is of the legacy or of the modern era as briko.mcp/modern?
   tells them apart. A legacy message carries the session id and the
   revision the last `initialize` through this client was answered with.
   A modern one carries its version, method and name in its headers.

   Results. `exchange!` and `request!` never throw for what a server or
   the network does. A request ends as one of

     {:response message :text t :status n :ran r}
     {:failed reason :status n :ran r}

   where message is the JSON-RPC result or error, with string keys and
   the request's id, :text the JSON text it was read from (absent when an
   error came with a null id, which is replaced), :status the HTTP status
   or nil when none arrived, and reason one of `failures`. :ran says
   whether the server ran the request, so that a caller can tell what is
   safe to send again: :yes, :no, or :unknown whenever there is doubt.

     a result                                          :response          :yes
     a JSON-RPC error with 401 403 404 405 413 429     :response          :no
     a JSON-RPC error with any other status            :response          :unknown
     connection refused, or not opened in time         :unreachable       :no
     the header function failed                        :headers           :no
     401, also after the retry                         :unauthorized      :no
     403                                               :forbidden         :no
     the session ended and no new one could be opened,
     or the new one was answered 404 as well          :session-ended     :no
     any other 404, 405, 413                           :http-status       :no
     429                                               :rate-limited      :no
     3xx, other 4xx, 5xx                               :http-status       :unknown
     the TLS handshake failed                          :tls               :unknown
     202 or 204 to a request                           :no-response       :unknown
     the connection broke                              :broken            :unknown
     the stream ended without the response             :ended-early       :unknown
     a body, line or event over its limit              :too-large         :unknown
     no JSON-RPC answer, bad UTF-8, a foreign id       :invalid-response  :unknown
     the deadline or the idle timeout passed           :timeout           :unknown
     the request was cancelled                         :cancelled         :unknown
     either of the two before anything was sent        :timeout :cancelled  :no

   A JSON-RPC error wins over the rows by status. :cancelled does not
   mean the server stopped: it may run the request to its end.

   The header function. :headers is a function called before every HTTP
   request, retries included, with {:method :url :session :version :body
   :retry}: :method is :post or :delete, :body the exact bytes to be sent
   (nil for :delete), :retry the status that caused a retry or nil. It
   returns a map of header name to string, or nil, and may run on several
   threads at once. A header this client sets itself is refused, and
   nothing is sent. An exception of briko.mcp/rpc-error! leaves
   `exchange!` and `request!` unchanged, so a caller can name its own
   refusal; any other becomes :headers.

   Retries. A message is sent again at most once after a 401, with
   headers asked for anew, and at most once after the session it named
   ended (404 to a legacy request with a session id), in a session opened
   by replaying `initialize`. Requests that meet the same ended session
   share one replay. The log level and the resource subscriptions of the
   ended session are lost. In both cases the server refused the message
   before running it; nothing else is sent again, and one deadline covers
   every attempt.

   Cancellation. A request ends when its briko.mcp.cancel token is
   cancelled. Each POST runs on a thread of its own, and only that thread
   is interrupted: the calling thread, on which the header function and
   :on-message run, never is. A legacy server does not take a closed
   connection for a cancellation, so it is then sent
   `notifications/cancelled` from a further thread.

   Limits. Headers of annotated tool parameters (Mcp-Param) are not sent,
   so a modern server refuses a call of a tool that has them with -32020.
   No GET stream is opened, so what a legacy server sends outside a
   request is not seen. A server's own requests are not handed to the
   caller: `ping` is answered, any other with -32601. Paging and falling
   back to another revision are the caller's. Each POST opens a
   connection of its own unless :transport pools them.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.protocol :as protocol]
            [briko.clock :as clock]
            [briko.http :as http]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.sse :as sse]
            [clojure.string :as str])
  (:import (java.nio.charset StandardCharsets)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def failures
  "Every reason a :failed result carries (see the namespace doc)."
  #{:unreachable :headers :unauthorized :forbidden :session-ended :http-status :rate-limited :tls
    :no-response :broken :ended-early :too-large :invalid-response :timeout :cancelled})

(def defaults
  "The options of `client` where the caller gives none.

   - :url, the MCP endpoint, https or a loopback http URL: required.
   - :headers, the header function (see the namespace doc): none.
   - :version, the revision `connect!` and `request!` speak, one of
     briko.mcp/supported-versions: \"2025-11-25\".
   - :client-info, `{:name … :version …}`, required by `connect!`.
   - :capabilities, the client capabilities announced: none.
   - :max-message-bytes, the longest message read: 16 MiB.
   - :timeout-ms, the deadline of a message: 60 s. A
     `subscriptions/listen` has none.
   - :initialize-timeout-ms, the deadline of `connect!` and of the replay
     that opens a new session: 20 s.
   - :on-failure, a function of {:stage :reason :error}, called where an
     exception is dropped: :stage is :headers or :request, :error the
     exception or nil. An exception of the caller's own header function
     may hold a secret, so do not log it unread. What the function throws
     is dropped.
   - :connect-timeout-ms, :idle-timeout-ms, :ssl-context, :connect-to,
     :allow-insecure-http?, :transport and :clock, as briko.http takes
     them. The idle timeout never applies to `subscriptions/listen`."
  {:url nil
   :headers nil
   :version (first mcp/legacy-versions)
   :client-info nil
   :capabilities {}
   :max-message-bytes (:max-message-bytes mcp/defaults)
   :timeout-ms 60000
   :initialize-timeout-ms 20000
   :on-failure nil
   :connect-timeout-ms (:connect-timeout-ms http/defaults)
   :idle-timeout-ms nil
   :ssl-context nil
   :connect-to nil
   :allow-insecure-http? false
   :transport nil
   :clock nil})

(def ^:private http-options
  "The options handed to briko.http as they are."
  [:connect-timeout-ms :ssl-context :connect-to :allow-insecure-http? :clock])

(def ^:private look-ms
  "How often a waiting call looks at its token and its deadline."
  25)

(def ^:private aside-ms
  "The deadline of a message sent beside a request: a cancellation or the
   answer to a request of the server."
  5000)

(def ^:private close-ms
  "The longest `close!` waits for the server."
  2000)

(def ^:private longest-ms
  "The largest timeout briko.http takes, about 24.8 days."
  (dec Integer/MAX_VALUE))

(def ^:private largest-body
  "The largest :max-bytes and :max-line-bytes briko.http takes for a body
   it holds in memory."
  (- Integer/MAX_VALUE 9))

(defn- invalid!
  "Throws the ::invalid-arguments refusal with `message` and `data`."
  ([message] (invalid! message nil))
  ([message data]
   (throw (ex-info message (assoc data :type ::invalid-arguments)))))

(defn- timeout?
  "Whether `n` is a timeout in milliseconds briko.http takes."
  [n]
  (and (int? n) (< 0 (long n) Integer/MAX_VALUE)))

;; The client

;; state holds what the last initialize set up: :session (the session id
;; or nil), :version (the negotiated revision), :initialize ({:message
;; :body}, to replay it), and :renewal, the promise of a replay in
;; progress. close! removes :session, while a server without sessions
;; leaves it nil. asides holds a promise for each thread `aside!` runs.
(defrecord Client [options state ids asides])

(defn client?
  "Whether `x` is a client from `client`."
  [x]
  (instance? Client x))

(defrecord ^:private Probe []
  http/Transport
  (-open [_ _] (throw (ex-info "every check passed" {::checked true}))))

(defn- check-http-options!
  "Refuses a URL or an option briko.http would refuse, by making a
   request whose transport opens nothing: briko.http checks the request
   before it opens its transport."
  [url options]
  (try
    (http/request :post url (-> (select-keys options http-options)
                                (assoc :idle-timeout-ms (:idle-timeout-ms options) :transport (->Probe))))
    (catch clojure.lang.ExceptionInfo e
      (when-not (::checked (ex-data e))
        (if (http/refusal? e)
          (invalid! (ex-message e) {:reason (:type (ex-data e)) :option (:option (ex-data e))})
          (throw e))))))

(defn client
  "A client of the MCP endpoint `options` name, which opens no connection
   yet. The options are those of `defaults`. An unknown option, a missing
   :url and a value of another kind are refused with
   ::invalid-arguments, as is a URL briko.http refuses."
  [options]
  (when-not (map? options)
    (invalid! "the options must be a map"))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys options)))]
    (invalid! (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [url headers version client-info capabilities max-message-bytes timeout-ms
                initialize-timeout-ms on-failure transport]
         :as options} (merge defaults options)]
    (doseq [[k ok? wanted]
            [[:url (string? url) "a string"]
             [:headers (or (nil? headers) (fn? headers)) "nil or a function"]
             [:version (some #{version} mcp/supported-versions) "a revision of briko.mcp/supported-versions"]
             [:client-info (or (nil? client-info) (map? client-info)) "nil or a map"]
             [:capabilities (map? capabilities) "a map"]
             ;; 16 bytes more, room for the field name, still make a line
             ;; limit briko.http takes
             [:max-message-bytes (and (int? max-message-bytes) (< 0 (long max-message-bytes) (- (long largest-body) 16)))
              "a positive int below 2 GiB"]
             [:timeout-ms (timeout? timeout-ms) "a positive int"]
             [:initialize-timeout-ms (timeout? initialize-timeout-ms) "a positive int"]
             [:on-failure (or (nil? on-failure) (fn? on-failure)) "nil or a function"]
             [:transport (or (nil? transport) (protocol/implements? http/Transport transport)) "nil or a briko.http/Transport"]]]
      (when-not ok?
        (invalid! (str k " must be " wanted) {:option k})))
    (check-http-options! url options)
    (->Client options (atom {}) (atom 0) (atom #{}))))

(defn- check-client!
  "Refuses `c` when it did not come from `client`."
  [c]
  (when-not (client? c)
    (invalid! "expected a client from briko.mcp.client/client")))

(defn- report!
  "Hands the failure of `stage` to the client's :on-failure and drops
   what that throws."
  [c stage reason error]
  (when-let [f (:on-failure (:options c))]
    (try (f {:stage stage :reason reason :error error})
         ;; a failing report must not change the answer to the request
         #_{:splint/disable [lint/catch-throwable]}
         (catch Throwable _ nil))))

(defn- spawn!
  "Runs `f` on a new daemon thread named `thread-name`, with the dynamic
   bindings of the calling thread, and returns the thread. `f` must not
   throw."
  ^Thread [thread-name f]
  (doto (Thread. ^Runnable (bound-fn* f) ^String thread-name)
    (.setDaemon true)
    (.start)))

(defn- aside!
  "`spawn!` for work no caller waits for but `close!`, which gives it time
   to finish."
  [c thread-name f]
  (let [done (promise)
        asides (:asides c)]
    (swap! asides conj done)
    (spawn! thread-name #(try (f)
                              (finally (swap! asides disj done)
                                       (deliver done true)))))
  nil)

;; Deadlines and tokens

(defn- deadline-of
  "The deadline `ms` from now on the client's clock, or nil without `ms`."
  [c ms]
  (when ms (clock/deadline (clock/of (:clock (:options c))) ms)))

(defn- stopped
  "Why a call must stop now: :cancelled or :timeout, or nil while it may
   go on. A token that ran past its own deadline is a timeout."
  [signal deadline]
  (cond
    (and signal (cancel/cancelled? signal)) (if (= :deadline (cancel/reason signal)) :timeout :cancelled)
    (and deadline (clock/expired? deadline)) :timeout))

;; Headers

(def ^:private owned-headers
  "The headers the client sets, which the header function may not name."
  #{"accept" "content-type" "last-event-id" "mcp-session-id" "mcp-protocol-version" "mcp-method" "mcp-name"})

(defn- owned?
  "Whether the client sets the header `k` itself."
  [k]
  (let [k (str/lower-case (if (keyword? k) (name k) (str k)))]
    (or (contains? owned-headers k) (str/starts-with? k "mcp-param-"))))

(defn- asked-headers
  "What the header function answers for `call`, a map of header name to
   value, or ::failed when it threw or named a header the client owns. An
   exception of briko.mcp/rpc-error! is thrown on."
  [c call]
  (if-let [f (:headers (:options c))]
    (let [[hs error] (try [(f call) nil]
                          ;; the caller's own code: whatever it throws ends this
                          ;; message and never its thread
                          #_{:splint/disable [lint/catch-throwable]}
                          (catch Throwable e
                            (if (mcp/rpc-error? e) (throw e) [::failed e])))
          ok? (or (nil? hs) (and (map? hs) (not-any? owned? (keys hs))))]
      (if ok?
        (or hs {})
        (do (report! c :headers :headers error) ::failed)))
    {}))

(defn- protocol-headers
  "The headers the revision asks for with `message` of `era` in
   `session`, {:session :version}. An `initialize` names no session."
  [message era session]
  (let [initialize? (= "initialize" (get message "method"))]
    (cond-> (if (= :modern era) (mcp/mirrored-headers message) {})
      (and (= :legacy era) (not initialize?) (:version session)) (assoc "MCP-Protocol-Version" (:version session))
      (and (= :legacy era) (not initialize?) (:session session)) (assoc "Mcp-Session-Id" (:session session)))))

;; Reading an answer

(def ^:private refused-statuses
  "The statuses with which a server refuses a request before running it."
  #{401 403 404 405 413 429})

(defn- failed
  "A :failed result."
  [reason status ran]
  {:failed reason :status status :ran ran})

(defn- failed-status
  "The :failed result of an answer that is no 2xx and carries no JSON-RPC
   error."
  [status]
  (failed (case (long status)
            401 :unauthorized
            403 :forbidden
            429 :rate-limited
            :http-status)
          status
          (if (refused-statuses status) :no :unknown)))

(defn- judge
  "What `message`, parsed from `text`, is to the request `id` answered
   with `status`: {:end result} for its response or for one that is none,
   {:notification message :text text}, or {:request message} for a
   request of the server."
  [message text id status]
  (let [answer? (and (map? message) (= "2.0" (get message "jsonrpc")) (not (contains? message "method")))
        error (when answer? (get message "error"))
        error? (and (map? error) (integer? (get error "code")) (string? (get error "message"))
                    (not (contains? message "result")))
        result? (and answer? (contains? message "result") (not (contains? message "error")))
        ran (cond result? :yes (refused-statuses status) :no :else :unknown)
        {:keys [kind]} (mcp/classify message)]
    (cond
      (and (or result? error?) (some? id) (= id (get message "id")))
      {:end {:response message :text text :status status :ran ran}}

      ;; an error the server could not tie to a request answers the only
      ;; request of this exchange
      (and error? (some? id) (contains? message "id") (nil? (get message "id")))
      {:end {:response (assoc message "id" id) :status status :ran ran}}

      (= :notification kind) {:notification message :text text}
      (= :request kind) {:request message}
      :else {:end (failed :invalid-response status :unknown)})))

(defn- refused
  "The result a refusal `e` of briko.http stands for, with the `status`
   that had arrived, if any."
  [e status]
  (let [[reason ran] (case (:type (ex-data e))
                       (::http/connect-failed ::http/connect-timeout) [:unreachable :no]
                       ::http/invalid-header [:headers :no]
                       ::http/tls-failed [:tls :unknown]
                       (::http/timeout ::http/idle-timeout) [:timeout :unknown]
                       (::http/too-large ::http/line-too-long) [:too-large :unknown]
                       ::http/malformed-line [:invalid-response :unknown]
                       ::http/interrupted [:cancelled :unknown]
                       [:broken :unknown])]
    (failed reason status ran)))

(defn- media-type
  "The media type the response `headers` name, lower-case, without
   parameters."
  [headers]
  (some-> (first (get headers "content-type")) (str/split #";" 2) first str/trim str/lower-case))

(defn- success?
  "Whether `status` is a 2xx."
  [status]
  (<= 200 (long status) 299))

(defn- run-post
  "Sends `body` with `headers` and hands what arrives to `put!`, one map
   at a time: what `judge` returns for each message, and at last {:end
   result}, with :error an exception that explains it. `answered` is an
   atom that holds {:status :session :events?} once the headers arrived.
   `id` is nil for a message that expects no response, which ends as
   {:accepted true :status n} on a 2xx."
  [c body headers {:keys [id deadline endless?]} answered put!]
  (let [{:keys [url max-message-bytes idle-timeout-ms transport] :as options} (:options c)
        parse (fn [text] (mcp/read-json text {:max-message-bytes max-message-bytes}))
        text (StringBuilder.)
        read-event (sse/event-reader {:max-event-bytes max-message-bytes})
        ended? (volatile! false)
        put! (fn [m] (when-not @ended? (when (:end m) (vreset! ended? true)) (put! m)))
        accepted (fn [status] {:accepted true :status status})
        on-response (fn [{:keys [status headers]}]
                      (let [events? (and (success? status) (= "text/event-stream" (media-type headers)))]
                        (reset! answered {:status status :session (first (get headers "mcp-session-id")) :events? events?})
                        ;; a stream may run long; anything else is one message
                        (when-not events? {:max-bytes max-message-bytes})))
        on-line (fn [line]
                  (let [{:keys [status events?]} @answered]
                    (if events?
                      (try (doseq [data (read-event line)]
                             (put! (judge (parse data) data id status)))
                           (catch clojure.lang.ExceptionInfo e
                             (if (= ::sse/event-too-large (:type (ex-data e)))
                               (put! {:end (failed :too-large status :unknown)})
                               (throw e))))
                      (.append text (str line "\n")))))]
    (try
      (let [answer (http/request :post url
                                 (merge (select-keys options http-options)
                                        {:headers headers
                                         :body body
                                         :transport transport
                                         :as :lines
                                         :on-line on-line
                                         :on-response on-response
                                         :on-malformed :refuse
                                         :max-line-bytes (+ 16 (long max-message-bytes))
                                         :max-bytes largest-body
                                         :idle-timeout-ms (when-not endless? idle-timeout-ms)
                                         :timeout-ms (if deadline (max 1 (clock/remaining-ms deadline)) longest-ms)}))
            {:keys [status events?]} @answered
            whole (if (success? status) (str text) (str (:body answer)))
            ;; briko.http replaces the malformed bytes of an answer that is
            ;; no 2xx, so one that shows a replacement is not relayed. A 2xx
            ;; refuses them, and there the character is the server's own.
            altered? (and (not (success? status)) (str/includes? whole "\uFFFD"))
            judged (when-not (or events? altered?) (judge (parse whole) whole id status))]
        (put! {:end (cond
                      (= :deadline (:truncated answer)) (failed :timeout status :unknown)
                      (and (nil? id) (success? status)) (accepted status)
                      events? (failed :ended-early status :unknown)
                      (contains? #{202 204} status) (failed :no-response status :unknown)
                      (success? status) (or (:end judged) (failed :invalid-response status :unknown))
                      ;; only an error may come with such a status
                      (get-in judged [:end :response "error"]) (:end judged)
                      :else (failed-status status))}))
      ;; This thread owns nothing but the request, and whoever waits for it
      ;; must learn of every end.
      #_{:splint/disable [lint/catch-throwable]}
      (catch Throwable e
        (put! {:end (refused e (:status @answered)) :error e})))))

;; One POST

(declare post!)

(defn- answer-server!
  "Answers `request`, a request of the server that arrived in an answer:
   `ping` with an empty result, any other with -32601, so the server does
   not wait for it. Whether the answer arrives does not matter to the
   request it belongs to."
  [c request call]
  (let [id (get request "id")
        answer (merge {"jsonrpc" "2.0" "id" id}
                      (if (= "ping" (get request "method"))
                        {"result" {}}
                        {"error" {"code" mcp/method-not-found "message" "method not found: this client answers no requests"}}))
        own (deadline-of c aside-ms)
        outer (:deadline call)]
    (try
      (post! c answer (.getBytes ^String (mcp/write-json answer) StandardCharsets/UTF_8)
             {:era (:era call) :session (:session call) :signal (:signal call)
              :deadline (if (and outer (< (clock/remaining-ms outer) (clock/remaining-ms own))) outer own)})
      (catch clojure.lang.ExceptionInfo e
        (when-not (mcp/rpc-error? e) (throw e))
        (report! c :headers :headers e)))
    nil))

(defn- post!
  "Sends `message`, whose bytes are `body`, once and returns its result,
   with the session id the answer named as :session of its metadata.
   `call`: :era, :session ({:session :version} to name in the headers),
   :signal, :deadline, :retry, :on-message and :endless? for a request
   without a deadline.

   The request runs on a thread of its own, which hands each message over
   through a queue of one and is interrupted when this function returns,
   so the caller's functions run on the calling thread alone and one
   message at a time is held."
  [c message body {:keys [era session signal deadline retry on-message] :as call}]
  (let [before (stopped signal deadline)
        id (when (contains? message "method") (get message "id"))
        asked (when-not before
                (asked-headers c {:method :post :url (:url (:options c)) :session (:session session)
                                  :version (:version session) :body body :retry retry}))
        ;; the header function may have run past the deadline
        before (or before (stopped signal deadline))]
    (cond
      before (failed before nil :no)
      (= ::failed asked) (failed :headers nil :no)
      :else
      (let [headers (merge asked
                           {"Content-Type" "application/json" "Accept" "application/json, text/event-stream"}
                           (protocol-headers message era session))
            queue (LinkedBlockingQueue. 1)
            answered (atom nil)
            put! (fn [m]
                   ;; interrupted once nobody waits for the message any more
                   (try (.put queue m) (catch InterruptedException _ (.interrupt (Thread/currentThread)))))
            worker (spawn! "briko-mcp-post" #(run-post c body headers (assoc call :id id) answered put!))]
        (try
          (loop []
            (if-let [why (stopped signal deadline)]
              (failed why (:status @answered) :unknown)
              (let [{:keys [end error notification text request] :as arrived} (.poll queue look-ms TimeUnit/MILLISECONDS)]
                (cond
                  (nil? arrived) (recur)
                  end (do (when error (report! c :request (:failed end) error))
                          (vary-meta end assoc ::session (:session @answered)))
                  notification (do (when on-message (on-message notification text)) (recur))
                  ;; only while a request waits: answers to answers would
                  ;; let a server keep this call going round
                  :else (do (when (some? id) (answer-server! c request call)) (recur))))))
          (finally (.interrupt worker)))))))

(defn- announce-cancel!
  "Tells a legacy server, from a thread of its own, that the request `id`
   sent in `session` is cancelled, since it does not take a closed
   connection for one."
  [c id session]
  (aside! c "briko-mcp-cancelled"
          (fn []
            (let [message {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" {"requestId" id}}]
              (try
                (post! c message (.getBytes ^String (mcp/write-json message) StandardCharsets/UTF_8)
                       {:era :legacy :session session :deadline (deadline-of c aside-ms)})
                ;; its failure changes no result
                #_{:splint/disable [lint/catch-throwable]}
                (catch Throwable e (report! c :headers :headers e)))))))

(defn- post-authorized!
  "`post!`, sent once more with headers asked for anew after a 401. `call`
   as `post!` takes it, and :authorized?, true when that retry is spent.
   Returns [result authorized?]."
  [c message body {:keys [authorized?] :as call}]
  (let [r (post! c message body call)]
    (if (and (= 401 (:status r)) (not authorized?) (not (#{:timeout :cancelled} (:failed r))))
      [(post! c message body (assoc call :retry 401)) true]
      [r authorized?])))

;; Sessions

(defn- session-of
  "The {:session :version} the result `r` of an `initialize` opened, or
   nil when it opened none: a revision that is no header value, or a
   session id that is not visible ASCII, which the specification forbids."
  [r]
  (let [version (get-in r [:response "result" "protocolVersion"])
        id (::session (meta r))]
    (when (and (string? version) (re-matches #"[\x21-\x7E]{1,64}" version)
               (or (nil? id) (re-matches #"[\x21-\x7E]+" id)))
      {:session id :version version})))

(def ^:private initialized
  "The notification that ends the handshake."
  {"jsonrpc" "2.0" "method" "notifications/initialized"})

(defn- end-session!
  "Sends the DELETE that ends `opened`, a {:session :version}, by
   `deadline`, and ignores the answer."
  [c {:keys [session version] :as opened} deadline]
  (let [{:keys [url transport] :as options} (:options c)]
    (try
      (let [asked (asked-headers c {:method :delete :url url :session session :version version
                                    :body nil :retry nil})]
        (when-not (or (= ::failed asked) (stopped nil deadline))
          (http/request :delete url
                        (merge (select-keys options http-options)
                               {:headers (merge asked (protocol-headers {} :legacy opened))
                                :transport transport
                                :timeout-ms (max 1 (clock/remaining-ms deadline))}))))
      ;; the server ends the session by itself in time
      #_{:splint/disable [lint/catch-throwable]}
      (catch Throwable e (report! c :request :close e))))
  nil)

(defn- abandon!
  "Ends the session `opened`, which no request will use, on a thread of
   its own."
  [c opened]
  (when (:session opened)
    (aside! c "briko-mcp-abandon" #(end-session! c opened (deadline-of c close-ms)))))

(defn- replay!
  "Opens a new session by sending the `initialize` in `state` again, then
   `notifications/initialized`, within :initialize-timeout-ms. Returns
   the new {:session :version}, or nil when a step failed or the server
   chose another revision; a session opened by then is ended."
  [c {:keys [initialize version]}]
  (try
    (let [deadline (deadline-of c (:initialize-timeout-ms (:options c)))
          [r authorized?] (post-authorized! c (:message initialize) (:body initialize) {:era :legacy :deadline deadline})
          opened (session-of r)]
      (if (and (= version (:version opened))
               (try
                 (let [[r] (post-authorized! c initialized (.getBytes ^String (mcp/write-json initialized) StandardCharsets/UTF_8)
                                             {:era :legacy :session opened :deadline deadline :authorized? authorized?})]
                   (:accepted r))
                 (catch clojure.lang.ExceptionInfo e
                   (when-not (mcp/rpc-error? e) (throw e))
                   (report! c :headers :session-ended e)
                   nil)))
        opened
        (abandon! c opened)))
    ;; The waiting requests must learn of every end.
    #_{:splint/disable [lint/catch-throwable]}
    (catch Throwable e
      (report! c :headers :session-ended e)
      nil)))

(defn- renew!
  "Waits until the session `dead` is replaced, starting the one replay
   that does so unless it runs already or is done. Returns nil once
   another session is in place, else the :failed result of the request
   that waited under `signal` and `deadline`; a closed client opens no
   other. A session the replay opened for nobody is ended."
  [c dead signal deadline]
  (let [p (promise)
        {:keys [renewal session] :as state}
        (swap! (:state c) #(if (and (= dead (:session %)) (nil? (:renewal %))) (assoc % :renewal p) %))]
    (when (identical? p renewal)
      (aside! c "briko-mcp-session"
              (fn []
                (let [opened (replay! c state)
                      ;; close! or another initialize may have come first
                      [found] (swap-vals! (:state c) #(cond-> %
                                                        (identical? p (:renewal %)) (dissoc :renewal)
                                                        (and opened (= dead (:session %))) (merge opened)))
                      dead? (= dead (:session found))]
                  (deliver p (if dead? (some? opened) (contains? found :session)))
                  (when-not (or dead? (= (:session opened) (:session found)))
                    (abandon! c opened))))))
    (cond
      (not (contains? state :session)) (failed :session-ended 404 :no)
      (= dead session)
      (loop []
        (let [done (deref renewal look-ms ::waiting)]
          (cond
            (true? done) nil
            (false? done) (failed :session-ended 404 :no)
            :else (if-let [why (stopped signal deadline)]
                    (failed why 404 :no)
                    (recur))))))))

(def ^:private handshake
  "The methods that open a session, which no replay repeats."
  #{"initialize" "notifications/initialized"})

(defn- check-exchange!
  "Refuses the arguments of `exchange!` it cannot use."
  [c message {:keys [signal timeout-ms on-message body] :as opts}]
  (check-client! c)
  (when-not (and (map? message) (string? (get message "method")))
    (invalid! "a message is a map with string keys and a \"method\""))
  (when-not (or (nil? opts) (and (map? opts) (every? #{:signal :timeout-ms :on-message :body} (keys opts))))
    (invalid! "an exchange takes :signal, :timeout-ms, :on-message and :body"))
  (when-not (or (nil? signal) (cancel/token? signal))
    (invalid! ":signal must be a briko.mcp.cancel token" {:option :signal}))
  (when-not (or (nil? timeout-ms) (timeout? timeout-ms))
    (invalid! ":timeout-ms must be a positive int" {:option :timeout-ms}))
  (when-not (or (nil? on-message) (fn? on-message))
    (invalid! ":on-message must be a function" {:option :on-message}))
  (when-not (or (nil? body) (bytes? body))
    (invalid! ":body must be a byte array" {:option :body})))

(defn exchange!
  "Sends `message`, one whole JSON-RPC request or notification with
   string keys, and returns its result as the namespace doc describes it;
   a notification the server took ends as {:accepted true :status n}.

   An `initialize` that succeeds makes its session and revision those of
   every later legacy message, and is kept to be replayed once that
   session ends.

   `opts`:
   - :body, the bytes `message` was read from, sent as they are; without
     it the message is written by briko.json;
   - :signal, a briko.mcp.cancel token that ends the exchange;
   - :timeout-ms, its deadline over every attempt, the client's
     :timeout-ms unless given; a `subscriptions/listen` has none unless
     it is given here;
   - :on-message, `(fn [message text])`, called on this thread with each
     notification that arrives before the response, parsed and as text.
     What it throws leaves this function.

   Arguments of another kind are refused with ::invalid-arguments."
  ([c message] (exchange! c message nil))
  ([c message {:keys [signal timeout-ms on-message body] :as opts}]
   (check-exchange! c message opts)
   (let [^String written (when-not body (mcp/write-json message))
         body (or body (.getBytes written StandardCharsets/UTF_8))
         ;; as the server reads it, so the headers name what the body holds
         message (if written (mcp/read-json written {:max-message-bytes largest-body}) message)
         _ (when (= ::mcp/unreadable message)
             (invalid! "the message nests deeper than a server reads"))
         method (get message "method")
         era (if (mcp/modern? message nil) :modern :legacy)
         endless? (= "subscriptions/listen" method)
         deadline (deadline-of c (or timeout-ms (when-not endless? (:timeout-ms (:options c)))))
         call {:era era :signal signal :deadline deadline :on-message on-message :endless? endless?}]
     (loop [renewed? false
            authorized? false]
       (let [{:keys [session] :as state} @(:state c)
             named (when (and (= :legacy era) (not= "initialize" method)) (select-keys state [:session :version]))
             [r authorized?] (post-authorized! c message body
                                               (assoc call :session named :authorized? authorized? :retry (when renewed? 404)))]
         (cond
           (and (= 404 (:status r)) (:session named) (not renewed?) (not (handshake method))
                (not (#{:timeout :cancelled} (:failed r))))
           (or (renew! c session signal deadline) (recur true authorized?))

           (and (= "initialize" method) (get-in r [:response "result"]))
           (if-let [opened (session-of r)]
             (do (reset! (:state c) (assoc opened :initialize {:message message :body body}))
                 r)
             (failed :invalid-response (:status r) :unknown))

           (and renewed? (= 404 (:status r)) (= :http-status (:failed r)))
           (assoc r :failed :session-ended)

           :else
           (do (when (and (= :legacy era) (#{:timeout :cancelled} (:failed r)) (= :unknown (:ran r))
                          (some? (get message "id")) (not= "initialize" method))
                 (announce-cancel! c (get message "id") named))
               r)))))))

;; Requests by method

(defn- modern-client?
  "Whether the client speaks a modern revision."
  [c]
  (some? (some #{(:version (:options c))} mcp/modern-versions)))

(defn- with-meta-fields
  "`params` with the `_meta` a modern request carries, where they do not
   name it themselves."
  [c params]
  (if (modern-client? c)
    (let [{:keys [version capabilities client-info]} (:options c)
          own (or (get params "_meta") (get params :_meta))]
      (-> params
          (dissoc :_meta)
          (assoc "_meta" (merge (cond-> {mcp/meta-protocol-version version
                                         mcp/meta-client-capabilities capabilities}
                                  client-info (assoc mcp/meta-client-info client-info))
                                own))))
    params))

(defn request!
  "Sends a request for `method` with `params`, a map or nil, in the
   client's :version, under an id of its own, and returns its result as
   the namespace doc describes it. `opts` are :signal, :timeout-ms and
   :on-message, as `exchange!` takes them."
  ([c method params] (request! c method params nil))
  ([c method params opts]
   (check-client! c)
   (when-not (and (string? method) (or (nil? params) (map? params)))
     (invalid! "a request takes a method name and a map of params"))
   (when (contains? opts :body)
     (invalid! "a request writes its own :body" {:option :body}))
   (let [params (with-meta-fields c params)]
     (exchange! c (cond-> {"jsonrpc" "2.0" "id" (swap! (:ids c) inc) "method" method}
                    params (assoc "params" params))
                opts))))

(defn notify!
  "Sends the notification `method` with `params`, a map or nil. Returns
   {:accepted true :status n}, or a :failed result."
  [c method params]
  (check-client! c)
  (when-not (and (string? method) (or (nil? params) (map? params)))
    (invalid! "a notification takes a method name and a map of params"))
  (let [params (with-meta-fields c params)]
    (exchange! c (cond-> {"jsonrpc" "2.0" "method" method} params (assoc "params" params)))))

(declare close!)

(defn connect!
  "Opens the session of a legacy revision: `initialize` with the
   client's :version, :capabilities and :client-info, then
   `notifications/initialized`, each within :initialize-timeout-ms.
   Returns the result of `initialize`, or the :failed result of the step
   that failed. A server that answers with a legacy revision of its own
   is spoken to in that one, and one that answers with a revision
   briko.mcp does not know fails as :invalid-response.

   A modern revision has no handshake: nothing is sent, and nil is
   returned. A legacy client without :client-info is refused with
   ::invalid-arguments."
  [c]
  (check-client! c)
  (when-not (modern-client? c)
    (let [{:keys [version capabilities client-info initialize-timeout-ms]} (:options c)
          limits {:timeout-ms initialize-timeout-ms}]
      (when-not client-info
        (invalid! "connect! needs the client's :client-info" {:option :client-info}))
      (let [r (request! c "initialize" {"protocolVersion" version "capabilities" capabilities "clientInfo" client-info} limits)
            chosen (get-in r [:response "result" "protocolVersion"])]
        (cond
          (nil? chosen) r
          (not-any? #{chosen} mcp/legacy-versions) (do (close! c) (failed :invalid-response (:status r) :unknown))
          :else (let [noted (exchange! c initialized limits)]
                  (if (:failed noted) noted r)))))))

(defn- settle!
  "Waits until the threads of `aside!` are done or `deadline` passed."
  [c deadline]
  (loop []
    (when-let [done (first @(:asides c))]
      (when-not (stopped nil deadline)
        (deref done look-ms nil)
        (recur)))))

(defn close!
  "Ends the legacy session, if there is one, with a DELETE the server may
   refuse and whose answer is ignored. Cancellations still being sent go
   out first, and a session that a replay is opening is ended too. All of
   it, the header function included, gets at most 2 s. Returns nil."
  [c]
  (check-client! c)
  (let [[{:keys [session] :as state}] (swap-vals! (:state c) dissoc :session)
        deadline (deadline-of c close-ms)]
    ;; half of the time, so a server that takes no cancellation still
    ;; sees the DELETE
    (settle! c (deadline-of c (quot (long close-ms) 2)))
    (when session
      (aside! c "briko-mcp-close" #(end-session! c (select-keys state [:session :version]) deadline)))
    (settle! c deadline)
    nil))
