;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.proxy
  "Serves a Model Context Protocol server that lives behind a Streamable
   HTTP endpoint over stdio: each message a client writes on stdin goes
   to the endpoint through a handler and a header function of the caller,
   and what comes back is written to stdout. A process in the account of
   an agent can so add a credential or a signature the agent's own MCP
   client cannot make.

     (serve {:url \"https://notes.example/mcp\"
             :headers (fn [{:keys [body]}] {\"X-Signature\" (sign body)})
             :handler (request-transform #(merge-meta % {\"example/agent\" \"a1\"}))})

   The era of a message is the client's: the proxy never translates
   between revisions. briko.mcp.client sends the messages, and its
   namespace doc describes the header function, the retries, the replay
   of an ended session and the results.

   The handler. `(fn [ctx message])` runs for every request but
   `initialize`, on a thread of the request's own; message is the parsed
   request with string keys. It returns exactly one of

     {:forward message}   send this request and answer with its response
     {:result r}          answer with the result r; nothing is forwarded
     {:response m}        answer with m, the :response of a `:call`

   or refuses with briko.mcp/rpc-error!, whose code, message and data
   reach the client. The proxy sets the id of the answer. ctx holds

     - :call, `(call message)` or `(call message opts)`, which sends a
       request of the handler's own, `{\"method\" … \"params\" …}`, and
       returns its result as briko.mcp.client describes it, :ran
       included. The proxy gives it an id under a random prefix. `opts`:
       :timeout-ms, and :relay? true to write the notifications that
       arrive for it to the client, which are dropped otherwise; for
       progress the handler puts the client's progressToken into the call.
       A modern call takes the protocol version, the client capabilities
       and the client info from the client's request where its own `_meta`
       does not name them.
     - :signal, the briko.mcp.cancel token of the request. Nothing
       interrupts a handler: a cancelled one goes on, and every later call
       returns :cancelled without sending anything.
     - :era, :legacy or :modern.

   A forwarded message equal to the one received is sent as the bytes
   received. Any other is written anew by briko.json, which reads
   decimals as doubles, so a decimal of more digits than a double holds
   loses them. The protocol version and the client capabilities in
   `_meta` must stay as they were, and `initialize` is neither forwarded
   nor called by a handler. Arguments a handler adds must be named by the
   schema of the tool: a briko.mcp server refuses an unknown one.

   Answers. A response or a notification of the endpoint is written as
   the text it arrived in, so its numbers stay as they are, with line
   breaks between tokens turned into spaces and hidden code points
   escaped as briko.json/escape-hidden does. Notifications of a forwarded
   request come before its response. Answers are written in the order
   requests finish.

   A forwarded request without a response is answered -32603 with a fixed
   message and data naming the :reason, one of briko.mcp.client/failures,
   the HTTP :status and :ran (\"yes\", \"no\" or \"unknown\"). A handler that
   throws, or returns anything else, is answered -32603 with the reason
   \"handler\". These answers quote no exception, no header and no body of a
   response. A JSON-RPC error of the endpoint is a response and reaches
   the client whole, whatever its HTTP status.

   Cancellation. `notifications/cancelled` is not forwarded: it cancels
   the token of the request it names, which ends the calls running for
   it, and nothing more is written for that request. The endpoint may
   still run it. The deadline of a request covers its handler, its header
   functions and every retry, and the client is answered when it passes.

   Bounds. At most :max-requests requests run at once, each holding a
   message of :max-message-bytes a few times over (as bytes, as text and
   as a value), so the defaults allow about 1 GiB, and more where messages
   are made of very many tiny values; a caller whose messages are small
   lowers the limit. A
   `subscriptions/listen` has no deadline and holds one of the requests
   while it is open. It ends when the endpoint closes it, after 2 GiB, or
   after 24.8 days, and the client has to listen again.

   Limits. Responses of the client are dropped, since no request of the
   endpoint reaches it, and those of briko.mcp.client hold: no Mcp-Param
   headers and no GET stream.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.protocol :as protocol]
            [briko.clock :as clock]
            [briko.json :as json]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.client :as client]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.stdio :as stdio]
            [clojure.string :as str])
  (:import (java.util UUID)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def defaults
  "The options of `serve` where the caller gives none, beside :url,
   :headers, :max-message-bytes, :connect-timeout-ms, :idle-timeout-ms,
   :ssl-context, :connect-to, :allow-insecure-http?, :transport and
   :clock, which briko.mcp.client/defaults describes.

   - :handler, the handler (see the namespace doc): forwards unchanged.
   - :port, a briko.mcp.stdio/Port: the process's stdin and stdout.
   - :max-requests, the most requests running at once: 16.
   - :deadline-ms, the deadline of a request: 5 min.
   - :shutdown-ms, how long running requests may finish once stdin
     ended: 1 s.
   - :initialize-timeout-ms, the deadline of `initialize`, of
     `notifications/initialized` and of the replay that opens a new
     session: 20 s. The next line is read once the first two are done.
   - :on-failure, a function of {:stage :reason :error}, called where a
     failure is dropped or answered without its cause: :stage is
     :handler, :headers, :request or :notification, :reason a keyword,
     and :error the exception or nil. An exception of the caller's own
     code may hold a secret, so do not log it unread. What the function
     throws is dropped."
  {:handler nil
   :port nil
   :max-requests 16
   :deadline-ms 300000
   :shutdown-ms 1000
   :initialize-timeout-ms 20000
   :on-failure nil})

(def ^:private client-options
  "The options handed to briko.mcp.client as they are."
  #{:url :headers :max-message-bytes :initialize-timeout-ms :on-failure :connect-timeout-ms :idle-timeout-ms
    :ssl-context :connect-to :allow-insecure-http? :transport :clock})

(def ^:private queued-notifications
  "The most notifications of the client waiting to be sent."
  16)

(def ^:private notification-ms
  "The deadline of a notification of the client."
  10000)

(def ^:private sender-ms
  "How long the notifications still waiting may take once stdin ended."
  1000)

(defn- invalid!
  "Throws the ::invalid-arguments refusal with `message` and `data`."
  ([message] (invalid! message nil))
  ([message data]
   (throw (ex-info message (assoc data :type ::invalid-arguments)))))

;; Handlers

(defn request-transform
  "A handler that forwards `(f message)`, for a transform that needs no
   call of its own."
  [f]
  (when-not (ifn? f)
    (invalid! "request-transform takes a function"))
  (fn [_ message] {:forward (f message)}))

(defn merge-meta
  "The request `message` with the map `m`, string keys, merged into the
   `_meta` of its params. An entry of m replaces one of the same name."
  [message m]
  (when-not (and (map? message) (map? m))
    (invalid! "merge-meta takes a message and a map"))
  (update-in message ["params" "_meta"] merge m))

(def ^:private era-fields
  "The `_meta` fields that decide how a server reads a modern request."
  [mcp/meta-protocol-version mcp/meta-client-capabilities])

(defn- era-of
  "The era of `message`."
  [message]
  (if (mcp/modern? message nil) :modern :legacy))

(defn- meta-of
  "The `_meta` of `message`, a map or nil."
  [message]
  (let [params (get message "params")
        m (when (map? params) (get params "_meta"))]
    (when (map? m) m)))

(defn- request?
  "Whether `m` is what a handler may forward or call: a map with a
   method other than `initialize`, and params that are a map or absent."
  [m]
  (and (map? m) (string? (get m "method")) (not= "initialize" (get m "method"))
       (or (nil? (get m "params")) (map? (get m "params")))))

(defn- caller
  "The :call of the handler's ctx for the client request `message`, run
   under `token`. `emit!` writes the text of a notification to the
   client."
  [c message token emit!]
  (let [prefix (str "briko-" (UUID/randomUUID) "-")
        sent (atom 0)]
    (fn call
      ([m] (call m nil))
      ([m {:keys [timeout-ms relay?] :as opts}]
       (when-not (request? m)
         (invalid! "a call is a map with a \"method\" other than initialize and a map of \"params\""))
       (when-not (or (nil? opts) (and (map? opts) (every? #{:timeout-ms :relay?} (keys opts))))
         (invalid! "a call takes :timeout-ms and :relay?"))
       (let [m (cond-> (assoc (select-keys m ["method" "params"])
                              "jsonrpc" "2.0" "id" (str prefix (swap! sent inc)))
                 (= :modern (era-of message))
                 (update-in ["params" "_meta"] #(merge (select-keys (meta-of message) (conj era-fields mcp/meta-client-info)) %)))]
         (client/exchange! c m (cond-> {:signal token}
                                 timeout-ms (assoc :timeout-ms timeout-ms)
                                 relay? (assoc :on-message (fn [_ text] (emit! text))))))))))

;; Answers

(defn- one-line
  "The JSON `text` of the endpoint as one line for the client. Valid JSON
   holds raw line breaks between tokens only, where a space means the
   same."
  [text]
  (json/escape-hidden (str/replace text #"[\r\n]" " ")))

(defn- failure-text
  "The fixed message for `reason`, one of briko.mcp.client/failures."
  [reason]
  (str "internal error: "
       (case reason
         :unreachable "the endpoint could not be reached"
         :headers "the headers of the request could not be made"
         :unauthorized "the endpoint refused the credential"
         :forbidden "the endpoint forbids the request"
         :session-ended "the session has ended and no new one could be opened"
         :http-status "the endpoint answered with an unexpected HTTP status"
         :rate-limited "the endpoint is limiting requests"
         :tls "the TLS handshake with the endpoint failed"
         :no-response "the endpoint accepted the request without a response"
         :broken "the connection to the endpoint broke"
         :ended-early "the endpoint ended the stream without a response"
         :too-large "the endpoint sent more than the message limit"
         :invalid-response "the endpoint sent no valid response"
         :timeout "the request ran past its deadline"
         :cancelled "the request was cancelled")))

(defn- failure-line
  "The line answering `id` for the :failed result `r`."
  [id {:keys [failed status ran]}]
  (mcp/write-response
   (stdio/error-answer id mcp/internal-error (failure-text failed)
                       (cond-> {:reason (name failed) :ran (name ran)} status (assoc :status status)))))

(defn- handler-line
  "The line answering `id` when the handler failed."
  [id]
  (mcp/write-response (stdio/error-answer id mcp/internal-error "internal error: the handler failed" {:reason "handler"})))

(defn- result-line
  "The line answering `id` with the result `r` of briko.mcp.client, or
   nil for a cancelled request, which is answered nothing."
  [id {:keys [response text failed] :as r}]
  (cond
    text (one-line text)
    response (mcp/write-response {:jsonrpc "2.0" :id id :error (get response "error")})
    (= :cancelled failed) nil
    :else (failure-line id r)))

(defn- refusal-line
  "The line answering `id` with the error of `e`, an exception of
   briko.mcp/rpc-error!."
  [id e]
  (let [{::mcp/keys [code data]} (ex-data e)]
    (mcp/write-response (stdio/error-answer id code (ex-message e) data))))

(defn- response-line
  "The line answering `id` with the JSON-RPC response `m` a handler
   passes on, or nil when `m` is none."
  [id m]
  (when (and (map? m) (not= (contains? m "result") (contains? m "error")))
    (mcp/write-response (if (contains? m "result")
                          {:jsonrpc "2.0" :id id :result (get m "result")}
                          {:jsonrpc "2.0" :id id :error (get m "error")}))))

(defn- report!
  "Hands a failure to `on-failure`, when given, and drops what that
   throws."
  [on-failure stage reason error]
  (when on-failure
    (try (on-failure {:stage stage :reason reason :error error})
         ;; a failing report must not change the answer to the request
         #_{:splint/disable [lint/catch-throwable]}
         (catch Throwable _ nil))))

(defn- forward!
  "Sends `m`, which a handler returned for the request `message` read
   from `body`, and returns the line answering it."
  [c message body m token emit!]
  (let [id (get message "id")]
    (when-not (and (request? m) (= (select-keys (meta-of message) era-fields) (select-keys (meta-of m) era-fields)))
      (invalid! "a handler forwards a request that keeps the protocol version and the client capabilities"))
    (let [m (assoc m "jsonrpc" "2.0" "id" id)]
      (result-line id (client/exchange! c m (cond-> {:signal token :on-message (fn [_ text] (emit! text))}
                                              (= m message) (assoc :body body)))))))

(defn- answer-request
  "The line answering the request `message` read from the bytes `body`,
   or nil when it is answered nothing: runs the handler under `token` and
   does what it returned."
  [{:keys [client handler on-failure]} message body token emit!]
  (let [id (get message "id")]
    (try
      (let [answer (handler {:call (caller client message token emit!) :signal token :era (era-of message)} message)]
        (when-not (and (map? answer) (= 1 (count answer)))
          (invalid! "a handler returns exactly one of :forward, :result and :response"))
        (let [[k v] (first answer)]
          (case k
            :forward (forward! client message body v token emit!)
            :result (mcp/write-response {:jsonrpc "2.0" :id id :result v})
            :response (or (response-line id v) (invalid! "a :response is a JSON-RPC response"))
            (invalid! "a handler returns exactly one of :forward, :result and :response"))))
      ;; The caller's own code: whatever it throws answers this request
      ;; and no other.
      #_{:splint/disable [lint/catch-throwable]}
      (catch Throwable e
        (if (mcp/rpc-error? e)
          (refusal-line id e)
          (do (report! on-failure :handler :handler e)
              (handler-line id)))))))

;; Reading the client

(defn- read-message
  "The message in the bytes `line`, or {::answer a} with the -32700
   answer to a line that holds none."
  [line max-message-bytes]
  (try
    (json/parse-bytes line {:max-bytes max-message-bytes})
    (catch clojure.lang.ExceptionInfo e
      (if (json/refusal? e)
        {::answer (stdio/error-answer nil mcp/parse-error (str "parse error: " (ex-message e))
                                      (merge {:rule (name (:type (ex-data e)))} (select-keys (ex-data e) [:line :column])))}
        (throw e)))))

(defn- response?
  "Whether `message` is a response of the client."
  [message]
  (and (map? message) (not (contains? message "method")) (contains? message "id")
       (or (contains? message "result") (contains? message "error"))))

(defn- unusable
  "The -32600 or -32602 answer to a `message` that is neither a request
   nor a notification the proxy can handle, or nil for one it can."
  [message kind]
  (let [id (when (map? message) (get message "id"))
        id (when (or (string? id) (integer? id)) id)]
    (cond
      (sequential? message) (stdio/error-answer nil mcp/invalid-request "invalid request: batches are not supported" nil)
      (= :other kind) (stdio/error-answer id mcp/invalid-request "invalid request: not a JSON-RPC 2.0 message" nil)
      (and (= :request kind) (contains? message "params") (not (map? (get message "params"))))
      (stdio/error-answer id mcp/invalid-params "params must be an object" nil))))

(defn- start-sender!
  "Starts the thread that sends the client's notifications in order and
   returns {:offer! :stop!}: `(offer! message body)` queues one and
   returns whether there was room, `(stop!)` lets those waiting be sent
   for `sender-ms` and then cancels the one being sent."
  [c clock dropped!]
  (let [queue (LinkedBlockingQueue. (int queued-notifications))
        ending? (volatile! false)
        token (cancel/token {:clock clock})
        send! (fn [[message body]]
                (try
                  (let [r (client/exchange! c message {:body body :timeout-ms notification-ms :signal token})]
                    (when (:failed r) (dropped! (:failed r) nil)))
                  ;; nobody waits for a notification
                  #_{:splint/disable [lint/catch-throwable]}
                  (catch Throwable e (dropped! :headers e))))
        ^Runnable work (bound-fn []
                         (loop []
                           (let [m (.poll queue 25 TimeUnit/MILLISECONDS)]
                             (when m (send! m))
                             (when (or m (not @ending?)) (recur)))))
        thread (doto (Thread. work "briko-mcp-notifications")
                 (.setDaemon true)
                 (.start))]
    {:offer! (fn [message body] (.offer queue [message body]))
     :stop! (fn []
              (vreset! ending? true)
              (.join ^Thread thread (long sender-ms))
              (cancel/cancel! token :closed)
              (.clear queue))}))

(defn- check-options!
  "`opts` over `defaults`, refusing what `serve` does not take. What it
   hands to briko.mcp.client and briko.mcp.inflight is checked there."
  [opts]
  (when-not (map? opts)
    (invalid! "the options must be a map"))
  (when-let [unknown (seq (remove (into client-options (keys defaults)) (keys opts)))]
    (invalid! (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [handler port max-requests deadline-ms shutdown-ms] :as opts} (merge defaults opts)
        positive? #(and (int? %) (< 0 (long %) Integer/MAX_VALUE))]
    (doseq [[k ok? wanted] [[:handler (or (nil? handler) (fn? handler)) "nil or a function"]
                            [:port (or (nil? port) (protocol/implements? stdio/Port port)) "nil or a briko.mcp.stdio/Port"]
                            [:max-requests (positive? max-requests) "a positive int"]
                            [:deadline-ms (positive? deadline-ms) "a positive int"]
                            [:shutdown-ms (positive? shutdown-ms) "a positive int"]]]
      (when-not ok?
        (invalid! (str k " must be " wanted) {:option k})))
    opts))

(defn- open-client
  "The briko.mcp.client of the proxy under `opts`, refusing with this
   namespace's ::invalid-arguments what that refuses."
  [opts]
  (try
    (client/client (assoc (select-keys opts client-options) :timeout-ms (:deadline-ms opts)))
    (catch clojure.lang.ExceptionInfo e
      (if (= ::client/invalid-arguments (:type (ex-data e)))
        (invalid! (ex-message e) (dissoc (ex-data e) :type))
        (throw e)))))

(defn serve
  "Reads one JSON-RPC message per line until the input ends, sends each
   to the endpoint and writes the answers, as the namespace doc describes
   it. `opts` are those of `defaults`; :url is required, and anything
   else, or a value of another kind, is refused with
   ::invalid-arguments.

   A line that holds no JSON message answers -32700, a batch -32600, a
   request beyond :max-requests -32603 with the reason \"busy\", and one
   that reuses the id of a running request -32600. Notifications are sent
   in order from a queue of 16, each within 10 s, so a slow one holds up
   neither a request nor a cancellation; one that finds the queue full or
   cannot be delivered is dropped and reported to :on-failure.

   Once the input ends, running requests get :shutdown-ms to finish and
   are then cancelled, and waiting notifications get one second. The
   cancellations sent to the endpoint and the DELETE that ends the
   session get two seconds more. Nothing is written once serve returns."
  [opts]
  (let [{:keys [port handler max-requests deadline-ms shutdown-ms initialize-timeout-ms on-failure] c :clock :as opts}
        (check-options! opts)
        upstream (open-client opts)
        max-message-bytes (:max-message-bytes (:options upstream))
        proxy {:client upstream :on-failure on-failure :handler (or handler (fn [_ message] {:forward message}))}
        port (or port (stdio/system-port))
        reg (inflight/registry {:max-requests max-requests :deadline-ms deadline-ms :clock c})
        lock (Object.)
        closed? (volatile! false)
        ;; Every write takes the lock and checks closed?, so no line
        ;; follows serve's return.
        write-line! (fn [line] (locking lock (when-not @closed? (stdio/write-line port line))))
        write! (fn [answer] (write-line! (mcp/write-response answer)))
        ;; Request key -> outcome promise, delivered once its answer is
        ;; written.
        pending (atom {})
        dropped! (fn [reason error] (report! on-failure :notification reason error))
        {:keys [offer! stop!]} (start-sender! upstream c dropped!)
        ;; initialize and its notification run on the reading thread: a
        ;; client that writes its whole input at once has its session
        ;; before the next message is sent.
        initialize! (fn [message body]
                      (let [id (get message "id")]
                        (write-line!
                         (try (result-line id (client/exchange! upstream message {:body body :timeout-ms initialize-timeout-ms}))
                              (catch clojure.lang.ExceptionInfo e
                                (if (mcp/rpc-error? e) (refusal-line id e) (throw e)))))))
        initialized! (fn [message body]
                       (try (let [r (client/exchange! upstream message {:body body :timeout-ms initialize-timeout-ms})]
                              (when (:failed r) (dropped! (:failed r) nil)))
                            (catch clojure.lang.ExceptionInfo e
                              (if (mcp/rpc-error? e) (dropped! :headers e) (throw e)))))
        request! (fn [message body {:keys [id method]}]
                   (let [open? (volatile! true)
                         start (fn [token]
                                 (let [emit! (fn [text]
                                               (let [line (one-line text)]
                                                 (locking lock
                                                   (when (and @open? (not (cancel/cancelled? token)))
                                                     (write-line! line)))))]
                                   {:line (answer-request proxy message body token emit!)}))
                         finish (fn [o]
                                  ;; no notification follows the answer
                                  (locking lock (vreset! open? false))
                                  (when-let [line (case (:outcome o)
                                                    :done (:line (:value o))
                                                    :deadline (failure-line id {:failed :timeout :ran :unknown})
                                                    (some-> (stdio/outcome-answer id o) mcp/write-response))]
                                    (write-line! line)))
                         started (inflight/start! reg [nil id] start {:method method :on-outcome finish})]
                     (case started
                       :busy (write! (stdio/error-answer id mcp/internal-error "internal error: too many requests in flight" {:reason "busy"}))
                       :duplicate (write! (stdio/error-answer id mcp/invalid-request "invalid request: a request with this id is in flight" nil))
                       (swap! pending #(assoc (into {} (remove (comp realized? val)) %) [nil id] started)))))
        cancel! (fn [message]
                  (let [params (get message "params")
                        id (when (map? params) (get params "requestId"))]
                    (when (or (string? id) (integer? id))
                      (inflight/cancel! reg [nil id] :cancelled))))
        take! (fn [body]
                (let [message (read-message body max-message-bytes)
                      {:keys [kind method] :as what} (mcp/classify message)]
                  (if-let [answer (or (when (map? message) (::answer message))
                                      (when-not (response? message) (unusable message kind)))]
                    (write! answer)
                    (cond
                      (response? message) (dropped! :response nil)
                      (and (= :request kind) (= "initialize" method)) (initialize! message body)
                      (= :request kind) (request! message body what)
                      (= "notifications/initialized" method) (initialized! message body)
                      (= "notifications/cancelled" method) (cancel! message)
                      (not (offer! message body)) (dropped! :queue-full nil)))))
        next-line (stdio/line-reader port max-message-bytes)]
    (try
      (loop []
        (when-let [line (next-line)]
          (if (= ::stdio/too-long line)
            (write! (stdio/too-long-answer max-message-bytes))
            (take! line))
          (recur)))
      (finally
        (let [clock (clock/of c)
              left (stdio/await-outcomes clock @pending shutdown-ms)]
          (doseq [k (keys left)] (inflight/cancel! reg k :closed))
          (stdio/await-outcomes clock left 100))
        (stop!)
        (client/close! upstream)
        (locking lock (vreset! closed? true))))
    nil))
