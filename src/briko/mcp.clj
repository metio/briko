;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp
  "The message layer of a Model Context Protocol server: one JSON-RPC
   message in, the response to it and the HTTP status it calls for out,
   whatever carries the bytes.

   Two eras of the protocol are answered side by side. The legacy
   revisions (`legacy-versions`) open with an `initialize` handshake. The
   modern revisions (`modern-versions`) have no handshake: every request
   names its revision and the client's capabilities in its own `_meta`,
   and is answered from what it carries alone. A message is modern when
   its `_meta` names a protocol version, when its method is
   `server/discover` (which only the modern revisions know), or when the
   HTTP request's `MCP-Protocol-Version` header names a modern revision;
   an `initialize` is always the handshake.

   A server is built by `server` from a map:

   - :server-info, `{:name … :version …}`, required.
   - :instructions, the server instructions, left out when nil.
   - :cache, `{:ttlMs n :cacheScope \"public\"|\"private\"}`, the caching
     hints every cacheable result carries (`cacheable-methods`, and
     `server/discover`); `{:ttlMs 0 :cacheScope \"private\"}` unless
     given, which tells a client to cache nothing.
   - :features, a sequence of features. A feature is a map of
     :capabilities, merged into what both eras announce; :handlers,
     method name to `(fn [params request] result)`; :notifications,
     notification method to `(fn [params request] _)`; and :context,
     `(fn [request params] request)`, which every request passes through
     before its handler, and which may refuse it. `tools` builds the
     feature of a tool registry, briko.mcp.prompts the one of a prompt
     registry, briko.mcp.completion the one of argument completion,
     briko.mcp.logging the one of logging, briko.mcp.inflight the one of
     cancellation, briko.mcp.subscriptions the one of subscriptions, and
     briko.skill-catalog the one of a skill catalog.
   - :capabilities and :handlers, a feature of the server's own.

   `params` is the message's params (string keys, as parsed); `request` is
   `{:era :legacy|:modern :id … :method … :headers … :meta … :session …
   :emit … :signal … :streams? …}`, where :headers is nil on stdio, :meta
   is the params' `_meta`, :session the legacy session's key, :emit the
   transport's way to send a notification about the request (`notify!`,
   `progress!`), :signal its briko.mcp.cancel token (`cancelled?`), and
   :streams? whether the transport can hold the request open as a
   stream while it reads others.
   Two features answering one method or notification are refused when
   the server is built. `ping` is answered without a handler in the legacy
   era (revision 2026-07-28 removed it), and `resources/templates/list`
   (with no templates) when the capabilities name :resources.

   `supported-versions` lists every revision, modern and legacy, in
   `server/discover` and in the UnsupportedProtocolVersionError of a
   modern request naming another. A legacy request over HTTP whose
   MCP-Protocol-Version header names a revision the server does not
   speak answers 400.

   Every list (`list-methods`) answers in one page: no result carries a
   `nextCursor`, so a request naming a cursor names one this server never
   issued and answers -32602. A handler refuses a request with
   `rpc-error!`, which answers with a JSON-RPC error object instead of a
   result. Any other exception, an Error included, answers -32603, so the
   session survives whatever the client sends.

   Notifications (messages without an `id`) never get a response; one runs
   the :notifications handler a feature registered for it, if any. Over
   HTTP the caller answers 202 for one that was
   accepted; a modern notification that fails the `_meta` or header
   checks carries the status of the refusal.

   Messages are read and written by briko.json. A message, as text or as
   UTF-8 bytes, is exactly one JSON value of RFC 8259 in valid UTF-8, no
   longer than :max-message-bytes in UTF-8 (16 MiB unless the caller sets
   it), nesting at most 64 levels, with no
   key named twice and no number literal over 100 characters; anything
   else answers -32700 with a message and :data naming the rule it broke,
   never the text. Answers are written with every hidden code point
   escaped as \\uXXXX. briko.json resolves cheshire when first used, so
   the namespace loads on the JVM without the dependency; babashka
   carries cheshire, and a native image must require `cheshire.core` and
   `cheshire.factory` where it is built.

   briko.mcp.stdio carries messages over stdin and stdout, and
   briko.mcp.http over a Streamable HTTP endpoint of whatever HTTP server
   the caller runs; both read with `handle-line` and write with
   `write-response`."
  (:require [briko.json :as json]
            [briko.json-schema :as json-schema]
            [briko.mcp.cancel :as cancel]
            [clojure.math :as math]
            [clojure.string :as str])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.charset StandardCharsets)
           (java.util Base64)))

(set! *warn-on-reflection* true)

(def legacy-versions
  "The revisions of the initialize handshake, newest first. initialize
   answers in the client's revision when it is one of them, else in the
   newest, as revision 2025-11-25 negotiates (basic/lifecycle)."
  ["2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05"])

(def modern-versions
  "The revisions without a handshake: every request names its revision
   and the client's capabilities in its own `_meta`."
  ["2026-07-28"])

(def supported-versions
  "Every revision the server speaks, newest first: what `server/discover`
   names as supportedVersions and an UnsupportedProtocolVersionError as
   supported. A dual-era server lists its legacy revisions too, as the
   example of revision 2026-07-28 (basic/versioning) does, so a client
   that also speaks a legacy revision can fall back to initialize."
  (into modern-versions legacy-versions))

(def meta-protocol-version "io.modelcontextprotocol/protocolVersion")
(def meta-client-capabilities "io.modelcontextprotocol/clientCapabilities")
(def meta-client-info "io.modelcontextprotocol/clientInfo")
(def meta-server-info "io.modelcontextprotocol/serverInfo")

(def parse-error -32700)
(def invalid-request -32600)
(def method-not-found -32601)
(def invalid-params -32602)
(def internal-error -32603)
(def header-mismatch
  "A modern Streamable HTTP request whose headers differ from its body."
  -32020)
(def unsupported-version
  "A modern request naming a revision the server does not speak."
  -32022)

(def refusal-types
  "Every :type of an ex-info this namespace throws or hands to a tool's
   :refusal function. ::invalid-arguments refuses a call of this API
   with arguments it cannot take; ::invalid-tool-arguments refuses a
   `tools/call` whose arguments do not fit the tool's input schema, and
   its data names the tool, the :parameter and the :reason
   (::unknown-parameter, ::missing-parameter, ::wrong-type,
   ::unsafe-integer for an integer mirrored into an Mcp-Param header
   beyond plus or minus 2^53-1, or
   ::schema for a value that breaks a keyword nested deeper, whose data
   also carries the briko.json-schema :errors)."
  #{::invalid-arguments ::invalid-tool-arguments})

(def list-methods
  "The methods that list something. Each answers in one page, and a
   request naming a cursor answers -32602."
  #{"tools/list" "prompts/list" "resources/list" "resources/templates/list" "skills/list"})

(def cacheable-methods
  "The methods whose result carries the server's :cache hints: those
   revision 2026-07-28 requires them on, beside `server/discover`, and
   the Skills extension's two reads."
  #{"tools/list" "prompts/list" "resources/list" "resources/templates/list" "resources/read"
    "skills/list" "skills/get"})

(def default-cache
  "The caching hints of a server that names none: stale at once, and
   never shared between callers."
  {:ttlMs 0 :cacheScope "private"})

;; Errors

(defn rpc-error!
  "Answers the request being handled with the JSON-RPC error `code`.
   `opts`: :data, the error's data; :status, the HTTP status a modern
   request answers with (200 by default). A legacy request always
   answers 200."
  ([code message] (rpc-error! code message nil))
  ([code message {:keys [data status]}]
   (throw (ex-info message {::code code ::data data ::status (or status 200)}))))

(defn rpc-error?
  "Whether e was thrown by `rpc-error!`."
  [e]
  (some? (::code (ex-data e))))

(defn- error-object
  "A JSON-RPC error response for `id` with `code` and `message`, and
   `data` when it is not nil."
  [id code message data]
  {:jsonrpc "2.0" :id id
   :error (cond-> {:code code :message message} (some? data) (assoc :data data))})

(defn- result-object
  "A JSON-RPC result response for `id` carrying `r`."
  [id r]
  {:jsonrpc "2.0" :id id :result r})

;; JSON

(def defaults
  "The options `handle-line` and `read-json` use where the
   caller gives none.

   - :max-message-bytes, the longest message in UTF-8 bytes: 16 MiB."
  {:max-message-bytes 16777216})

(defn- options
  "`opts` merged over `defaults`, refusing a key outside `allowed` and a
   :max-message-bytes that is no positive int below Integer/MAX_VALUE."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (throw (ex-info "the options must be a map" {:type ::invalid-arguments})))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (throw (ex-info (str "unknown options " (pr-str (vec unknown)))
                    {:type ::invalid-arguments :unknown (vec unknown)})))
  (let [opts (merge defaults opts)
        limit (:max-message-bytes opts)]
    (when-not (and (int? limit) (< 0 (long limit) Integer/MAX_VALUE))
      (throw (ex-info ":max-message-bytes must be a positive int below Integer/MAX_VALUE"
                      {:type ::invalid-arguments :option :max-message-bytes})))
    opts))

(defn- read-message
  "The JSON value `s` holds, or the briko.json refusal of it. `s` is a
   String or a byte array of UTF-8, which is refused unless it is valid
   UTF-8."
  [s max-message-bytes]
  (try
    (if (bytes? s)
      (json/parse-bytes s {:max-bytes max-message-bytes})
      (json/parse-string s {:max-bytes max-message-bytes}))
    (catch ExceptionInfo e
      (if (json/refusal? e) e (throw e)))))

(defn- parse-error-answer
  "The -32700 answer to a message briko.json refused. The message and
   :data name the rule (`rule`, and :line and :column where the refusal
   has them); neither quotes the text."
  [message rule position]
  {:response (error-object nil parse-error (str "parse error: " message)
                           (merge {:rule rule} (select-keys position [:line :column])))
   :status 200})

(defn read-json
  "The single JSON value `s` holds, or ::unreadable when briko.json
   refuses it: not exactly one value, longer than :max-message-bytes,
   or breaking one of its rules (see the namespace doc). `opts`:
   :max-message-bytes."
  ([s] (read-json s nil))
  ([s opts]
   (let [msg (read-message s (:max-message-bytes (options opts #{:max-message-bytes})))]
     (if (instance? Throwable msg) ::unreadable msg))))

(defn write-json
  "x as a JSON string, written by briko.json/write-string: hidden code
   points escaped, and a map whose keys print to one name refused with
   that namespace's ex-info."
  [x]
  (json/write-string x))

(defn write-response
  "A response as handle-message returns it, as one line of JSON. A
   response briko.json refuses to write (keys that print to one name, a
   value nested deeper than it prints, a value JSON cannot encode)
   becomes a -32603 error for the same id, naming the rule."
  [response]
  (try
    (json/write-string response)
    (catch ExceptionInfo e
      (if (json/refusal? e)
        (json/write-string
         (error-object (:id response) internal-error
                       (str "internal error: the response cannot be written as JSON: " (ex-message e))
                       {:rule (name (:type (ex-data e)))}))
        (throw e)))))

;; Headers

(defn- one-header
  "The value of header h (lower-case): a string as it is, a collection
   only when it holds exactly one value. A header sent twice is treated
   as missing."
  [headers h]
  (let [v (get headers h)]
    (cond
      (string? v) v
      (and (coll? v) (= 1 (count v)) (string? (first v))) (first v)
      :else nil)))

(defn header-value
  "A mirrored header value as the client meant it: the Base64 sentinel
   form `=?base64?…?=` decoded, anything else as sent. An undecodable
   sentinel is ::undecodable, which equals no parameter."
  [v]
  (if-let [[_ b64] (and (string? v) (re-matches #"=\?base64\?([A-Za-z0-9+/]*={0,2})\?=" v))]
    (try (String. (.decode (Base64/getDecoder) ^String b64) StandardCharsets/UTF_8)
         (catch IllegalArgumentException _ ::undecodable))
    v))

(defn encode-header-value
  "The string `v` as the value of a mirrored header, which
   `header-value` reads back as v: v itself where a header can carry it
   unchanged, else the Base64 sentinel form of its UTF-8 bytes. That form
   is used for an empty value, for one with a character outside printable
   ASCII, for one that begins or ends with a space, which HTTP strips,
   and for one that looks like the sentinel form itself."
  [v]
  (when-not (string? v)
    (throw (ex-info "a header value is a string" {:type ::invalid-arguments})))
  (if (and (re-matches #"[\x21-\x7E](?:[\x20-\x7E]*[\x21-\x7E])?" v)
           (not (str/starts-with? v "=?base64?")))
    v
    (str "=?base64?" (.encodeToString (Base64/getEncoder) (.getBytes ^String v StandardCharsets/UTF_8)) "?=")))

(def ^:private named-param
  {"tools/call" "name" "resources/read" "uri" "prompts/get" "name"})

(defn mirrored-headers
  "The headers a client sends with the modern message `msg` (string
   keys, as parsed) over Streamable HTTP, a map from name to value:
   MCP-Protocol-Version from its `_meta`, Mcp-Method, and Mcp-Name for a
   method that names a tool, a resource or a prompt. A value the message
   lacks, or holds as anything but a string, gets no header, and the
   server refuses the message for it. Headers of annotated tool
   parameters (Mcp-Param) are not among them."
  [{:strs [method params]}]
  (let [params (if (map? params) params {})
        version (get-in params ["_meta" meta-protocol-version])
        field (named-param method)
        named (when field (get params field))]
    (cond-> {}
      (string? version) (assoc "MCP-Protocol-Version" version)
      (string? method) (assoc "Mcp-Method" method)
      (string? named) (assoc "Mcp-Name" (encode-header-value named)))))

(defn- header-text?
  "Whether a header value holds only what RFC 9110 lets a field value
   carry: visible ASCII, space and horizontal tab. A value outside it is
   one a client had to send in the Base64 sentinel form."
  [v]
  (or (nil? v) (some? (re-matches #"[\t\x20-\x7E]*" v))))

(defn- check-headers!
  "The Streamable HTTP rule of the modern revisions: the version, method
   and name the body carries must stand in the headers, unchanged, so
   nothing that routes on the headers sees another request than the one
   that runs."
  [headers method params version]
  (let [mismatch #(rpc-error! header-mismatch (str "header mismatch: " %) {:status 400})]
    (doseq [h ["mcp-protocol-version" "mcp-method" "mcp-name"]]
      (when-not (header-text? (one-header headers h))
        (mismatch (str h " holds a character a header value may not carry"))))
    (when-not (= version (one-header headers "mcp-protocol-version"))
      (mismatch "MCP-Protocol-Version must equal the request's protocol version"))
    (when-not (= method (one-header headers "mcp-method"))
      (mismatch "Mcp-Method must equal the request's method"))
    (when-let [field (named-param method)]
      (when-not (= (get params field) (header-value (one-header headers "mcp-name")))
        (mismatch (str "Mcp-Name must equal params." field))))))

;; Eras

(defn- check-legacy-header!
  "The Streamable HTTP rule of the legacy revisions from 2025-06-18: a
   request whose MCP-Protocol-Version header names no revision the
   server speaks answers 400 (basic/transports of 2025-11-25). A request
   without the header is one of revision 2025-03-26, which had none."
  [headers]
  (let [v (get headers "mcp-protocol-version")]
    (when (and (some? v) (not-any? #{(one-header headers "mcp-protocol-version")} supported-versions))
      (throw (ex-info "invalid request: unsupported MCP-Protocol-Version"
                      {::code invalid-request ::data {:supported supported-versions} ::status 400 ::any-era true})))))

(defn modern?
  "Whether a parsed message is a request of a modern revision. `headers`
   are the HTTP request's (lower-case names), nil on stdio."
  [{:strs [method params]} headers]
  (and (not= "initialize" method)
       (or (= "server/discover" method)
           (and (map? params) (some? (get-in params ["_meta" meta-protocol-version])))
           (boolean (some #{(one-header headers "mcp-protocol-version")} modern-versions)))))

(defn- answer
  "The result of a method both eras answer, or ::unknown. A list refuses
   a cursor before its handler runs, and a cacheable result gets the
   server's caching hints where it names none of its own. `ping` is
   answered in the legacy era only: revision 2026-07-28 removed it."
  [{:keys [handlers cache]} method params request]
  (if-let [f (get handlers method)]
    (do
      (when (and (list-methods method) (some? (get params "cursor")))
        (rpc-error! invalid-params "invalid cursor: this server answers every list in one page"))
      (let [r (f params request)]
        (if (and (cacheable-methods method) (map? r))
          (merge cache r)
          r)))
    (if (and (= "ping" method) (= :legacy (:era request))) {} ::unknown)))

(defn- modern-result
  "Result `r` as a modern revision answers it: with a resultType
   (complete unless `r` names one) and the server's info in `_meta`."
  [server r]
  (-> r
      (update :resultType #(or % "complete"))
      (assoc-in [:_meta meta-server-info] (:server-info server))))

(defn- check-modern!
  "Refuses a modern request whose `_meta` lacks the protocol version or
   the client capabilities (-32602), names a revision the server does
   not speak (-32022), or, over HTTP, whose mirrored headers differ from
   its body (-32020); each with status 400."
  [method params headers]
  (let [version (get-in params ["_meta" meta-protocol-version])]
    (when-not (string? version)
      (rpc-error! invalid-params (str "the request's _meta needs " meta-protocol-version) {:status 400}))
    (when-not (some #{version} modern-versions)
      (rpc-error! unsupported-version "Unsupported protocol version"
                  {:data {:supported supported-versions :requested version} :status 400}))
    (when-not (map? (get-in params ["_meta" meta-client-capabilities]))
      (rpc-error! invalid-params (str "the request's _meta needs " meta-client-capabilities) {:status 400}))
    (when headers (check-headers! headers method params version))))

(defn- modern
  "The response to a modern request: `server/discover` from the server
   map, any other method from its handler, -32601 with status 404 for a
   method no handler answers."
  [server id method params request]
  (if (= "server/discover" method)
    (result-object id (modern-result server
                                     (cond-> (merge (:cache server)
                                                    {:supportedVersions supported-versions
                                                     :capabilities (:capabilities server)})
                                       (:instructions server) (assoc :instructions (:instructions server)))))
    (let [r (answer server method params request)]
      (when (= ::unknown r)
        (rpc-error! method-not-found (str "method not found: " method) {:status 404}))
      (result-object id (modern-result server r)))))

(defn- legacy
  "The response to a legacy request: `initialize` in the client's
   revision when the server speaks it, else the newest, any other method
   from its handler, -32601 for a method no handler answers."
  [server id method params request]
  (if (= "initialize" method)
    (result-object id (cond-> {:protocolVersion (let [asked (get params "protocolVersion")]
                                                  (if (some #{asked} legacy-versions) asked (first legacy-versions)))
                               :capabilities (:capabilities server)
                               :serverInfo (:server-info server)}
                        (:instructions server) (assoc :instructions (:instructions server))))
    (let [r (answer server method params request)]
      (when (= ::unknown r)
        (rpc-error! method-not-found (str "method not found: " method)))
      (result-object id r))))

(def ^:private never
  "The token of a request no one can cancel."
  (cancel/token))

(defn- notify-features
  "Runs the :notifications handler of `method`, if a feature registered
   one. A notification is answered nothing, so whatever the handler
   throws is dropped."
  [server method params request]
  (when-let [f (get (:notifications server) method)]
    (try (f params request)
         ;; Notifications are fire and forget: no failure may reach the client.
         #_{:splint/disable [lint/catch-throwable]}
         (catch Throwable _ nil))))

(defn classify
  "What a parsed message is, for a transport deciding how to run it:
   `{:kind :request :id id :method m}` for a request with a valid id,
   `{:kind :notification :method m}` for a notification, and
   `{:kind :other}` for anything else, which handle-message answers at
   once."
  [msg]
  (let [{:strs [jsonrpc id method]} (when (map? msg) msg)]
    (cond
      (not (and (= "2.0" jsonrpc) (string? method))) {:kind :other}
      (not (contains? msg "id")) {:kind :notification :method method}
      (or (string? id) (integer? id)) {:kind :request :id id :method method}
      :else {:kind :other})))

(defn cancelled?
  "Whether the request a handler runs for has been cancelled: by its
   client, by its deadline or by its transport closing. A handler that
   runs long reads it between steps and returns early; what it returns
   then is dropped."
  [request]
  (cancel/cancelled? (or (:signal request) never)))

(defn notify!
  "Sends the notification `method` with `params` about the request a
   handler runs for, through the transport's :emit: on its SSE response
   stream over Streamable HTTP, on stdout over stdio. Returns whether it
   was sent: never once the request is cancelled, and never where the
   transport cannot carry it."
  [request method params]
  (boolean (and (not (cancelled? request))
                ((or (:emit request) (constantly false)) {:jsonrpc "2.0" :method method :params params}))))

(defn progress!
  "Sends `notifications/progress` for the request a handler runs for,
   when its `_meta` carries a progressToken (a string or an integer), as
   revisions 2025-11-25 and 2026-07-28 define progress. `progress` is a
   number that must exceed the last one sent for the request; `opts`:
   :total, a number, and :message, a string. Returns whether it was
   sent: never without a token, for a progress that does not increase,
   or once the request is cancelled. Several threads of one request may
   call it: the request's check, send and record run under one lock, so
   the values sent stay strictly increasing."
  ([request progress] (progress! request progress nil))
  ([request progress {:keys [total message]}]
   (let [token (get (:meta request) "progressToken")
         last-sent (::progress request)]
     (when-not (and (number? progress) (or (nil? total) (number? total)) (or (nil? message) (string? message)))
       (throw (ex-info "progress! takes a number, and a number :total and string :message" {:type ::invalid-arguments})))
     (letfn [(send! []
               (boolean
                (and (or (string? token) (integer? token))
                     (or (nil? last-sent) (nil? @last-sent) (< (double @last-sent) (double progress)))
                     (notify! request "notifications/progress"
                              (cond-> {:progressToken token :progress progress}
                                total (assoc :total total)
                                message (assoc :message message)))
                     (do (when last-sent (vreset! last-sent progress)) true))))]
       ;; Held across the send as well: a claim alone would keep the
       ;; record increasing while two sends cross on the wire.
       (if last-sent (locking last-sent (send!)) (send!))))))

(defn- valid-id?
  "Whether `id` is an id a request may carry: a string or an integer."
  [id]
  (or (string? id) (integer? id)))

(defn- response-object?
  "Whether a parsed message is a JSON-RPC response a client sends, to a
   request of the server: an id and exactly one of result and error, and
   no method. It is never answered."
  [msg]
  (and (map? msg)
       (= "2.0" (get msg "jsonrpc"))
       (contains? msg "id")
       (not (contains? msg "method"))
       (not= (contains? msg "result") (contains? msg "error"))))

(def ^:private batching-versions
  "The revisions whose clients may send a JSON-RPC batch. Revision
   2025-06-18 removed batches (changelog of 2025-06-18)."
  #{"2025-03-26" "2024-11-05"})

(defn- batch-allowed?
  "Whether a batch may arrive with `headers`: on stdio, without the
   MCP-Protocol-Version header (revision 2025-03-26 sends none), or
   under a header naming a batching revision."
  [headers]
  (or (nil? (get headers "mcp-protocol-version"))
      (contains? batching-versions (one-header headers "mcp-protocol-version"))))

(defn- handle-one
  "handle-message for a message that is neither a batch nor a response."
  [server msg {:keys [headers emit signal session streams?]}]
  (if-not (map? msg)
    {:response (error-object nil invalid-request "invalid request: not a JSON object" nil) :status 200}
    (let [{:strs [id method params]} msg
          notification? (and (not (contains? msg "id")) (string? method) (= "2.0" (get msg "jsonrpc")))
          era (if (modern? msg headers) :modern :legacy)
          reply-id (when (valid-id? id) id)]
      (try
        (cond
          (not= "2.0" (get msg "jsonrpc"))
          (rpc-error! invalid-request "invalid request: jsonrpc must be \"2.0\"" {:status 400})

          (not (string? method))
          (rpc-error! invalid-request "invalid request: method must be a string" {:status 400})

          (and (not notification?) (not (valid-id? id)))
          (rpc-error! invalid-request "invalid request: id must be a string or an integer" {:status 400})

          (and (contains? msg "params") (not (map? params)))
          (rpc-error! invalid-params "params must be an object" {:status 400})

          :else
          (let [params (or params {})
                meta (get params "_meta")
                request {:era era :id id :method method :headers headers
                         :meta (if (map? meta) meta {})
                         :session session
                         :emit (or emit (constantly false))
                         :signal (or signal never)
                         :streams? (boolean streams?)
                         ::progress (volatile! nil)}]
            (if (= :modern era)
              (check-modern! method params headers)
              (when headers (check-legacy-header! headers)))
            (cond
              notification? (do (notify-features server method params request)
                                {:response nil :status 202})
              :else (let [request (reduce (fn [r f] (f r params)) request (:contexts server))]
                      (if (= :modern era)
                        {:response (modern server id method params request) :status 200}
                        {:response (legacy server id method params request) :status 200})))))
         ;; The protocol boundary: any failure, an Error included, becomes
         ;; a JSON-RPC error answer instead of ending the session.
        #_{:splint/disable [lint/catch-throwable]}
        (catch Throwable e
          (let [{::keys [code data status any-era]} (ex-data e)
                status (if (and code (or any-era (= :modern era))) status 200)]
            (cond
              notification? {:response nil :status (if (= 200 status) 202 status)}
              code {:response (error-object reply-id code (ex-message e) data) :status status}
              :else {:response (error-object reply-id internal-error
                                             (str "internal error: " (or (ex-message e) (.getName (class e))))
                                             nil)
                     :status 200})))))))

(declare handle-message)

(defn- handle-batch
  "`{:response r :status s}` for the JSON-RPC batch `msgs`: r is the
   vector of the answers to its requests in their order, nil when it
   holds only notifications and responses, as JSON-RPC 2.0 batches are
   answered. Each element is handled as handle-message handles a single
   message; an element that is itself an array is refused."
  [server msgs opts]
  (let [answers (into [] (keep (fn [m]
                                 (if (sequential? m)
                                   (error-object nil invalid-request "invalid request: not a JSON object" nil)
                                   (:response (handle-message server m opts)))))
                      msgs)]
    (if (seq answers)
      {:response answers :status 200}
      {:response nil :status 202})))

(defn handle-message
  "`{:response r :status s}` for one parsed JSON-RPC message `msg`
   (string keys, as briko.json reads JSON): r is the response map, nil for
   a notification, and s the HTTP status it calls for. A JSON-RPC
   response the client sends is accepted with r nil and status 202. A
   batch, which revisions 2024-11-05 and 2025-03-26 allow, is answered
   with r the vector of its answers, nil when none of its messages is a
   request; under a header naming a later revision it is refused as a
   message that is no object. `opts`:
   :headers, the HTTP request's headers as lower-case names to a string
   or a collection of strings, nil or absent on stdio; :emit, the
   function a handler sends a notification about its request through
   (see `notify!`), which returns whether it was sent; :signal, the
   briko.mcp.cancel token of the request (see `cancelled?`); :session,
   the key of the legacy session the message arrived on; :streams?,
   whether the transport keeps reading other messages while this request
   runs, so a handler may hold it open as a stream. A transport
   fills them; a caller that leaves them out gets a request whose
   notifications go nowhere and which is never cancelled.

   A notification runs the handler a feature registered for its method
   under :notifications, if any, and is answered nothing whatever that
   handler does. A request passes through every feature's :context
   function before its handler runs."
  ([server msg] (handle-message server msg nil))
  ([server msg opts]
   (cond
     (response-object? msg) {:response nil :status 202}
     (and (sequential? msg) (seq msg) (batch-allowed? (:headers opts))) (handle-batch server msg opts)
     :else (handle-one server msg opts))))

(defn handle-line
  "`{:response r :status s}` for one JSON-RPC message, as a String or as
   a byte array of UTF-8, as handle-message answers it. A message that
   briko.json refuses (see the namespace doc), bytes that are not valid
   UTF-8 included, answers -32700 with a null id. `opts`: :headers,
   :emit, :signal, :session and :streams?, as handle-message takes them;
   :max-message-bytes."
  ([server line] (handle-line server line nil))
  ([server line opts]
   (let [{:keys [max-message-bytes] :as opts} (options opts #{:headers :max-message-bytes :emit :signal :session :streams?})
         msg (read-message line max-message-bytes)]
     (if (instance? Throwable msg)
       (let [data (ex-data msg)]
         (parse-error-answer (ex-message msg) (name (:type data)) data))
       (handle-message server msg (dissoc opts :max-message-bytes))))))

;; Tools

(defn- field
  "The value of a JSON Schema keyword `k` (a string) in schema map `m`,
   whose keys may be keywords or strings; `absent` (nil unless given)
   when `m` holds neither."
  ([m k] (field m k nil))
  ([m k absent]
   (let [v (get m (keyword k) ::absent)]
     (if (= ::absent v) (get m k absent) v))))

(def ^:private json-types
  #{"string" "integer" "number" "boolean" "object" "array" "null"})

(defn- json-type
  "The JSON Schema type name of a parsed JSON value."
  [v]
  (cond
    (nil? v) "null"
    (string? v) "string"
    (boolean? v) "boolean"
    (integer? v) "integer"
    (number? v) "number"
    (map? v) "object"
    (sequential? v) "array"
    :else (.getName (class v))))

(defn- type-names
  "The type names a property schema's `type` keyword allows: one string
   or a collection of them; nil when it names none."
  [prop]
  (let [t (field prop "type")]
    (cond (nil? t) nil (string? t) [t] :else (vec t))))

(defn- fits?
  "Whether value v is of one of the JSON Schema types `types`. An
   integer is a number, and a number with no fraction is an integer, as
   JSON Schema reads them."
  [types v]
  (let [t (json-type v)]
    (boolean (some #(or (= % t)
                        (and (= "number" %) (= "integer" t))
                        (and (= "integer" %) (= "number" t)
                             (Double/isFinite (double v)) (== (double v) (math/rint (double v)))))
                   types))))

(defn- properties
  "The property schemas of an input schema as property name (string) to
   schema."
  [schema]
  (update-keys (or (field schema "properties") {}) name))

(defn- check-tool!
  "Refuses a tool definition `tools` cannot serve: a name outside the
   characters and length the specification asks for, no :call function,
   or an input schema that is no object schema, names an unknown type or
   requires a parameter it does not describe."
  [{tool-name :name :keys [call inputSchema]}]
  (let [bad #(throw (ex-info (str "tool " (pr-str tool-name) ": " %) {:type ::invalid-arguments :tool tool-name}))]
    (when-not (and (string? tool-name) (re-matches #"[A-Za-z0-9_.-]{1,128}" tool-name))
      (bad "a tool name is 1 to 128 of A-Z a-z 0-9 _ . -"))
    (when-not (fn? call) (bad "needs a :call function"))
    (when-not (and (map? inputSchema) (= "object" (field inputSchema "type")))
      (bad "needs an :inputSchema of type object"))
    (let [props (field inputSchema "properties")
          required (field inputSchema "required")]
      (when-not (or (nil? props) (and (map? props) (every? map? (vals props))))
        (bad "properties must map names to schemas"))
      (doseq [[k prop] (properties inputSchema)
              :let [types (type-names prop)]]
        (when-not (and (every? string? types) (every? json-types types))
          (bad (str "property " k " names an unknown type"))))
      (when-not (or (nil? required) (and (sequential? required) (every? (set (keys (properties inputSchema))) required)))
        (bad "required must list described properties")))))

(defn- compile-schema
  "The briko.json-schema validator of the `which` schema of tool
   `tool-name`, refusing with ::invalid-arguments a schema it cannot
   validate completely."
  [tool-name which schema]
  (try (json-schema/compile schema)
       (catch ExceptionInfo e
         (throw (ex-info (str "tool " (pr-str tool-name) ": " which " " (ex-message e))
                         {:type ::invalid-arguments :tool tool-name})))))

(def ^:private header-token #"[!#$%&'*+\-.^_`|~0-9A-Za-z]+")

(def ^:private subschema-keywords
  ["additionalProperties" "items" "not" "prefixItems" "allOf" "anyOf" "oneOf" "$defs"])

(defn- header-params
  "The parameters tool `tool-name` mirrors into Mcp-Param headers: one
   `{:header n :path [k …] :type t}` per `x-mcp-header` of its input
   schema. Refuses with ::invalid-arguments an annotation revision
   2026-07-28 rules out (basic/transports/streamable-http): an empty
   value or one outside the token characters of a header name, a value
   repeated case-insensitively, a property whose type is not exactly one
   of integer, string or boolean, and a property not reachable from the
   root through `properties` alone."
  [tool-name schema]
  (let [bad #(throw (ex-info (str "tool " (pr-str tool-name) ": x-mcp-header " %) {:type ::invalid-arguments :tool tool-name}))
        found (volatile! [])
        walk (fn walk [s path reachable?]
               (when (map? s)
                 (let [h (field s "x-mcp-header" ::absent)]
                   (when-not (= ::absent h)
                     (when-not reachable? (bad "is taken only on a property reached through properties alone"))
                     (when-not (and (string? h) (re-matches header-token h)) (bad "must be a non-empty header name token"))
                     (when-not (#{"integer" "string" "boolean"} (field s "type"))
                       (bad (str h " must annotate a property of type integer, string or boolean")))
                     (vswap! found conj {:header h :path path :type (field s "type")})))
                 (doseq [[k sub] (properties s)] (walk sub (conj path k) reachable?))
                 (doseq [k subschema-keywords
                         :let [sub (field s k)]
                         :when (some? sub)]
                   (cond
                     (and (= "$defs" k) (map? sub)) (run! #(walk % path false) (vals sub))
                     (sequential? sub) (run! #(walk % path false) sub)
                     :else (walk sub path false)))))]
    (walk schema [] true)
    (when-let [twice (some (fn [[n c]] (when (< 1 c) n)) (frequencies (map (comp str/lower-case :header) @found)))]
      (bad (str "names " twice " twice")))
    @found))

(defn- header-string
  "The string an Mcp-Param header carries for argument value `v`: a
   string as it is, an integer in decimal, a boolean as true or false."
  [v]
  (if (boolean? v) (if v "true" "false") (str v)))

(defn- check-param-headers!
  "The Mcp-Param rule of revision 2026-07-28 for a tools/call over HTTP:
   every annotated parameter with a value in `args` must stand in its
   header, Base64 sentinel decoded, as `header-string` writes it, and a
   declared header must hold only the characters a header value may
   carry. Answers -32020 with status 400 otherwise. A parameter that is
   absent or null expects no header."
  [{tool-name :name :keys [header-params]} args headers]
  (doseq [{:keys [header path]} header-params
          :let [h (str "mcp-param-" (str/lower-case header))
                raw (one-header headers h)
                v (get-in args path)
                mismatch #(rpc-error! header-mismatch (str "header mismatch: Mcp-Param-" header " " %) {:status 400})]]
    (when (and (contains? headers h) (nil? raw))
      (mismatch "is sent more than once"))
    (when-not (header-text? raw)
      (mismatch "holds a character a header value may not carry"))
    (when (and (some? v) (not= (header-string v) (header-value raw)))
      (mismatch (str "must equal the argument " (str/join "." path) " of " tool-name)))))

(defn- object-schema?
  "Whether a schema's root says it describes an object, as revision
   2025-11-25 requires of an output schema."
  [schema]
  (= "object" (field schema "type")))

(defn- advertised
  "A tool as tools/list lists it: every key but :call, with an input
   schema that does not say whether it takes other properties saying it
   takes none, as the argument check enforces."
  [tool]
  (-> (dissoc tool :call :input-validator :output-validator :header-params)
      (update :inputSchema #(if (= ::absent (field % "additionalProperties" ::absent))
                              (assoc % :additionalProperties false)
                              %))))

(defn- refuse-arguments!
  "Throws the ::invalid-tool-arguments refusal of a call of `tool-name`
   for `parameter`, with `reason` and `message`."
  [tool-name reason parameter message]
  (throw (ex-info message {:type ::invalid-tool-arguments :reason reason :tool tool-name :parameter parameter})))

(defn- check-arguments!
  "Refuses `args` (string keys) for a tool whose input schema does not
   take them: a parameter it does not describe, unless its
   additionalProperties allows more; a required parameter that is
   absent or null; or a value of another JSON type than its property
   names. Checks in that order, each over the parameters in name order,
   so the refusal is the same on every call, and then every other
   keyword of the input schema through briko.json-schema (::schema). A
   null optional parameter counts as absent."
  [{tool-name :name schema :inputSchema :as tool} args]
  (let [props (properties schema)
        names (sort (keys props))
        takes (if (seq names) (str "; it takes " (str/join ", " names)) "; it takes none")
        extra (field schema "additionalProperties" ::absent)
        open? (not (or (= ::absent extra) (false? extra)))]
    (when-not open?
      (doseq [k (sort (keys args)) :when (not (contains? props k))]
        (refuse-arguments! tool-name ::unknown-parameter k (str tool-name " has no parameter " k takes))))
    (doseq [k (sort (field schema "required")) :when (nil? (get args k))]
      (refuse-arguments! tool-name ::missing-parameter k (str tool-name " needs the parameter " k takes)))
    (doseq [k (sort (keys args))
            :let [v (get args k)
                  types (type-names (get props k))]
            :when (and (some? v) (seq types) (not (fits? types v)))]
      (refuse-arguments! tool-name ::wrong-type k
                         (str tool-name " takes " k " as " (str/join " or " types) ", not " (json-type v))))
    (doseq [{:keys [path type]} (:header-params tool)
            :let [v (get-in args path)]
            :when (and (= "integer" type) (integer? v) (< 9007199254740991 (abs (bigint v))))]
      (refuse-arguments! tool-name ::unsafe-integer (first path)
                         (str tool-name " takes " (str/join "." path) " only within plus or minus 2^53-1, as its header requires")))
    (when-let [[{:keys [path message]} :as errs] (seq (json-schema/errors (:input-validator tool) (into {} (remove (comp nil? val)) args)))]
      (throw (ex-info (str tool-name " takes " (if (seq path) (str/join "." path) "its arguments") ": " message)
                      {:type ::invalid-tool-arguments :reason ::schema :tool tool-name
                       :parameter (first path) :errors (vec errs)})))))

(defn- tool-result
  "The tools/call result of a tool's answer `{:text :structured :error?}`
   for tool `t` in era `era`. Structured content goes in
   `structuredContent`, and, when the tool gave no :text, its JSON goes
   in the text block, which the specification asks of a tool returning
   structured content. A tool with an output schema must return
   structured content that fits it unless it reports a tool error;
   anything else is a server error (-32603), since a client may trust
   the schema. A legacy client sees structured content only when it is
   an object, as revision 2025-11-25 defines it."
  [{tool-name :name :keys [output-validator]} {:keys [text error?] :as answer} era]
  (let [structured? (contains? answer :structured)
        structured (:structured answer)]
    (when (and output-validator (not error?))
      (when-not structured?
        (rpc-error! internal-error (str "internal error: tool " tool-name " returned no structured content for its output schema")))
      (when-let [[{:keys [path message]}] (seq (json-schema/errors output-validator structured))]
        (rpc-error! internal-error (str "internal error: tool " tool-name " returned structured content that does not fit its output schema at "
                                        (if (seq path) (str/join "." path) "the root") ": " message))))
    (let [send? (and structured? (or (= :modern era) (map? structured)))]
      (cond-> {:content [{:type "text" :text (if (and (nil? text) structured?) (json/write-string structured) (str text))}]
               :isError (boolean error?)}
        send? (assoc :structuredContent structured)))))

(defn tools
  "The feature of a tool registry: the `tools` capability and the
   `tools/list` and `tools/call` handlers over `defs`, a sequence of maps
   with :name, :inputSchema and :call, and any other key of a tool
   definition (:title, :description, :annotations, :outputSchema …),
   which tools/list lists as given. A definition is refused with
   ::invalid-arguments when its name is outside 1 to 128 of
   `A-Za-z0-9_.-` or repeats another's, it has no :call, its input
   schema is no object schema, names an unknown type or requires an
   undescribed parameter, or its input or output schema is one
   briko.json-schema cannot validate completely.

   :call is `(fn [arguments request] {:text s :structured v :error? b})`:
   the tool's answer as text, its structured content (any JSON value,
   which must fit the :outputSchema when the tool has one), and whether
   it is a tool error, which the client sees as `isError` in the result
   (see `tool-result`). Revision 2025-11-25 defines an output schema and
   structured content as objects only, so a legacy client is listed the
   :outputSchema only when its root type is object.

   A property of the input schema may carry `x-mcp-header`, which a
   modern client over Streamable HTTP mirrors into an `Mcp-Param-<name>`
   header; the annotation is checked when the tool is defined (see
   `header-params`) and each call over HTTP against its headers (see
   `check-param-headers!`), before the arguments.

   :call runs only once the arguments fit the input schema (see
   `check-arguments!`); arguments that do not are a tool error whose text
   is `(refusal e)` for the ::invalid-tool-arguments ex-info e, its
   message unless `opts` names a :refusal function. A call naming no
   known tool, or carrying arguments that are not an object, answers
   -32602; absent arguments are an empty object."
  ([defs] (tools defs nil))
  ([defs {:keys [refusal] :or {refusal ex-message}}]
   (when-not (sequential? defs)
     (throw (ex-info "tools takes a sequence of tool definitions" {:type ::invalid-arguments})))
   (when-not (fn? refusal)
     (throw (ex-info ":refusal must be a function" {:type ::invalid-arguments})))
   (run! check-tool! defs)
   (when-let [dupe (some (fn [[n c]] (when (< 1 c) n)) (frequencies (map :name defs)))]
     (throw (ex-info (str "two tools are named " dupe) {:type ::invalid-arguments :tool dupe})))
   (let [defs (mapv (fn [{tool-name :name :keys [inputSchema outputSchema] :as t}]
                      (cond-> (assoc t
                                     :input-validator (compile-schema tool-name "input schema" inputSchema)
                                     :header-params (header-params tool-name inputSchema))
                        (contains? t :outputSchema)
                        (assoc :output-validator (compile-schema tool-name "output schema" outputSchema))))
                    defs)
         by-name (zipmap (map :name defs) defs)
         modern-listing (mapv advertised defs)
         legacy-listing (mapv #(cond-> % (not (object-schema? (:outputSchema %))) (dissoc :outputSchema)) modern-listing)]
     {:capabilities {:tools {}}
      :handlers
      {"tools/list" (fn [_ request] {:tools (if (= :modern (:era request)) modern-listing legacy-listing)})
       "tools/call" (fn [params request]
                      (let [tool-name (get params "name")
                            args (get params "arguments" {})
                            tool (when (string? tool-name) (get by-name tool-name))]
                        (cond
                          (not (string? tool-name)) (rpc-error! invalid-params "tools/call needs a tool name")
                          (nil? tool) (rpc-error! invalid-params (str "unknown tool " tool-name))
                          (not (map? args)) (rpc-error! invalid-params "tool arguments must be an object")
                          :else (if-let [e (do (when (and (= :modern (:era request)) (:headers request))
                                                 (check-param-headers! tool args (:headers request)))
                                               (try (check-arguments! tool args) nil
                                                    (catch ExceptionInfo e e)))]
                                  {:content [{:type "text" :text (str (refusal e))}] :isError true}
                                  (tool-result tool ((:call tool) args request) (:era request))))))}})))

;; Servers

(defn- invalid!
  "Throws the ::invalid-arguments refusal with `message`."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(defn- merge-capabilities
  "Capability maps merged key by key, maps within maps merged too, so
   two features may each add an extension."
  [a b]
  (merge-with (fn [x y] (if (and (map? x) (map? y)) (merge-capabilities x y) y)) a b))

(defn- check-feature!
  "Refuses a feature that is no map of :capabilities (a map), :handlers
   and :notifications (method names to functions) and :context (a
   function)."
  [{:keys [capabilities handlers] :as feature}]
  (when-not (and (map? feature) (every? #{:capabilities :handlers :notifications :context} (keys feature)))
    (invalid! "a feature is a map of :capabilities, :handlers, :notifications and :context"))
  (when-not (or (nil? (:notifications feature))
                (and (map? (:notifications feature)) (every? string? (keys (:notifications feature)))
                     (every? fn? (vals (:notifications feature)))))
    (invalid! "a feature's :notifications map method names to functions"))
  (when-not (or (nil? (:context feature)) (fn? (:context feature)))
    (invalid! "a feature's :context is a function"))
  (when-not (or (nil? capabilities) (map? capabilities))
    (invalid! "a feature's :capabilities must be a map"))
  (when-not (or (nil? handlers)
                (and (map? handlers) (every? string? (keys handlers)) (every? fn? (vals handlers))))
    (invalid! "a feature's :handlers map method names to functions")))

(defn- check-cache!
  "Refuses caching hints other than nil or {:ttlMs n :cacheScope s},
   n an int of at least 0 and s public or private."
  [cache]
  (when-not (or (nil? cache)
                (and (map? cache) (= #{:ttlMs :cacheScope} (set (keys cache)))
                     (int? (:ttlMs cache)) (not (neg? (long (:ttlMs cache))))
                     (#{"public" "private"} (:cacheScope cache))))
    (invalid! ":cache is {:ttlMs n :cacheScope s}, n an int of at least 0 and s \"public\" or \"private\"")))

(defn server
  "A server from `opts` (see the namespace doc): the capabilities of
   every feature merged, the handlers, notification handlers and
   contexts of every feature joined, and the caching hints. Refused with
   ::invalid-arguments: a key outside the documented ones, :server-info
   without a :name, instructions that are no string, an invalid :cache
   or feature, and two features answering one method or notification."
  [{:keys [server-info instructions cache capabilities handlers features] :as opts}]
  (when-not (map? opts) (invalid! "a server is built from a map"))
  (when-let [unknown (seq (remove #{:server-info :instructions :cache :capabilities :handlers :features} (keys opts)))]
    (invalid! (str "a server takes no " (str/join ", " (map pr-str unknown)))))
  (when-not (and (map? server-info) (string? (:name server-info)) (not (str/blank? (:name server-info))))
    (invalid! "a server needs :server-info with a :name"))
  (when-not (or (nil? instructions) (string? instructions))
    (invalid! ":instructions must be a string"))
  (when-not (or (nil? features) (sequential? features))
    (invalid! ":features must be a sequence of features"))
  (check-cache! cache)
  (let [all (cons {:capabilities capabilities :handlers handlers} features)
        _ (run! check-feature! all)
        joined (reduce (fn [acc {:keys [handlers]}]
                         (when-let [twice (seq (filter #(contains? acc %) (keys handlers)))]
                           (invalid! (str "two features answer " (str/join ", " (sort twice)))))
                         (merge acc handlers))
                       {} all)
        notifications (reduce (fn [acc {:keys [notifications]}]
                                (when-let [twice (seq (filter #(contains? acc %) (keys notifications)))]
                                  (invalid! (str "two features handle " (str/join ", " (sort twice)))))
                                (merge acc notifications))
                              {} all)
        caps (reduce merge-capabilities {} (keep :capabilities all))
        resources? (or (contains? caps :resources) (contains? caps "resources"))]
    (cond-> {:server-info server-info
             :cache (or cache default-cache)
             :capabilities caps
             :notifications notifications
             :contexts (vec (keep :context all))
             :handlers (cond-> joined
                         (and resources? (not (contains? joined "resources/templates/list")))
                         (assoc "resources/templates/list" (fn [_ _] {:resourceTemplates []})))}
      instructions (assoc :instructions instructions))))
