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
  (:require [briko.loopback :as loopback]
            [briko.mcp :as mcp]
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
