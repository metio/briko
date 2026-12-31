;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-upstream-fixture
  "Upstream MCP servers for the tests of briko.mcp.client and
   briko.mcp.proxy, over briko.http.fake-server: scripted ones, and a
   whole briko.mcp server behind briko.mcp.http."
  (:require [briko.http.fake-server :as fake-server]
            [briko.json :as json]
            [briko.mcp :as mcp]
            [briko.mcp.http :as mcp-http]
            [clojure.string :as str])
  (:import (java.io OutputStream)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def modern (first mcp/modern-versions))

(defn message
  "The JSON-RPC message a recorded request carries, or nil."
  [request]
  (when (seq (:body request)) (json/parse-string (:body request))))

(defn sent
  "The methods of the messages `server` received, in order; :delete for a
   DELETE and :response for a response."
  [server]
  (mapv #(if (= "DELETE" (:method %)) :delete (get (message %) "method" :response)) (fake-server/requests server)))

(defn json-answer
  "A response carrying `m` as JSON."
  ([m] (json-answer 200 m))
  ([status m] {:status status :headers {"Content-Type" "application/json"} :body (json/write-string m)}))

(defn result
  "A response carrying the result `r` for the request in `request`."
  [request r]
  (json-answer {:jsonrpc "2.0" :id (get (message request) "id") :result r}))

(defn write!
  "Writes the text `s` to `out` and flushes."
  [^OutputStream out ^String s]
  (.write out (.getBytes s StandardCharsets/UTF_8))
  (.flush out))

(defn event
  "`m`, a message or its text, as one event."
  [m]
  (str "data: " (if (string? m) m (json/write-string m)) "\n\n"))

(defn stream
  "A response whose event stream `(f out)` writes."
  [f]
  {:write (fn [out]
            (write! out "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream; charset=utf-8\r\nConnection: close\r\n\r\n")
            (f out))})

(defn handshake
  "The answer of a legacy server to the handshake and to a DELETE, with
   the session id `sid` (none when nil), or nil for any other request."
  ([request sid] (handshake request sid "2025-11-25"))
  ([request sid version]
   (let [{:strs [method]} (message request)]
     (cond
       (= "DELETE" (:method request)) {:status 204}
       (= "initialize" method)
       (cond-> (result request {:protocolVersion version :capabilities {} :serverInfo {:name "up" :version "1"}})
         sid (assoc-in [:headers "Mcp-Session-Id"] sid))
       (str/starts-with? (str method) "notifications/") {:status 202}))))

(defn endpoint
  "A script answering through briko.mcp.http/handler for `server`, a
   briko.mcp server, with the options `opts` of that handler."
  [server opts]
  (let [answer (mcp-http/handler server (merge {:guard (constantly nil)} opts))]
    (fn [{:keys [method headers body-bytes]}]
      (update (answer {:method method :headers headers :body body-bytes}) :status #(or % 200)))))

(defn await!
  "Waits up to 5 s until (pred) holds and returns whether it did."
  [pred]
  (let [until (+ (System/nanoTime) 5000000000)]
    (loop []
      (cond (pred) true
            (< until (System/nanoTime)) false
            :else (do (Thread/sleep 5) (recur))))))
