;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-http-test
  (:require [briko.loopback :as loopback]
            [briko.mcp :as mcp]
            [briko.mcp.http :as http]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io ByteArrayInputStream)))

(def ^:private server
  (mcp/server {:server-info {:name "demo" :version "1"}
               :features [(mcp/tools [{:name "echo" :inputSchema {:type "object" :properties {:text {:type "string"}}}
                                       :call (fn [args _] {:text (get args "text")})}])]}))

(def ^:private token "0123456789abcdef0123456789abcdef")

(def ^:private cfg (loopback/config {:host "127.0.0.1" :port 7777 :max-body-bytes 1000}))

(defn- guard
  "The guard of a loopback server on 127.0.0.1:7777 with a bearer token."
  [request]
  (or (loopback/guard cfg request) (loopback/bearer-refusal token request)))

(def ^:private good-headers {"host" "127.0.0.1:7777" "authorization" (str "Bearer " token)})

(defn- post
  ([body] (post body nil nil))
  ([body headers opts]
   (http/exchange server {:method "POST" :headers (merge good-headers headers) :body body}
                  (merge {:guard guard :max-message-bytes 1000} opts))))

(def ^:private ^String ping "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}")

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28"
   "io.modelcontextprotocol/clientInfo" {"name" "t" "version" "1"}
   "io.modelcontextprotocol/clientCapabilities" {}})

(deftest a-post-is-answered-with-json
  (let [{:keys [status headers body]} (post ping)]
    (is (= 200 status))
    (is (= {"Content-Type" "application/json"} headers))
    (is (= {"jsonrpc" "2.0" "id" 1 "result" {}} (json/parse-string body))))
  (testing "the body as bytes, a stream, a keyword method"
    (is (= 200 (:status (post (.getBytes ping "UTF-8")))))
    (is (= 200 (:status (post (ByteArrayInputStream. (.getBytes ping "UTF-8"))))))
    (is (= 200 (:status (http/exchange server {:method :post :headers good-headers :body ping} {:guard guard}))))))

(deftest the-guard-decides-first
  (doseq [[why headers status] [["foreign host" {"host" "evil.example:7777"} 421]
                                ["foreign origin" {"origin" "http://evil.example"} 403]
                                ["no token" {"authorization" nil} 401]
                                ["wrong token" {"authorization" "Bearer wrong-token-wrong-token-wrong-token"} 401]
                                ["declared too large" {"content-length" "1001"} 413]]]
    (is (= status (:status (post ping headers nil))) why))
  (testing "a refused request never reaches the server, a GET included"
    (is (= 401 (:status (http/exchange server {:method "GET" :headers (dissoc good-headers "authorization")} {:guard guard})))))
  (testing "the guard sees the request as given"
    (let [seen (atom nil)]
      (http/exchange server {:method "POST" :headers {"x" "y"} :body ping} {:guard #(do (reset! seen %) nil)})
      (is (= {:method "POST" :headers {"x" "y"} :body ping} @seen)))))

(deftest only-post-carries-messages
  (doseq [m ["GET" "DELETE" "PUT" :get]]
    (let [r (http/exchange server {:method m :headers good-headers} {:guard guard})]
      (is (= 405 (:status r)) (pr-str m))
      (is (= "POST" (get-in r [:headers "Allow"]))))))

(deftest a-body-over-the-bound-is-413
  (let [big (str "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"params\":{\"x\":\"" (str/join (repeat 1000 "a")) "\"}}")]
    (doseq [body [big (.getBytes big "UTF-8") (ByteArrayInputStream. (.getBytes big "UTF-8"))]]
      (is (= (:too-large loopback/refusals) (post body)) (str (type body)))))
  (testing "negative control: exactly the bound is read"
    (let [body (str "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"," (str/join (repeat 10 " ")) "}")]
      (is (= 200 (:status (post body nil {:max-message-bytes (count body)})))))))

(deftest a-body-that-is-not-utf-8-is-a-parse-error
  (let [bs (byte-array (concat (.getBytes "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"p" "UTF-8") [(unchecked-byte 0xc3)] (.getBytes "\"}" "UTF-8")))
        {:keys [status body]} (post bs)]
    (is (= 200 status))
    (is (= "invalid-utf8" (get-in (json/parse-string body) ["error" "data" "rule"])))))

(deftest a-notification-is-accepted-without-a-body
  (is (= {:status 202 :headers {} :body ""} (post "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")))
  (testing "a modern notification that fails the header check carries its status"
    (is (= {:status 400 :headers {} :body ""}
           (post (json/generate-string {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" {"_meta" modern-meta}})
                 {"mcp-protocol-version" "2026-07-28" "mcp-method" "other"} nil)))))

(deftest modern-errors-carry-their-http-status
  (let [{:keys [status body]} (post (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" "tools/list" "params" {"_meta" modern-meta}})
                                    {"mcp-protocol-version" "2026-07-28" "mcp-method" "resources/list"} nil)]
    (is (= 400 status))
    (is (= -32020 (get-in (json/parse-string body) ["error" "code"]))))
  (testing "headers as collections, as com.sun.net.httpserver hands them over"
    (is (= 200 (:status (post (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" "tools/list" "params" {"_meta" modern-meta}})
                              {"mcp-protocol-version" ["2026-07-28"] "mcp-method" ["tools/list"]} nil))))))

(deftest a-legacy-initialize-may-start-a-session
  (let [init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-06-18\"}}"
        n (atom 0)
        new-session #(str "s-" (swap! n inc))]
    (is (= "s-1" (get-in (post init nil {:new-session new-session}) [:headers "Mcp-Session-Id"])))
    (is (nil? (get-in (post ping nil {:new-session new-session}) [:headers "Mcp-Session-Id"])) "only initialize")
    (is (nil? (get-in (post (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" "server/discover" "params" {"_meta" modern-meta}})
                            nil {:new-session new-session})
                      [:headers "Mcp-Session-Id"]))
        "a modern request gets no session")
    (is (= 1 @n))
    (is (nil? (get-in (post init) [:headers "Mcp-Session-Id"])) "negative control: without :new-session none")))

(deftest invalid-options-are-refused
  (doseq [opts [{} {:guard "x"} {:guard guard :max-message-bytes 0} {:guard guard :new-session 1} {:guard guard :other 1}]]
    (is (= ::http/invalid-arguments
           (:type (ex-data (try (http/exchange server {:method "POST" :headers good-headers :body ping} opts) nil
                                (catch clojure.lang.ExceptionInfo e e)))))
        (pr-str opts)))
  (is (= ::http/invalid-arguments
         (:type (ex-data (try (post 42) nil (catch clojure.lang.ExceptionInfo e e))))))
  (is (contains? http/refusal-types ::http/invalid-arguments)))
