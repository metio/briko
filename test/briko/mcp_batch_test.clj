;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-batch-test
  "Messages that are not one request: a client's JSON-RPC response,
   which is accepted without an answer, and the JSON-RPC batches of
   revisions 2024-11-05 and 2025-03-26."
  (:require [briko.loopback :as loopback]
            [briko.mcp :as mcp]
            [briko.mcp.http :as http]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]))

(def ^:private server
  (mcp/server {:server-info {:name "demo" :version "1"}
               :features [(mcp/tools [{:name "echo" :inputSchema {:type "object" :properties {:text {:type "string"}}}
                                       :call (fn [args _] {:text (get args "text")})}])]}))

(def ^:private ^String result-response "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}")
(def ^:private ^String error-response "{\"jsonrpc\":\"2.0\",\"id\":\"a\",\"error\":{\"code\":-32601,\"message\":\"no\"}}")
(def ^:private ^String ping-batch "[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}]")

(def ^:private token "0123456789abcdef0123456789abcdef")
(def ^:private cfg (loopback/config {:host "127.0.0.1" :port 7777 :max-body-bytes 1000}))
(defn- guard [request] (or (loopback/guard cfg request) (loopback/bearer-refusal token request)))
(def ^:private good-headers {"host" "127.0.0.1:7777" "authorization" (str "Bearer " token)})

(defn- post [body headers]
  (http/exchange server {:method "POST" :headers (merge good-headers headers) :body body}
                 {:guard guard :max-message-bytes 1000}))

(defn- stdio-answers [in]
  (let [p (fake/port in)]
    (stdio/serve server {:port p})
    (mapv json/parse-string (fake/written p))))

(deftest a-client-response-is-accepted-without-an-answer
  (doseq [line [result-response error-response]]
    (testing line
      (is (= {:response nil :status 202} (mcp/handle-line server line nil)))
      (is (= {:response nil :status 202}
             (mcp/handle-line server line {:headers {"mcp-protocol-version" "2025-11-25"}})))
      (let [r (post line {"mcp-protocol-version" "2025-11-25"})]
        (is (= 202 (:status r)))
        (is (= "" (:body r))))
      (let [p (promise)]
        (http/serve! server {:method "POST" :headers {"mcp-protocol-version" "2025-11-25"} :body line}
                     (http/whole-responder p) {:guard (constantly nil)})
        (is (= 202 (:status @p)))
        (is (= "" (:body @p))))))
  (testing "over stdio nothing is written for it"
    (is (= [{"jsonrpc" "2.0" "id" 2 "result" {}}]
           (stdio-answers (str result-response "\n{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}\n"))))))

(deftest a-message-with-both-result-and-error-is-still-refused
  (is (= -32600 (get-in (mcp/handle-line server "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{},\"error\":{}}" nil)
                        [:response :error :code]))))

(deftest a-batch-is-answered-as-an-array-in-revision-2025-03-26
  (testing "without a header, as revision 2025-03-26 sends it"
    (is (= {:response [{:jsonrpc "2.0" :id 1 :result {}}] :status 200}
           (mcp/handle-line server ping-batch nil))))
  (testing "with the header of a batching revision"
    (doseq [v ["2025-03-26" "2024-11-05"]]
      (is (= [{:jsonrpc "2.0" :id 1 :result {}}]
             (:response (mcp/handle-line server ping-batch {:headers {"mcp-protocol-version" v}}))))))
  (testing "over HTTP"
    (let [r (post ping-batch nil)]
      (is (= 200 (:status r)))
      (is (= [{"jsonrpc" "2.0" "id" 1 "result" {}}] (json/parse-string (:body r)))))
    (let [p (promise)]
      (http/serve! server {:method "POST" :headers {} :body ping-batch} (http/whole-responder p) {:guard (constantly nil)})
      (is (= [{"jsonrpc" "2.0" "id" 1 "result" {}}] (json/parse-string (:body @p))))))
  (testing "over stdio"
    (is (= [[{"jsonrpc" "2.0" "id" 1 "result" {}}]] (stdio-answers (str ping-batch "\n"))))))

(deftest a-batch-answers-each-request-and-skips-notifications-and-responses
  (let [batch (str "[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"},"
                   "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"},"
                   result-response ","
                   "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"nope\"},"
                   "3]")
        {:keys [response status]} (mcp/handle-line server batch nil)]
    (is (= 200 status))
    (is (= [1 2 nil] (mapv :id response)))
    (is (= {} (:result (first response))))
    (is (= -32601 (get-in response [1 :error :code])))
    (is (= -32600 (get-in response [2 :error :code]))))
  (testing "a batch of notifications alone is answered nothing"
    (is (= {:response nil :status 202}
           (mcp/handle-line server "[{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}]" nil)))))

(deftest batches-are-refused-where-they-do-not-belong
  (testing "an empty batch"
    (is (= -32600 (get-in (mcp/handle-line server "[]" nil) [:response :error :code]))))
  (testing "a revision from 2025-06-18, which removed batches"
    (doseq [v ["2025-06-18" "2025-11-25" "2026-07-28"]]
      (is (= -32600 (get-in (mcp/handle-line server ping-batch {:headers {"mcp-protocol-version" v}})
                            [:response :error :code]))))))
