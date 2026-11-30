;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-http-endpoint-test
  "The whole-response MCP endpoint: whole-responder, loopback-guard and
   handler. Every token in these tests is a dummy value."
  (:require [briko.loopback :as loopback]
            [briko.mcp :as mcp]
            [briko.mcp.http :as http]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.session :as session]
            [briko.mcp.subscriptions :as subscriptions]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private token (str/join (repeat 40 "t")))
(def ^:private port 7999)

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28" "io.modelcontextprotocol/clientCapabilities" {}})

(defn- modern-call [id tool meta]
  (json/generate-string {"jsonrpc" "2.0" "id" id "method" "tools/call"
                         "params" {"name" tool "arguments" {} "_meta" (merge modern-meta meta)}}))

(defn- modern-headers [tool extra]
  (merge {"mcp-protocol-version" "2026-07-28" "mcp-method" "tools/call" "mcp-name" tool
          "content-type" "application/json" "authorization" (str "Bearer " token)}
         extra))

(defn- demo-server [gate]
  (mcp/server {:server-info {:name "demo" :version "1"}
               :features [(mcp/tools [{:name "count" :inputSchema {:type "object"}
                                       :call (fn [_ request]
                                               (mcp/progress! request 1 {:total 2})
                                               (mcp/progress! request 2 {:total 2})
                                               {:text "counted"})}
                                      {:name "wait" :inputSchema {:type "object"}
                                       :call (fn [_ request]
                                               (loop []
                                                 (cond (realized? gate) {:text "released"}
                                                       (mcp/cancelled? request) {:text "cancelled"}
                                                       :else (do (Thread/sleep 2) (recur)))))}])]}))

(def ^:private guard (http/loopback-guard {:port port :token token}))

;; whole-responder

(deftest a-whole-response-is-delivered-as-it-is
  (let [p (promise)
        r (http/whole-responder p)]
    (http/respond! r {:status 202 :headers {} :body ""})
    (is (= {:status 202 :headers {} :body ""} @p))))

(deftest a-stream-becomes-one-event-stream-body
  (let [p (promise)
        r (http/whole-responder p)]
    (http/open-stream! r http/sse-headers)
    (is (true? (http/send-event! r "{\"a\":1}")))
    (is (true? (http/send-event! r "{\"b\":2}")))
    (http/close-stream! r)
    (is (= {:status 200 :headers http/sse-headers :body "data: {\"a\":1}\n\ndata: {\"b\":2}\n\n"} @p))))

;; loopback-guard

(deftest the-origin-is-refused-before-the-token
  (let [foreign {:headers {"origin" "http://evil.example"}}]
    (is (= 403 (:status (guard foreign))) "a foreign page without a token learns 403, not 401")
    (is (= 403 (:status (guard (assoc-in foreign [:headers "authorization"] (str "Bearer " token)))))))
  (is (= 401 (:status (guard {:headers {}}))))
  (is (= 401 (:status (guard {:headers {"authorization" "Bearer wrong"}}))))
  (is (= 401 (:status (guard {:headers {"origin" (str "http://127.0.0.1:" port)}}))))
  (is (nil? (guard {:headers {"authorization" (str "Bearer " token)}})))
  (is (nil? (guard {:headers {"authorization" (str "Bearer " token) "origin" (str "http://localhost:" port)}}))))

(deftest with-check-host-the-whole-loopback-guard-runs-first
  (let [g (http/loopback-guard {:port port :token token :check-host? true :max-body-bytes 10})
        auth {"authorization" (str "Bearer " token)}]
    (is (= 421 (:status (g {:headers (assoc auth "host" "evil.example")}))))
    (is (= 421 (:status (g {:headers {"host" "evil.example"}}))) "Host comes before the token")
    (is (= 413 (:status (g {:headers (assoc auth "host" (str "127.0.0.1:" port) "content-length" "11")}))))
    (is (nil? (g {:headers (assoc auth "host" (str "127.0.0.1:" port))})))
    (testing "without :check-host? a foreign Host is the page server's to refuse"
      (is (nil? (guard {:headers (assoc auth "host" "evil.example")}))))))

(deftest the-guard-refuses-what-it-cannot-use
  (is (= ::loopback/invalid-token (:type (ex-data (try (http/loopback-guard {:port port :token "short"}) (catch Exception e e))))))
  (is (= ::loopback/not-loopback (:type (ex-data (try (http/loopback-guard {:host "0.0.0.0" :port port :token token}) (catch Exception e e))))))
  (is (= ::loopback/invalid-config (:type (ex-data (try (http/loopback-guard {:port 0 :token token}) (catch Exception e e))))))
  (is (= ::http/invalid-arguments (:type (ex-data (try (http/loopback-guard {:port port :token token :path "/mcp"}) (catch Exception e e)))))))

;; handler

(deftest the-handler-answers-whole-on-the-calling-thread
  (let [h (http/handler (demo-server (promise)) {:guard guard})]
    (testing "a ring :request-method stands in for :method"
      (let [resp (h {:request-method :post :headers (modern-headers "count" {}) :body (modern-call 1 "count" {})})]
        (is (= 200 (:status resp)))
        (is (= "counted" (get-in (json/parse-string (:body resp)) ["result" "content" 0 "text"])))))
    (testing "notifications become one event stream for a client that takes events"
      (let [resp (h {:method :post :headers (modern-headers "count" {"accept" "text/event-stream"})
                     :body (modern-call 2 "count" {"progressToken" "p"})})]
        (is (= "text/event-stream" (get-in resp [:headers "Content-Type"])))
        (is (= 3 (count (re-seq #"(?m)^data: " (:body resp)))))))
    (is (= 401 (:status (h {:method :post :headers {} :body (modern-call 3 "count" {})}))))
    (is (= 405 (:status (h {:method :put :headers {"authorization" (str "Bearer " token)}}))))))

(deftest the-handler-runs-requests-under-the-registry-without-collisions
  (let [reg (inflight/registry {:max-requests 4})
        gate (promise)
        h (http/handler (demo-server gate) {:guard guard :inflight reg})
        call #(future (h {:method :post :headers (modern-headers "wait" {}) :body (modern-call 1 "wait" {})}))
        a (call)
        b (call)]
    (is (= 2 (count (loop [n 0] (let [r (inflight/running reg)]
                                  (if (or (= 2 (count r)) (< 400 n)) r (do (Thread/sleep 5) (recur (inc n)))))))))
    (deliver gate true)
    (doseq [f [a b]]
      (is (= "released" (get-in (json/parse-string (:body (deref f 2000 {:body "{}"}))) ["result" "content" 0 "text"]))))))

(deftest the-handler-refuses-what-a-whole-response-cannot-carry
  (is (thrown? clojure.lang.ExceptionInfo
               (http/handler (demo-server (promise)) {:guard guard :sessions (session/registry)
                                                      :subscriptions (subscriptions/hub {:lists #{"tools"}})})))
  (is (thrown? clojure.lang.ExceptionInfo (http/handler (demo-server (promise)) {})) "no guard")
  (is (thrown? clojure.lang.ExceptionInfo (http/handler (demo-server (promise)) {:guard guard :other 1}))))
