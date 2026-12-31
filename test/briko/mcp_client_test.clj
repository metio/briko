;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-client-test
  (:require [briko.clock.fake :as fake-clock]
            [briko.http.fake-server :as fake-server]
            [briko.http-fixture :as http-fixture]
            [briko.json :as json]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.client :as client]
            [briko.mcp.session :as session]
            [briko.mcp-upstream-fixture :as up :refer [await! message]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.net ServerSocket)
           (java.util.concurrent CountDownLatch TimeUnit)))

(def ^:private info {:name "test" :version "1"})

(defn- client-of
  [server opts]
  (client/client (merge {:url (str (:url server) "/mcp") :client-info info :timeout-ms 8000} opts)))

(defn- free-port
  "A loopback port nothing listens on."
  []
  (with-open [s (ServerSocket. 0)] (.getLocalPort s)))

(def ^:private ask {"jsonrpc" "2.0" "id" 7 "method" "tools/list"})

(defn- summary
  "What the result table says about `r`."
  [r]
  [(or (:failed r) :response) (:ran r) (:status r)])

;; The result table

(defn- rpc-error
  [id]
  {:jsonrpc "2.0" :id id :error {:code -32000 :message "no" :data {:retry_after_seconds 3}}})

(def ^:private table
  "[what script opts result requests-the-upstream-saw]"
  [["a result" #(up/result % {:ok 1}) {} [:response :yes 200] 1]
   ["a result in a stream" (fn [r] (up/stream #(up/write! % (up/event {:jsonrpc "2.0" :id (get (message r) "id") :result {}})))) {} [:response :yes 200] 1]
   ["an error with 200" (up/json-answer (rpc-error 7)) {} [:response :unknown 200] 1]
   ["an error with 400" (up/json-answer 400 (rpc-error 7)) {} [:response :unknown 400] 1]
   ["an error with 503" (up/json-answer 503 (rpc-error 7)) {} [:response :unknown 503] 1]
   ["an error with 429 and a null id" (up/json-answer 429 (rpc-error nil)) {} [:response :no 429] 1]
   ["an error with 403" (up/json-answer 403 (rpc-error 7)) {} [:response :no 403] 1]
   ["an error with 401" (up/json-answer 401 (rpc-error 7)) {} [:response :no 401] 2]
   ["an error with 404" (up/json-answer 404 (rpc-error 7)) {} [:response :no 404] 1]
   ["an error with 405" (up/json-answer 405 (rpc-error 7)) {} [:response :no 405] 1]
   ["an error with 413" (up/json-answer 413 (rpc-error 7)) {} [:response :no 413] 1]
   ["a throwing header function" {} {:headers (fn [_] (throw (ex-info "no" {})))} [:headers :no nil] 0]
   ["an owned header" {} {:headers (constantly {"mcp-SESSION-id" "x"})} [:headers :no nil] 0]
   ["an invalid header" {} {:headers (constantly {"X" "a\nb"})} [:headers :no nil] 0]
   ["401" {:status 401 :body "who?"} {} [:unauthorized :no 401] 2]
   ["403" {:status 403} {} [:forbidden :no 403] 1]
   ["404" {:status 404} {} [:http-status :no 404] 1]
   ["405" {:status 405} {} [:http-status :no 405] 1]
   ["413" {:status 413} {} [:http-status :no 413] 1]
   ["429" {:status 429} {} [:rate-limited :no 429] 1]
   ["302" {:status 302 :headers {"Location" "/other"}} {} [:http-status :unknown 302] 1]
   ["418" {:status 418} {} [:http-status :unknown 418] 1]
   ["500" {:status 500 :body "<html>"} {} [:http-status :unknown 500] 1]
   ["a result with 500" (up/json-answer 500 {:jsonrpc "2.0" :id 7 :result {}}) {} [:http-status :unknown 500] 1]
   ["202" {:status 202} {} [:no-response :unknown 202] 1]
   ["204" {:status 204} {} [:no-response :unknown 204] 1]
   ["a reset" {:reset? true} {} [:broken :unknown nil] 1]
   ["a cut body" {:headers {"Content-Type" "application/json" "Content-Length" "100"} :chunks ["{"]} {} [:broken :unknown 200] 1]
   ["a stream without the response" (up/stream #(up/write! % ": nothing\n\ndata: {")) {} [:ended-early :unknown 200] 1]
   ["a body over the limit" #(up/result % {:text (str/join (repeat 300 "a"))}) {:max-message-bytes 200} [:too-large :unknown 200] 1]
   ["an error body over the limit" {:status 500 :body (str/join (repeat 300 "a"))} {:max-message-bytes 200} [:too-large :unknown 500] 1]
   ["a line over the limit" (up/stream #(up/write! % (up/event (str/join (repeat 300 "a"))))) {:max-message-bytes 200} [:too-large :unknown 200] 1]
   ["an event over the limit" (up/stream #(up/write! % (str/join (repeat 3 (str "data: " (str/join (repeat 100 "a")) "\n"))))) {:max-message-bytes 200} [:too-large :unknown 200] 1]
   ["no JSON" {:headers {"Content-Type" "application/json"} :body "hello"} {} [:invalid-response :unknown 200] 1]
   ["no JSON in a stream" (up/stream #(up/write! % (up/event "hello"))) {} [:invalid-response :unknown 200] 1]
   ["an array" (up/json-answer [{:jsonrpc "2.0" :id 7 :result {}}]) {} [:invalid-response :unknown 200] 1]
   ["bad UTF-8" {:headers {"Content-Type" "application/json"}
                 :body (byte-array (concat (.getBytes "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{\"a\":\"") [0xC3 0x28] (.getBytes "\"}}")))}
    {} [:invalid-response :unknown 200] 1]
   ["a foreign id" (up/json-answer {:jsonrpc "2.0" :id 8 :result {}}) {} [:invalid-response :unknown 200] 1]
   ["an id of another type" (up/json-answer {:jsonrpc "2.0" :id "7" :result {}}) {} [:invalid-response :unknown 200] 1]
   ["a result with a null id" (up/json-answer {:jsonrpc "2.0" :id nil :result {}}) {} [:invalid-response :unknown 200] 1]
   ["an idle stream" {:silent? true} {:idle-timeout-ms 150} [:timeout :unknown nil] 2]])

(deftest every-cause-has-its-result
  (doseq [[what script opts wanted requests] table]
    (testing what
      (fake-server/with-server script
        (fn [server]
          (let [r (client/exchange! (client-of server opts) ask)]
            (is (= wanted (summary r)))
            (when (:response r)
              (is (= 7 (get-in r [:response "id"]))))
            ;; a timeout is followed by the cancellation on its own thread
            (is (await! #(= requests (count (fake-server/requests server)))))
            (is (<= (count (filter #{"tools/list"} (up/sent server))) (min 2 (long requests))))))))))

(deftest a-server-that-cannot-be-reached-did-not-run-it
  (let [c (client/client {:url (str "http://127.0.0.1:" (free-port) "/mcp")})]
    (is (= [:unreachable :no nil] (summary (client/exchange! c ask))))))

(deftest a-failed-tls-handshake-is-named
  (let [s (http-fixture/start! (fn [_ _] nil) {:tls? true})]
    (try (is (= [:tls :unknown nil] (summary (client/exchange! (client/client {:url (:base s)}) ask))))
         (finally ((:stop s))))))

(deftest a-replacement-character-of-the-server-arrives
  (doseq [[what script] [["JSON" #(up/result % {:text "a\uFFFDb"})]
                         ["a stream" (fn [r] (up/stream #(up/write! % (up/event {:jsonrpc "2.0" :id (get (message r) "id") :result {:text "a\uFFFDb"}}))))]]]
    (testing what
      (fake-server/with-server script
        (fn [server]
          (let [r (client/exchange! (client-of server {}) ask)]
            (is (= [:response :yes 200] (summary r)))
            (is (= "a\uFFFDb" (get-in r [:response "result" "text"]))))))))
  (testing "an error text that may have been altered is not relayed"
    (fake-server/with-server (up/json-answer 400 (assoc-in (rpc-error 7) [:error :message] "a\uFFFDb"))
      (fn [server] (is (= [:http-status :unknown 400] (summary (client/exchange! (client-of server {}) ask))))))))

(deftest a-null-id-error-keeps-its-data
  (fake-server/with-server (up/json-answer 429 (rpc-error nil))
    (fn [server]
      (let [r (client/exchange! (client-of server {}) ask)]
        (is (= 3 (get-in r [:response "error" "data" "retry_after_seconds"])))
        (is (not (contains? r :text)))))))

(deftest a-deadline-or-a-cancel-before-sending-did-not-run-it
  (fake-server/with-server {}
    (fn [server]
      (let [slow (client-of server {:headers (fn [_] (Thread/sleep 120) {})})
            token (doto (cancel/token) (cancel/cancel!))]
        (is (= [:timeout :no nil] (summary (client/exchange! slow ask {:timeout-ms 40}))))
        (is (= [:cancelled :no nil] (summary (client/exchange! slow ask {:signal token}))))
        (is (= [] (fake-server/requests server)))))))

;; Both eras against briko's own server

(def ^:private echo
  (mcp/server {:server-info info
               :features [(mcp/tools [{:name "echo" :inputSchema {:type "object" :properties {:q {:type "string"}}}
                                       :call (fn [args request]
                                               (mcp/progress! request 1)
                                               {:text (str "q=" (or (get args "q") (:q args)))})}])]}))

(deftest a-legacy-session-from-connect-to-close
  (let [sessions (session/registry)]
    (fake-server/with-server (up/endpoint echo {:sessions sessions})
      (fn [server]
        (let [c (client-of server {})
              notes (atom [])
              r (client/connect! c)
              sid (first (session/ids sessions))]
          (is (= "2025-11-25" (get-in r [:response "result" "protocolVersion"])))
          (let [r (client/request! c "tools/call" {:name "echo" :arguments {:q "x"} :_meta {:progressToken "p"}}
                                   {:on-message (fn [m text] (swap! notes conj [(get m "method") (json/parse-string text)]))})]
            (is (= "q=x" (get-in r [:response "result" "content" 0 "text"])))
            (is (= "notifications/progress" (ffirst @notes))))
          (is (= {:accepted true :status 202} (client/notify! c "notifications/roots/list_changed" nil)))
          (is (nil? (client/close! c)))
          (is (= ["initialize" "notifications/initialized" "tools/call" "notifications/roots/list_changed" :delete] (up/sent server)))
          (is (= [nil sid sid sid sid] (mapv #(get-in % [:headers "mcp-session-id"]) (fake-server/requests server))))
          (is (= [nil "2025-11-25"] (mapv #(get-in % [:headers "mcp-protocol-version"]) (take 2 (fake-server/requests server)))))
          (is (empty? (session/ids sessions)))
          (is (nil? (client/close! c)) "a client without a session sends nothing")
          (is (= 5 (count (fake-server/requests server)))))))))

(deftest a-modern-request-needs-no-handshake
  (fake-server/with-server (up/endpoint echo {})
    (fn [server]
      (let [c (client-of server {:version up/modern})]
        (is (nil? (client/connect! c)))
        (is (= [] (fake-server/requests server)))
        (is (= "q=x" (get-in (client/request! c "tools/call" {:name "echo" :arguments {:q "x"}}) [:response "result" "content" 0 "text"])))
        (is (= [:response :no 404] (summary (client/request! c "no/such" nil))) "method not found starts no session")
        (is (= {:accepted true :status 202} (client/notify! c "notifications/x" nil)))
        (client/close! c)
        (is (= ["tools/call" "no/such" "notifications/x"] (up/sent server)))))))

(deftest connect-names-the-step-that-failed
  (doseq [[script wanted] [[{:status 500} [:http-status :unknown 500]]
                           [#(up/handshake % "s" "1999-01-01") [:invalid-response :unknown 200]]
                           [#(up/handshake % "s\tid") [:invalid-response :unknown 200]]
                           [#(if (= "initialize" (get (message %) "method")) (up/handshake % "s") {:status 500}) [:http-status :unknown 500]]]]
    (fake-server/with-server script
      (fn [server] (is (= wanted (summary (client/connect! (client-of server {})))))))))

;; The header function

(deftest the-header-function-sees-the-bytes-the-upstream-received
  (let [calls (atom [])
        tries (atom 0)]
    (fake-server/with-server
      (fn [r] (or (up/handshake r "s1")
                  (if (= 1 (swap! tries inc)) {:status 401} (up/result r {}))))
      (fn [server]
        (let [c (client-of server {:headers (fn [call] (swap! calls conj call) {"X-Count" (str (count @calls))})})]
          (client/connect! c)
          (is (= :yes (:ran (client/request! c "tools/list" nil))))
          (client/close! c)
          (is (= (map :body (fake-server/requests server))
                 (map #(if-let [b (:body %)] (String. ^bytes b "UTF-8") "") @calls)))
          (is (= ["1" "2" "3" "4" "5"] (map #(get-in % [:headers "x-count"]) (fake-server/requests server))))
          (is (= [[:post nil nil] [:post "s1" nil] [:post "s1" nil] [:post "s1" 401] [:delete "s1" nil]]
                 (map (juxt :method :session :retry) @calls)))
          (is (every? #(= #{:method :url :session :version :body :retry} (set (keys %))) @calls)))))))

(deftest a-header-the-client-owns-is-refused
  (fake-server/with-server #(up/result % {})
    (fn [server]
      (doseq [h ["Accept" "content-type" "Last-Event-ID" "MCP-Session-Id" "MCP-Protocol-Version" "Mcp-Method" "Mcp-Name" "Mcp-Param-X" :accept]]
        (is (= [:headers :no nil] (summary (client/exchange! (client-of server {:headers (constantly {h "x"})}) ask))) (str h)))
      (is (= [] (fake-server/requests server))))))

(deftest a-named-refusal-of-the-header-function-leaves-the-call
  (fake-server/with-server {}
    (fn [server]
      (let [c (client-of server {:headers (fn [_] (mcp/rpc-error! -32001 "no credential"))})
            e (try (client/exchange! c ask) (catch clojure.lang.ExceptionInfo e e))]
        (is (mcp/rpc-error? e))
        (is (= "no credential" (ex-message e)))))))

;; Ended sessions

(defn- expiring
  "A script whose session s1 has ended once `ended?` holds, with s2 to
   follow; `version` is what the second initialize answers."
  [ended? version]
  (let [opened (atom 0)]
    (fn [r]
      (let [{:strs [method]} (message r)
            sid (get-in r [:headers "mcp-session-id"])]
        (cond
          (= "initialize" method) (let [n (swap! opened inc)] (up/handshake r (str "s" n) (if (= 1 n) "2025-11-25" version)))
          (= "notifications/initialized" method) {:status 202}
          (and (ended?) (= "s1" sid)) {:status 404}
          :else (up/result r {:sid sid}))))))

(defn- deleted
  "The session ids `server` was sent a DELETE for."
  [server]
  (keep #(when (= "DELETE" (:method %)) (get-in % [:headers "mcp-session-id"])) (fake-server/requests server)))

(deftest concurrent-requests-of-an-ended-session-share-one-replay
  (let [arrived (CountDownLatch. 6)
        script (expiring (constantly true) "2025-11-25")]
    (fake-server/with-server
      (fn [r]
        ;; no 404 leaves before all six requests are in
        (when (= ["tools/list" "s1"] [(get (message r) "method") (get-in r [:headers "mcp-session-id"])])
          (.countDown arrived)
          (.await arrived 5 TimeUnit/SECONDS))
        (script r))
      (fn [server]
        (let [c (client-of server {})]
          (client/connect! c)
          (let [rs (mapv deref (mapv (fn [_] (future (client/request! c "tools/list" nil))) (range 6)))]
            (is (= #{"s2"} (set (map #(get-in % [:response "result" "sid"]) rs))))
            (is (= 2 (count (filter #{"initialize"} (up/sent server)))))
            (is (= 12 (count (filter #{"tools/list"} (up/sent server)))))
            (is (= 1 (count (distinct (map :body (filter #(= "initialize" (get (message %) "method")) (fake-server/requests server))))))
                "the replay sends the bytes of the first handshake")))))))

(deftest a-401-and-a-404-make-three-sends-at-most
  (let [n (atom 0)]
    (fake-server/with-server
      (fn [r] (or (up/handshake r (str "s" (System/nanoTime)))
                  (case (long (swap! n inc)) 1 {:status 401} 2 {:status 404} {:status 401})))
      (fn [server]
        (let [c (client-of server {})]
          (client/connect! c)
          (is (= [:unauthorized :no 401] (summary (client/request! c "tools/list" nil))))
          (is (= 3 @n)))))))

(deftest a-404-in-the-new-session-ends-the-request
  (doseq [[answer wanted] [[(constantly {:status 404}) [:session-ended :no 404]]
                           [#(up/json-answer 404 (rpc-error (get (message %) "id"))) [:response :no 404]]]]
    (fake-server/with-server
      (fn [r] (or (up/handshake r "s") (answer r)))
      (fn [server]
        (let [c (client-of server {})]
          (client/connect! c)
          ;; the server hands out one id for good, so its new session has
          ;; the name of the old one
          (is (= wanted (summary (client/request! c "tools/list" nil))))
          (is (= 2 (count (filter #{"tools/list"} (up/sent server))))))))))

(deftest a-client-closed-during-a-replay-ends-the-new-session
  (let [replaying (promise)
        go (promise)
        n (atom 0)
        script (expiring (constantly true) "2025-11-25")]
    (fake-server/with-server
      (fn [r]
        (cond
          (= "DELETE" (:method r)) (do (deliver go true) {:status 204})
          (and (= "initialize" (get (message r) "method")) (= 2 (swap! n inc)))
          (do (deliver replaying true) (deref go 5000 nil) (script r))
          :else (script r)))
      (fn [server]
        (let [c (client-of server {})]
          (client/connect! c)
          (let [waiting (future (client/request! c "tools/list" nil))]
            (is (deref replaying 5000 false))
            ;; the DELETE of the old session lets the replay go on
            (client/close! c)
            (is (= [:session-ended :no 404] (summary (deref waiting 5000 nil))))
            (is (await! #(= ["s1" "s2"] (deleted server))))
            (is (= 1 (count (filter #{"tools/list"} (up/sent server)))) "nothing is sent without a session")))))))

(deftest a-replay-that-fails-ends-the-requests
  (doseq [version ["2025-06-18" "no\nversion"]]
    (fake-server/with-server (expiring (constantly true) version)
      (fn [server]
        (let [c (client-of server {})]
          (client/connect! c)
          (is (= [:session-ended :no 404] (summary (client/request! c "tools/list" nil))))
          (is (= 1 (count (filter #{"tools/list"} (up/sent server)))))
          (when (= "2025-06-18" version)
            (is (await! #(= ["s2"] (deleted server))) "the session nobody will use is ended")))))))

(deftest a-replay-whose-second-step-is-refused-ends-the-requests
  (let [n (atom 0)]
    (fake-server/with-server (expiring (constantly true) "2025-11-25")
      (fn [server]
        (let [c (client-of server {:on-failure (constantly true)
                                   :headers (fn [{:keys [^bytes body]}]
                                              (when (and body (str/includes? (String. body "UTF-8") "notifications/initialized")
                                                         (= 2 (swap! n inc)))
                                                (mcp/rpc-error! -32001 "no credential")))})]
          (client/connect! c)
          (is (= [:session-ended :no 404] (summary (client/request! c "tools/list" nil))))
          (is (await! #(= ["s2"] (deleted server)))))))))

(deftest cancelling-one-waiter-leaves-the-replay-to-the-others
  (let [replaying (promise)
        go (promise)
        n (atom 0)
        script (expiring (constantly true) "2025-11-25")]
    (fake-server/with-server
      (fn [r]
        (when (and (= "initialize" (get (message r) "method")) (= 2 (swap! n inc)))
          (deliver replaying true)
          (deref go 5000 nil))
        (script r))
      (fn [server]
        (let [c (client-of server {})
              token (cancel/token)]
          (client/connect! c)
          (let [a (future (client/request! c "tools/list" nil {:signal token}))
                _ (deref replaying 5000 nil)
                b (future (client/request! c "tools/list" nil))]
            (cancel/cancel! token)
            (is (= [:cancelled :no 404] (summary (deref a 5000 nil))))
            (deliver go true)
            (is (= "s2" (get-in (deref b 5000 nil) [:response "result" "sid"])))
            (is (= 2 @n))))))))

;; Cancellation

(deftest a-cancel-interrupts-the-post-and-not-the-caller
  (doseq [stage [:before-headers :inside-the-stream]
          version ["2025-11-25" up/modern]]
    (testing (str stage " " version)
      (let [reached (promise)
            gone (promise)]
        (fake-server/with-server
          (fn [r]
            (or (when-not (= "tools/call" (get (message r) "method")) (or (up/handshake r "s1") {:status 202}))
                (if (= :before-headers stage)
                  (do (deliver reached true) (deref gone 5000 nil) {})
                  (up/stream (fn [out]
                               (up/write! out ": open\n\n")
                               (deliver reached true)
                               (deref gone 5000 nil))))))
          (fn [server]
            (let [c (client-of server {:version version})
                  token (cancel/token)
                  _ (client/connect! c)
                  call (future [(client/request! c "tools/call" {:name "x"} {:signal token})
                                (.isInterrupted (Thread/currentThread))])]
              (is (deref reached 5000 false))
              (cancel/cancel! token)
              (let [[r interrupted?] (deref call 3000 nil)]
                (is (= [:cancelled :unknown] (take 2 (summary r))))
                (is (false? interrupted?)))
              (if (= up/modern version)
                (is (= ["tools/call"] (up/sent server)))
                (let [id (get (message (first (filter #(= "tools/call" (get (message %) "method")) (fake-server/requests server)))) "id")]
                  (is (await! #(= "notifications/cancelled" (peek (up/sent server)))))
                  (is (= id (get-in (message (peek (fake-server/requests server))) ["params" "requestId"])))
                  (is (= "s1" (get-in (peek (fake-server/requests server)) [:headers "mcp-session-id"])))))
              (deliver gone true))))))))

(deftest a-deadline-inside-a-stream-is-a-timeout
  (let [done (promise)
        clock (fake-clock/clock)]
    (fake-server/with-server
      (up/stream (fn [out] (up/write! out (up/event {:jsonrpc "2.0" :method "notifications/message" :params {}})) (deref done 5000 nil)))
      (fn [server]
        ;; the deadline passes once the stream has begun
        (is (= [:timeout :unknown 200]
               (summary (client/exchange! (client-of server {:clock clock}) ask
                                          {:timeout-ms 300 :on-message (fn [_ _] (fake-clock/advance! clock 300))}))))
        (deliver done true)))))

;; Requests of the server

(deftest a-request-of-the-server-is-answered
  (let [answered (CountDownLatch. 2)]
    (fake-server/with-server
      (fn [r]
        (if (get (message r) "method")
          (up/stream (fn [out]
                       (up/write! out (up/event {:jsonrpc "2.0" :id "p" :method "ping"}))
                       (up/write! out (up/event {:jsonrpc "2.0" :id "s" :method "sampling/createMessage" :params {}}))
                       (when (.await answered 5 TimeUnit/SECONDS)
                         (up/write! out (up/event {:jsonrpc "2.0" :id 7 :result {}})))))
          (do (.countDown answered)
              ;; an answer that asks again is not followed
              (up/stream #(up/write! % (up/event {:jsonrpc "2.0" :id "again" :method "ping"}))))))
      (fn [server]
        (is (= :yes (:ran (client/exchange! (client-of server {}) ask))))
        (let [[ping other & more] (map message (rest (fake-server/requests server)))]
          (is (= {"jsonrpc" "2.0" "id" "p" "result" {}} ping))
          (is (= ["s" -32601] [(get other "id") (get-in other ["error" "code"])]))
          (is (nil? more)))))))

;; Options

(deftest the-options-are-checked
  (doseq [opts [nil {} {:url "ftp://x"} {:url "http://example.org/"} {:url "http://127.0.0.1:1" :other 1}
                {:url "http://127.0.0.1:1" :headers {}} {:url "http://127.0.0.1:1" :version "1"}
                {:url "http://127.0.0.1:1" :timeout-ms 0} {:url "http://127.0.0.1:1" :transport 1}
                {:url "http://127.0.0.1:1" :connect-timeout-ms -1} {:url "http://127.0.0.1:1" :idle-timeout-ms "1"}]]
    (is (= ::client/invalid-arguments
           (try (client/client opts) (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
        (pr-str opts)))
  (let [c (client/client {:url "http://127.0.0.1:1"})]
    (doseq [f [#(client/exchange! {} ask) #(client/exchange! c {}) #(client/exchange! c ask {:other 1})
               #(client/exchange! c ask {:signal 1}) #(client/exchange! c ask {:body "x"}) #(client/connect! c)
               #(client/request! c :x nil) #(client/request! c "x" [])]]
      (is (= ::client/invalid-arguments
             (try (f) (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))

(deftest a-dropped-exception-reaches-on-failure
  (let [seen (atom [])]
    (fake-server/with-server {:reset? true}
      (fn [server]
        (let [report #(do (swap! seen conj %) (throw (ex-info "ignored" {})))]
          (client/exchange! (client-of server {:headers (fn [_] (throw (ex-info "secret" {}))) :on-failure report}) ask)
          (client/exchange! (client-of server {:on-failure report}) ask)
          (is (= [[:headers :headers "secret"] [:request :broken]]
                 [(update ((juxt :stage :reason :error) (first @seen)) 2 ex-message) ((juxt :stage :reason) (second @seen))]))
          (is (some? (:error (second @seen)))))))))
