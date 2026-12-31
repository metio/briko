;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-proxy-test
  (:require [briko.clock.fake :as fake-clock]
            [briko.http.fake-server :as fake-server]
            [briko.json :as json]
            [briko.mcp :as mcp]
            [briko.mcp.proxy :as proxy]
            [briko.mcp.session :as session]
            [briko.mcp.stdio.fake :as fake]
            [briko.mcp-upstream-fixture :as up :refer [await! message]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util.concurrent CountDownLatch TimeUnit)))

(def ^:private init
  {:jsonrpc "2.0" :id 0 :method "initialize"
   :params {:protocolVersion "2025-11-25" :capabilities {} :clientInfo {:name "t" :version "1"}}})

(def ^:private initialized {:jsonrpc "2.0" :method "notifications/initialized"})

(defn- request-line
  "A request line for `method` under `id`."
  ([id method] (request-line id method nil))
  ([id method params] (cond-> {:jsonrpc "2.0" :id id :method method} params (assoc :params params))))

(defn- modern-params
  [params]
  (assoc params "_meta" (merge {mcp/meta-protocol-version up/modern
                                mcp/meta-client-capabilities {"roots" {}}
                                mcp/meta-client-info {"name" "t"}}
                               (get params "_meta"))))

(defn- text-of
  [m]
  (if (string? m) m (json/write-string m)))

(defn- options
  [server opts]
  (merge {:url (str (:url server) "/mcp") :shutdown-ms 5000} opts))

(defn- piped
  "What the proxy writes for the whole input `lines` before `server`."
  [server opts lines]
  (let [port (fake/port (str/join (map #(str (text-of %) "\n") lines)))]
    (proxy/serve (options server (assoc opts :port port)))
    (fake/written port)))

(defn- answers
  "`lines` parsed, by id."
  [lines]
  (into {} (map (juxt #(get % "id") identity)) (map json/parse-string lines)))

(defn- answer
  "The one answer of a proxy with `opts` before `script` to a request."
  ([script opts] (answer script opts (request-line 1 "tools/list")))
  ([script opts line]
   (fake-server/with-server script
     (fn [server]
       (let [lines (piped server opts [line])]
         (is (= 1 (count lines)))
         (json/parse-string (first lines)))))))

(defn- with-pipe
  "Runs the proxy before `server` over a pipe, calls (f pipe), and ends
   the input once f returned."
  [server opts f]
  (let [pipe (fake/pipe)
        serving (future (proxy/serve (options server (assoc opts :port pipe))))]
    (try (f pipe)
         (finally (fake/end! pipe)
                  (is (nil? (deref serving 9000 ::hangs)))))))

(defn- wait-for
  "The lines written to `pipe` once there are `n`."
  [pipe n]
  (fake/await-written pipe #(<= n (count %)) 5000))

;; Whole sessions

(defn- echo-server
  []
  (mcp/server {:server-info {:name "up" :version "1"}
               :features [(mcp/tools [{:name "echo" :inputSchema {:type "object" :properties {:q {:type "string"}}}
                                       :call (fn [args request]
                                               (mcp/progress! request 1)
                                               {:text (str "q=" (or (get args "q") (:q args)))})}])]}))

(deftest a-client-that-pipes-its-whole-input-gets-a-session
  (let [sessions (session/registry)]
    (fake-server/with-server (up/endpoint (echo-server) {:sessions sessions})
      (fn [server]
        (let [lines (piped server {} [init initialized
                                      (request-line 1 "tools/call" {:name "echo" :arguments {:q "x"} :_meta {:progressToken "p"}})])
              by-id (answers lines)]
          (is (= "2025-11-25" (get-in by-id [0 "result" "protocolVersion"])))
          (is (= "q=x" (get-in by-id [1 "result" "content" 0 "text"])))
          (is (= ["notifications/progress" nil] (map #(get (json/parse-string %) "method") (drop 1 lines)))
              "the notification comes before the response")
          (is (= ["initialize" "notifications/initialized" "tools/call" :delete] (up/sent server)))
          (is (empty? (session/ids sessions))))))))

(deftest a-modern-client-is-served-without-a-session
  (fake-server/with-server (up/endpoint (echo-server) {})
    (fn [server]
      (let [by-id (answers (piped server {} [(request-line 1 "tools/call" (modern-params {"name" "echo" "arguments" {"q" "x"}}))
                                             (request-line 2 "no/such" (modern-params {}))]))]
        (is (= "q=x" (get-in by-id [1 "result" "content" 0 "text"])))
        (is (= mcp/method-not-found (get-in by-id [2 "error" "code"])))
        (is (= #{"tools/call" "no/such"} (set (up/sent server))) "no handshake and no DELETE")))))

;; Streaming

(deftest an-event-is-relayed-while-the-upstream-still-works
  (let [go (promise)]
    (fake-server/with-server
      (fn [_] (up/stream (fn [out]
                           (up/write! out (up/event {:jsonrpc "2.0" :method "notifications/message" :params {:n 1}}))
                           (when (deref go 5000 nil)
                             (up/write! out (up/event {:jsonrpc "2.0" :id 1 :result {}}))))))
      (fn [server]
        (with-pipe server {}
          (fn [pipe]
            (fake/feed! pipe (text-of (request-line 1 "tools/list")))
            (is (= ["notifications/message"] (map #(get (json/parse-string %) "method") (wait-for pipe 1))))
            (deliver go true)
            (is (= 1 (get (json/parse-string (second (wait-for pipe 2))) "id")))))))))

(deftest answers-are-written-in-the-order-requests-finish
  (let [second-done (promise)]
    (fake-server/with-server
      (fn [r] (when (= 1 (get (message r) "id")) (deref second-done 5000 nil)) (up/result r {}))
      (fn [server]
        (with-pipe server {}
          (fn [pipe]
            (fake/feed! pipe (text-of (request-line 1 "a")))
            (fake/feed! pipe (text-of (request-line 2 "b")))
            (is (= [2] (map #(get (json/parse-string %) "id") (wait-for pipe 1))))
            (deliver second-done true)
            (is (= [2 1] (map #(get (json/parse-string %) "id") (wait-for pipe 2))))))))))

(deftest a-request-beyond-the-bound-is-busy
  (let [go (promise)]
    (fake-server/with-server
      (fn [r] (deref go 5000 nil) (up/result r {}))
      (fn [server]
        (with-pipe server {}
          (fn [pipe]
            (doseq [i (range 17)] (fake/feed! pipe (text-of (request-line i "x"))))
            (let [busy (json/parse-string (first (wait-for pipe 1)))]
              (is (= [16 "busy"] [(get busy "id") (get-in busy ["error" "data" "reason"])])))
            (fake/feed! pipe (text-of (request-line 3 "x")))
            (is (= [3 mcp/invalid-request] ((juxt #(get % "id") #(get-in % ["error" "code"])) (json/parse-string (second (wait-for pipe 2))))))
            (deliver go true)
            (is (= 18 (count (wait-for pipe 18))))))))))

(deftest notifications-keep-their-order-and-report-what-is-dropped
  (let [go (promise)
        seen (atom [])]
    (fake-server/with-server
      (fn [_] (deref go 5000 nil) {:status 202})
      (fn [server]
        (with-pipe server {:on-failure #(swap! seen conj (select-keys % [:stage :reason]))}
          (fn [pipe]
            (fake/feed! pipe (text-of {:jsonrpc "2.0" :method "notifications/n0"}))
            (is (await! #(= 1 (count (fake-server/requests server)))))
            (doseq [i (range 1 18)] (fake/feed! pipe (text-of {:jsonrpc "2.0" :method (str "notifications/n" i)})))
            (is (await! #(seq @seen)))
            (is (= [{:stage :notification :reason :queue-full}] @seen))
            (deliver go true)
            (is (await! #(= 17 (count (fake-server/requests server)))))
            (is (= (map #(str "notifications/n" %) (range 17)) (up/sent server)))))))))

(deftest a-request-of-the-upstream-never-reaches-the-client
  (let [answered (CountDownLatch. 2)]
    (fake-server/with-server
      (fn [r]
        (if (get (message r) "method")
          (up/stream (fn [out]
                       (up/write! out (up/event {:jsonrpc "2.0" :id 1 :method "ping"}))
                       (up/write! out (up/event {:jsonrpc "2.0" :id 1 :method "roots/list"}))
                       (when (.await answered 5 TimeUnit/SECONDS)
                         (up/write! out (up/event {:jsonrpc "2.0" :id 1 :result {:done true}})))))
          (do (.countDown answered) {:status 202})))
      (fn [server]
        (let [lines (piped server {} [(request-line 1 "tools/list")])]
          (is (= [{"jsonrpc" "2.0" "id" 1 "result" {"done" true}}] (map json/parse-string lines)))
          (is (= [{} -32601] [(get (message (nth (fake-server/requests server) 1)) "result")
                              (get-in (message (nth (fake-server/requests server) 2)) ["error" "code"])])))))))

;; The handler

(deftest a-handler-can-call-twice-and-answer-itself
  (let [seen (atom [])]
    (fake-server/with-server
      (fn [r] (up/result r {:method (get (message r) "method")}))
      (fn [server]
        (let [handler (fn [{:keys [call era signal]} m]
                        (swap! seen conj era (some? signal))
                        {:result {:got [(get-in (call {"method" "a"}) [:response "result" "method"])
                                        (:ran (call {"method" "b" "params" {"x" 1}}))]
                                  :asked (get m "method")}})
              lines (piped server {:handler handler} [(request-line 9 "tools/call")])]
          (is (= {"jsonrpc" "2.0" "id" 9 "result" {"got" ["a" "yes"] "asked" "tools/call"}} (json/parse-string (first lines))))
          (is (= ["a" "b"] (up/sent server)))
          (is (= [:legacy true] @seen))
          (let [ids (map #(get (message %) "id") (fake-server/requests server))]
            (is (every? #(re-matches #"briko-[0-9a-f-]{36}-[12]" %) ids))
            (is (apply distinct? ids))))))))

(deftest a-handler-can-forward-another-message
  (fake-server/with-server #(up/result % (get (message %) "params"))
    (fn [server]
      (let [lines (piped server {:handler (proxy/request-transform #(-> % (proxy/merge-meta {"k" "v"}) (assoc "id" 99)))}
                         [(request-line 1 "tools/call" {:name "x" :_meta {:progressToken 5}}) (request-line 2 "tools/list")])]
        (is (= {1 {"name" "x" "_meta" {"progressToken" 5 "k" "v"}} 2 {"_meta" {"k" "v"}}}
               (update-vals (answers lines) #(get % "result"))) "the client's id is kept")))))

(deftest a-handler-can-pass-a-response-on
  (doseq [[script wanted] [[#(up/result % {:a 1}) {"result" {"a" 1}}]
                           [#(up/json-answer 429 {:jsonrpc "2.0" :id (get (message %) "id") :error {:code -1 :message "slow"}})
                            {"error" {"code" -1 "message" "slow"}}]]]
    (is (= (merge {"jsonrpc" "2.0" "id" 1} wanted)
           (answer script {:handler (fn [{:keys [call]} m] {:response (:response (call m))})})))))

(deftest a-named-refusal-reaches-the-client
  (let [refuse (fn [& _] (mcp/rpc-error! -32050 "not signed" {:data {:why "key"}}))
        wanted {"code" -32050 "message" "not signed" "data" {"why" "key"}}]
    (doseq [opts [{:handler refuse} {:headers refuse} {:headers refuse :handler (fn [{:keys [call]} m] (call m))}]
            line [(request-line 1 "tools/list") init]
            :when (not (and (= line init) (:handler opts) (nil? (:headers opts))))]
      (is (= wanted (get (answer {} opts line) "error"))))))

(deftest what-a-handler-may-not-return-is-an-error-and-nothing-is-sent
  (let [modern (request-line 1 "tools/list" (modern-params {}))
        meta-key (fn [k v] (fn [_ m] {:forward (assoc-in m ["params" "_meta" k] v)}))]
    (doseq [[what handler line]
            [["throws" (fn [_ _] (throw (ex-info "s3cret" {}))) modern]
             ["an Error" (fn [_ _] (throw (StackOverflowError. "s3cret"))) modern]
             ["nil" (constantly nil) modern]
             ["two keys" (fn [_ m] {:forward m :result {}}) modern]
             ["another key" (constantly {:reply 1}) modern]
             ["a response that is none" (constantly {:response {"id" 1}}) modern]
             ["no message" (constantly {:forward "x"}) modern]
             ["initialize" (fn [_ m] {:forward (assoc m "method" "initialize")}) modern]
             ["a call of initialize" (fn [{:keys [call]} _] (call {"method" "initialize"})) modern]
             ["another version" (meta-key mcp/meta-protocol-version "2025-11-25") modern]
             ["other capabilities" (meta-key mcp/meta-client-capabilities {}) modern]
             ["no _meta" (fn [_ m] {:forward (update m "params" dissoc "_meta")}) modern]
             ["another era" (meta-key mcp/meta-protocol-version up/modern) (request-line 1 "tools/list")]]]
      (testing what
        (fake-server/with-server {}
          (fn [server]
            (let [seen (atom [])
                  [line & more] (piped server {:handler handler :on-failure #(swap! seen conj (:stage %))} [line])]
              (is (nil? more))
              (is (= {"code" mcp/internal-error "message" "internal error: the handler failed" "data" {"reason" "handler"}}
                     (get (json/parse-string line) "error")))
              (is (= [:handler] @seen))
              (is (= [] (fake-server/requests server))))))))))

(deftest a-call-relays-notifications-only-when-asked
  (fake-server/with-server
    (fn [r] (up/stream #(up/write! % (str (up/event {:jsonrpc "2.0" :method "notifications/progress" :params {:progressToken 1 :progress 1}})
                                          (up/event {:jsonrpc "2.0" :id (get (message r) "id") :result {}})))))
    (fn [server]
      (doseq [[relay? n] [[true 2] [false 1] [nil 1]]]
        (is (= n (count (piped server {:handler (fn [{:keys [call]} m] (call m {:relay? relay?}) {:result {}})} [(request-line 1 "x")])))
            (str relay?))))))

(deftest a-modern-call-takes-its-meta-from-the-request
  (fake-server/with-server #(up/result % {})
    (fn [server]
      (piped server {:handler (fn [{:keys [call]} _]
                                (call {"method" "a"})
                                (call {"method" "b" "params" {"x" 1 "_meta" {mcp/meta-client-capabilities {} "own" 1}}})
                                {:result {}})}
             [(request-line 1 "x" (modern-params {"_meta" {"progressToken" 3}}))])
      (let [[a b] (map #(get-in (message %) ["params" "_meta"]) (fake-server/requests server))]
        (is (= (get (modern-params {}) "_meta") a) "the progress token is the handler's to pass on")
        (is (= (assoc (get (modern-params {}) "_meta") mcp/meta-client-capabilities {} "own" 1) b))
        (is (= [up/modern "a"] ((juxt #(get % "mcp-protocol-version") #(get % "mcp-method"))
                                (:headers (first (fake-server/requests server))))))))))

;; Errors

(deftest a-failure-is-answered-with-its-reason
  (doseq [[script opts data] [[{:status 401 :headers {"Content-Type" "text/plain"} :body "who?"} {} {"reason" "unauthorized" "status" 401 "ran" "no"}]
                              [{:status 403} {} {"reason" "forbidden" "status" 403 "ran" "no"}]
                              [{:status 500} {} {"reason" "http-status" "status" 500 "ran" "unknown"}]
                              [{:reset? true} {} {"reason" "broken" "ran" "unknown"}]
                              [(up/stream (fn [_])) {} {"reason" "ended-early" "status" 200 "ran" "unknown"}]]]
    (let [{:strs [id error]} (answer script opts)]
      (is (= [1 mcp/internal-error data] [id (get error "code") (get error "data")]))
      (is (str/starts-with? (get error "message") "internal error: ")))))

(deftest a-deadline-is-answered-as-a-timeout
  (let [clock (fake-clock/clock)
        gone (promise)]
    (fake-server/with-server
      ;; the deadline passes once the endpoint has the request
      (fn [r] (when (get (message r) "id") (fake-clock/advance! clock 200) (deref gone 5000 nil)) {:status 202})
      (fn [server]
        (with-pipe server {:deadline-ms 200 :clock clock}
          (fn [pipe]
            (fake/feed! pipe (text-of (request-line 1 "tools/list")))
            (let [{:strs [id error]} (json/parse-string (first (wait-for pipe 1)))]
              (is (= [1 mcp/internal-error {"reason" "timeout" "ran" "unknown"}] [id (get error "code") (get error "data")])))
            (deliver gone true)))))))

(deftest an-error-with-a-null-id-gets-the-id-of-the-request
  (is (= {"jsonrpc" "2.0" "id" 1 "error" {"code" -32000 "message" "slow down" "data" {"retry_after_seconds" 7}}}
         (answer (up/json-answer 429 {:jsonrpc "2.0" :id nil :error {:code -32000 :message "slow down" :data {:retry_after_seconds 7}}}) {}))))

(deftest input-that-is-no-request-is-answered-and-not-sent
  (fake-server/with-server {}
    (fn [server]
      (doseq [[line wanted] [["{" [nil mcp/parse-error]]
                             ["[]" [nil mcp/invalid-request]]
                             ["[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"x\"}]" [nil mcp/invalid-request]]
                             ["7" [nil mcp/invalid-request]]
                             ["{\"id\":3,\"method\":\"x\"}" [3 mcp/invalid-request]]
                             ["{\"jsonrpc\":\"2.0\",\"id\":null,\"method\":\"x\"}" [nil mcp/invalid-request]]
                             ["{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"x\",\"params\":[1]}" [4 mcp/invalid-params]]
                             [(str "\"" (str/join (repeat 300 "a")) "\"") [nil mcp/parse-error]]]]
        (let [[a & more] (map json/parse-string (piped server {:max-message-bytes 200} [line]))]
          (is (nil? more))
          (is (= wanted [(get a "id") (get-in a ["error" "code"])]) line)))
      (testing "a response is dropped and reported"
        (let [seen (atom [])]
          (is (= [] (piped server {:on-failure #(swap! seen conj (:reason %))} ["{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}"])))
          (is (= [:response] @seen))))
      (is (= [] (fake-server/requests server))))))

(deftest a-failed-initialize-can-be-sent-again
  (let [n (atom 0)]
    (fake-server/with-server
      (fn [r] (if (= 1 (swap! n inc)) {:silent? true} (or (up/handshake r "s1") (up/result r {}))))
      (fn [server]
        (let [[a b c] (map json/parse-string
                           (piped server {:initialize-timeout-ms 1500} [init (assoc init :id 1) initialized (request-line 2 "x")]))]
          (is (= [0 "timeout"] [(get a "id") (get-in a ["error" "data" "reason"])]))
          (is (= [1 "2025-11-25"] [(get b "id") (get-in b ["result" "protocolVersion"])]))
          (is (= 2 (get c "id"))))))))

(deftest no-answer-holds-a-secret
  (let [secret "s3cret-value"
        headers (constantly {"Authorization" secret})]
    (doseq [[what script opts] [["401" {:status 401 :body secret} {:headers headers}]
                                ["500" {:status 500 :body secret} {:headers headers}]
                                ["no JSON" {:headers {"Content-Type" "application/json"} :body secret} {:headers headers}]
                                ["no JSON in a stream" (up/stream #(up/write! % (up/event secret))) {:headers headers}]
                                ["a foreign id" (up/json-answer {:jsonrpc "2.0" :id secret :result secret}) {:headers headers}]
                                ["reset" {:reset? true} {:headers headers}]
                                ["a bad header" {} {:headers (constantly {"X" (str secret "\n")})}]
                                ["a throwing header function" {} {:headers (fn [_] (throw (ex-info secret {:k secret})))}]
                                ["a throwing handler" {} {:handler (fn [_ _] (throw (ex-info secret {:k secret})))}]]]
      (testing what
        (fake-server/with-server script
          (fn [server]
            (let [text (str/join (piped server opts [(request-line 1 "tools/list")]))]
              (is (str/includes? text "internal error"))
              (is (not (str/includes? text secret))))))))))

;; Fidelity

(deftest an-unchanged-message-keeps-its-text
  (let [digits "0.1234567890123456789"
        line (str "{\"jsonrpc\": \"2.0\", \"id\":1,\"method\":\"x\",\"params\":{\"n\":" digits "}}")
        answer-text (str "{\r\n  \"jsonrpc\": \"2.0\",\n\n  \"id\": 1,\r  \"result\": {\"n\": " digits ", \"t\": \"a\u202eb\u200bä\"}\n}\n")]
    (doseq [script [{:headers {"Content-Type" "application/json"} :body answer-text}
                    (up/stream #(up/write! % (str (str/join (map (fn [l] (str "data: " l "\n")) (str/split answer-text #"\r\n|\n|\r"))) "\n")))]]
      (fake-server/with-server script
        (fn [server]
          (let [[out & more] (piped server {} [line])]
            (is (nil? more))
            (is (= line (:body (first (fake-server/requests server)))))
            (is (str/includes? out (str "\"n\": " digits)))
            (is (str/includes? out "a\\u202Eb\\u200Bä"))
            (is (not (re-find #"[\r\n]" out)))
            (is (= "a\u202eb\u200bä" (get-in (json/parse-string out) ["result" "t"])))))))))

;; Options

(deftest the-options-are-checked
  (doseq [opts [nil {} {:url "http://127.0.0.1:1" :other 1} {:url "http://127.0.0.1:1" :timeout-ms 1}
                {:url "http://127.0.0.1:1" :handler {}} {:url "http://127.0.0.1:1" :port 1}
                {:url "http://127.0.0.1:1" :max-requests 0} {:url "http://127.0.0.1:1" :deadline-ms nil}
                {:url "http://127.0.0.1:1" :shutdown-ms -1} {:url "http://example.org"} {:url "http://127.0.0.1:1" :headers 1}]]
    (is (= ::proxy/invalid-arguments
           (try (proxy/serve opts) (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
        (pr-str opts)))
  (doseq [f [#(proxy/request-transform 1) #(proxy/merge-meta nil {}) #(proxy/merge-meta {} nil)]]
    (is (= ::proxy/invalid-arguments (try (f) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))
