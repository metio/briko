;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-notify-test
  (:require [briko.clock.fake :as cfake]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.http :as http]
            [briko.mcp.http.fake :as hfake]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.logging :as logging]
            [briko.mcp.session :as session]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28" "io.modelcontextprotocol/clientCapabilities" {}})

(defn- wait-cancelled
  "Waits until the request is cancelled or `gate` is delivered."
  [request gate]
  (loop []
    (cond (realized? gate) :released
          (mcp/cancelled? request) :cancelled
          :else (do (Thread/sleep 2) (recur)))))

(defn- tools
  "The demo tools: `count` sends progress for each of :steps and logs,
   `wait` waits for the promise in `gate` or its cancellation."
  [gate cancelled]
  (mcp/tools [{:name "count" :inputSchema {:type "object" :properties {:steps {:type "integer"}}}
               :call (fn [args request]
                       (doseq [i (range 1 (inc (long (get args "steps" 2))))]
                         (mcp/progress! request i {:total (get args "steps" 2) :message (str "step " i)})
                         (logging/log! request "info" {:step i})
                         (logging/log! request "debug" {:step i}))
                       {:text "counted"})}
              {:name "wait" :inputSchema {:type "object"}
               :call (fn [_ request]
                       (let [r (wait-cancelled request gate)]
                         (when (= :cancelled r) (deliver cancelled true))
                         {:text (name r)}))}]))

(defn- demo
  "A server with the demo tools, logging, and cancellation over `reg`."
  [{:keys [gate cancelled reg sessions]}]
  (mcp/server {:server-info {:name "demo" :version "1"}
               :features (cond-> [(tools (or gate (promise)) (or cancelled (promise)))
                                  (logging/feature (cond-> {} sessions (assoc :sessions sessions)))]
                           reg (conj (inflight/feature reg)))}))

(defn- modern-call
  "A modern tools/call message of `tool` with `args`, id `id`, and `meta`
   merged into its _meta."
  [id tool args meta]
  {"jsonrpc" "2.0" "id" id "method" "tools/call"
   "params" {"name" tool "arguments" args "_meta" (merge modern-meta meta)}})

(deftest handlers-send-notifications-through-the-transport
  (let [sent (atom [])
        {:keys [response]} (mcp/handle-message (demo {}) (modern-call 1 "count" {"steps" 3}
                                                                      {"progressToken" "p1" "io.modelcontextprotocol/logLevel" "info"})
                                               {:emit (fn [m] (swap! sent conj m) true)})]
    (is (= "counted" (get-in response [:result :content 0 :text])))
    (is (= [1 2 3] (map #(get-in % [:params :progress]) (filter #(= "notifications/progress" (:method %)) @sent))))
    (is (every? #(= "p1" (get-in % [:params :progressToken])) (filter #(= "notifications/progress" (:method %)) @sent)))
    (is (= [{:level "info" :data {:step 1}} {:level "info" :data {:step 2}} {:level "info" :data {:step 3}}]
           (map :params (filter #(= "notifications/message" (:method %)) @sent)))
        "debug is below the level")))

(deftest no-notification-without-what-asks-for-it
  (let [sent (atom [])
        emit (fn [m] (swap! sent conj m) true)]
    (mcp/handle-message (demo {}) (modern-call 1 "count" {"steps" 2} {}) {:emit emit})
    (is (empty? @sent) "no progress token and no log level")
    (testing "a level outside the list is refused before the handler runs"
      (let [{:keys [status response]} (mcp/handle-message (demo {}) (modern-call 2 "count" {} {"io.modelcontextprotocol/logLevel" "loud"})
                                                          {:emit emit})]
        (is (= 400 status))
        (is (= mcp/invalid-params (get-in response [:error :code])))
        (is (empty? @sent))))))

(deftest progress-must-increase-and-stops-once-cancelled
  (let [sent (atom [])
        signal (cancel/token)
        result (atom nil)
        server (mcp/server {:server-info {:name "s" :version "1"}
                            :features [(mcp/tools [{:name "p" :inputSchema {:type "object"}
                                                    :call (fn [_ r]
                                                            (reset! result [(mcp/progress! r 1)
                                                                            (mcp/progress! r 1)
                                                                            (mcp/progress! r 0.5)
                                                                            (mcp/progress! r 2.5)
                                                                            (do (cancel/cancel! signal) (mcp/progress! r 3))])
                                                            {:text "ok"})}])]})]
    (mcp/handle-message server (modern-call 1 "p" {} {"progressToken" 7}) {:emit (fn [m] (swap! sent conj m) true) :signal signal})
    (is (= [true false false true false] @result))
    (is (= [1 2.5] (map #(get-in % [:params :progress]) @sent)))))

(deftest any-progress-sequence-is-sent-strictly-increasing
  (let [result (tc/quick-check 200
                               (prop/for-all [steps (gen/vector (gen/one-of [gen/small-integer (gen/double* {:infinite? false :NaN? false})]))]
                                 (let [sent (atom [])
                                       server (mcp/server {:server-info {:name "s" :version "1"}
                                                           :features [(mcp/tools [{:name "p" :inputSchema {:type "object"}
                                                                                   :call (fn [_ r] (run! #(mcp/progress! r %) steps) {:text "ok"})}])]})]
                                   (mcp/handle-message server (modern-call 1 "p" {} {"progressToken" "t"}) {:emit (fn [m] (swap! sent conj m) true)})
                                   (let [ps (map #(double (get-in % [:params :progress])) @sent)]
                                     (and (apply < ##-Inf ps)
                                          (= (count ps)
                                             (if (seq steps) (count (dedupe (reductions max (map double steps)))) 0)))))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

(deftest logging-levels-follow-the-era
  (let [sessions (session/registry)
        sid (session/open! sessions)
        server (demo {:sessions sessions})
        legacy (fn [method params] (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" method "params" params} {:session sid}))]
    (testing "modern: setLevel is gone"
      (let [{:keys [status response]} (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "logging/setLevel"
                                                                  "params" {"level" "info" "_meta" modern-meta}})]
        (is (= 404 status))
        (is (= mcp/method-not-found (get-in response [:error :code])))))
    (testing "legacy: setLevel keeps the level in the session"
      (is (= mcp/invalid-params (get-in (legacy "logging/setLevel" {"level" "loud"}) [:response :error :code])))
      (is (= {} (get-in (legacy "logging/setLevel" {"level" "warning"}) [:response :result])))
      (is (= "warning" (:log-level (session/state sessions sid))))
      (let [sent (atom [])
            l (mcp/server {:server-info {:name "s" :version "1"}
                           :features [(logging/feature {:sessions sessions})
                                      (mcp/tools [{:name "l" :inputSchema {:type "object"}
                                                   :call (fn [_ r] {:text (pr-str [(logging/log! r "info" "i") (logging/log! r "error" "e")])})}])]})]
        (is (= "[false true]" (get-in (mcp/handle-message l {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "l"}}
                                                          {:session sid :emit (fn [m] (swap! sent conj m) true)})
                                      [:response :result :content 0 :text])))
        (is (= ["e"] (map #(get-in % [:params :data]) @sent)))))
    (testing "legacy without a session to keep the level in"
      (is (= mcp/internal-error (get-in (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "logging/setLevel"
                                                                    "params" {"level" "info"}})
                                        [:response :error :code]))))
    (testing "the capability is advertised only with the feature"
      (is (contains? (get-in (legacy "initialize" {}) [:response :result :capabilities]) :logging))
      (is (not (contains? (get-in (mcp/handle-message (mcp/server {:server-info {:name "s" :version "1"} :features []})
                                                      {"jsonrpc" "2.0" "id" 1 "method" "initialize"})
                                  [:response :result :capabilities])
                          :logging))))))

(deftest the-limiter-drops-what-exceeds-the-rate
  (let [c (cfake/clock)
        l (logging/limiter {:per-second 2 :burst 3 :clock c})]
    (is (= [true true true false] (repeatedly 4 #(logging/take! l))))
    (cfake/advance! c 500)
    (is (= [true false] (repeatedly 2 #(logging/take! l))) "one token in half a second")
    (cfake/advance! c 10000)
    (is (= [true true true false] (repeatedly 4 #(logging/take! l))) "refilled to the burst, no further")))

(deftest logging-refuses-what-it-cannot-use
  (doseq [opts [{:limiter :x} {:sessions :x} {:other 1}]]
    (is (= ::logging/invalid-arguments
           (try (logging/feature opts) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
        (pr-str opts)))
  (is (= ::logging/invalid-arguments
         (try (logging/log! {} "verbose" "x") nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))

(deftest features-may-handle-notifications
  (let [seen (atom [])
        server (mcp/server {:server-info {:name "s" :version "1"}
                            :features [{:notifications {"notifications/x" (fn [params _] (swap! seen conj params) (throw (ex-info "dropped" {})))}}]})]
    (is (= {:response nil :status 202}
           (mcp/handle-message server {"jsonrpc" "2.0" "method" "notifications/x" "params" {"a" 1}})))
    (is (= [{"a" 1}] @seen))
    (is (thrown? clojure.lang.ExceptionInfo
                 (mcp/server {:server-info {:name "s" :version "1"}
                              :features [{:notifications {"n" identity}} {:notifications {"n" identity}}]}))
        "two features cannot handle one notification")))

(deftest messages-are-classified-for-transports
  (is (= {:kind :request :id 1 :method "a"} (mcp/classify {"jsonrpc" "2.0" "id" 1 "method" "a"})))
  (is (= {:kind :notification :method "n"} (mcp/classify {"jsonrpc" "2.0" "method" "n"})))
  (doseq [m [{"jsonrpc" "2.0" "id" 1.5 "method" "a"} {"jsonrpc" "1.0" "id" 1 "method" "a"} {"id" 1} [1] nil]]
    (is (= {:kind :other} (mcp/classify m)) (pr-str m))))

;; stdio

(defn- line [m] (json/generate-string m))

(defn- parsed [lines] (mapv json/parse-string lines))

(deftest stdio-runs-requests-concurrently-and-cancels-them
  (let [reg (inflight/registry)
        cancelled (promise)
        p (fake/pipe)
        done (future (stdio/serve (demo {:reg reg :cancelled cancelled}) {:port p :inflight reg}))]
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "wait"}}))
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 2 "method" "tools/call" "params" {"name" "count" "arguments" {"steps" 2}
                                                                                "_meta" {"progressToken" "c"}}}))
    (let [w (parsed (fake/await-written p #(some (fn [l] (re-find #"\"id\":2" l)) %) 2000))]
      (is (= ["notifications/progress" "notifications/progress"] (keep #(get % "method") w))
          "the second request ran while the first waited")
      (is (= "counted" (get-in (last w) ["result" "content" 0 "text"]))))
    (fake/feed! p (line {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" {"requestId" 1 "reason" "stop"}}))
    (is (true? (deref cancelled 2000 false)) "the cancellation reached the handler")
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 3 "method" "ping"}))
    (let [w (parsed (fake/await-written p #(some (fn [l] (re-find #"\"id\":3" l)) %) 2000))]
      (is (= [2 3] (keep #(get % "id") w)) "the cancelled request is answered nothing"))
    (fake/end! p)
    (is (nil? (deref done 2000 ::timeout)))
    (is (empty? (inflight/running reg)))))

(deftest stdio-bounds-the-requests-in-flight
  (let [reg (inflight/registry {:max-requests 1})
        gate (promise)
        p (fake/pipe)
        done (future (stdio/serve (demo {:reg reg :gate gate}) {:port p :inflight reg}))]
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "wait"}}))
    (fake/await-written p (constantly false) 100)
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "wait"}}))
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 2 "method" "tools/call" "params" {"name" "wait"}}))
    (let [w (parsed (fake/await-written p #(= 2 (count %)) 2000))]
      (is (= [-32600 -32603] (map #(get-in % ["error" "code"]) w)) "a reused id, then the bound")
      (is (= "busy" (get-in (second w) ["error" "data" "reason"]))))
    (deliver gate :go)
    (let [w (parsed (fake/await-written p #(= 3 (count %)) 2000))]
      (is (= "released" (get-in (last w) ["result" "content" 0 "text"]))))
    (fake/end! p)
    (is (nil? (deref done 2000 ::timeout)))))

(deftest stdio-answers-a-request-past-its-deadline
  (let [reg (inflight/registry {:deadline-ms 50})
        p (fake/pipe)
        done (future (stdio/serve (demo {:reg reg}) {:port p :inflight reg}))]
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 9 "method" "tools/call" "params" {"name" "wait"}}))
    (let [w (parsed (fake/await-written p seq 2000))]
      (is (= -32603 (get-in w [0 "error" "code"])))
      (is (= "deadline" (get-in w [0 "error" "data" "reason"]))))
    (fake/end! p)
    (is (nil? (deref done 2000 ::timeout)))))

(deftest stdio-keeps-one-session-for-the-connection
  (let [sessions (session/registry)
        p (fake/port (str (line {"jsonrpc" "2.0" "id" 1 "method" "logging/setLevel" "params" {"level" "error"}}) "\n"
                          (line {"jsonrpc" "2.0" "method" "n"}) "\n"))
        seen (atom nil)]
    (stdio/serve (mcp/server {:server-info {:name "s" :version "1"}
                              :features [(logging/feature {:sessions sessions})
                                         {:notifications {"n" (fn [_ r] (reset! seen (:session r)))}}]})
                 {:port p :sessions sessions})
    (is (= {} (get (first (parsed (fake/written p))) "result")) "setLevel found the session")
    (is (string? @seen) "every message carries the session")
    (is (empty? (session/ids sessions)) "closed when the input ended")))

;; HTTP

(defn- modern-headers
  "The headers of a modern tools/call of `tool`, with `extra`."
  [tool extra]
  (merge {"mcp-protocol-version" "2026-07-28" "mcp-method" "tools/call" "mcp-name" tool "content-type" "application/json"}
         extra))

(defn- post
  "Runs serve! for a POST of `msg` with `headers`, returning the fake
   responder's log."
  ([server msg headers] (post server msg headers nil nil))
  ([server msg headers opts r]
   (let [r (or r (hfake/responder))]
     (http/serve! server {:method :post :headers headers :body (json/generate-string msg)} r
                  (merge {:guard (constantly nil)} opts))
     (hfake/log r))))

(defn- events [log] (mapv #(json/parse-string (second %)) (filter #(= :event (first %)) log)))

(deftest http-streams-notifications-when-the-client-takes-events
  (let [log (post (demo {}) (modern-call 1 "count" {"steps" 2} {"progressToken" "p"})
                  (modern-headers "count" {"accept" "application/json, text/event-stream"}))]
    (is (= [:open :event :event :event :close] (map first log)))
    (is (= http/sse-headers (second (first log))))
    (let [es (events log)]
      (is (= ["notifications/progress" "notifications/progress" nil] (map #(get % "method") es)))
      (is (= "counted" (get-in (last es) ["result" "content" 0 "text"])) "the response ends the stream"))))

(deftest http-answers-json-without-notifications-otherwise
  (testing "the client takes only JSON"
    (let [log (post (demo {}) (modern-call 1 "count" {"steps" 2} {"progressToken" "p"})
                    (modern-headers "count" {"accept" "application/json"}))]
      (is (= [:respond] (map first log)))
      (is (= "counted" (get-in (json/parse-string (:body (second (first log)))) ["result" "content" 0 "text"])))))
  (testing "negative control: nothing to stream answers JSON even when events are taken"
    (is (= [:respond] (map first (post (demo {}) (modern-call 1 "count" {"steps" 2} {})
                                       (modern-headers "count" {"accept" "text/event-stream, application/json"})))))))

(deftest a-modern-client-closing-the-stream-cancels-its-request
  (let [cancelled (promise)
        server (mcp/server {:server-info {:name "s" :version "1"}
                            :features [(mcp/tools [{:name "spin" :inputSchema {:type "object"}
                                                    :call (fn [_ r]
                                                            (loop [i 1]
                                                              (if (mcp/progress! r i)
                                                                (do (Thread/sleep 1) (recur (inc i)))
                                                                (do (deliver cancelled (mcp/cancelled? r)) {:text "stopped"}))))}])]})
        r (hfake/responder {:accept-events 2})
        log (post server (modern-call 1 "spin" {} {"progressToken" 1})
                  (modern-headers "spin" {"accept" "text/event-stream"}) nil r)]
    (is (true? (deref cancelled 2000 false)))
    (is (= [:open :event :event :close] (map first log)) "answered nothing after the client went")))

(deftest the-callers-signal-cancels-a-modern-request
  (let [signal (cancel/token)
        cancelled (promise)
        f (future (post (demo {:cancelled cancelled}) (modern-call 1 "wait" {} {}) (modern-headers "wait" {})
                        {:signal signal} nil))]
    (Thread/sleep 50)
    (cancel/cancel! signal :disconnected)
    (is (true? (deref cancelled 2000 false)))
    (is (= [[:respond {:status 204 :headers {} :body ""}]] (deref f 2000 ::timeout)))))

(defn- wait-running
  "Waits until `reg` runs a request, for up to a second; its keys."
  [reg]
  (loop [n 0] (if (or (seq (inflight/running reg)) (< 200 n)) (inflight/running reg) (do (Thread/sleep 5) (recur (inc n))))))

(deftest http-cancels-a-legacy-request-through-another-post-of-its-session
  (let [reg (inflight/registry)
        sessions (session/registry)
        cancelled (promise)
        server (demo {:reg reg :cancelled cancelled :sessions sessions})
        opts {:inflight reg :sessions sessions}
        init (post server {"jsonrpc" "2.0" "id" 1 "method" "initialize" "params" {"protocolVersion" "2025-11-25"}} {} opts nil)
        sid (get-in (second (first init)) [:headers "Mcp-Session-Id"])
        legacy {"mcp-protocol-version" "2025-11-25" "mcp-session-id" sid}
        f (future (post server {"jsonrpc" "2.0" "id" "w" "method" "tools/call" "params" {"name" "wait" "arguments" {}}}
                        legacy opts nil))]
    (is (= #{[sid "w"]} (wait-running reg)))
    (let [log (post server {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" {"requestId" "w"}} legacy opts nil)]
      (is (= 202 (:status (second (first log))))))
    (is (true? (deref cancelled 2000 false)))
    (is (= [[:respond {:status 204 :headers {} :body ""}]] (deref f 2000 ::timeout)))))

(deftest a-sessionless-notification-cannot-cancel-another-clients-request
  (let [reg (inflight/registry)
        gate (promise)
        cancelled (promise)
        server (demo {:reg reg :gate gate :cancelled cancelled})
        f (future (post server (modern-call "w" "wait" {} {}) (modern-headers "wait" {}) {:inflight reg} nil))]
    (is (= 1 (count (wait-running reg))))
    (let [log (post server {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" {"requestId" "w" "_meta" modern-meta}}
                    {"mcp-protocol-version" "2026-07-28" "mcp-method" "notifications/cancelled"} {:inflight reg} nil)]
      (is (= 202 (:status (second (first log))))))
    (is (= ::not-cancelled (deref cancelled 200 ::not-cancelled)))
    (deliver gate true)
    (is (= "released" (get-in (json/parse-string (:body (second (first (deref f 2000 ::timeout)))))
                              ["result" "content" 0 "text"])))))

(deftest two-sessionless-clients-may-run-the-same-id-at-once
  (let [reg (inflight/registry)
        gate (promise)
        server (demo {:reg reg :gate gate})
        call #(future (post server (modern-call 1 "wait" {} {}) (modern-headers "wait" {}) {:inflight reg} nil))
        a (call)
        b (call)]
    (is (= 2 (count (loop [n 0] (let [r (inflight/running reg)]
                                  (if (or (= 2 (count r)) (< 200 n)) r (do (Thread/sleep 5) (recur (inc n)))))))))
    (deliver gate true)
    (doseq [f [a b]]
      (let [[[kind response]] (deref f 2000 ::timeout)]
        (is (= :respond kind))
        (is (= 200 (:status response)))
        (is (= "released" (get-in (json/parse-string (:body response)) ["result" "content" 0 "text"])))))))

(deftest http-legacy-sessions-are-minted-checked-and-ended
  (let [sessions (session/registry)
        server (demo {:sessions sessions})
        opts {:sessions sessions}
        legacy {"mcp-protocol-version" "2025-11-25"}
        init (post server {"jsonrpc" "2.0" "id" 1 "method" "initialize" "params" {"protocolVersion" "2025-11-25"}} {} opts nil)
        sid (get-in (second (first init)) [:headers "Mcp-Session-Id"])]
    (is (string? sid))
    (is (= #{sid} (session/ids sessions)))
    (is (= 400 (:status (second (first (post server {"jsonrpc" "2.0" "id" 2 "method" "tools/list"} legacy opts nil)))))
        "no session id")
    (is (= 404 (:status (second (first (post server {"jsonrpc" "2.0" "id" 2 "method" "tools/list"}
                                             (assoc legacy "mcp-session-id" "unknown") opts nil))))))
    (is (= 200 (:status (second (first (post server {"jsonrpc" "2.0" "id" 2 "method" "tools/list"}
                                             (assoc legacy "mcp-session-id" sid) opts nil))))))
    (testing "the session keeps the log level"
      (post server {"jsonrpc" "2.0" "id" 3 "method" "logging/setLevel" "params" {"level" "debug"}}
            (assoc legacy "mcp-session-id" sid) opts nil)
      (is (= "debug" (:log-level (session/state sessions sid)))))
    (testing "a modern request carries no session"
      (is (= 200 (:status (second (first (post server (modern-call 4 "count" {} {}) (modern-headers "count" {}) opts nil)))))))
    (let [del (fn [h] (let [r (hfake/responder)]
                        (http/serve! server {:method :delete :headers h} r {:guard (constantly nil) :sessions sessions})
                        (:status (second (first (hfake/log r))))))]
      (is (= 400 (del {})))
      (is (= 204 (del {"mcp-session-id" sid})))
      (is (= 404 (del {"mcp-session-id" sid}))))
    (is (= 404 (:status (second (first (post server {"jsonrpc" "2.0" "id" 5 "method" "tools/list"}
                                             (assoc legacy "mcp-session-id" sid) opts nil)))))
        "an ended session")))

(deftest http-serve-refuses-what-it-cannot-use
  (let [r (hfake/responder)]
    (is (thrown? clojure.lang.ExceptionInfo (http/serve! (demo {}) {:method :post} r {})) "no guard")
    (is (thrown? clojure.lang.ExceptionInfo (http/serve! (demo {}) {:method :post} r {:guard (constantly nil) :inflight {}})))
    (is (thrown? clojure.lang.ExceptionInfo (http/serve! (demo {}) {:method :post} r {:guard (constantly nil) :signal :x})))
    (is (thrown? clojure.lang.ExceptionInfo (http/serve! (demo {}) {:method :post} r {:guard (constantly nil) :other 1})))
    (is (thrown? clojure.lang.ExceptionInfo (http/serve! (demo {}) {:method :post} :r {:guard (constantly nil)})))
    (http/serve! (demo {}) {:method :get} r {:guard (constantly nil)})
    (is (= 405 (:status (second (first (hfake/log r))))) "GET belongs to the subscription stream")
    (let [r (hfake/responder)]
      (http/serve! (demo {}) {:method :post} r {:guard (constantly {:status 403 :headers {} :body ""})})
      (is (= 403 (:status (second (first (hfake/log r)))))))))

(deftest the-callers-signal-does-not-cancel-a-legacy-request
  (doseq [opts [{} {:inflight (inflight/registry)}]]
    (testing (if (:inflight opts) "under an inflight registry" "on the serving thread")
      (let [signal (doto (cancel/token) (cancel/cancel! :disconnected))
            server (demo (cond-> {} (:inflight opts) (assoc :reg (:inflight opts))))
            log (post server {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "count" "arguments" {"steps" 1}}}
                      {"mcp-protocol-version" "2025-11-25"} (assoc opts :signal signal) nil)
            [kind response] (first log)]
        (is (= :respond kind))
        (is (= 200 (:status response)) "a disconnection is no cancellation")
        (is (= "counted" (get-in (json/parse-string (:body response)) ["result" "content" 0 "text"])))))))

(defn- blocked-or-done?
  "Whether thread `t` waits on a monitor or a condition, or has ended.
   Every waiting state counts, since babashka's `locking` may wait
   rather than block."
  [^Thread t]
  (contains? #{"BLOCKED" "WAITING" "TIMED_WAITING" "TERMINATED"} (str (.getState t))))

(deftest progress-stays-increasing-across-threads-of-one-request
  (let [sent (atom [])
        req (promise)
        other (promise)
        server (mcp/server {:server-info {:name "s" :version "1"}
                            :features [(mcp/tools [{:name "p" :inputSchema {:type "object"}
                                                    :call (fn [_ r] (deliver req r) (mcp/progress! r 4) {:text "ok"})}])]})
        ;; While progress 4 is on its way out, a second thread of the
        ;; same request sends 3; emit returns only once that thread
        ;; finished or waits, so 3 can never be checked after 4 was
        ;; recorded unless something holds it back.
        emit (fn [m]
               (swap! sent conj (get-in m [:params :progress]))
               (when (= 4 (get-in m [:params :progress]))
                 (let [t (Thread. ^Runnable (fn [] (deliver other (mcp/progress! @req 3))))]
                   (.start t)
                   (loop [n 0]
                     (when (and (< n 2000) (not (blocked-or-done? t)))
                       (Thread/sleep 1)
                       (recur (inc n))))
                   (is (blocked-or-done? t) "the second thread ran into progress! within two seconds")))
               true)]
    (mcp/handle-message server (modern-call 1 "p" {} {"progressToken" "t"}) {:emit emit})
    (is (false? (deref other 5000 ::timeout)) "3 after 4 is not sent")
    (is (= [4] @sent))))
