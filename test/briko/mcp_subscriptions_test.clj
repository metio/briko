;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-subscriptions-test
  (:require [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.http :as http]
            [briko.mcp.http.fake :as hfake]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.session :as session]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [briko.mcp.subscriptions :as subs]
            [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28" "io.modelcontextprotocol/clientCapabilities" {}})

(def ^:private sid-key "io.modelcontextprotocol/subscriptionId")

(defn- refusal
  "The :type of the refusal `f` throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- eventually
  "Waits up to two seconds until `(f)` is truthy, and returns its value."
  [f]
  (loop [n 0]
    (or (f) (when (< n 400) (Thread/sleep 5) (recur (inc n))))))

(defn- server
  "A server with the feature of hub `h` and `features`."
  [h & features]
  (mcp/server {:server-info {:name "s" :version "1"} :features (into [(subs/feature h)] features)}))

(defn- listen-msg
  "A modern subscriptions/listen with id `id` and filter `f`."
  [id f]
  {"jsonrpc" "2.0" "id" id "method" "subscriptions/listen" "params" {"notifications" f "_meta" modern-meta}})

(defn- start-listen
  "Runs subscriptions/listen of `msg` on `srv` in a future with a
   recording emit; returns [future sent-atom signal]."
  ([srv msg] (start-listen srv msg (fn [_] true)))
  ([srv msg before-emit]
   (let [sent (atom [])
         signal (cancel/token)]
     [(future (mcp/handle-message srv msg {:emit (fn [m] (and (before-emit m) (do (swap! sent conj m) true)))
                                           :signal signal :streams? true}))
      sent signal])))

(deftest a-listen-stream-is-acknowledged-fed-and-closed
  (let [h (subs/hub {:lists #{"tools"} :subscribe true})
        [f sent] (start-listen (server h) (listen-msg "l1" {"toolsListChanged" true "promptsListChanged" true
                                                            "resourceSubscriptions" ["file:///a" "file:///a"]}))]
    (is (eventually #(seq @sent)))
    (is (= {:jsonrpc "2.0" :method "notifications/subscriptions/acknowledged"
            :params {:_meta {sid-key "l1"} :notifications {"toolsListChanged" true "resourceSubscriptions" ["file:///a"]}}}
           (first @sent))
        "prompts are not honoured: the hub announces no prompt changes")
    (subs/list-changed! h "tools")
    (subs/resource-updated! h "file:///b")
    (subs/resource-updated! h "file:///a")
    (is (eventually #(= 3 (count @sent))))
    (subs/close! h)
    (let [{:keys [response]} (deref f 2000 ::timeout)]
      (is (= [["notifications/tools/list_changed" {:_meta {sid-key "l1"}}]
              ["notifications/resources/updated" {:uri "file:///a" :_meta {sid-key "l1"}}]
              ["notifications/cancelled" {:_meta {sid-key "l1"} :requestId "l1" :reason "the server closed the subscription"}]]
             (map (fn [m] [(:method m) (:params m)]) (rest @sent)))
          "file:///b is not watched")
      (is (= "complete" (get-in response [:result :resultType])))
      (is (= "l1" (get-in response [:result :_meta sid-key])) "the graceful end names the subscription"))
    (is (zero? (subs/subscribers h)))))

(deftest a-cancelled-listen-ends-and-frees-its-place
  (let [h (subs/hub {:lists #{"tools"} :max-subscribers 1})
        srv (server h)
        [f sent signal] (start-listen srv (listen-msg 1 {"toolsListChanged" true}))]
    (is (eventually #(seq @sent)))
    (testing "the hub is full"
      (let [{:keys [response]} (mcp/handle-message srv (listen-msg 2 {}) {:emit (constantly true) :streams? true})]
        (is (= mcp/internal-error (get-in response [:error :code])))
        (is (= "busy" (get-in response [:error :data :reason])))))
    (cancel/cancel! signal "bye")
    (deref f 2000 ::timeout)
    (is (zero? (subs/subscribers h)))
    (subs/list-changed! h "tools")
    (is (= 1 (count @sent)) "nothing after the cancellation")))

(deftest a-slow-reader-overflows-and-is-ended
  (let [h (subs/hub {:subscribe true :max-queue 2})
        gate (promise)
        [f sent] (start-listen (server h) (listen-msg 1 {"resourceSubscriptions" ["u"]})
                               (fn [m] (when-not (= "notifications/subscriptions/acknowledged" (:method m)) @gate) true))]
    (is (eventually #(seq @sent)))
    (dotimes [_ 6] (subs/resource-updated! h "u"))
    (deliver gate true)
    (let [{:keys [response]} (deref f 2000 ::timeout)]
      (is (= "too many undelivered notifications" (get-in (last @sent) [:params :reason])))
      (is (= "complete" (get-in response [:result :resultType]))))
    (is (< (count @sent) 8) "the overflowing notifications were dropped")))

(deftest listen-refuses-what-it-cannot-serve
  (let [h (subs/hub {:lists #{"tools"} :subscribe true :max-uris 2})
        srv (server h)
        ask (fn [msg opts] (mcp/handle-message srv msg opts))
        stream {:emit (constantly true) :streams? true}]
    (doseq [[why f] [["not an object" ["x"]]
                     ["not a boolean" {"toolsListChanged" "yes"}]
                     ["not strings" {"resourceSubscriptions" [1]}]
                     ["too many" {"resourceSubscriptions" ["a" "b" "c"]}]]]
      (let [{:keys [status response]} (ask (listen-msg 1 f) stream)]
        (is (= mcp/invalid-params (get-in response [:error :code])) why)
        (is (= 400 status) why)))
    (is (= mcp/internal-error (get-in (ask (listen-msg 1 {}) {:emit (constantly true)}) [:response :error :code]))
        "a transport that cannot hold the stream")
    (let [{:keys [status response]} (ask (listen-msg 1 {}) {:emit (constantly false) :streams? true})]
      (is (= [400 mcp/invalid-request] [status (get-in response [:error :code])]) "no stream to send on"))
    (is (= mcp/method-not-found (get-in (ask {"jsonrpc" "2.0" "id" 1 "method" "subscriptions/listen"} stream)
                                        [:response :error :code]))
        "legacy clients subscribe with resources/subscribe")
    (is (zero? (subs/subscribers h)) "no refusal leaves a subscriber behind")))

(deftest the-capabilities-follow-the-hub
  (let [caps (fn [h] (get-in (mcp/handle-message (server h) {"jsonrpc" "2.0" "id" 1 "method" "initialize"})
                             [:response :result :capabilities]))]
    (is (= {:tools {:listChanged true} :resources {:subscribe true}}
           (select-keys (caps (subs/hub {:lists #{"tools"} :subscribe true})) [:tools :prompts :resources])))
    (is (= {} (select-keys (caps (subs/hub {})) [:tools :prompts :resources])) "negative control: nothing to announce")
    (is (= {:listChanged true :subscribe true}
           (:resources (caps (subs/hub {:lists #{"resources"} :subscribe true})))))))

(deftest legacy-subscriptions-live-in-the-session
  (let [sessions (session/registry)
        sid (session/open! sessions)
        h (subs/hub {:lists #{"prompts"} :subscribe true :sessions sessions :max-uris 2})
        srv (server h)
        ask (fn [method params opts] (:response (mcp/handle-message srv {"jsonrpc" "2.0" "id" 1 "method" method "params" params} opts)))
        ch (subs/attach! h {:session sid})]
    (is (= :taken (subs/attach! h {:session sid})) "one channel per session")
    (is (= {} (:result (ask "resources/subscribe" {"uri" "a"} {:session sid}))))
    (is (= {} (:result (ask "resources/subscribe" {"uri" "b"} {:session sid}))))
    (is (= {} (:result (ask "resources/subscribe" {"uri" "a"} {:session sid}))) "again is no more")
    (is (= mcp/invalid-params (get-in (ask "resources/subscribe" {"uri" "c"} {:session sid}) [:error :code])) "the bound")
    (is (= {} (:result (ask "resources/unsubscribe" {"uri" "b"} {:session sid}))))
    (is (= #{"a"} (:subscriptions (session/state sessions sid))))
    (is (= mcp/internal-error (get-in (ask "resources/subscribe" {"uri" "a"} {}) [:error :code])) "no session")
    (is (= mcp/invalid-params (get-in (ask "resources/subscribe" {"uri" 1} {:session sid}) [:error :code])))
    (is (= mcp/method-not-found (get-in (ask "resources/subscribe" {"uri" "a" "_meta" modern-meta} {}) [:error :code]))
        "modern clients use subscriptions/listen")
    (subs/resource-updated! h "b")
    (subs/resource-updated! h "a")
    (subs/list-changed! h "prompts")
    (is (= [["notifications/resources/updated" {:uri "a"}] ["notifications/prompts/list_changed" {}]]
           (map (fn [m] [(:method m) (:params m)]) [(subs/next! ch 100) (subs/next! ch 100)]))
        "no subscription id outside a modern stream")
    (is (nil? (subs/next! ch 20)))
    (subs/close! h)
    (is (= :closed (subs/next! ch 20)))))

(deftest hubs-refuse-what-they-cannot-use
  (doseq [opts [nil {:lists #{"files"}} {:lists ["tools"]} {:subscribe "yes"} {:sessions {}} {:max-queue 0} {:other 1}]]
    (is (= ::subs/invalid-arguments (refusal #(subs/hub opts))) (pr-str opts)))
  (let [h (subs/hub {:lists #{"tools"}})]
    (is (= ::subs/invalid-arguments (refusal #(subs/list-changed! h "prompts"))))
    (is (= ::subs/invalid-arguments (refusal #(subs/resource-updated! h "u"))) "built without :subscribe")
    (is (nil? (subs/list-changed! h "tools")) "negative control")))

(deftest a-stream-receives-exactly-what-it-asked-for
  (let [kinds ["tools" "prompts" "resources"]
        result (tc/quick-check 200
                               (prop/for-all [wanted (gen/set (gen/elements kinds))
                                              uris (gen/set (gen/elements ["a" "b" "c"]))
                                              events (gen/vector (gen/one-of [(gen/fmap #(vector :list %) (gen/elements kinds))
                                                                              (gen/fmap #(vector :uri %) (gen/elements ["a" "b" "c" "d"]))])
                                                                 0 20)]
                                 (let [h (subs/hub {:lists (set kinds) :subscribe true})
                                       sub (subs/attach! h {:listen-id 1 :lists wanted :uris uris})]
                                   (doseq [[k v] events]
                                     (if (= :list k) (subs/list-changed! h v) (subs/resource-updated! h v)))
                                   (let [got (loop [acc []] (let [m (subs/next! sub 0)] (if (map? m) (recur (conj acc m)) acc)))
                                         expected (filter (fn [[k v]] (if (= :list k) (contains? wanted v) (contains? uris v))) events)]
                                     (and (= (count expected) (count got))
                                          (every? #(= 1 (get-in % [:params :_meta sid-key])) got))))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

;; stdio

(defn- line [m] (json/generate-string m))

(defn- written [p] (mapv json/parse-string (fake/written p)))

(deftest stdio-holds-a-listen-open-and-ends-it-on-cancel
  (let [h (subs/hub {:lists #{"tools"}})
        reg (inflight/registry)
        p (fake/pipe)
        done (future (stdio/serve (server h (inflight/feature reg)) {:port p :inflight reg :subscriptions h}))]
    (fake/feed! p (line (listen-msg 5 {"toolsListChanged" true})))
    (is (eventually #(seq (fake/written p))))
    (subs/list-changed! h "tools")
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 6 "method" "ping"}))
    (is (eventually #(= 3 (count (fake/written p)))))
    (fake/feed! p (line {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" {"requestId" 5}}))
    (is (eventually #(zero? (subs/subscribers h))))
    (fake/end! p)
    (is (nil? (deref done 2000 ::timeout)))
    (let [w (written p)]
      (is (= "notifications/subscriptions/acknowledged" (get (first w) "method")))
      (is (= #{["notifications/tools/list_changed" 5] [nil nil]}
             (set (map (fn [m] [(get m "method") (get-in m ["params" "_meta" sid-key])]) (rest w))))
          "the ping was answered while the stream stayed open")
      (is (= 3 (count w)) "the cancelled listen is answered nothing"))))

(deftest stdio-is-the-legacy-sessions-channel
  (let [sessions (session/registry)
        h (subs/hub {:subscribe true :sessions sessions})
        p (fake/pipe)
        done (future (stdio/serve (server h) {:port p :sessions sessions :subscriptions h}))]
    (subs/resource-updated! h "a")
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 1 "method" "initialize" "params" {"protocolVersion" "2025-11-25"}}))
    (fake/feed! p (line {"jsonrpc" "2.0" "id" 2 "method" "resources/subscribe" "params" {"uri" "a"}}))
    (is (eventually #(= 2 (count (fake/written p)))))
    (is (= 1 (subs/subscribers h)) "the channel opened with initialize")
    (subs/resource-updated! h "a")
    (is (eventually #(= 3 (count (fake/written p)))))
    (fake/end! p)
    (is (nil? (deref done 2000 ::timeout)))
    (is (= {"jsonrpc" "2.0" "method" "notifications/resources/updated" "params" {"uri" "a"}} (last (written p))))
    (is (zero? (subs/subscribers h)) "the channel ends with the connection")))

;; HTTP

(defn- events [log] (mapv #(json/parse-string (second %)) (filter #(= :event (first %)) log)))

(deftest http-holds-a-listen-on-its-response-stream
  (let [h (subs/hub {:lists #{"tools"}})
        r (hfake/responder)
        msg (listen-msg 9 {"toolsListChanged" true})
        f (future (http/serve! (server h) {:method :post :body (json/generate-string msg)
                                           :headers {"mcp-protocol-version" "2026-07-28" "mcp-method" "subscriptions/listen"
                                                     "accept" "application/json, text/event-stream"}}
                               r {:guard (constantly nil)}))]
    (is (eventually #(seq (events (hfake/log r)))))
    (subs/list-changed! h "tools")
    (is (eventually #(= 2 (count (events (hfake/log r))))))
    (subs/close! h)
    (deref f 2000 ::timeout)
    (let [log (hfake/log r)]
      (is (= [:open :event :event :event :event :close] (map first log)))
      (is (= ["notifications/subscriptions/acknowledged" "notifications/tools/list_changed" "notifications/cancelled" nil]
             (map #(get % "method") (events log))))
      (is (= 9 (get-in (last (events log)) ["result" "_meta" sid-key]))))))

(deftest http-listen-needs-an-event-stream
  (let [h (subs/hub {:lists #{"tools"}})
        r (hfake/responder)]
    (http/serve! (server h) {:method :post :body (json/generate-string (listen-msg 1 {}))
                             :headers {"mcp-protocol-version" "2026-07-28" "mcp-method" "subscriptions/listen"
                                       "accept" "application/json"}}
                 r {:guard (constantly nil)})
    (is (= 400 (:status (second (first (hfake/log r))))))
    (is (zero? (subs/subscribers h)))))

(deftest http-get-is-the-legacy-sessions-channel
  (let [sessions (session/registry)
        h (subs/hub {:subscribe true :lists #{"tools"} :sessions sessions})
        srv (server h)
        opts {:guard (constantly nil) :sessions sessions :subscriptions h}
        sid (session/open! sessions)
        get! (fn [headers] (let [r (hfake/responder)] (http/serve! srv {:method :get :headers headers} r opts) (hfake/log r)))
        status (fn [log] (:status (second (first log))))
        legacy {"mcp-session-id" sid "accept" "text/event-stream"}
        r (hfake/responder)
        f (future (http/serve! srv {:method :get :headers legacy} r opts))]
    (is (eventually #(= 1 (subs/subscribers h))))
    (testing "refusals"
      (is (= 409 (status (get! legacy))) "one stream per session")
      (is (= 405 (status (get! (assoc legacy "mcp-protocol-version" "2026-07-28")))))
      (is (= 406 (status (get! (dissoc legacy "accept")))))
      (is (= 400 (status (get! (dissoc legacy "mcp-session-id")))))
      (is (= 404 (status (get! (assoc legacy "mcp-session-id" "gone")))))
      (let [r (hfake/responder)]
        (http/serve! srv {:method :get :headers legacy} r {:guard (constantly nil)})
        (is (= ["POST"] [(get-in (second (first (hfake/log r))) [:headers "Allow"])]) "no hub, no GET")))
    (http/serve! srv {:method :post :body (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" "resources/subscribe" "params" {"uri" "a"}})
                      :headers {"mcp-session-id" sid "mcp-protocol-version" "2025-11-25"}}
                 (hfake/responder) opts)
    (subs/resource-updated! h "a")
    (subs/list-changed! h "tools")
    (is (eventually #(= 2 (count (events (hfake/log r))))))
    (session/close! sessions sid)
    (is (nil? (deref f 2000 ::timeout)) "the stream ends with the session")
    (is (= [:open :event :event :close] (map first (hfake/log r))))
    (is (= ["notifications/resources/updated" "notifications/tools/list_changed"] (map #(get % "method") (events (hfake/log r)))))
    (is (zero? (subs/subscribers h)))))

(defrecord ^:private ClosingResponder [log sessions sid gate]
  http/Responder
  (respond! [_ response] (swap! log conj [:respond response]) nil)
  (open-stream! [_ headers] (swap! log conj [:open headers]) nil)
  (send-event! [_ data]
    (swap! log conj [:event data])
    (session/close! sessions sid)
    (deref gate 2000 nil)
    true)
  (close-stream! [_] (swap! log conj [:close]) nil))

(deftest http-get-ends-with-its-session-while-events-are-queued
  (let [sessions (session/registry)
        h (subs/hub {:lists #{"tools"} :sessions sessions})
        sid (session/open! sessions)
        gate (promise)
        r (->ClosingResponder (atom []) sessions sid gate)
        f (future (http/serve! (server h) {:method :get :headers {"mcp-session-id" sid "accept" "text/event-stream"}} r
                               {:guard (constantly nil) :sessions sessions :subscriptions h}))]
    (is (eventually #(= 1 (subs/subscribers h))))
    (dotimes [_ 3] (subs/list-changed! h "tools"))
    (is (eventually #(seq (events @(:log r)))))
    (deliver gate true)
    (is (nil? (deref f 2000 ::timeout)) "the stream ends with the session")
    (is (= [:open :event :close] (map first @(:log r))) "no queued event follows the close")
    (is (zero? (subs/subscribers h)))))

(defn- paused-update!
  "Runs `f` while the first call of briko.mcp.session/update! waits:
   that call delivers `entered` and waits for `release` before it runs;
   later calls run at once."
  [entered release f]
  (let [original session/update!
        first? (atom true)]
    (with-redefs [session/update! (fn [& args]
                                    (when (compare-and-set! first? true false)
                                      (deliver entered true)
                                      (deref release 5000 nil))
                                    (apply original args))]
      (f))))

(deftest concurrent-legacy-subscribes-respect-max-uris
  (let [sessions (session/registry)
        sid (session/open! sessions)
        srv (server (subs/hub {:subscribe true :sessions sessions :max-uris 1}))
        ask (fn [uri] (:response (mcp/handle-message srv {"jsonrpc" "2.0" "id" 1 "method" "resources/subscribe" "params" {"uri" uri}}
                                                     {:session sid})))
        entered (promise)
        release (promise)]
    (paused-update! entered release
                    (fn []
                      (let [a (future (ask "a"))]
                        (is (true? (deref entered 5000 false)))
                        (let [b (ask "b")]
                          (deliver release true)
                          (let [answers [(deref a 5000 ::timeout) b]]
                            (is (= 1 (count (filter #(= mcp/invalid-params (get-in % [:error :code])) answers)))
                                "one of the two is refused")
                            (is (= 1 (count (filter #(= {} (:result %)) answers)))))))))
    (is (= 1 (count (:subscriptions (session/state sessions sid)))))))

(deftest a-subscribe-whose-session-closes-meanwhile-is-answered
  (let [sessions (session/registry)
        sid (session/open! sessions)
        srv (server (subs/hub {:subscribe true :sessions sessions :max-uris 1}))
        entered (promise)
        release (promise)]
    (paused-update! entered release
                    (fn []
                      (let [a (future (:response (mcp/handle-message srv {"jsonrpc" "2.0" "id" 1 "method" "resources/subscribe"
                                                                          "params" {"uri" "a"}}
                                                                     {:session sid})))]
                        (is (true? (deref entered 5000 false)))
                        (session/close! sessions sid)
                        (deliver release true)
                        (is (= {} (:result (deref a 5000 ::timeout))) "answered without an error"))))))
