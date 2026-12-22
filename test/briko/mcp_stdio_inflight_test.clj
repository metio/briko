;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-stdio-inflight-test
  (:require [briko.clock.fake :as cfake]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defrecord GatedPort [inner gated? entered gate]
  stdio/Port
  (read-bytes [_ buf] (stdio/read-bytes inner buf))
  (write-line [_ line]
    (when (gated? line)
      (deliver entered line)
      @gate)
    (stdio/write-line inner line)))

(defn- gated
  "A port over fake port `inner` whose write of a line for which `gated?`
   holds delivers that line to the promise `entered` and then blocks
   until the promise `gate` is delivered."
  [inner gated? entered gate]
  (->GatedPort inner gated? entered gate))

(defn- line
  "The JSON text of message `m`."
  [m]
  (json/generate-string m))

(defn- call
  "A tools/call request of tool `tool` with id `id` and `args`."
  [id tool args]
  {"jsonrpc" "2.0" "id" id "method" "tools/call" "params" {"name" tool "arguments" args}})

(def ^:private initialize
  {"jsonrpc" "2.0" "id" 0 "method" "initialize"
   "params" {"protocolVersion" "2025-11-25" "capabilities" {} "clientInfo" {"name" "c" "version" "1"}}})

(defn- input
  "The lines of `messages` as one input, each ended by a line feed."
  [messages]
  (str/join (map #(str (line %) "\n") messages)))

(defn- answer-ids
  "The ids of the answers among the `written` lines, as a set."
  [written]
  (set (keep #(get (json/parse-string %) "id") written)))

(defn- sleeping-server
  "A server whose tool `nap` sleeps for its argument `ms` and answers
   its argument `body`, and whose tool `hold` waits for the promise
   `release` without looking at its cancellation, then hands a log
   notification to the transport's :emit directly, past the cancellation
   check of briko.mcp/notify!, and answers `held`; it registers the cancellation
   feature over `reg`."
  [reg release]
  (mcp/server {:server-info {:name "s" :version "1"}
               :features [(mcp/tools [{:name "nap" :inputSchema {:type "object"}
                                       :call (fn [args _]
                                               (Thread/sleep (long (get args "ms" 0)))
                                               {:text (get args "body" "ok")})}
                                      {:name "hold" :inputSchema {:type "object"}
                                       :call (fn [_ request]
                                               @release
                                               ((:emit request) {:jsonrpc "2.0" :method "notifications/message" :params {:level "info" :data "late"}})
                                               {:text "held"})}])
                          (inflight/feature reg)]}))

(deftest serve-returns-only-after-the-last-answer-is-written
  (let [reg (inflight/registry)
        entered (promise)
        gate (promise)
        inner (fake/port (input [initialize (call 1 "nap" {})]))
        p (gated inner #(str/includes? % "\"id\":1") entered gate)
        done (future (stdio/serve (sleeping-server reg (promise)) {:port p :inflight reg}))]
    (is (some? (deref entered 2000 nil)) "the answer's write began")
    (is (empty? (inflight/running reg)) "the registry freed the key before the answer was written")
    (is (= ::serving (deref done 300 ::serving))
        "serve waits for the answer while its write is held, although the input ended and the registry is empty")
    (deliver gate :go)
    (is (nil? (deref done 2000 ::timeout)))
    (is (= #{0 1} (answer-ids (fake/written inner))) "both answers were written before serve returned")))

(deftest no-line-is-written-after-serve-returns
  (let [reg (inflight/registry)
        release (promise)
        p (fake/port (input [(call 1 "hold" {})]))]
    (stdio/serve (sleeping-server reg release) {:port p :inflight reg :shutdown-ms 20})
    (let [at-return (fake/written p)]
      (deliver release :go)
      (Thread/sleep 100)
      (is (empty? at-return) "a request cancelled at close is answered nothing")
      (is (= at-return (fake/written p))
          "a handler that ignores its cancellation writes neither notifications nor an answer once serve returned"))))

(deftest closing-cancels-only-the-requests-of-this-connection
  (let [reg (inflight/registry)
        other (inflight/start! reg [:elsewhere 1] (fn [token] (while (not (cancel/cancelled? token)) (Thread/sleep 2)) :stopped) nil)
        p (fake/port (input [(call 1 "nap" {"ms" 5})]))]
    (try
      (stdio/serve (sleeping-server reg (promise)) {:port p :inflight reg :shutdown-ms 20})
      (is (= #{1} (answer-ids (fake/written p))))
      (is (= #{[:elsewhere 1]} (inflight/running reg)) "a request another transport runs on the registry keeps running")
      (finally
        (inflight/cancel! reg [:elsewhere 1] :test)
        (deref other 2000 nil)))))

(deftest every-answer-is-written-before-serve-returns
  (let [result (tc/quick-check
                60
                (prop/for-all [naps (gen/vector (gen/choose 0 3) 1 6)
                               body-size (gen/choose 0 20000)]
                  (let [reg (inflight/registry)
                        body (str/join (repeat body-size "x"))
                        calls (map-indexed (fn [i ms] (call (inc i) "nap" {"ms" ms "body" body})) naps)
                        p (fake/port (input (cons initialize calls)))]
                    (stdio/serve (sleeping-server reg (promise)) {:port p :inflight reg})
                    (= (set (range (inc (count naps)))) (answer-ids (fake/written p))))))]
    (is (true? (:pass? result)) (pr-str (dissoc result :result)))))

(deftest many-runs-through-the-fake-port-lose-no-answer
  (let [lost (atom [])
        body (str/join (repeat 200000 "x"))]
    (dotimes [run 200]
      (let [reg (inflight/registry)
            p (fake/port (input [initialize (call 1 "nap" {"ms" (mod run 16) "body" body})]))]
        (stdio/serve (sleeping-server reg (promise)) {:port p :inflight reg})
        (when-not (= #{0 1} (answer-ids (fake/written p)))
          (swap! lost conj run))))
    (is (empty? @lost) (str "runs that lost an answer: " (pr-str @lost)))))

(deftest a-notification-serialised-across-the-deadline-is-not-written-after-the-answer
  (let [c (cfake/clock)
        reg (inflight/registry {:deadline-ms 1000 :clock c})
        entered (promise)
        hold (promise)
        sent (promise)
        ;; Realising the data runs while the notification is serialised,
        ;; so the handler sits inside the transport's write until hold.
        data (lazy-seq (deliver entered true) @hold ["late"])
        srv (mcp/server {:server-info {:name "s" :version "1"}
                         :features [(mcp/tools [{:name "slow" :inputSchema {:type "object"}
                                                 :call (fn [_ r]
                                                         (deliver sent (mcp/notify! r "notifications/message" {:level "info" :data data}))
                                                         {:text "done"})}])
                                    (inflight/feature reg)]})
        p (fake/pipe)
        done (future (stdio/serve srv {:port p :inflight reg}))]
    (fake/feed! p (line (call 1 "slow" {})))
    (is (true? (deref entered 5000 false)) "the handler is serialising its notification")
    (cfake/advance! c 2000)
    (let [w (fake/await-written p seq 5000)]
      (is (= "deadline" (get-in (json/parse-string (first w)) ["error" "data" "reason"]))))
    (deliver hold true)
    (is (false? (deref sent 5000 ::timeout)) "the notification is reported unsent")
    (fake/end! p)
    (is (nil? (deref done 5000 ::timeout)))
    (is (= 1 (count (fake/written p))) "no line follows the answer")))

(deftest a-helper-threads-notification-after-the-answer-is-dropped
  (let [go (promise)
        emitted (promise)
        srv (mcp/server {:server-info {:name "s" :version "1"}
                         :features [(mcp/tools [{:name "spawn" :inputSchema {:type "object"}
                                                 :call (fn [_ r]
                                                         (future @go
                                                                 (deliver emitted ((:emit r) {:jsonrpc "2.0" :method "notifications/message"
                                                                                              :params {:level "info" :data "late"}})))
                                                         {:text "answered"})}])]})
        p (fake/pipe)
        done (future (stdio/serve srv {:port p}))]
    (fake/feed! p (line (call 1 "spawn" {})))
    (let [w (fake/await-written p seq 5000)]
      (is (= "answered" (get-in (json/parse-string (first w)) ["result" "content" 0 "text"]))))
    (deliver go true)
    (is (not (deref emitted 5000 ::timeout)) "the helper's notification is reported unsent")
    (fake/end! p)
    (is (nil? (deref done 5000 ::timeout)))
    (is (= 1 (count (fake/written p))) "the answer is the last line")))
