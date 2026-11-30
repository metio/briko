;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-stdio-clock-test
  "briko.mcp.stdio/serve measures its shutdown wait on the monotonic
   reading of its :clock, never on the wall clock."
  (:require [briko.clock :as clock]
            [briko.mcp :as mcp]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [cheshire.core :as json]
            [clojure.test :refer [deftest is]]))

(defrecord ^:private SteppingClock [wall offset by-ns]
  clock/Clock
  (-wall-ms [_] (swap! wall + 3600000))
  (-mono-ns [_] (+ (System/nanoTime) (long (swap! offset + (long by-ns)))))
  (-sleep-ms [_ ms] (Thread/sleep (long ms))))

(defn- stepping
  "A clock whose wall reading jumps an hour forward at every reading, and
   whose monotonic reading is System/nanoTime moved by-ns further at
   every reading."
  [by-ns]
  (->SteppingClock (atom 0) (atom 0) by-ns))

(defn- napping-server
  "A server whose tool `nap` sleeps for its argument `ms` and the
   in-flight feature over reg."
  [reg]
  (mcp/server {:server-info {:name "s" :version "1"}
               :features [(mcp/tools [{:name "nap" :inputSchema {:type "object" :properties {:ms {:type "integer"}}}
                                       :call (fn [args _]
                                               (Thread/sleep (long (get args "ms" 0)))
                                               {:text "awake"})}])
                          (inflight/feature reg)]}))

(defn- nap-input
  "One line asking for a nap of ms milliseconds."
  [ms]
  (str (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" "tools/call"
                              "params" {"name" "nap" "arguments" {"ms" ms}}})
       "\n"))

(defn- awake?
  "Whether a line among written carries the nap's result."
  [written]
  (boolean (some #(= "awake" (get-in (json/parse-string %) ["result" "content" 0 "text"])) written)))

(deftest a-wall-clock-step-does-not-cut-the-shutdown-wait-short
  (let [reg (inflight/registry)
        p (fake/port (nap-input 200))]
    (stdio/serve (napping-server reg) {:port p :inflight reg :shutdown-ms 5000 :clock (stepping 0)})
    (is (awake? (fake/written p)) "the request finished within the monotonic wait")))

(deftest the-shutdown-wait-runs-on-the-monotonic-reading-of-the-clock
  (let [reg (inflight/registry)
        p (fake/port (nap-input 3000))
        start (clock/mono-ns clock/system)]
    ;; Every reading moves the monotonic counter ten seconds, past the
    ;; 5 s wait, so serve cancels the nap at once.
    (stdio/serve (napping-server reg) {:port p :inflight reg :shutdown-ms 5000 :clock (stepping 10000000000)})
    (is (< (clock/elapsed-ms clock/system start) 2500) "serve did not wait for the nap")
    ;; Whether the interrupted call still gets an error answer depends on
    ;; when the interrupt reaches it, so only the nap's result is ruled out.
    (is (not (awake? (fake/written p))) "the nap was cancelled before it finished")))

(deftest serve-refuses-a-clock-that-is-none
  (doseq [x [:system (fn [] 0)]]
    (is (= ::stdio/invalid-arguments
           (try (stdio/serve (napping-server (inflight/registry)) {:port (fake/port "") :clock x}) nil
                (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
        (pr-str x))))
