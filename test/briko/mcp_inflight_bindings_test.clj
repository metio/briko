;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-inflight-bindings-test
  (:require [briko.mcp :as mcp]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(def ^:dynamic *who*
  "What the calling thread bound; :unbound outside a binding."
  :unbound)

(deftest a-request-runs-with-the-callers-bindings
  (let [reg (inflight/registry)
        seen (promise)
        outcome (binding [*who* :caller]
                  (inflight/start! reg [nil 1] (fn [_] *who*)
                                   {:on-outcome (fn [_] (deliver seen *who*))}))]
    (is (= {:outcome :done :value :caller} (deref outcome 5000 nil)) "the request saw the binding")
    (is (= :caller (deref seen 5000 nil)) ":on-outcome saw it too")))

(deftest a-binding-made-after-start-does-not-reach-the-request
  (let [reg (inflight/registry)
        go (promise)
        outcome (binding [*who* :at-start]
                  (let [o (inflight/start! reg [nil 1] (fn [_] @go *who*) nil)]
                    (binding [*who* :later]
                      (deliver go true)
                      o)))]
    (is (= :at-start (:value (deref outcome 5000 nil))))))

(deftest without-a-binding-the-root-value-is-seen
  (let [outcome (inflight/start! (inflight/registry) [nil 1] (fn [_] *who*) nil)]
    (is (= :unbound (:value (deref outcome 5000 nil))))))

(deftest a-tool-served-over-stdio-with-a-registry-sees-the-binding
  (let [server (mcp/server {:server-info {:name "s" :version "1"}
                            :features [(mcp/tools [{:name "who" :inputSchema {:type "object"}
                                                    :call (fn [_ _] {:text (str *who*)})}])]})
        msgs [{"jsonrpc" "2.0" "id" 0 "method" "initialize"
               "params" {"protocolVersion" "2025-11-25" "capabilities" {} "clientInfo" {"name" "c" "version" "1"}}}
              {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "who" "arguments" {}}}]
        p (fake/port (str/join (map #(str (json/generate-string %) "\n") msgs)))
        reg (inflight/registry)]
    (binding [*who* :serving-thread]
      (stdio/serve server {:port p :inflight reg}))
    (let [answer (some #(let [m (json/parse-string %)] (when (= 1 (get m "id")) m)) (fake/written p))]
      (is (= ":serving-thread" (get-in answer ["result" "content" 0 "text"]))))))
