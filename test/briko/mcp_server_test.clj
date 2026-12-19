;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-server-test
  "Servers composed from features: tool argument checks, one-page lists,
   caching hints, header characters and messages as bytes."
  (:require [briko.mcp :as mcp]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private calls (atom []))

(def ^:private note-tool
  {:name "note"
   :title "Note"
   :description "Writes a note."
   :annotations {:readOnlyHint false :destructiveHint false}
   :inputSchema {:type "object"
                 :properties {:text {:type "string"}
                              :count {:type "integer"}
                              :ratio {:type "number"}
                              :tags {:type "array"}
                              :labels {:type "object"}
                              :pinned {:type "boolean"}
                              :maybe {:type ["string" "null"]}}
                 :required ["text"]}
   :call (fn [args _] (swap! calls conj args) {:text "noted"})})

(def ^:private open-tool
  {:name "open"
   :inputSchema {"type" "object" "additionalProperties" true}
   :call (fn [args _] {:text (pr-str (sort (keys args)))})})

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28"
   "io.modelcontextprotocol/clientInfo" {"name" "test" "version" "1"}
   "io.modelcontextprotocol/clientCapabilities" {}})

(defn- srv
  ([features] (srv features nil))
  ([features extra]
   (mcp/server (merge {:server-info {:name "t" :version "1"}
                       :cache {:ttlMs 1000 :cacheScope "public"}
                       :features features}
                      extra))))

(defn- rpc
  "The response to method with params, through JSON and back."
  ([server method params] (rpc server method params nil))
  ([server method params headers]
   (-> (mcp/handle-line server (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" method "params" params})
                        {:headers headers})
       :response json/generate-string json/parse-string)))

(defn- call [server tool args]
  (get (rpc server "tools/call" {"name" tool "arguments" args}) "result"))

(deftest a-call-whose-arguments-fit-the-schema-runs-the-tool
  (reset! calls [])
  (let [server (srv [(mcp/tools [note-tool])])
        args {"text" "hi" "count" 3 "ratio" 0.5 "tags" ["a"] "labels" {"k" "v"} "pinned" true "maybe" nil}]
    (is (= {"content" [{"type" "text" "text" "noted"}] "isError" false} (call server "note" args)))
    (is (= [args] @calls))
    (testing "an integer is a number and a whole double an integer"
      (is (false? (get (call server "note" {"text" "x" "ratio" 2}) "isError")))
      (is (false? (get (call server "note" {"text" "x" "count" 2.0}) "isError"))))
    (testing "a null optional parameter counts as absent"
      (is (false? (get (call server "note" {"text" "x" "count" nil}) "isError"))))))

(deftest arguments-that-do-not-fit-are-a-tool-error-naming-the-parameter
  (reset! calls [])
  (let [server (srv [(mcp/tools [note-tool])])
        takes "; it takes count, labels, maybe, pinned, ratio, tags, text"]
    (doseq [[args text] [[{"text" "x" "colour" "red"} (str "note has no parameter colour" takes)]
                         [{"text" "x" "b" 1 "a" 2} (str "note has no parameter a" takes)]
                         [{} (str "note needs the parameter text" takes)]
                         [{"text" nil} (str "note needs the parameter text" takes)]
                         [{"text" 7} "note takes text as string, not integer"]
                         [{"text" "x" "count" 1.5} "note takes count as integer, not number"]
                         [{"text" "x" "count" "1"} "note takes count as integer, not string"]
                         [{"text" "x" "tags" {}} "note takes tags as array, not object"]
                         [{"text" "x" "labels" []} "note takes labels as object, not array"]
                         [{"text" "x" "pinned" "true"} "note takes pinned as boolean, not string"]
                         [{"text" "x" "maybe" 1} "note takes maybe as string or null, not integer"]]]
      (is (= {"content" [{"type" "text" "text" text}] "isError" true} (call server "note" args)) (pr-str args)))
    (is (= [] @calls) "the tool never ran"))
  (testing "unknown parameters are checked before missing ones"
    (is (str/includes? (get-in (call (srv [(mcp/tools [note-tool])]) "note" {"x" 1}) ["content" 0 "text"])
                       "no parameter x")))
  (testing "the application renders the refusal"
    (let [server (srv [(mcp/tools [note-tool] {:refusal (fn [e] (str (name (:reason (ex-data e))) "/" (:parameter (ex-data e))))})])]
      (is (= "unknown-parameter/colour" (get-in (call server "note" {"text" "x" "colour" 1}) ["content" 0 "text"])))
      (is (= "missing-parameter/text" (get-in (call server "note" {}) ["content" 0 "text"])))
      (is (= "wrong-type/text" (get-in (call server "note" {"text" 1}) ["content" 0 "text"])))))
  (testing "a refusal's data names the tool, the parameter and the reason"
    (let [seen (atom nil)
          server (srv [(mcp/tools [note-tool] {:refusal (fn [e] (reset! seen (ex-data e)) "no")})])]
      (call server "note" {"text" "x" "colour" 1})
      (is (= {:type ::mcp/invalid-tool-arguments :reason ::mcp/unknown-parameter :tool "note" :parameter "colour"} @seen))
      (is (contains? mcp/refusal-types (:type @seen))))))

(deftest missing-required-parameters-are-named-in-name-order
  (let [seen (atom nil)
        tool {:name "t"
              :inputSchema {"type" "object"
                            "properties" {"a" {"type" "string"} "b" {"type" "string"}}
                            "required" ["b" "a"]}
              :call (fn [_ _] {:text "ran"})}
        server (srv [(mcp/tools [tool] {:refusal (fn [e] (reset! seen (ex-data e)) "no")})])]
    (call server "t" {})
    (is (= {:type ::mcp/invalid-tool-arguments :reason ::mcp/missing-parameter :tool "t" :parameter "a"} @seen))))

(deftest a-schema-that-takes-more-takes-unknown-parameters
  (is (= "(\"a\" \"b\")" (get-in (call (srv [(mcp/tools [open-tool])]) "open" {"b" 1 "a" 2}) ["content" 0 "text"]))))

(deftest tools-list-states-what-the-check-enforces
  (let [listed (get-in (rpc (srv [(mcp/tools [note-tool open-tool])]) "tools/list" {}) ["result" "tools"])]
    (is (= ["note" "open"] (map #(get % "name") listed)))
    (is (false? (get-in listed [0 "inputSchema" "additionalProperties"])))
    (is (true? (get-in listed [1 "inputSchema" "additionalProperties"])) "a schema's own choice stays")
    (is (= {"readOnlyHint" false "destructiveHint" false} (get-in listed [0 "annotations"])))
    (is (= "Note" (get-in listed [0 "title"])))
    (is (not-any? #(contains? % "call") listed))))

(deftest a-tool-definition-is-checked
  (doseq [bad [[{:name "has space" :inputSchema {:type "object"} :call identity}]
               [{:name "" :inputSchema {:type "object"} :call identity}]
               [{:name (str/join (repeat 129 "a")) :inputSchema {:type "object"} :call identity}]
               [{:name "x" :inputSchema {:type "object"}}]
               [{:name "x" :call identity}]
               [{:name "x" :inputSchema {:type "string"} :call identity}]
               [{:name "x" :inputSchema {:type "object" :properties {:a {:type "text"}}} :call identity}]
               [{:name "x" :inputSchema {:type "object" :properties {:a "string"}} :call identity}]
               [{:name "x" :inputSchema {:type "object" :properties {:a {:type "string"}} :required ["b"]} :call identity}]
               [{:name "x" :inputSchema {:type "object"} :call identity} {:name "x" :inputSchema {:type "object"} :call identity}]
               {:name "x"}]]
    (is (= ::mcp/invalid-arguments (:type (ex-data (try (mcp/tools bad) nil (catch clojure.lang.ExceptionInfo e e)))))
        (pr-str bad)))
  (is (= ::mcp/invalid-arguments (:type (ex-data (try (mcp/tools [] {:refusal "x"}) nil (catch clojure.lang.ExceptionInfo e e))))))
  (testing "negative control: the largest name and every type are taken"
    (is (map? (mcp/tools [{:name (str/join (repeat 128 "a")) :inputSchema {:type "object"} :call identity}
                          note-tool])))))

(deftest features-merge-their-capabilities-and-handlers
  (let [skills {:capabilities {:resources {} :extensions {"io.modelcontextprotocol/skills" {}}}
                :handlers {"resources/list" (fn [_ _] {:resources []})}}
        other {:capabilities {:extensions {"x/y" {}}} :handlers {"x/get" (fn [_ _] {:ok true})}}
        server (srv [(mcp/tools [note-tool]) skills other])
        caps (get-in (rpc server "initialize" {}) ["result" "capabilities"])]
    (is (= {"tools" {} "resources" {} "extensions" {"io.modelcontextprotocol/skills" {} "x/y" {}}} caps))
    (is (= {"ok" true} (get (rpc server "x/get" {}) "result")))
    (testing "resources/templates/list is answered when resources are announced"
      (is (= {"resourceTemplates" [] "ttlMs" 1000 "cacheScope" "public"}
             (get (rpc server "resources/templates/list" {}) "result"))))
    (testing "negative control: without resources it is an unknown method"
      (is (= -32601 (get-in (rpc (srv [(mcp/tools [])]) "resources/templates/list" {}) ["error" "code"]))))))

(deftest every-list-answers-in-one-page-and-refuses-a-cursor
  (let [server (srv [(mcp/tools [note-tool])]
                    {:handlers {"resources/list" (fn [_ _] {:resources []})
                                "skills/list" (fn [_ _] {:skills []})
                                "prompts/list" (fn [_ _] {:prompts []})}
                     :capabilities {:resources {}}})]
    (doseq [m (sort mcp/list-methods)]
      (is (nil? (get-in (rpc server m {}) ["result" "nextCursor"])) m)
      (doseq [cursor ["abc" "" 0]]
        (let [e (get (rpc server m {"cursor" cursor}) "error")]
          (is (= -32602 (get e "code")) (str m " " (pr-str cursor)))
          (is (str/includes? (get e "message") "cursor")))))
    (testing "negative control: a null cursor is no cursor, and other methods ignore the key"
      (is (contains? (get (rpc server "tools/list" {"cursor" nil}) "result") "tools"))
      (is (= {} (get (rpc server "ping" {"cursor" "x"}) "result"))))))

(deftest cacheable-results-carry-the-servers-hints
  (let [server (srv [(mcp/tools [note-tool])]
                    {:capabilities {:resources {}}
                     :handlers {"resources/list" (fn [_ _] {:resources []})
                                "resources/read" (fn [_ _] {:contents [] :ttlMs 5 :cacheScope "private"})
                                "skills/get" (fn [_ _] {:skill {}})}})]
    (doseq [m ["tools/list" "resources/list" "resources/templates/list" "skills/get"]]
      (is (= [1000 "public"] (mapv (get (rpc server m {}) "result") ["ttlMs" "cacheScope"])) m))
    (testing "a handler's own hints win"
      (is (= 5 (get-in (rpc server "resources/read" {}) ["result" "ttlMs"]))))
    (testing "server/discover carries them"
      (is (= 1000 (get-in (rpc server "server/discover" {"_meta" modern-meta}) ["result" "ttlMs"]))))
    (testing "a tool call is not cacheable"
      (is (not (contains? (call server "note" {"text" "x"}) "ttlMs"))))
    (testing "a server naming no hints says to cache nothing"
      (is (= {"tools" [] "ttlMs" 0 "cacheScope" "private"}
             (get (rpc (mcp/server {:server-info {:name "x"} :features [(mcp/tools [])]}) "tools/list" {}) "result"))))))

(deftest a-mirrored-header-with-characters-a-header-cannot-carry-is-a-mismatch
  (let [server (srv [(mcp/tools [note-tool])])
        body (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" "tools/call"
                                    "params" {"name" "note" "arguments" {"text" "x"} "_meta" modern-meta}})
        headers {"mcp-protocol-version" "2026-07-28" "mcp-method" "tools/call" "mcp-name" "note"}]
    (is (= 200 (:status (mcp/handle-line server body {:headers headers}))) "positive control")
    (doseq [[h v] [["mcp-name" "no\u0000te"] ["mcp-name" "nöte"] ["mcp-method" "tools/call\n"]]]
      (let [{:keys [status response]} (mcp/handle-line server body {:headers (assoc headers h v)})]
        (is (= 400 status) (pr-str v))
        (is (= -32020 (get-in response [:error :code])) (pr-str v))))
    (testing "negative control: a header text with spaces is compared, and differs"
      (is (= -32020 (get-in (mcp/handle-line server body {:headers (assoc headers "mcp-name" "no te")}) [:response :error :code]))))))

(deftest a-message-as-bytes-must-be-valid-utf-8
  (let [server (srv [(mcp/tools [note-tool])])
        ping (.getBytes "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}" "UTF-8")]
    (is (= {:jsonrpc "2.0" :id 1 :result {}} (:response (mcp/handle-line server ping))))
    (doseq [bad (map #(byte-array (map unchecked-byte %)) [[0x7b 0xff 0x7d] [0x22 0xc3 0x22] [0x22 0xed 0xa0 0x80 0x22]])]
      (let [r (:response (mcp/handle-line server bad))]
        (is (= -32700 (get-in r [:error :code])))
        (is (= "invalid-utf8" (get-in r [:error :data :rule])))))
    (testing "the bound counts the bytes"
      (is (= "too-large" (get-in (mcp/handle-line server ping {:max-message-bytes 10}) [:response :error :data :rule]))))))

;; babashka carries test.check without its clojure.test integration, so
;; the property runs through quick-check inside a deftest.
(def ^:private json-value
  (gen/recursive-gen (fn [inner] (gen/one-of [(gen/vector inner 0 3) (gen/map gen/string inner {:max-elements 3})]))
                     (gen/one-of [gen/small-integer gen/string gen/boolean (gen/return nil)
                                  (gen/double* {:infinite? false :NaN? false})])))

(deftest any-arguments-get-a-tool-result
  (let [server (srv [(mcp/tools [note-tool])])
        result (tc/quick-check
                300
                (prop/for-all [args (gen/map (gen/elements ["text" "count" "ratio" "tags" "labels" "pinned" "maybe" "x"]) json-value)]
                  (let [r (call server "note" args)]
                    (and (boolean? (get r "isError"))
                         (string? (get-in r ["content" 0 "text"]))))))]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))
