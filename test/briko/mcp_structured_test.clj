;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-structured-test
  (:require [briko.mcp :as mcp]
            [clojure.test :refer [deftest is testing]]))

(def ^:private weather
  {:name "weather"
   :inputSchema {:type "object" :properties {:city {:type "string" :minLength 1} :days {:type "integer" :minimum 1 :maximum 7}}
                 :required ["city"]}
   :outputSchema {:type "object" :properties {:temperature {:type "number"} :conditions {:type "string"}}
                  :required ["temperature" "conditions"]}
   :call (fn [{:strs [city]} _]
           (case city
             "Nowhere" {:text "no such city" :error? true}
             "Broken" {:structured {:temperature "warm" :conditions "sunny"}}
             "Silent" {:text "fine"}
             {:structured {:temperature 22.5 :conditions "sunny"}}))})

(def ^:private users
  {:name "users"
   :inputSchema {:type "object"}
   :outputSchema {:type "array" :items {:type "object" :properties {:id {:type "string"}} :required ["id"]}}
   :call (fn [_ _] {:structured [{:id "1"} {:id "2"}] :text "two users"})})

(def ^:private free
  {:name "free" :inputSchema {:type "object"} :call (fn [_ _] {:structured {:any "thing"}})})

(def ^:private server
  (mcp/server {:server-info {:name "demo" :version "1"} :features [(mcp/tools [weather users free])]}))

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28" "io.modelcontextprotocol/clientCapabilities" {}})

(defn- rpc
  "The response to `method` with `params`, in the modern era when
   `modern?`."
  [modern? method params]
  (:response (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" method
                                         "params" (cond-> params modern? (assoc "_meta" modern-meta))})))

(defn- call
  "The result of calling tool `t` with `args`."
  ([t args] (call true t args))
  ([modern? t args] (:result (rpc modern? "tools/call" {"name" t "arguments" args}))))

(deftest structured-content-is-returned-with-its-json-as-text
  (is (= {:content [{:type "text" :text "{\"temperature\":22.5,\"conditions\":\"sunny\"}"}]
          :isError false
          :structuredContent {:temperature 22.5 :conditions "sunny"}}
         (dissoc (call "weather" {"city" "Oslo"}) :resultType :_meta)))
  (is (= "two users" (get-in (call "users" {}) [:content 0 :text])) "the tool's own text is kept")
  (is (= [{:id "1"} {:id "2"}] (:structuredContent (call "users" {}))) "any JSON value in the modern era")
  (is (= {:any "thing"} (:structuredContent (call "free" {}))) "a tool without output schema may return structured content"))

(deftest a-tool-error-needs-no-structured-content
  (is (= {:content [{:type "text" :text "no such city"}] :isError true}
         (dissoc (call "weather" {"city" "Nowhere"}) :resultType :_meta))))

(deftest structured-content-that-does-not-fit-is-a-server-error
  (let [r (rpc true "tools/call" {"name" "weather" "arguments" {"city" "Broken"}})]
    (is (= mcp/internal-error (get-in r [:error :code])))
    (is (= "internal error: tool weather returned structured content that does not fit its output schema at temperature: must be number, not string"
           (get-in r [:error :message]))))
  (is (= mcp/internal-error (get-in (rpc true "tools/call" {"name" "weather" "arguments" {"city" "Silent"}}) [:error :code]))
      "no structured content at all"))

(deftest nested-input-keywords-are-tool-errors
  (doseq [[args text] [[{"city" ""} "weather takes city: needs at least 1 characters"]
                       [{"city" "Oslo" "days" 9} "weather takes days: must be at most 7"]]]
    (let [r (call "weather" args)]
      (is (true? (:isError r)) (pr-str args))
      (is (= text (get-in r [:content 0 :text])))))
  (testing "negative control: arguments within the bounds run the tool"
    (is (false? (:isError (call "weather" {"city" "Oslo" "days" 7}))))))

(deftest the-schema-refusal-carries-its-errors
  (let [seen (atom nil)
        srv (mcp/server {:server-info {:name "x"}
                         :features [(mcp/tools [weather] {:refusal #(do (reset! seen (ex-data %)) "refused")})]})]
    (mcp/handle-message srv {"jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" {"name" "weather" "arguments" {"city" ""}}})
    (is (= {:type ::mcp/invalid-tool-arguments :reason ::mcp/schema :tool "weather" :parameter "city"}
           (dissoc @seen :errors)))
    (is (= [{:path ["city"] :keyword "minLength" :message "needs at least 1 characters"}] (:errors @seen)))))

(deftest a-legacy-client-sees-object-output-only
  (let [listed (fn [modern?] (into {} (map (fn [t] [(:name t) (:outputSchema t)])) (get-in (rpc modern? "tools/list" {}) [:result :tools])))]
    (is (= {"weather" (:outputSchema weather) "users" (:outputSchema users) "free" nil} (listed true)))
    (is (= {"weather" (:outputSchema weather) "users" nil "free" nil} (listed false))))
  (is (not (contains? (call false "users" {}) :structuredContent)) "an array is no structured content before 2026-07-28")
  (is (= {:temperature 22.5 :conditions "sunny"} (:structuredContent (call false "weather" {"city" "Oslo"})))))

(deftest schemas-briko-cannot-validate-are-refused-when-the-tool-is-defined
  (doseq [t [(assoc weather :outputSchema {:type "object" :patternProperties {}})
             (assoc weather :inputSchema {:type "object" :properties {:a {:type "string" :format "date" :contentEncoding "base64"}}})
             (assoc weather :outputSchema {:$ref "https://example.com/schema.json"})]]
    (is (= ::mcp/invalid-arguments (:type (ex-data (try (mcp/tools [t]) nil (catch clojure.lang.ExceptionInfo e e))))))))
