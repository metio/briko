;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-versions-test
  (:require [briko.mcp :as mcp]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.nio.charset StandardCharsets)
           (java.util Base64)))

(def ^:private sql
  {:name "execute_sql"
   :inputSchema {:type "object"
                 :properties {:region {:type "string" :x-mcp-header "Region"}
                              :limit {:type "integer" :x-mcp-header "Limit"}
                              :dry {:type "boolean" :x-mcp-header "Dry-Run"}
                              :target {:type "object" :properties {:db {:type "string" :x-mcp-header "Db"}}}
                              :query {:type "string"}}
                 :required ["query"]}
   :call (fn [args _] {:text (pr-str (into (sorted-map) args))})})

(def ^:private server
  (mcp/server {:server-info {:name "demo" :version "1"} :features [(mcp/tools [sql])]}))

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28" "io.modelcontextprotocol/clientCapabilities" {}})

(defn- call
  "The {:response :status} of a modern tools/call of execute_sql with
   `args` over HTTP with the standard headers and `extra` ones."
  [args extra]
  (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "tools/call"
                              "params" {"name" "execute_sql" "arguments" args "_meta" modern-meta}}
                      {:headers (merge {"mcp-protocol-version" "2026-07-28" "mcp-method" "tools/call" "mcp-name" "execute_sql"}
                                       extra)}))

(defn- b64
  "The Base64 sentinel form of `s`."
  [^String s]
  (str "=?base64?" (.encodeToString (Base64/getEncoder) (.getBytes s StandardCharsets/UTF_8)) "?="))

(deftest annotated-arguments-must-stand-in-their-headers
  (testing "every value mirrored, as its string form"
    (let [{:keys [status response]} (call {"query" "q" "region" "us-west1" "limit" 42 "dry" false "target" {"db" "main"}}
                                          {"mcp-param-region" "us-west1" "mcp-param-limit" "42"
                                           "mcp-param-dry-run" "false" "mcp-param-db" "main"})]
      (is (= 200 status))
      (is (false? (get-in response [:result :isError])))))
  (testing "a value outside the safe header characters, Base64 encoded"
    (is (= 200 (:status (call {"query" "q" "region" "Hello, 世界"} {"mcp-param-region" (b64 "Hello, 世界")})))))
  (testing "absent and null values expect no header"
    (is (= 200 (:status (call {"query" "q"} {}))))
    (is (= 200 (:status (call {"query" "q" "region" nil} {})))))
  (doseq [[why args headers] [["missing header" {"query" "q" "region" "eu"} {}]
                              ["different value" {"query" "q" "region" "eu"} {"mcp-param-region" "us"}]
                              ["integer spelt otherwise" {"query" "q" "limit" 42} {"mcp-param-limit" "042"}]
                              ["boolean capitalised" {"query" "q" "dry" true} {"mcp-param-dry-run" "True"}]
                              ["nested value missing" {"query" "q" "target" {"db" "x"}} {}]
                              ["undecodable sentinel" {"query" "q" "region" "eu"} {"mcp-param-region" "=?base64?***?="}]
                              ["invalid character" {"query" "q"} {"mcp-param-region" "aé"}]
                              ["sent twice" {"query" "q" "region" "eu"} {"mcp-param-region" ["eu" "eu"]}]]]
    (let [{:keys [status response]} (call args headers)]
      (is (= 400 status) why)
      (is (= mcp/header-mismatch (get-in response [:error :code])) why)))
  (testing "a header the tool does not declare is ignored"
    (is (= 200 (:status (call {"query" "q"} {"mcp-param-other" "xé"}))))))

(deftest headers-are-checked-only-for-modern-http
  (is (false? (get-in (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "tools/call"
                                                  "params" {"name" "execute_sql" "arguments" {"query" "q" "region" "eu"}
                                                            "_meta" modern-meta}})
                      [:response :result :isError]))
      "stdio carries no headers")
  (is (false? (get-in (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "tools/call"
                                                  "params" {"name" "execute_sql" "arguments" {"query" "q" "region" "eu"}}}
                                          {:headers {"mcp-protocol-version" "2025-11-25"}})
                      [:response :result :isError]))
      "a legacy request over HTTP"))

(deftest an-annotated-integer-beyond-the-safe-range-is-a-tool-error
  (let [{:keys [response]} (call {"query" "q" "limit" 9007199254740992} {"mcp-param-limit" "9007199254740992"})]
    (is (true? (get-in response [:result :isError])))
    (is (str/includes? (get-in response [:result :content 0 :text]) "2^53-1")))
  (is (false? (get-in (call {"query" "q" "limit" -9007199254740991} {"mcp-param-limit" "-9007199254740991"})
                      [:response :result :isError]))
      "negative control: the bound itself"))

(deftest annotations-are-checked-when-the-tool-is-defined
  (doseq [[why props] [["empty" {:a {:type "string" :x-mcp-header ""}}]
                       ["not a token" {:a {:type "string" :x-mcp-header "Re gion"}}]
                       ["control character" {:a {:type "string" :x-mcp-header "A\rB"}}]
                       ["number type" {:a {:type "number" :x-mcp-header "A"}}]
                       ["object type" {:a {:type "object" :x-mcp-header "A"}}]
                       ["type list" {:a {:type ["string" "null"] :x-mcp-header "A"}}]
                       ["case-insensitive repeat" {:a {:type "string" :x-mcp-header "Region"}
                                                   :b {:type "string" :x-mcp-header "REGION"}}]
                       ["inside items" {:a {:type "array" :items {:type "string" :x-mcp-header "A"}}}]
                       ["inside anyOf" {:a {:anyOf [{:type "string" :x-mcp-header "A"}]}}]]]
    (is (= ::mcp/invalid-arguments
           (:type (ex-data (try (mcp/tools [{:name "t" :inputSchema {:type "object" :properties props} :call identity}]) nil
                                (catch clojure.lang.ExceptionInfo e e)))))
        why))
  (testing "negative control: tools/list lists the annotations as given"
    (is (= "Region" (get-in (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "tools/list"})
                            [:response :result :tools 0 :inputSchema :properties :region :x-mcp-header])))))

(deftest a-legacy-request-names-a-revision-the-server-speaks
  (let [ask (fn [v] (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "tools/list"} {:headers {"mcp-protocol-version" v}}))]
    (doseq [v ["2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05"]]
      (is (= 200 (:status (ask v))) v))
    (doseq [v ["1999-01-01" "" "2025-11-25 " ["2025-11-25" "2025-06-18"]]]
      (let [{:keys [status response]} (ask v)]
        (is (= 400 status) (pr-str v))
        (is (= mcp/invalid-request (get-in response [:error :code])))))
    (is (= 200 (:status (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "tools/list"} {:headers {}})))
        "no header is revision 2025-03-26")))

(deftest the-revisions-are-listed-newest-first
  (is (= ["2026-07-28" "2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05"] mcp/supported-versions))
  (is (= "2025-11-25" (first mcp/legacy-versions))))

(deftest any-arguments-pass-or-fail-the-header-check-as-their-headers-say
  (let [value (gen/one-of [gen/string gen/small-integer gen/boolean (gen/return nil)])
        result (tc/quick-check 200
                               (prop/for-all [region (gen/one-of [gen/string (gen/return nil)])
                                              mirror? gen/boolean
                                              _ value]
                                 (let [args (cond-> {"query" "q"} (some? region) (assoc "region" region))
                                       safe? (and region (re-matches #"[\t\x20-\x7E]*" region)
                                                  (not (re-matches #"=\?base64\?.*\?=" region)))
                                       header (when mirror? {"mcp-param-region" (if safe? region (when region (b64 region)))})
                                       {:keys [status]} (call args (into {} (remove (comp nil? val)) header))]
                                   (if (and (some? region) (not mirror?))
                                     (= 400 status)
                                     (= 200 status)))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

(deftest an-encoded-header-value-reads-back-as-the-value
  (let [value (gen/fmap str/join (gen/vector (gen/one-of [gen/string-ascii (gen/elements [" " "ä" "😀" "\n" "\t" "=?base64?" "YQ==" "?="])]) 0 6))
        result (tc/quick-check 500 (prop/for-all [v value]
                                     (let [e (mcp/encode-header-value v)]
                                       (and (= v (mcp/header-value e))
                                            (some? (re-matches #"[\x21-\x7E]([\x20-\x7E]*[\x21-\x7E])?" e))))))]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk]))))
  (is (= "get entry" (mcp/encode-header-value "get entry")) "a plain value is sent as it is")
  (doseq [v ["" " a" "a " "ä" "=?base64?YQ==?="]]
    (is (str/starts-with? (mcp/encode-header-value v) "=?base64?"))))

(deftest mirrored-headers-pass-the-header-check
  (let [server (mcp/server {:server-info {:name "t" :version "1"}
                            :handlers {"tools/call" (fn [_ _] {:content []})
                                       "resources/read" (fn [_ _] {:contents []})
                                       "tools/list" (fn [_ _] {:tools []})}})
        version (first mcp/modern-versions)]
    (doseq [[method params] {"tools/call" {"name" "größe "} "resources/read" {"uri" "x://a b"} "tools/list" {}}
            :let [msg {"jsonrpc" "2.0" "id" 1 "method" method
                       "params" (assoc params "_meta" {mcp/meta-protocol-version version mcp/meta-client-capabilities {}})}
                  headers (update-keys (mcp/mirrored-headers msg) str/lower-case)]]
      (testing method
        (is (= 200 (:status (mcp/handle-message server msg {:headers headers}))))
        (is (= mcp/header-mismatch
               (get-in (mcp/handle-message server msg {:headers (dissoc headers "mcp-method")}) [:response :error :code])))))))
