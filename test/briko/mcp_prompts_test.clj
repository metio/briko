;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-prompts-test
  (:require [briko.mcp :as mcp]
            [briko.mcp.completion :as completion]
            [briko.mcp.prompts :as prompts]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private review
  {:name "code_review"
   :title "Request Code Review"
   :description "Asks for a review"
   :arguments [{:name "code" :description "The code" :required true}
               {:name "language" :required false}]
   :get (fn [{:strs [code language]} _]
          {:description "Code review prompt"
           :messages [{:role "user"
                       :content {:type "text" :text (str "Review this " (or language "code") ":\n" code)}}]})})

(def ^:private bare {:name "hello" :get (fn [_ _] {:messages [{:role "assistant" :content {:type "text" :text "hi"}}]})})

(def ^:private languages ["clojure" "clj-kondo" "c" "go" "java"])

(def ^:private server
  (mcp/server {:server-info {:name "demo" :version "1"}
               :features [(prompts/feature [review bare])
                          (completion/feature
                           {:prompts {"code_review" {"language" (fn [v _ _] (filterv #(str/starts-with? % v) languages))}
                                      "hello" {}}
                            :templates {"file:///{path}" {"path" (fn [v ctx _] {:values [(str v (get ctx "dir" ""))]
                                                                                :total 7})}}})]}))

(defn- rpc
  "The response of `server` to a legacy request of `method` with
   `params`."
  ([method params] (rpc server method params))
  ([srv method params]
   (:response (mcp/handle-message srv {"jsonrpc" "2.0" "id" 1 "method" method "params" params}))))

(defn- error-code
  "The error code of response `r`."
  [r]
  (get-in r [:error :code]))

(deftest the-capabilities-are-announced
  (is (= {:prompts {} :completions {}}
         (get-in (rpc "initialize" {"protocolVersion" "2025-06-18"}) [:result :capabilities])))
  (testing "negative control: a server without the features announces neither"
    (is (= {} (get-in (rpc (mcp/server {:server-info {:name "x"}}) "initialize" {}) [:result :capabilities])))))

(deftest prompts-are-listed-without-their-function
  (let [listed (get-in (rpc "prompts/list" {}) [:result :prompts])]
    (is (= [(dissoc review :get) (dissoc bare :get)] listed))
    (is (= "private" (get-in (rpc "prompts/list" {}) [:result :cacheScope])) "the server's cache hints"))
  (is (= mcp/invalid-params (error-code (rpc "prompts/list" {"cursor" "x"}))) "one page"))

(deftest a-prompt-is-got-with-its-arguments
  (is (= {:description "Code review prompt"
          :messages [{:role "user" :content {:type "text" :text "Review this go:\nx := 1"}}]}
         (:result (rpc "prompts/get" {"name" "code_review" "arguments" {"code" "x := 1" "language" "go"}}))))
  (is (= "Review this code:\nx" (get-in (rpc "prompts/get" {"name" "code_review" "arguments" {"code" "x"}})
                                        [:result :messages 0 :content :text]))
      "an optional argument may be absent")
  (is (= "hi" (get-in (rpc "prompts/get" {"name" "hello"}) [:result :messages 0 :content :text]))
      "absent arguments are none"))

(deftest a-prompt-refuses-arguments-that-do-not-fit
  (doseq [[why params message]
          [["no name" {} "prompts/get needs a prompt name"]
           ["unknown prompt" {"name" "nope"} "unknown prompt nope"]
           ["arguments no object" {"name" "hello" "arguments" ["x"]} "prompt arguments must be an object"]
           ["undeclared argument" {"name" "code_review" "arguments" {"code" "x" "lang" "go"}}
            "code_review has no argument lang; it takes code, language"]
           ["missing required" {"name" "code_review" "arguments" {"language" "go"}}
            "code_review needs the argument code; it takes code, language"]
           ["null required" {"name" "code_review" "arguments" {"code" nil}}
            "code_review needs the argument code; it takes code, language"]
           ["not a string" {"name" "code_review" "arguments" {"code" 42}} "code_review takes code as a string"]
           ["argument to a prompt without arguments" {"name" "hello" "arguments" {"x" "y"}}
            "hello has no argument x; it takes none"]]]
    (let [r (rpc "prompts/get" params)]
      (is (= mcp/invalid-params (error-code r)) why)
      (is (= message (get-in r [:error :message])) why))))

(deftest a-malformed-prompt-answers-an-internal-error
  (doseq [[why result] [["no messages" {}]
                        ["role" {:messages [{:role "system" :content {:type "text" :text "x"}}]}]
                        ["content type" {:messages [{:role "user" :content {:type "video"}}]}]
                        ["description" {:description 1 :messages []}]
                        ["not a map" "text"]]]
    (let [srv (mcp/server {:server-info {:name "x"} :features [(prompts/feature [{:name "p" :get (constantly result)}])]})]
      (is (= mcp/internal-error (error-code (rpc srv "prompts/get" {"name" "p"}))) why)))
  (testing "negative control: every content type is accepted, with string keys too"
    (let [msgs (mapv (fn [t] {"role" "user" "content" {"type" t}}) (sort prompts/content-types))
          srv (mcp/server {:server-info {:name "x"} :features [(prompts/feature [{:name "p" :get (constantly {:messages msgs})}])]})]
      (is (= msgs (get-in (rpc srv "prompts/get" {"name" "p"}) [:result :messages]))))))

(deftest prompt-definitions-are-checked
  (doseq [[why defs] [["not a sequence" {:name "p"}]
                      ["no name" [{:get identity}]]
                      ["blank name" [{:name " " :get identity}]]
                      ["control character" [{:name "a\nb" :get identity}]]
                      ["no get" [{:name "p"}]]
                      ["arguments not maps" [{:name "p" :get identity :arguments ["a"]}]]
                      ["argument without name" [{:name "p" :get identity :arguments [{:required true}]}]]
                      ["required not boolean" [{:name "p" :get identity :arguments [{:name "a" :required "yes"}]}]]
                      ["argument twice" [{:name "p" :get identity :arguments [{:name "a"} {:name "a"}]}]]
                      ["prompt twice" [{:name "p" :get identity} {:name "p" :get identity}]]]]
    (is (= ::prompts/invalid-arguments
           (:type (ex-data (try (prompts/feature defs) nil (catch clojure.lang.ExceptionInfo e e)))))
        why))
  (is (contains? prompts/refusal-types ::prompts/invalid-arguments))
  (testing "negative control: a name with spaces and non-ASCII letters is a plain name"
    (is (map? (prompts/feature [{:name "Résumé review" :get identity}])))))

(defn- complete
  "The response to a completion/complete of `arg` typed as `value` for
   `ref`, with `context` when given."
  ([ref arg value] (complete ref arg value nil))
  ([ref arg value context]
   (rpc "completion/complete" (cond-> {"ref" ref "argument" {"name" arg "value" value}}
                                context (assoc "context" context)))))

(deftest completion-suggests-values
  (is (= {:values ["clojure" "clj-kondo" "c"] :hasMore false}
         (get-in (complete {"type" "ref/prompt" "name" "code_review"} "language" "c") [:result :completion])))
  (is (= {:values ["src/"] :hasMore false :total 7}
         (get-in (complete {"type" "ref/resource" "uri" "file:///{path}"} "path" "src" {"arguments" {"dir" "/"}})
                 [:result :completion]))
      "the context reaches the completer, and its total is kept")
  (is (= {:values [] :hasMore false}
         (get-in (complete {"type" "ref/prompt" "name" "code_review"} "code" "x") [:result :completion]))
      "an argument without a completer has no suggestions")
  (is (= {:values [] :hasMore false}
         (get-in (complete {"type" "ref/prompt" "name" "hello"} "x" "") [:result :completion]))))

(deftest completion-refuses-malformed-requests
  (doseq [[why ref arg value context]
          [["unknown prompt" {"type" "ref/prompt" "name" "nope"} "a" "" nil]
           ["unknown template" {"type" "ref/resource" "uri" "file:///x"} "a" "" nil]
           ["unknown ref type" {"type" "ref/tool" "name" "x"} "a" "" nil]
           ["ref no object" "ref/prompt" "a" "" nil]
           ["value no string" {"type" "ref/prompt" "name" "code_review"} "language" 1 nil]
           ["name no string" {"type" "ref/prompt" "name" "code_review"} nil "x" nil]
           ["context no object" {"type" "ref/prompt" "name" "code_review"} "language" "x" "ctx"]
           ["context arguments not strings" {"type" "ref/prompt" "name" "code_review"} "language" "x" {"arguments" {"a" 1}}]]]
    (is (= mcp/invalid-params (error-code (complete ref arg value context))) why)))

(deftest completion-cuts-at-one-hundred
  (let [srv (fn [r] (mcp/server {:server-info {:name "x"}
                                 :features [(completion/feature {:prompts {"p" {"a" (constantly r)}}})]}))
        ask #(get-in (rpc (srv %) "completion/complete" {"ref" {"type" "ref/prompt" "name" "p"}
                                                         "argument" {"name" "a" "value" ""}})
                     [:result :completion])
        many (mapv str (range 250))]
    (is (= {:values (subvec many 0 100) :hasMore true :total 250} (ask many)))
    (is (= {:values (subvec many 0 100) :hasMore true :total 1000} (ask {:values many :total 1000})))
    (is (= {:values (subvec many 0 100) :hasMore false} (ask (subvec many 0 100))) "negative control: exactly 100")
    (is (= mcp/internal-error (get-in (rpc (srv [1 2]) "completion/complete" {"ref" {"type" "ref/prompt" "name" "p"}
                                                                              "argument" {"name" "a" "value" ""}})
                                      [:error :code]))
        "a completer returning no strings")))

(deftest completer-maps-are-checked
  (doseq [bad [nil [] {:tools {}} {:prompts []} {:prompts {"p" {"a" "f"}}} {:templates {:p {}}}]]
    (is (= ::completion/invalid-arguments
           (:type (ex-data (try (completion/feature bad) nil (catch clojure.lang.ExceptionInfo e e)))))
        (pr-str bad)))
  (is (contains? completion/refusal-types ::completion/invalid-arguments))
  (is (map? (completion/feature {})) "negative control: no completers at all"))

(deftest the-features-answer-the-modern-era-too
  (let [meta {"io.modelcontextprotocol/protocolVersion" "2026-07-28" "io.modelcontextprotocol/clientCapabilities" {}}
        r (:response (mcp/handle-message server {"jsonrpc" "2.0" "id" 1 "method" "prompts/get"
                                                 "params" {"name" "hello" "_meta" meta}}))]
    (is (= "complete" (get-in r [:result :resultType])))
    (is (= "hi" (get-in r [:result :messages 0 :content :text])))))

(deftest any-arguments-get-a-prompt-or-invalid-params
  (let [value (gen/one-of [gen/string gen/small-integer (gen/return nil) gen/boolean])
        args (gen/map (gen/elements ["code" "language" "other"]) value)
        result (tc/quick-check 200
                               (prop/for-all [a args]
                                 (let [r (rpc "prompts/get" {"name" "code_review" "arguments" a})
                                       fits? (and (string? (get a "code"))
                                                  (every? #{"code" "language"} (keys a))
                                                  (every? string? (vals a)))]
                                   (if fits?
                                     (string? (get-in r [:result :messages 0 :content :text]))
                                     (= mcp/invalid-params (error-code r))))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))
