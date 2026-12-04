;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.json-schema-test
  (:require [briko.json :as json]
            [briko.json-schema :as js]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- keywords-of
  "The keywords of the failures of `value` against `schema`."
  [schema value]
  (mapv :keyword (js/errors (js/compile schema) value)))

(defn- refusal
  "The ex-data of what f throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest types-are-checked
  (doseq [[t ok bad] [["string" "a" 1] ["integer" 3 3.5] ["number" 3.5 "3"] ["boolean" false nil]
                      ["null" nil false] ["object" {} []] ["array" [] {}]]]
    (is (= [] (keywords-of {:type t} ok)) t)
    (is (= ["type"] (keywords-of {:type t} bad)) t))
  (is (= [] (keywords-of {:type "integer"} 3.0)) "a number without fraction is an integer")
  (is (= [] (keywords-of {:type ["string" "null"]} nil)))
  (is (= [] (keywords-of true 42)))
  (is (= ["false"] (keywords-of false 42))))

(deftest object-keywords-are-checked
  (let [s {:type "object" :properties {:a {:type "string"} :b {:type "integer" :minimum 0}}
           :required ["a"] :additionalProperties false :maxProperties 2}]
    (is (= [] (keywords-of s {"a" "x" "b" 1})))
    (is (= [] (keywords-of s {:a "x"})) "keyword keys read as names")
    (is (= ["required"] (keywords-of s {"b" 1})))
    (is (= ["type"] (keywords-of s {"a" 1})))
    (is (= ["minimum"] (keywords-of s {"a" "x" "b" -1})))
    (is (= ["false" "maxProperties"] (keywords-of s {"a" "x" "b" 1 "c" 2})))
    (is (= [["b"]] (mapv :path (js/errors (js/compile s) {"a" "x" "b" "y"}))) "the path names the property"))
  (is (= ["minProperties"] (keywords-of {:minProperties 1} {})))
  (is (= ["type"] (keywords-of {:additionalProperties {:type "integer"}} {"x" "y"}))))

(deftest array-keywords-are-checked
  (let [s {:type "array" :prefixItems [{:type "string"}] :items {:type "integer"} :minItems 1 :maxItems 3 :uniqueItems true}]
    (is (= [] (keywords-of s ["a" 1 2])))
    (is (= ["minItems"] (keywords-of s [])))
    (is (= ["maxItems"] (keywords-of s ["a" 1 2 3])))
    (is (= ["type"] (keywords-of s [1])))
    (is (= ["type"] (keywords-of s ["a" "b"])))
    (is (= ["uniqueItems"] (keywords-of s ["a" 1 1])))
    (is (= ["uniqueItems"] (keywords-of {:uniqueItems true} [1 1.0])) "equal numbers are equal items")
    (is (= [["2"]] (mapv :path (js/errors (js/compile s) ["a" 1 "x"]))))))

(deftest string-and-number-keywords-are-checked
  (is (= [] (keywords-of {:minLength 2 :maxLength 2} "😀😀")) "lengths count code points")
  (is (= ["maxLength"] (keywords-of {:maxLength 1} "ab")))
  (is (= ["minLength"] (keywords-of {:minLength 1} "")))
  (is (= [] (keywords-of {:pattern "b+"} "abbc")) "a pattern is searched anywhere")
  (is (= ["pattern"] (keywords-of {:pattern "^b"} "abc")))
  (is (= ["exclusiveMinimum"] (keywords-of {:exclusiveMinimum 1} 1)))
  (is (= ["exclusiveMaximum"] (keywords-of {:exclusiveMaximum 1} 1)))
  (is (= ["maximum"] (keywords-of {:maximum 1} 1.5)))
  (is (= [] (keywords-of {:multipleOf 0.1} 0.3)) "decimal arithmetic, not doubles")
  (is (= ["multipleOf"] (keywords-of {:multipleOf 2} 3)))
  (is (= ["enum"] (keywords-of {:enum ["a" 1]} "b")))
  (is (= [] (keywords-of {:enum [{"a" 1}]} {:a 1})))
  (is (= ["const"] (keywords-of {:const 1} 2))))

(deftest composition-is-checked
  (is (= [] (keywords-of {:anyOf [{:type "string"} {:type "integer"}]} 1)))
  (is (= ["anyOf"] (keywords-of {:anyOf [{:type "string"} {:type "integer"}]} true)))
  (is (= ["oneOf"] (keywords-of {:oneOf [{:type "number"} {:type "integer"}]} 1)) "fits both")
  (is (= [] (keywords-of {:oneOf [{:type "number"} {:type "integer"}]} 1.5)))
  (is (= ["type" "minimum"] (keywords-of {:allOf [{:type "integer"} {:minimum 5}]} 1.5)))
  (is (= ["not"] (keywords-of {:not {:type "null"}} nil)))
  (let [tree {:$defs {:node {:type "object" :properties {:kids {:type "array" :items {:$ref "#/$defs/node"}}}}}
              :$ref "#/$defs/node"}]
    (is (= [] (keywords-of tree {"kids" [{"kids" []}]})))
    (is (= ["type"] (keywords-of tree {"kids" [{"kids" "x"}]})))
    (is (= ["$ref"] (keywords-of tree (reduce (fn [acc _] {"kids" [acc]}) {} (range 40))))
        "references are followed only so deep")))

(deftest schemas-that-cannot-be-validated-completely-are-refused
  (doseq [[why schema] [["unknown keyword" {:type "object" :patternProperties {}}]
                        ["nested unknown keyword" {:properties {:a {:if {:type "string"}}}}]
                        ["foreign dialect" {:$schema "http://json-schema.org/draft-07/schema#"}]
                        ["remote ref" {:$ref "https://example.com/s.json"}]
                        ["undefined ref" {:$ref "#/$defs/missing"}]
                        ["nested defs" {:properties {:a {:$defs {}}}}]
                        ["bad type" {:type "text"}]
                        ["repeated type" {:type ["string" "string"]}]
                        ["bad required" {:required "a"}]
                        ["bad count" {:minLength -1}]
                        ["bad multipleOf" {:multipleOf 0}]
                        ["bad pattern" {:pattern "("}]
                        ["empty anyOf" {:anyOf []}]
                        ["schema not a map" "string"]
                        ["deep" (reduce (fn [acc _] {:items acc}) {} (range 40))]]]
    (is (= ::js/invalid-schema (:type (refusal #(js/compile schema)))) why))
  (is (= ::js/invalid-schema (:type (refusal #(js/compile {:anyOf (vec (repeat 20 {}))} {:max-subschemas 10}))))
      "the subschema count is bounded")
  (testing "negative control: annotations, extension keys and the 2020-12 dialect are taken"
    (is (map? (js/compile {:$schema js/dialect :title "t" :description "d" :default 1 :examples [1] :format "email"
                           :$comment "c" :deprecated false :readOnly true :writeOnly false :x-mcp-header "Region"})))))

(deftest a-count-beyond-a-long-is-refused-typed
  (doseq [text ["{\"minLength\": 9223372036854775808}"
                "{\"maxItems\": 99999999999999999999}"
                "{\"properties\": {\"a\": {\"maxProperties\": 18446744073709551616}}}"]]
    (is (= ::js/invalid-schema (:type (refusal #(js/compile (json/parse-string text))))) text))
  (testing "negative control: the largest long is a count, and a bigint minimum is a number"
    (is (= [] (keywords-of (json/parse-string "{\"maxLength\": 9223372036854775807}") "abc")))
    (is (= [] (keywords-of (json/parse-string "{\"minimum\": -99999999999999999999}") 1)))))

(deftest a-schema-nested-past-its-data-bound-is-refused-before-it-is-walked
  (doseq [depth [1000 8000]]
    (is (= ::js/invalid-schema (:type (refusal #(js/compile (reduce (fn [acc _] {"items" acc}) {} (range depth))))))
        (str depth " levels of items")))
  (is (= ::js/invalid-schema (:type (refusal #(js/compile {:const (reduce (fn [acc _] [acc]) [] (range 5000))}))))
      "a deep keyword value is bounded too")
  (testing "negative control: a deep const within the bound is taken"
    (is (= [] (keywords-of {:const (reduce (fn [acc _] [acc]) [] (range 60))}
                           (reduce (fn [acc _] [acc]) [] (range 60)))))))

(deftest invalid-calls-are-refused
  (is (= ::js/invalid-arguments (:type (refusal #(js/errors {:type "string"} "x")))))
  (is (= ::js/invalid-arguments (:type (refusal #(js/compile {} {:max-depth 0})))))
  (is (= ::js/invalid-arguments (:type (refusal #(js/compile {} {:other 1})))))
  (is (= #{::js/invalid-schema ::js/invalid-arguments} js/refusal-types)))

(deftest errors-are-bounded
  (is (= 16 (count (js/errors (js/compile {:items {:type "string"}}) (vec (range 100))))))
  (is (= 3 (count (js/errors (js/compile {:items {:type "string"}} {:max-errors 3}) (vec (range 100)))))))

(deftest a-value-fits-the-schema-of-its-own-type
  (let [value (gen/recursive-gen (fn [inner] (gen/one-of [(gen/vector inner 0 3) (gen/map gen/string-alphanumeric inner {:max-elements 3})]))
                                 (gen/one-of [gen/string gen/large-integer gen/boolean (gen/return nil)
                                              (gen/double* {:infinite? false :NaN? false})]))
        type-of (fn [v] (cond (nil? v) "null" (boolean? v) "boolean" (string? v) "string" (number? v) "number"
                              (map? v) "object" :else "array"))
        result (tc/quick-check 300 (prop/for-all [v value]
                                     (and (js/valid? (js/compile {:type (type-of v)}) v)
                                          (js/valid? (js/compile {:const v}) v)
                                          (not (js/valid? (js/compile {:not {:const v}}) v)))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))
