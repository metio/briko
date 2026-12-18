;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.json-schema-test
  (:require [briko.json :as json]
            [briko.json-schema :as js]
            [clojure.string :as str]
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

(defn- deep-vec
  "A vector nested n deep around leaf."
  [n leaf]
  (reduce (fn [acc _] [acc]) leaf (range n)))

(defn- on-a-new-thread
  "What (f) returns on a fresh thread with the default stack, the :type
   of a refusal, or the class of anything else it throws,
   StackOverflowError included."
  [f]
  (deref (future (try (f)
                      (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))
                      (catch StackOverflowError t (class t))
                      (catch Exception t (class t))))
         60000 ::timeout))

(defn- items
  "A schema of n nested items keywords."
  [n]
  (reduce (fn [acc _] {"items" acc}) {} (range n)))

(deftest a-max-depth-past-the-stack-bound-is-refused
  (doseq [bad [(inc js/max-depth-limit) 1000 Integer/MAX_VALUE]]
    (is (= ::js/invalid-arguments (on-a-new-thread #(js/compile (items (min bad 2000)) {:max-depth bad :max-subschemas Integer/MAX_VALUE})))
        (str ":max-depth " bad)))
  (testing "negative control: a schema as deep as the largest :max-depth compiles"
    (is (map? (on-a-new-thread #(js/compile (items js/max-depth-limit) {:max-depth js/max-depth-limit}))))))

(deftest validation-through-references-stays-within-the-stack
  (let [tree {"$defs" {"a" {"items" {"$ref" "#/$defs/a"}}} "$ref" "#/$defs/a"}
        chain (fn [kw] {"$defs" {"a" {kw (if (= kw "allOf") [{"$ref" "#/$defs/a"}] {"$ref" "#/$defs/a"})}} "$ref" "#/$defs/a"})]
    (doseq [n [1000 100000]]
      (is (= ["$ref"] (mapv :keyword (on-a-new-thread #(js/errors (js/compile tree {:max-depth js/max-depth-limit}) (deep-vec n 1)))))
          (str n " levels of value")))
    (doseq [kw ["not" "allOf"]]
      (is (vector? (on-a-new-thread #(js/errors (js/compile (chain kw) {:max-depth js/max-depth-limit}) 1))) kw))
    (testing "a walk past the subschema bound fails $ref"
      (let [deep-def (fn [inner] (reduce (fn [x _] {"allOf" [x]}) inner (range 62)))
            defs (into {} (for [i (range 65)]
                            [(str "a" i) (deep-def (if (< i 64) {"$ref" (str "#/$defs/a" (inc i))} false))]))
            v (js/compile {"$defs" defs "$ref" "#/$defs/a0"} {:max-depth js/max-depth-limit :max-subschemas 1000000})]
        (is (= ["$ref"] (mapv :keyword (on-a-new-thread #(js/errors v 1)))))))
    (testing "negative control: a value within the bounds is validated"
      (is (= [] (js/errors (js/compile tree) (deep-vec 20 1)))))))

(deftest a-value-too-deep-to-compare-fails-the-comparing-keyword
  (doseq [n [1000 100000]]
    (is (= ["enum"] (mapv :keyword (on-a-new-thread #(js/errors (js/compile {:enum [1]}) (deep-vec n 1))))))
    (is (= ["const"] (mapv :keyword (on-a-new-thread #(js/errors (js/compile {:const [1]}) (deep-vec n 1))))))
    (is (= ["uniqueItems"] (mapv :keyword (on-a-new-thread #(js/errors (js/compile {:uniqueItems true}) [(deep-vec n 1) 2]))))))
  (testing "negative control: values within the bound are compared"
    (is (= [] (keywords-of {:const (deep-vec 100 1)} (deep-vec 100 1))))
    (is (= ["uniqueItems"] (keywords-of {:uniqueItems true} [(deep-vec 100 1) (deep-vec 100 1)])))
    (is (= [] (keywords-of {:uniqueItems true} [(deep-vec 100 1) (deep-vec 100 2)])))))

(deftest every-clojure-number-is-compared-exactly
  (is (js/valid? (js/compile {:type "number"}) 1/3))
  (is (= ["type"] (keywords-of {:type "integer"} 1/3)))
  (is (= [] (keywords-of {:minimum 1/3 :maximum 0.5} 1/3)))
  (is (= ["minimum"] (keywords-of {:minimum 1/3} 0.3333333333333333)) "1/3 is above its nearest double")
  (is (= ["exclusiveMaximum"] (keywords-of {:exclusiveMaximum 1/2} 0.5)))
  (is (= [] (keywords-of {:multipleOf 1/3} 2)))
  (is (= [] (keywords-of {:multipleOf 0.1} 3/10)))
  (is (= ["multipleOf"] (keywords-of {:multipleOf 1/3} 0.5)))
  (is (= ["multipleOf"] (keywords-of {:multipleOf 1/7} 1/3)))
  (testing "negative control: decimals keep their exact comparison"
    (is (= [] (keywords-of {:multipleOf 0.1} 0.3)))
    (is (= ["maximum"] (keywords-of {:maximum 9223372036854775807} 9223372036854775808N)))))

(deftest a-numeric-keyword-is-a-finite-number
  (doseq [k [:minimum :maximum :exclusiveMinimum :exclusiveMaximum :multipleOf]
          bad [##Inf ##-Inf ##NaN]]
    (is (= ::js/invalid-schema (:type (refusal #(js/compile {k bad})))) (str k " " bad)))
  (is (= ["type"] (keywords-of {:minimum 0} ##Inf)) "a value that is not finite fails type"))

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

(deftest a-pattern-that-overflows-the-stack-fails-pattern
  (let [s (js/compile {"type" "string" "pattern" "^(a|b)*$"})
        r (on-a-new-thread #(js/errors s (str/join (repeat 100000 "ab"))))]
    (is (vector? r))
    (is (every? #(= "pattern" (:keyword %)) r))))

(deftest const-enum-and-unique-items-compare-numbers-exactly
  (is (seq (js/errors (js/compile {:const 1/3}) 0.3333333333333333)))
  (is (seq (js/errors (js/compile {:enum [1e400M]}) 2e400M)))
  (is (= [] (js/errors (js/compile {:uniqueItems true}) [1e400M 2e400M])))
  (is (= [] (js/errors (js/compile {:enum [1e400M]}) 1e400M)))
  (is (= [] (js/errors (js/compile {:const 1/2}) 0.5)))
  (is (= [] (js/errors (js/compile {:const 1}) 1.0)))
  (is (= [] (js/errors (js/compile {:const 3/20}) 0.15M)))
  (is (seq (js/errors (js/compile {:uniqueItems true}) [1/2 0.5M 0.50M]))))

(deftest a-whole-big-decimal-beyond-double-range-is-an-integer
  (is (= [] (js/errors (js/compile {:type "integer"}) 1e400M)))
  (is (seq (js/errors (js/compile {:type "integer"}) (+ 1e400M 0.5M)))))
