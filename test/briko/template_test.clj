;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.template-test
  (:require [briko.template :as template]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal
  "The ex-data of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (template/refusal? e) (assoc (ex-data e) :message (ex-message e)) [:foreign (ex-message e)]))))

(defn- refusal-type
  [f]
  (let [r (refusal f)] (if (map? r) (:type r) r)))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(deftest placeholders-take-their-values
  (is (= "pass show matrix/bot login" (template/render "pass show {path} {field}" {:path "matrix/bot" :field "login"})))
  (is (= "v1.2.3" (template/render "v{version}" {:version "1.2.3"})))
  (is (= "exit 3 at :proven" (template/render "exit {exit} at {stage}" {:exit 3 :stage ":proven"})))
  (is (= "reached proven" (template/render "reached {stage}" {:stage :proven})) "a keyword renders by its name")
  (is (= "reached tik/proven" (template/render "reached {stage}" {:stage :tik/proven})))
  (is (= "no placeholders" (template/render "no placeholders" {})))
  (is (= "{\"a\": 1} {} { x } {1}" (template/render "{\"a\": 1} {} { x } {1}" {})) "braces that hold no key stay")
  (is (= "aa" (template/render "{x}{x}" {:x "a"})))
  (is (= "with-dash_and_under" (template/render "{a-b}{c_d}" {:a-b "with-dash" :c_d "_and_under"}))))

(deftest double-delimiters-take-double-braces
  (is (= "tik: \"t\" reached proven (abc)"
         (template/render "tik: \"{{title}}\" reached {{stage}} ({{short}})"
                          {:title "t" :stage "proven" :short "abc"} {:delimiters :double})))
  (is (= "{x} v" (template/render "{x} {{x}}" {:x "v"} {:delimiters :double}))))

(deftest a-value-is-never-read-as-template
  (is (= "title {stage} at proven"
         (template/render "title {title} at {stage}" {:title "{stage}" :stage "proven"})))
  (is (= "{{stage}} reached proven"
         (template/render "{{title}} reached {{stage}}" {:title "{{stage}}" :stage "proven"} {:delimiters :double})))
  (is (= "$1 \\1 $0" (template/render "{a}" {:a "$1 \\1 $0"})) "no regex replacement syntax either"))

(deftest unknown-keys-are-refused-or-kept
  (let [r (refusal #(template/render "pass show {pth}" {:path "x"}))]
    (is (= ::template/unknown-key (:type r)))
    (is (= :pth (:key r)))
    (is (str/includes? (:message r) "{pth}")))
  (is (= "a {other} b" (template/render "a {other} {x}" {:x "b"} {:unknown :keep})))
  (testing ":keys names what a template may name"
    (is (= ::template/unknown-key (refusal-type #(template/render "{path}" {:path "x"} {:keys #{:field}}))))
    (is (= "x" (template/render "{path}" {:path "x" :secret "s"} {:keys #{:path}})))))

(deftest missing-values-are-refused-without-the-other-values
  (let [r (refusal #(template/render "{path} {field}" {:path "hunter2"} {:keys #{:path :field}}))]
    (is (= ::template/missing-value (:type r)))
    (is (= :field (:key r)))
    (is (not (str/includes? (pr-str r) "hunter2"))))
  (is (= ::template/missing-value (refusal-type #(template/render "{a}" {:a nil})))))

(deftest values-and-templates-are-checked
  (doseq [bad [nil [] {"a" "x"} "a=x"]]
    (is (= ::template/invalid-values (refusal-type #(template/render "{a}" bad))) (pr-str bad)))
  (doseq [v [[1] {:x 1} #{1} '(1) inc]]
    (is (= ::template/invalid-values (refusal-type #(template/render "{a}" {:a v}))) (pr-str v)))
  (doseq [bad [nil 1 :a ["a"]]]
    (is (= ::template/invalid-template (refusal-type #(template/render bad {}))) (pr-str bad))))

(deftest options-are-checked
  (doseq [opts [[] {:delimiters :triple} {:unknown :empty} {:keys [:a]} {:keys #{"a"}} {:keys #{:ns/a}}
                {:max-chars -1} {:max-chars 1.5} {:escape true}]]
    (is (= ::template/invalid-options (refusal-type #(template/render "x" {} opts))) (pr-str opts))))

(deftest rendering-is-bounded
  (is (= ::template/too-long (refusal-type #(template/render (str/join (repeat 131073 "x")) {}))))
  (is (= ::template/too-long (refusal-type #(template/render "{a}{a}" {:a (str/join (repeat 70000 "x"))}))))
  (is (= ::template/too-long (refusal-type #(template/render "{a}" {:a "abcdef"} {:max-chars 5}))))
  (is (= "abcde" (template/render "{a}" {:a "abcde"} {:max-chars 5}))))

(deftest render-argv-keeps-one-argument-per-element
  (is (= ["notify-send" "tik" "a title; rm -rf ~ $(id)"]
         (template/render-argv ["notify-send" "tik" "{title}"] {:title "a title; rm -rf ~ $(id)"})))
  (is (= [] (template/render-argv [] {})))
  (is (= ::template/invalid-template (refusal-type #(template/render-argv "echo {a}" {:a "x"}))))
  (is (= ::template/unknown-key (refusal-type #(template/render-argv ["echo" "{b}"] {:a "x"})))))

(deftest placeholders-and-check-read-a-template-without-values
  (is (= #{:path :field} (template/placeholders "show {path} {field} {path} {\"x\"}")))
  (is (= #{:title} (template/placeholders "{{title}} {x}" {:delimiters :double})))
  (is (= #{} (template/placeholders "plain")))
  (is (= "show {path}" (template/check "show {path}" [:path :field])))
  (let [r (refusal #(template/check "show {path} {folder} {pth}" #{:path :field}))]
    (is (= ::template/unknown-key (:type r)))
    (is (= [:folder :pth] (:keys r))))
  (is (= "{x}" (template/check "{x}" [] {:unknown :keep}))))

;; Properties

(def ^:private key-gen
  (gen/elements [:a :b :title :stage :x-y]))

(def ^:private text-gen
  "Text that may hold placeholders, braces and replacement syntax."
  (gen/fmap str/join (gen/vector (gen/one-of [gen/string-alphanumeric
                                              (gen/elements ["{a}" "{b}" "{title}" "{{stage}}" "{x-y}" "{" "}" "$1" "\\" "{nope}"])])
                                 0 6)))

(deftest a-value-holding-placeholders-comes-out-verbatim
  (holds? 300
          (prop/for-all [k key-gen
                         value text-gen
                         prefix gen/string-alphanumeric
                         suffix gen/string-alphanumeric]
            (let [values (assoc (zipmap [:a :b :title :stage :x-y] (repeat "OTHER")) k value)]
              (= (str prefix value suffix)
                 (template/render (str prefix "{" (name k) "}" suffix) values))))))

(deftest a-template-without-placeholders-renders-as-itself
  (holds? 300
          (prop/for-all [s (gen/fmap #(str/replace % #"[{}]" "") gen/string)]
            (= s (template/render s {})))))

(deftest rendering-agrees-with-a-reference-split
  (holds? 300
          (prop/for-all [parts (gen/vector (gen/tuple gen/string-alphanumeric key-gen) 0 5)
                         tail gen/string-alphanumeric
                         values (gen/map key-gen text-gen)]
            (let [values (merge (zipmap [:a :b :title :stage :x-y] (repeat "v")) values)
                  t (str (str/join (map (fn [[lit k]] (str lit "{" (name k) "}")) parts)) tail)
                  expected (str (str/join (map (fn [[lit k]] (str lit (get values k))) parts)) tail)]
              (= expected (template/render t values))))))
