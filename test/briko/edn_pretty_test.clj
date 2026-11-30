;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-pretty-test
  (:require [briko.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defrecord Point [x y])

(def ^:private rlo (str (char 0x202e)))

(defn- refusal
  "The :type of the refusal (f), or :returned when it returns."
  [f]
  (try
    (f)
    :returned
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(def ^:private tags {:keyword 'test/keyword :symbol 'test/symbol})

(defn- read-back
  [text]
  (edn/read-string text {:readers (edn/name-readers tags)}))

(deftest a-value-that-fits-is-one-line-as-write-string-writes-it
  (doseq [x [nil 1 "s" [] {} #{} '() [1 2 3] {:a 1 :b [2 3]} '(1 (2 3)) #{:a}]]
    (is (= (str (edn/write-string x) "\n") (edn/write-pretty x)) (pr-str x))))

(deftest the-text-ends-with-exactly-one-newline
  (is (= "1\n" (edn/write-pretty 1)))
  (is (str/ends-with? (edn/write-pretty (vec (range 100)) {:width 10}) "99]\n"))
  (is (not (str/ends-with? (edn/write-pretty (vec (range 100)) {:width 10}) "\n\n"))))

(deftest a-collection-too-wide-puts-each-item-on-its-own-line
  (is (= "[1\n 2\n 3]\n" (edn/write-pretty [1 2 3] {:width 6})))
  (is (= "[1 2 3]\n" (edn/write-pretty [1 2 3] {:width 7})))
  (is (= "#{:a}\n" (edn/write-pretty #{:a} {:width 1})))
  (is (= "(1\n 2)\n" (edn/write-pretty '(1 2) {:width 3})))
  (is (= "[[1\n  2]\n [3\n  4]]\n" (edn/write-pretty [[1 2] [3 4]] {:width 4}))))

(deftest a-map-value-follows-its-key
  (is (= "{:name \"tik\"\n :steps [\"a\"\n         \"b\"]}\n"
         (edn/write-pretty {:name "tik" :steps ["a" "b"]} {:width 14})))
  (is (= "{:a {:b 1\n     :c 2}}\n" (edn/write-pretty {:a {:b 1 :c 2}} {:width 12}))))

(deftest an-atom-longer-than-the-width-is-never-broken
  (let [s (str/join (repeat 30 "x"))]
    (is (= (str "[\"" s "\"\n 1]\n") (edn/write-pretty [s 1] {:width 10})))))

(deftest print-vars-do-not-change-the-layout
  (let [x {:a (vec (range 10)) :b {:c (list 1 2 3 4) :d #{:x}} :e/f {:e/g "h"}}
        plain (edn/write-pretty x {:width 20})]
    (is (= plain (binding [*print-length* 3
                           *print-level* 2
                           *print-meta* true
                           *print-namespace-maps* true
                           *print-readably* false
                           *print-dup* true]
                   (edn/write-pretty x {:width 20}))))
    (is (str/includes? plain ":e/f {:e/g \"h\"}"))
    (is (= x (edn/read-string plain)))))

(deftest hidden-code-points-are-escaped
  (let [text (edn/write-pretty {:note (str "evil" rlo "txt") :c (char 0x202e)} {:width 5})]
    (is (str/includes? text "\"evil\\u202Etxt\""))
    (is (str/includes? text ":c \\u202E}"))
    (is (not (str/includes? text rlo)))
    (is (= {:note (str "evil" rlo "txt") :c (char 0x202e)} (edn/read-string text)))))

(deftest a-map-keeps-its-own-order
  (let [x (array-map :z 1 :a 2 :m 3)]
    (is (= "{:z 1\n :a 2\n :m 3}\n" (edn/write-pretty x {:width 5})))
    (is (= "{:z 1, :a 2, :m 3}\n" (edn/write-pretty x))))
  (is (= "{1 :a, 2 :b, 10 :c}\n" (edn/write-pretty (sorted-map 10 :c 2 :b 1 :a)))))

(deftest sorted-keys-are-ordered-by-their-text
  (is (= "{:a 2, :m 3, :z 1}\n" (edn/write-pretty (array-map :z 1 :a 2 :m 3) {:sort-keys? true})))
  (testing "keys of types that cannot be compared"
    (is (= "{\"s\" 3, 1 2, :k 1, [1] 4, nil 5}\n"
           (edn/write-pretty (array-map :k 1 1 2 "s" 3 [1] 4 nil 5) {:sort-keys? true}))))
  (testing "nested maps too"
    (is (= "{:a {:b 1, :c 2}, :b 0}\n"
           (edn/write-pretty (array-map :b 0 :a (array-map :c 2 :b 1)) {:sort-keys? true})))))

(deftest write-pretty-refuses-what-write-string-refuses
  (doseq [x [(->Point 1 2) (float 1.5) 1/2 (keyword "a b") (symbol (str "x" rlo)) (Object.)
             (char 0xd800) (reduce (fn [v _] [v]) [] (range 70)) (bigint (str/join (repeat 120 "9")))]]
    (let [expected (refusal #(edn/write-string x))]
      (is (not= :returned expected) (pr-str x))
      (is (= expected (refusal #(edn/write-pretty x))) (pr-str x)))))

(deftest bad-options-are-refused
  (doseq [[f opts] [[edn/write-pretty {:width 0}]
                    [edn/write-pretty {:width -1}]
                    [edn/write-pretty {:width "80"}]
                    [edn/write-pretty {:sort-keys? 1}]
                    [edn/write-pretty {:deadline-ms 1}]
                    [edn/write-pretty []]
                    [edn/write-string {:width 80}]
                    [edn/write-string {:sort-keys? true}]
                    [edn/write-string {:records :as-records}]
                    [edn/write-string {:ratios? "yes"}]
                    [edn/write-string {:name-tags {:keyword 'unqualified}}]
                    [edn/write-string {:name-tags {:keyword :not/symbol}}]
                    [edn/write-string {:name-tags {:keyword 'a/b :symbol 'a/b}}]
                    [edn/write-string {:name-tags {:string 'a/b}}]
                    [edn/write-string {:name-tags {}}]
                    [edn/write-string {:name-tags {:keyword (symbol "a" (str "b" rlo))}}]
                    [edn/write-string {:name-tags {:keyword (symbol "a" "b c")}}]]]
    (is (= ::edn/invalid-options (refusal #(f [1] opts))) (pr-str opts))))

(deftest records-are-written-as-maps-on-request
  (is (= "{:x 1, :y 2}" (edn/write-string (->Point 1 2) {:records :as-maps})))
  (is (= "[{:x 1, :y {:x 2, :y 3}}]" (edn/write-string [(->Point 1 (->Point 2 3))] {:records :as-maps})))
  (is (= "{:x 1, :y 2, :z 3}" (edn/write-string (assoc (->Point 1 2) :z 3) {:records :as-maps})))
  (is (= "{:x 1\n :y 2}\n" (edn/write-pretty (->Point 1 2) {:records :as-maps :width 6})))
  (is (= {:x 1 :y 2} (edn/read-string (edn/write-string (->Point 1 2) {:records :as-maps}))))
  (testing "a record that would read back as a duplicate is refused"
    (is (= ::edn/not-edn (refusal #(edn/write-string {(->Point 1 2) 1 {:x 1 :y 2} 2} {:records :as-maps}))))
    (is (= ::edn/not-edn (refusal #(edn/write-string #{(->Point 1 2) {:x 1 :y 2}} {:records :as-maps}))))
    (is (= "#{{:x 1, :y 2}}" (edn/write-string #{(->Point 1 2)} {:records :as-maps}))))
  (testing "the refusal names the record's class, never its fields"
    (let [e (try (edn/write-string (->Point "secret" 2)) (catch clojure.lang.ExceptionInfo e e))]
      (is (str/includes? (ex-message e) "Point"))
      (is (not (str/includes? (ex-message e) "secret"))))))

(deftest ratios-are-written-on-request
  (is (= ::edn/not-edn (refusal #(edn/write-string 1/2))))
  (doseq [r [1/2 -3/4 (/ 10000000000000000000001 3)]]
    (is (= r (edn/read-string (edn/write-string r {:ratios? true}))))
    (is (= r (edn/read-string (edn/write-pretty r {:ratios? true}))))))

(deftest unreadable-names-are-tagged-on-request
  (doseq [x [(keyword "a b") (keyword (str "key" rlo)) (keyword "ns" (str "n" rlo)) (keyword ":a")
             (symbol "a b") (symbol (str "sym" rlo)) (symbol "" "x") (keyword "1a")]]
    (let [text (edn/write-string {x [x]} {:name-tags tags})]
      (is (= {x [x]} (read-back text)) (pr-str x))
      (is (not (str/includes? text rlo)))
      (is (= {x [x]} (read-back (edn/write-pretty {x [x]} {:name-tags tags :width 1}))))))
  (is (= "#test/keyword \"a b\"" (edn/write-string (keyword "a b") {:name-tags tags})))
  (is (= "#test/symbol \"a\\u202Eb\"" (edn/write-string (symbol (str "a" rlo "b")) {:name-tags tags})))
  (testing "a readable name is written as itself"
    (is (= "[:a/b c]" (edn/write-string [:a/b 'c] {:name-tags tags}))))
  (testing "a name the tag cannot rebuild exactly stays refused"
    (is (= ::edn/unreadable-name (refusal #(edn/write-string (symbol "a/b" "c d") {:name-tags tags}))))
    (is (= ::edn/unreadable-name (refusal #(edn/write-string (keyword "a/b" "c d") {:name-tags tags})))))
  (testing "a kind without a tag stays refused"
    (is (= ::edn/unreadable-name (refusal #(edn/write-string (symbol "a b") {:name-tags {:keyword 'test/keyword}}))))))

(deftest a-tagged-name-counts-a-level
  (let [nest (fn [x n] (reduce (fn [v _] [v]) x (range n)))
        x (keyword "a b")]
    (is (string? (edn/write-string (nest x 63) {:name-tags tags})))
    (is (= ::edn/too-deep (refusal #(edn/write-string (nest x 64) {:name-tags tags}))))
    (is (= (nest x 63) (read-back (edn/write-string (nest x 63) {:name-tags tags}))) "reads back within the default depth")))

(deftest name-readers-rebuild-names-and-refuse-anything-but-a-string
  (let [readers (edn/name-readers tags)]
    (is (= #{'test/keyword 'test/symbol} (set (keys readers))))
    (is (= :a/b ((get readers 'test/keyword) "a/b")))
    (is (= 'x ((get readers 'test/symbol) "x")))
    (is (= ::edn/tag-failed (refusal #(read-back "#test/keyword 1"))))
    (is (= ::edn/tag-failed (refusal #(read-back "#test/symbol [\"x\"]")))))
  (is (= ::edn/invalid-options (refusal #(edn/name-readers {:keyword 'plain}))))
  (is (= {} (edn/name-readers nil))))
