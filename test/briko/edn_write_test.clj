;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-write-test
  (:require [briko.edn :as edn]
            [briko.json :as json]
            [clojure.instant :as instant]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util Date UUID)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (edn/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- refused [x] (refusal #(edn/write-string x)))

(def ^:private readers
  {'inst instant/read-instant-date
   'uuid #(UUID/fromString %)})

(defn- read-back [text] (edn/read-string text {:readers readers}))

(defn- cp [n] (String. (Character/toChars (int n))))

(defn- nest [depth inner] (str (str/join (repeat depth "[")) inner (str/join (repeat depth "]"))))

(defn- wrap [depth x] (nth (iterate vector x) depth))

(defrecord Point [x y])

(deftest prints-as-pr-str-without-namespace-maps
  (doseq [x [nil true false 0 -7 Long/MAX_VALUE (int 3) (short 4) (byte 5) 12345678901234567890N
             (biginteger 42) (biginteger "123456789012345678901234567890") 1.5 -0.0 1.0E-7 1.0E21 3.5M 1E+3M
             "plain" "quote \" backslash \\ newline \n tab \t return \r formfeed \f backspace \b" "Größe 日本"
             \a \newline \space \tab \backspace \formfeed \return \( \ü
             :k :ns/k 'sym 'ns/sym '/ (symbol "a.b" "c")
             [] '() #{} {} [1 [2 [3]]] '(1 (2)) #{:a} {:a 1 :b {:c [1 2]}} {:a/x 1 :a/y 2}
             (sorted-map :b 2 :a 1) (sorted-set 3 1 2) (range 4) (map inc [1 2]) (first {:k :v})
             (Date. 0) (UUID/fromString "6bd8c09f-3201-42b9-a3f5-7edb5deb0cf4")]]
    (is (= (binding [*print-namespace-maps* false] (pr-str x)) (edn/write-string x)) (pr-str x))))

(deftest symbolic-values-print-as-the-reader-reads-them
  (is (= "[##Inf ##-Inf ##NaN]" (edn/write-string [##Inf ##-Inf ##NaN]))))

(deftest output-is-independent-of-print-vars
  (let [x {:a/x (range 20) :a/y {:b/z [1 2 3]} :s (with-meta 'sym {:m 1}) :t "text"}
        plain (edn/write-string x)]
    (is (= plain
           (binding [*print-length* 2
                     *print-level* 1
                     *print-meta* true
                     *print-namespace-maps* true
                     *print-readably* false
                     *print-dup* true]
             (edn/write-string x))))
    (is (not (str/includes? plain "#:")))
    (is (not (str/includes? plain "...")))
    (is (not (str/includes? plain "^")))))

(deftest hidden-code-points-are-escaped
  (testing "in strings"
    (is (= "\"evil\\u202E\"" (edn/write-string (str "evil" (cp 0x202E)))))
    (is (= "\"\\u0000\\u0007\\u001B[31m\\u007F\\u0085\"" (edn/write-string (str (cp 0) (cp 7) (cp 0x1B) "[31m" (cp 0x7F) (cp 0x85)))))
    (is (= "\"\\u200B\\u2028\\uFEFF\\uDB40\\uDC01\"" (edn/write-string (str (cp 0x200B) (cp 0x2028) (cp 0xFEFF) (cp 0xE0001))))))
  (testing "a lone surrogate in a string"
    (is (= "\"\\uD800a\"" (edn/write-string (str (char 0xD800) "a"))))
    (is (= (str (char 0xD800) "a") (read-back (edn/write-string (str (char 0xD800) "a"))))))
  (testing "after an escaped backslash"
    (let [s (str "\\" (cp 0x202E))]
      (is (= "\"\\\\\\u202E\"" (edn/write-string s)))
      (is (= s (read-back (edn/write-string s))))))
  (testing "in characters"
    (is (= "\\u202E" (edn/write-string (char 0x202E))))
    (is (= "[\\u0000 \\u0085 \\a]" (edn/write-string [(char 0) (char 0x85) \a])))
    (is (= [(char 0x202E) (char 0)] (read-back (edn/write-string [(char 0x202E) (char 0)])))))
  (testing "readable text stays as it is"
    (is (= "\"Größe 日本 😀\"" (edn/write-string "Größe 日本 😀"))))
  (testing "nothing hidden remains in the output"
    (let [text (edn/write-string {:s (str/join (map cp (range 0 0x3000))) :c (mapv char (remove #(<= 0xD800 % 0xDFFF) (range 0 0x3000)))})]
      (is (= text (json/escape-hidden text))))))

(deftest values-read-back-equal
  (doseq [x [{:a/x 1 "k" [1.5 2N 3.25M] #{:s} '(a b/c)}
             [(Date. 1700000000123) (UUID/randomUUID)]
             (Date. -30000000000000)
             (Date. 253402300799999)
             (str (cp 0x202E) (cp 0) "x")
             (wrap 63 1)]]
    (is (= x (read-back (edn/write-string x))))))

(deftest nesting-is-bounded-by-the-readers-default
  (is (= (wrap 64 1) (read-back (edn/write-string (wrap 64 1)))))
  (is (= ::edn/too-deep (refused (wrap 65 1))))
  (is (= ::edn/too-deep (refused {:k (wrap 64 1)})))
  (is (= ::edn/too-deep (refused (wrap 64 '(1)))))
  (testing "##Inf, #inst and #uuid are a level of their own, as for the reader"
    (is (= :no-refusal (refused (wrap 63 ##Inf))))
    (is (= ::edn/too-deep (refused (wrap 64 ##Inf))))
    (is (= ::edn/too-deep (refused (wrap 64 ##NaN))))
    (is (= ::edn/too-deep (refused (wrap 64 (Date. 0)))))
    (is (= ::edn/too-deep (refused (wrap 64 (UUID/randomUUID)))))
    (is (= ::edn/too-deep (refusal #(edn/read-string (nest 64 "##Inf")))))))

(deftest numbers-are-bounded-by-the-readers-default
  (let [longest (bigint (str/join (repeat 98 "9")))]
    (is (= "-" (subs (edn/write-string (- longest)) 0 1)))
    (is (= (- longest) (read-back (edn/write-string (- longest)))) "100 characters with sign and N")
    (is (= ::edn/number-too-long (refused (* -10 longest))))
    (is (= ::edn/number-too-long (refused [(bigdec (str "0." (str/join (repeat 100 "1"))))])))
    (is (= ::edn/number-too-long (refused (biginteger (str/join (repeat 101 "1"))))))))

(deftest values-edn-cannot-carry-are-refused
  (doseq [x [(->Point 1 2) 1/2 (float 1.5) (Object.) (doto (java.util.ArrayList.) (.add 1)) (doto (java.util.HashMap.) (.put "a" 1))
             (object-array [1]) #"re" inc (atom 1) clojure.lang.PersistentQueue/EMPTY (char 0xD800) (char 0xDC00)
             (Date. -70000000000000) (Date. 300000000000000) [1 (Object.)] {:k (->Point 1 2)}]]
    (is (= ::edn/not-edn (refused x)) (str (class x)))))

(deftest keywords-and-symbols-that-do-not-read-back-are-refused
  (doseq [x [(keyword "a b") (keyword "") (symbol "") (keyword "ns" "")
             (symbol "nil") (symbol "true") (symbol "false") (symbol "1") (symbol "##Inf")
             (symbol "#foo") (symbol "#inst \"2020\"") (symbol "a;b") (symbol "a\"b") (symbol "a,b")
             (symbol "a(b") (keyword "a]") (symbol "\\a") (symbol "^a")
             (symbol (str (str/join (repeat 100000 "[")) "x"))
             (symbol (str (str/join (repeat 100000 "#_")) "x"))
             (keyword (str "x" (cp 0x200B))) (symbol (str (cp 0x202E) "x")) (keyword (str "x" (cp 0x3000) "y"))
             [:fine (keyword "a b")] {(keyword "a b") 1}]]
    (is (= ::edn/unreadable-name (refused x)) (pr-str x))))

(deftest refusals-carry-no-input
  (let [secret (str "s3cret" (cp 0x200B))]
    (doseq [f [#(edn/write-string (keyword secret)) #(edn/write-string (symbol secret))]]
      (let [e (try (f) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? e))
        (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) "s3cret")))))))

(deftest the-refusal-types-are-listed
  (is (contains? edn/refusal-types ::edn/not-edn))
  (is (contains? edn/refusal-types ::edn/unreadable-name))
  (is (contains? edn/refusal-types ::edn/too-deep))
  (is (contains? edn/refusal-types ::edn/number-too-long)))
