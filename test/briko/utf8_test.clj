;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.utf8-test
  (:require [briko.utf8 :as utf8]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- bytes-of [& xs] (byte-array (map unchecked-byte xs)))

(deftest valid-utf-8-decodes-to-its-text
  (is (= "" (utf8/decode (byte-array 0))))
  (is (= "Größe 😀" (utf8/decode (.getBytes "Größe 😀" "UTF-8")))))

(deftest malformed-utf-8-is-reported
  (doseq [bs [(bytes-of 0xff) (bytes-of 0xc3) (bytes-of 0xc0 0x80) (bytes-of 0xed 0xa0 0x80)
              (bytes-of 0xf4 0x90 0x80 0x80) (bytes-of 0x61 0x80 0x62)]]
    (is (nil? (utf8/decode bs)) (pr-str (vec bs)))))

(deftest anything-but-bytes-is-refused
  (doseq [bad ["text" nil [1 2]]]
    (is (= ::utf8/invalid-input (:type (ex-data (try (utf8/decode bad) nil (catch clojure.lang.ExceptionInfo e e))))))))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(deftest decoding-agrees-with-re-encoding
  (let [result (tc/quick-check
                500
                (prop/for-all [xs (gen/vector (gen/choose -128 127) 0 12)]
                  (let [bs (byte-array (map byte xs))
                        s (utf8/decode bs)]
                    (or (nil? s) (= (vec bs) (vec (.getBytes ^String s "UTF-8")))))))]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(deftest encoded-length-counts-utf-8-bytes
  (is (zero? (utf8/encoded-length "")))
  (is (= 1 (utf8/encoded-length "a")))
  (is (= 2 (utf8/encoded-length "ö")))
  (is (= 3 (utf8/encoded-length "東")))
  (is (= 4 (utf8/encoded-length "😀")))
  (is (= 12 (utf8/encoded-length "Größe 😀"))))

(deftest a-surrogate-standing-alone-has-no-utf-8-length
  (doseq [s ["\ud800" "\udc00" "a\ud800b" "\udc00\ud800" "x\ud83d"]]
    (is (= -1 (utf8/encoded-length s)) (pr-str s))
    (is (= -1 (#'utf8/counted-length s)) (pr-str s))
    (is (= -1 (#'utf8/encoded-length* s)) (pr-str s))))

(deftest encoded-length-takes-only-strings
  (doseq [bad [nil 1 (byte-array 0) [\a]]]
    (is (= ::utf8/invalid-input (:type (ex-data (try (utf8/encoded-length bad) nil (catch clojure.lang.ExceptionInfo e e))))))))

(def ^:private text-with-surrogates
  "Strings of arbitrary UTF-16 code units, surrogates standing alone included."
  (gen/fmap (fn [units] (String. (char-array (map char units))))
            (gen/vector (gen/one-of [(gen/choose 0 0x7f) (gen/choose 0x80 0xffff) (gen/choose 0xd800 0xdfff)]) 0 12)))

(defn- counts-like-the-encoder
  "The property that counter agrees with the JDK's strict encoder on
   every string, surrogates standing alone included."
  [counter]
  (prop/for-all [s text-with-surrogates]
    (= (counter s) (#'utf8/encoded-length* s))))

(deftest both-ways-of-counting-agree-with-the-encoder
  (doseq [counter [#'utf8/counted-length utf8/encoded-length]]
    (let [result (tc/quick-check 1000 (counts-like-the-encoder counter))]
      (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))
  (let [result (tc/quick-check 1000 (prop/for-all [s text-with-surrogates]
                                      (let [n (utf8/encoded-length s)]
                                        (or (neg? n) (= n (alength (.getBytes ^String s "UTF-8")))))))]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(deftest a-count-that-ignores-surrogates-disagrees-with-the-encoder
  (let [result (tc/quick-check 300 (counts-like-the-encoder (fn [^String s] (alength (.getBytes s "UTF-8")))) :seed 7)]
    (is (false? (:pass? result)) "the property can fail, so its passing means something")))
