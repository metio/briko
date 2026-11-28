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
