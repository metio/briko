;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.acvp-fixture
  "The NIST ACVP sigVer vectors under test/acvp, shared by the tests of
   briko.ml-dsa and briko.slh-dsa on the JVM and under babashka."
  (:require [briko.json :as json]
            [clojure.edn :as edn]))

(def source
  "Where the vectors come from, with their SHA-256."
  (edn/read-string (slurp "test/acvp/SOURCE.edn")))

(defn file
  "The path of the vector file called n."
  [n]
  (str "test/acvp/" n))

(defn hex->bytes
  "The bytes of the hex text s."
  ^bytes [^String s]
  (let [out (byte-array (quot (count s) 2))]
    (dotimes [i (alength out)]
      (aset out i (unchecked-byte (Integer/parseInt (subs s (* 2 i) (+ 2 (* 2 i))) 16))))
    out))

(defn cases
  "The test cases of the vector file called n, their hex fields decoded."
  [n]
  (let [v (json/parse-string (slurp (file n)) {:keys :keyword :max-bytes 4194304})]
    (for [t (:tests v)]
      (-> t
          (update :pk hex->bytes)
          (update :message hex->bytes)
          (update :context hex->bytes)
          (update :signature hex->bytes)))))

(defn random-bytes
  "n bytes drawn from random."
  ^bytes [^java.security.SecureRandom random n]
  (let [b (byte-array (int n))]
    (.nextBytes random b)
    b))
