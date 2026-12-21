;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-fixture
  "The RFC 10073 test vectors and the ML-DSA backends this runtime can
   run, shared by the briko.composite tests on the JVM and under
   babashka."
  (:require [briko.composite :as composite]
            [briko.json :as json]
            [briko.process :as process]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :as t])
  (:import (java.util Arrays Base64)))

(def source
  "Where the vectors come from, with their SHA-256."
  (edn/read-string (slurp "test/rfc10073/SOURCE.edn")))

(def vectors-file "test/rfc10073/testvectors.json")

(def ^:private vectors-json
  (delay (json/parse-string (slurp vectors-file) {:keys :keyword :max-bytes 1048576})))

(defn- b64
  ^bytes [^String s]
  (.decode (Base64/getDecoder) s))

(defn row
  "The decoded test case of the RFC row named tc-id, with the shared
   message :m and context string :ctx."
  [tc-id]
  (let [v @vectors-json
        t (or (first (filter #(= tc-id (:tcId %)) (:tests v)))
              (throw (ex-info (str "no " tc-id " case in the vectors") {})))]
    (into {:m (b64 (:m v)) :ctx (b64 (:ctx v))}
          (map (fn [[k s]] [k (b64 s)]))
          (dissoc t :tcId))))

(def p384
  "The vectors of id-MLDSA87-ECDSA-P384-SHA512."
  (delay (row "id-MLDSA87-ECDSA-P384-SHA512")))

(defn flip
  "A copy of b with the lowest bit of byte i flipped."
  ^bytes [^bytes b i]
  (let [c (Arrays/copyOf b (alength b))]
    (aset c (int i) (unchecked-byte (bit-xor 1 (aget c (int i)))))
    c))

(defn cat-bytes
  "The byte arrays one after the other."
  ^bytes [& parts]
  (let [out (java.io.ByteArrayOutputStream.)]
    (doseq [^bytes p parts] (.write out p 0 (alength p)))
    (.toByteArray out)))

(defn part
  "The bytes of b from `from` to `to`, exclusive."
  ^bytes [^bytes b from to]
  (Arrays/copyOfRange b (int from) (int to)))

(def babashka?
  (some? (System/getProperty "babashka.version")))

(def openssl-ml-dsa-87?
  "Whether the openssl on the PATH lists ML-DSA-87 (OpenSSL 3.5 or later)."
  (delay
    (let [r (process/run ["openssl" "list" "-signature-algorithms"] {:timeout-ms 20000})]
      (and (zero? (long (:exit r))) (str/includes? (:out r) "ML-DSA-87")))))

(defn backends
  "The ML-DSA backends this runtime can sign with: BouncyCastle on the
   JVM, and openssl wherever it has ML-DSA-87."
  []
  (cond-> []
    (not babashka?) (conj :bouncycastle)
    @openssl-ml-dsa-87? (conj :openssl)))

(defn verify-backends
  "The ML-DSA backends this runtime can verify with: those of `backends`
   and the pure one, which runs everywhere."
  []
  (conj (backends) :pure))

(defn backend-ns
  "The namespace of backend, as a string."
  [backend]
  (str "briko.composite." (case backend :bouncycastle "bc" (name backend))))

(defn opts
  "The options naming backend."
  [backend]
  {:backend backend})

(def scheme composite/mldsa87-ecdsa-p384-sha512)

(defn each-verify-backend
  "Calls (f backend) for every backend of `verify-backends`."
  [f]
  (doseq [b (verify-backends)] (f b)))

(defn each-backend
  "Calls (f backend) for every backend of `backends`. Where there is none,
   under babashka with an openssl before 3.5, it says so and asserts that
   the openssl backend does not accept the RFC signature, whether it
   answers false or is refused."
  [f]
  (let [bs (backends)]
    (if (seq bs)
      (doseq [b bs] (f b))
      (let [{:keys [pk ctx m sWithContext]} @p384]
        (println "SKIPPED: openssl on the PATH has no ML-DSA-87 and babashka cannot load BouncyCastle")
        (t/is (not (true? (try (composite/verify scheme pk ctx m sWithContext {:backend :openssl})
                               (catch clojure.lang.ExceptionInfo _ :refused))))
              "an openssl without ML-DSA-87 accepts nothing")))))
