;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-differential-test
  "The ECDSA half of briko.composite over Wycheproof's P-384 vectors and
   hand-built cases: every implementation the runtime has gives the
   answer the vectors ask for, and all of them the same one.

   BRIKO_EXPECT_LIBCRYPTO names the major.minor version of the libcrypto
   the process must have selected, so a CI job that meant to test it
   cannot pass on the JDK alone."
  (:require [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [briko.digest :as digest]
            [briko.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]])
  (:import (java.math BigInteger)
           (java.nio.file Files)))

(def ^:private directory "test/wycheproof")

(def ^:private source
  (edn/read-string (slurp (io/file directory "SOURCE.edn"))))

(defn- groups
  "The test groups of a vector file."
  [file]
  (:testGroups (json/parse-string (slurp (io/file directory file)) {:keys :keyword :max-bytes 1048576})))

(def ^:private signatures
  "The ECDSA cases, each with its public point :q."
  (delay (vec (for [{:keys [publicKey tests]} (groups "ecdsa_secp384r1_sha384_test.json")
                    t tests]
                {:id (:tcId t)
                 :comment (:comment t)
                 :result (:result t)
                 :q (fx/unhex (:uncompressed publicKey))
                 :m' (fx/unhex (:msg t))
                 :sig (fx/unhex (:sig t))}))))

(def ^:private spki-header "3076301006072a8648ce3d020106052b81040022036200")

(def ^:private invalid-points
  "The invalid public keys of the ECDH vectors that are a P-384 key with
   an uncompressed point, the only form a composite public key holds."
  (delay (vec (for [{:keys [tests]} (groups "ecdh_secp384r1_test.json")
                    {:keys [tcId result public]} tests
                    :when (and (= "invalid" result)
                               (str/starts-with? public (str spki-header "04"))
                               (= 240 (count public)))]
                {:id tcId :q (fx/unhex (subs public (count spki-header)))}))))

(def ^:private valid
  "One valid signature, with its r and s."
  (delay (let [{:keys [sig] :as t} (first (filter #(= "valid" (:result %)) @signatures))
               r-end (+ 4 (aget ^bytes sig 3))]
           (assoc t
                  :r (BigInteger. 1 (fx/part sig 4 r-end))
                  :s (BigInteger. 1 (fx/part sig (+ 2 r-end) (alength ^bytes sig)))))))

(deftest the-vectors-are-the-recorded-files
  (doseq [[file {:keys [sha256]}] (:files source)]
    (is (= sha256 (digest/hex (digest/sha256 (Files/readAllBytes (.toPath (io/file directory file))))))
        file)))

(deftest the-expected-libcrypto-is-under-test
  (let [selection (composite/classical-verifier {:backend :bouncycastle})
        expected (System/getenv "BRIKO_EXPECT_LIBCRYPTO")]
    (println "ECDSA P-384 implementations under test:" (fx/verifiers) selection)
    (if (str/blank? expected)
      (is (contains? #{:jdk :libcrypto} (:verifier selection)))
      (do (is (= :libcrypto (:verifier selection)) (pr-str selection))
          (is (str/starts-with? (str (:version selection)) (str expected ".")) (pr-str selection))))))

(deftest every-implementation-agrees-with-wycheproof
  (is (= {"valid" 194 "invalid" 310} (frequencies (map :result @signatures))))
  (doseq [{:keys [id comment result q m' sig]} @signatures]
    (is (= (= "valid" result) (fx/p384-verify q m' sig)) (str "tcId " id " " comment))))

(deftest a-verification-point-at-infinity-is-an-invalid-signature
  ;; OpenSSL reports these as -1, like an internal error.
  (let [by-id (into {} (map (juxt :id identity)) @signatures)]
    (doseq [id [422 454 457 471 472]
            :let [{:keys [q m' sig]} (by-id id)]]
      (is (true? (#'composite/ecdsa-in-range? sig)) (str "tcId " id " reaches the implementation"))
      (is (false? (fx/p384-verify q m' sig)) (str "tcId " id)))))

(deftest no-implementation-accepts-an-invalid-point
  (let [{:keys [m' sig]} @valid]
    (is (= 18 (count @invalid-points)))
    (doseq [{:keys [id q]} @invalid-points]
      (is (false? (fx/p384-verify q m' sig)) (str "tcId " id)))
    (doseq [[what q] fx/bad-points]
      (is (false? (fx/p384-verify q m' sig)) what))))

(deftest no-implementation-accepts-r-or-s-out-of-range
  (let [{:keys [q m' r s]} @valid]
    (is (true? (fx/p384-verify q m' (fx/ecdsa-der r s))) "positive control")
    (doseq [[what sig] (fx/out-of-range-signatures r s)]
      (is (false? (fx/p384-verify q m' sig)) what))))
