;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-vectors-test
  "briko.composite against the RFC 10073 test vectors of
   id-MLDSA87-ECDSA-P384-SHA512 on every ML-DSA backend this runtime has,
   with the negative controls that a verifier accepting everything would
   fail."
  (:require [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [briko.digest :as digest]
            [clojure.test :refer [deftest is testing]])
  (:import (java.nio.charset StandardCharsets)
           (java.util Arrays)))

(def ^:private scheme fx/scheme)

(def ^:private split 4627)

(deftest the-vectors-are-the-pinned-file
  (is (= (:sha256 fx/source) (digest/sha256-hex-file fx/vectors-file))))

(deftest the-sizes-are-those-of-rfc-10073-table-6
  (let [{:keys [pk sk]} @fx/p384]
    (is (= [2689 96] [(alength ^bytes pk) (alength ^bytes sk)]
           [(:public-key-bytes scheme) (:private-key-bytes scheme)]))
    (is (= "1.3.6.1.5.5.7.6.49" (:oid scheme)))
    (is (= "COMPSIG-MLDSA87-ECDSA-P384-SHA512" (:label scheme)))))

(deftest the-rfc-signatures-verify
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx s sWithContext]} @fx/p384
           o (fx/opts backend)]
       (testing (name backend)
         (is (true? (composite/verify scheme pk (byte-array 0) m s o)) "s without a context")
         (is (true? (composite/verify scheme pk "" m s o)) "s with the empty string as context")
         (is (true? (composite/verify scheme pk ctx m sWithContext o)) "sWithContext under the vectors' context")
         (is (true? (composite/verify scheme pk (String. ^bytes ctx StandardCharsets/UTF_8) m sWithContext o))
             "the context given as a string is its UTF-8 bytes"))))))

(deftest a-signature-does-not-verify-under-another-context
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx s sWithContext]} @fx/p384
           o (fx/opts backend)]
       (testing (name backend)
         (is (false? (composite/verify scheme pk ctx m s o)) "s under the vectors' context")
         (is (false? (composite/verify scheme pk (byte-array 0) m sWithContext o)) "sWithContext without one")
         (is (false? (composite/verify scheme pk (fx/flip ctx 0) m sWithContext o)) "one bit of the context flipped")
         (is (false? (composite/verify scheme pk (byte-array 1) m s o))
             "a context of one zero byte is not the empty context"))))))

(deftest a-changed-message-key-or-signature-does-not-verify
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx sWithContext]} @fx/p384
           o (fx/opts backend)
           sig ^bytes sWithContext
           last-sig (dec (alength sig))]
       (testing (name backend)
         (is (false? (composite/verify scheme pk ctx (fx/flip m 0) sig o)) "a flipped message bit")
         (is (false? (composite/verify scheme pk ctx (byte-array 0) sig o)) "the empty message")
         (is (false? (composite/verify scheme pk ctx m (fx/flip sig 0) o)) "a flipped bit at the start of the ML-DSA half")
         (is (false? (composite/verify scheme pk ctx m (fx/flip sig (dec split)) o)) "a flipped bit at the end of the ML-DSA half")
         (is (false? (composite/verify scheme pk ctx m (fx/flip sig (- last-sig 2)) o)) "a flipped bit in the ECDSA half")
         (is (false? (composite/verify scheme (fx/flip pk 5) ctx m sig o)) "a flipped bit in the ML-DSA public key")
         (is (false? (composite/verify scheme (fx/flip pk 2600) ctx m sig o)) "a flipped bit in the P-384 point")
         (is (false? (composite/verify scheme (fx/flip pk 2592) ctx m sig o)) "a P-384 point that is not uncompressed"))))))

(deftest a-truncated-or-extended-signature-does-not-verify
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx sWithContext]} @fx/p384
           o (fx/opts backend)
           sig ^bytes sWithContext
           n (alength sig)]
       (testing (name backend)
         (is (false? (composite/verify scheme pk ctx m (Arrays/copyOf sig (int split)) o)) "the ML-DSA half alone")
         (is (false? (composite/verify scheme pk ctx m (Arrays/copyOf sig (int (dec n))) o)) "one byte short")
         (is (false? (composite/verify scheme pk ctx m (Arrays/copyOf sig (int (inc n))) o)) "one zero byte appended")
         (is (false? (composite/verify scheme pk ctx m (fx/part sig split n) o)) "the ECDSA half alone")
         (is (false? (composite/verify scheme pk ctx m (byte-array 0) o)) "an empty signature"))))))

(deftest swapped-halves-do-not-verify
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx s sWithContext]} @fx/p384
           o (fx/opts backend)
           mldsa-of #(fx/part % 0 split)
           ecdsa-of #(fx/part % split (alength ^bytes %))]
       (testing (name backend)
         (is (false? (composite/verify scheme pk ctx m (fx/cat-bytes (ecdsa-of sWithContext) (mldsa-of sWithContext)) o))
             "the ECDSA half first")
         (is (false? (composite/verify scheme pk ctx m (fx/cat-bytes (mldsa-of s) (ecdsa-of sWithContext)) o))
             "the ML-DSA half of the signature without context beside the ECDSA half with it")
         (is (false? (composite/verify scheme pk ctx m (fx/cat-bytes (mldsa-of sWithContext) (ecdsa-of s)) o))
             "the ML-DSA half with context beside the ECDSA half without it")
         (is (false? (composite/verify scheme (fx/cat-bytes (fx/part pk 2592 2689) (fx/part pk 0 2592)) ctx m sWithContext o))
             "the public key halves swapped"))))))

(deftest signatures-of-other-rfc-rows-do-not-verify
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx]} @fx/p384
           o (fx/opts backend)]
       (testing (name backend)
         (doseq [tc ["id-MLDSA87-Ed448-SHAKE256" "id-MLDSA87-ECDSA-brainpoolP384r1-SHA512"
                     "id-MLDSA87-ECDSA-P521-SHA512" "id-MLDSA65-ECDSA-P384-SHA512" "id-ML-DSA-87"]]
           (let [other (fx/row tc)]
             (is (false? (composite/verify scheme pk ctx m (:sWithContext other) o))
                 (str tc " under the P-384 key")))))
       (testing (str (name backend) ": brainpoolP384r1, whose keys and signatures have P-384's sizes")
         (let [{bp-pk :pk bp-sig :sWithContext} (fx/row "id-MLDSA87-ECDSA-brainpoolP384r1-SHA512")]
           (is (= 2689 (alength ^bytes bp-pk)))
           (is (<= 4635 (alength ^bytes bp-sig) 4731))
           (is (false? (composite/verify scheme bp-pk ctx m bp-sig o))
               "its own key and signature do not verify as id-MLDSA87-ECDSA-P384-SHA512")))))))

(deftest the-label-is-the-ml-dsa-context-string
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx sWithContext]} @fx/p384
           verify-mldsa @(requiring-resolve (symbol (str "briko.composite." (if (= :openssl backend) "openssl" "bc"))
                                                    "verify"))
           m' (composite/message-representative scheme ctx m)
           label (.getBytes ^String (:label scheme) StandardCharsets/US_ASCII)
           mldsa-pk (fx/part pk 0 2592)
           mldsa-sig (fx/part sWithContext 0 split)]
       (testing (name backend)
         (is (true? (verify-mldsa mldsa-pk label m' mldsa-sig)) "with the label")
         (is (false? (verify-mldsa mldsa-pk (byte-array 0) m' mldsa-sig)) "without a context string")
         (is (false? (verify-mldsa mldsa-pk (.getBytes "COMPSIG-MLDSA87-ECDSA-P384-SHA513" StandardCharsets/US_ASCII)
                                   m' mldsa-sig))
             "with another label"))))))

(deftest the-public-key-derives-from-the-rfc-private-key
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk sk]} @fx/p384]
       (is (Arrays/equals ^bytes pk (composite/public-key scheme sk (fx/opts backend))) (name backend))))))

(deftest the-self-signed-certificate-verifies
  ;; RFC 10073 Appendix E, test 2: the certificate is signed by its own
  ;; key with an empty context string.
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk x5c]} @fx/p384
           ^bytes cert x5c
           read-tlv #'composite/read-tlv
           children #'composite/read-children
           outer (read-tlv cert 0 (alength cert))
           [tbs alg sig] (children cert (:start outer) (:end outer))
           ;; the whole DER element, its tag and length included
           tbs-bytes (fx/part cert (:start outer) (:end tbs))
           ;; a BIT STRING: its first octet counts the unused bits, here 0
           sig-bytes (fx/part cert (inc (long (:start sig))) (:end sig))
           o (fx/opts backend)]
       (testing (name backend)
         (is (= [0x30 0x30 0x03] [(:tag tbs) (:tag alg) (:tag sig)]))
         (is (zero? (aget cert (int (:start sig)))))
         (is (true? (composite/verify scheme pk (byte-array 0) tbs-bytes sig-bytes o)))
         (is (false? (composite/verify scheme pk (byte-array 0) (fx/flip tbs-bytes 40) sig-bytes o))
             "the certificate with one bit of its body flipped"))))))

(deftest fresh-signatures-verify-and-carry-their-context
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk sk m ctx]} @fx/p384
           o (fx/opts backend)
           fresh (composite/sign scheme sk ctx m o)
           fresh-empty (composite/sign scheme sk (byte-array 0) m o)
           [lo hi] (:signature-bytes scheme)]
       (testing (name backend)
         (is (<= lo (alength ^bytes fresh) hi))
         (is (true? (composite/verify scheme pk ctx m fresh o)))
         (is (true? (composite/verify scheme pk (byte-array 0) m fresh-empty o)))
         (is (false? (composite/verify scheme pk (byte-array 0) m fresh o)) "under another context")
         (is (false? (composite/verify scheme pk ctx (fx/flip m 3) fresh o)) "over another message")
         (is (true? (composite/verify scheme pk "tik-event" m (composite/sign scheme sk "tik-event" m o) o))
             "a context given as a string"))))))

(deftest every-fresh-signature-differs
  (fx/each-backend
   (fn [backend]
     (let [{:keys [sk m ctx]} @fx/p384
           o (fx/opts backend)
           a (composite/sign scheme sk ctx m o)
           b (composite/sign scheme sk ctx m o)]
       (testing (name backend)
         (is (not (Arrays/equals (fx/part a 0 split) (fx/part b 0 split)))
             "ML-DSA signs hedged")
         (is (not (Arrays/equals (fx/part a split (alength ^bytes a)) (fx/part b split (alength ^bytes b))))
             "the JDK draws each ECDSA nonce at random"))))))

(deftest the-backends-verify-each-others-signatures
  (let [bs (fx/backends)]
    (if (< (count bs) 2)
      (is (<= (count bs) 1) "only one backend here, so there is nothing to cross")
      (let [{:keys [pk sk m ctx]} @fx/p384]
        (doseq [signer bs verifier bs]
          (is (true? (composite/verify scheme pk ctx m (composite/sign scheme sk ctx m (fx/opts signer))
                                       (fx/opts verifier)))
              (str (name signer) " signs, " (name verifier) " verifies")))))))
