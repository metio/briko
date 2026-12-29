;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-ecdsa-test
  "The parts of briko.composite that need no ML-DSA backend and so run on
   every runtime: the message representative, the ECDSA P-384 half on each
   implementation the runtime has, and the exact DER and the range of r
   and s it requires."
  (:require [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [clojure.test :refer [deftest is testing]])
  (:import (java.math BigInteger)
           (java.security SecureRandom)
           (java.util HexFormat)))

(def ^:private scheme fx/scheme)

(def ^:private p384-verify fx/p384-verify)
(def ^:private p384-sign #'composite/p384-sign)
(def ^:private p384-generate #'composite/p384-generate)

(defn- hex ^String [^bytes b] (.formatHex (HexFormat/of) b))

(def ^:private n fx/n)

(defn- ecdsa-half ^bytes [^bytes sig] (fx/part sig 4627 (alength sig)))

(defn- p384-point ^bytes [^bytes pk] (fx/part pk 2592 2689))

(defn- p384-private ^bytes [^bytes sk] (fx/part sk 32 96))

(defn- integers
  "The r and s of a DER Ecdsa-Sig-Value with short lengths, as unsigned
   big integers."
  [^bytes der]
  (let [r-len (aget der 3)
        s-at (+ 4 r-len)
        s-len (aget der (int (inc s-at)))]
    [(BigInteger. 1 (fx/part der 4 s-at))
     (BigInteger. 1 (fx/part der (+ 2 s-at) (+ 2 s-at s-len)))]))

(deftest the-message-representative-is-the-rfc-example
  ;; RFC 10073 Appendix D builds M' for id-MLDSA65-ECDSA-P256-SHA512,
  ;; which shares the SHA-512 pre-hash; only its label differs.
  (let [representative #'composite/representative
        row {:label "COMPSIG-MLDSA65-ECDSA-P256-SHA512" :prehash #'composite/sha512}
        m (fx/unhex "00010203040506070809")
        prefix-and-label (str "436f6d706f73697465416c676f726974686d5369676e61747572657332303235"
                              "434f4d505349472d4d4c44534136352d45434453412d503235362d534841353132")
        ph (str "0f89ee1fcb7b0a4f7809d1267a029719004c5a5e5ec323a7c3523a20974f9a3f"
                "202f56fadba4cd9e8d654ab9f2e96dc5c795ea176fa20ede8d854c342f903533")]
    (is (= (str prefix-and-label "00" ph) (hex (representative row (byte-array 0) m))))
    (is (= (str prefix-and-label "08" "0813061205162623" ph)
           (hex (representative row (fx/unhex "0813061205162623") m))))))

(deftest the-message-representative-of-the-scheme
  (let [m' (composite/message-representative scheme "ctx" (.getBytes "m"))
        head (str "CompositeAlgorithmSignatures2025" "COMPSIG-MLDSA87-ECDSA-P384-SHA512")]
    (is (= (+ (count head) 1 3 64) (alength m')))
    (is (= head (String. m' 0 (count head) "US-ASCII")))
    (is (= 3 (aget m' (count head))))
    (is (= "ctx" (String. m' (inc (count head)) 3 "US-ASCII")))
    (is (thrown? clojure.lang.ExceptionInfo (composite/message-representative scheme (byte-array 256) (.getBytes "m"))))))

(deftest the-rfc-ecdsa-half-verifies-with-its-high-s
  (let [{:keys [pk m ctx sWithContext]} @fx/p384
        m' (composite/message-representative scheme ctx m)
        half (ecdsa-half sWithContext)
        [_ s] (integers half)]
    (is (true? (p384-verify (p384-point pk) m' half)))
    (is (pos? (.compareTo ^BigInteger s (.shiftRight ^BigInteger n 1))) "s lies in the upper half")
    (is (false? (p384-verify (p384-point pk) (composite/message-representative scheme "" m) half))
        "over the representative of another context")))

(deftest the-ecdsa-half-must-be-exact-der
  (let [{:keys [pk m ctx sWithContext]} @fx/p384
        q (p384-point pk)
        m' (composite/message-representative scheme ctx m)
        half (ecdsa-half sWithContext)
        [r s] (integers half)
        body (fx/part half 2 (alength half))
        padded-r (let [rb (.toByteArray ^BigInteger r)
                       rb (fx/cat-bytes (byte-array 1) rb)
                       ints (fx/cat-bytes (byte-array [(byte 2) (byte (alength rb))]) rb (fx/der-integer s))]
                   (fx/cat-bytes (byte-array [(byte 0x30) (byte (alength ints))]) ints))]
    (is (true? (p384-verify q m' (fx/ecdsa-der r s))) "positive control: the same r and s re-encoded")
    (doseq [[what bad] [["a long-form length" (fx/cat-bytes (fx/unhex "3081") (fx/part half 1 (alength half)))]
                        ["a trailing byte" (fx/cat-bytes half (byte-array 1))]
                        ["a trailing byte inside the sequence"
                         (fx/cat-bytes (byte-array [(byte 0x30) (byte (inc (alength body)))]) body (byte-array 1))]
                        ["r padded with a zero byte" padded-r]
                        ["r and s swapped" (fx/ecdsa-der s r)]
                        ["a SET instead of a SEQUENCE" (fx/cat-bytes (fx/unhex "31") (fx/part half 1 (alength half)))]
                        ["r alone" (let [ri (fx/der-integer r)]
                                     (fx/cat-bytes (byte-array [(byte 0x30) (byte (alength ri))]) ri))]
                        ["r negative" (let [ri (fx/cat-bytes (fx/unhex "0201ff") (fx/der-integer s))]
                                        (fx/cat-bytes (byte-array [(byte 0x30) (byte (alength ri))]) ri))]
                        ["zero r and s" (fx/unhex "3006020100020100")]
                        ["empty" (byte-array 0)]]]
      (is (false? (p384-verify q m' bad)) what))))

(deftest r-and-s-must-lie-between-1-and-n-minus-1
  (let [{:keys [pk m ctx sWithContext]} @fx/p384
        q (p384-point pk)
        m' (composite/message-representative scheme ctx m)
        [r s] (integers (ecdsa-half sWithContext))
        in-range? #'composite/ecdsa-in-range?
        top (.subtract ^BigInteger n BigInteger/ONE)]
    (is (true? (p384-verify q m' (fx/ecdsa-der r s))) "positive control")
    (doseq [[what sig] (fx/out-of-range-signatures r s)]
      (is (true? (#'composite/ecdsa-der? sig 49)) (str what " is exact DER"))
      (is (false? (in-range? sig)) what)
      (is (false? (p384-verify q m' sig)) what))
    (is (true? (in-range? (fx/ecdsa-der BigInteger/ONE BigInteger/ONE))))
    (is (true? (in-range? (fx/ecdsa-der top top))) "n - 1, 49 octets with a leading zero")))

(deftest s-and-n-minus-s-both-verify
  ;; ECDSA accepts (r, n - s) wherever it accepts (r, s); RFC 10073 does
  ;; not ask for a low s, and its vector carries a high one.
  (let [{:keys [pk m ctx sWithContext]} @fx/p384
        m' (composite/message-representative scheme ctx m)
        [r s] (integers (ecdsa-half sWithContext))]
    (is (true? (p384-verify (p384-point pk) m' (fx/ecdsa-der r (.subtract ^BigInteger n ^BigInteger s)))))
    (is (false? (p384-verify (p384-point pk) m' (fx/ecdsa-der r (.add ^BigInteger s BigInteger/ONE))))
        "negative control: s + 1")))

(deftest the-jdk-signs-and-verifies-the-p384-half
  (let [{:keys [pk sk m ctx]} @fx/p384
        m' (composite/message-representative scheme ctx m)
        random (SecureRandom.)
        a (p384-sign (p384-private sk) m' random)
        b (p384-sign (p384-private sk) m' random)]
    (is (<= 8 (alength ^bytes a) 104))
    (is (true? (p384-verify (p384-point pk) m' a)))
    (is (true? (p384-verify (p384-point pk) m' b)))
    (is (not= (hex a) (hex b)) "a fresh nonce every time")
    (is (false? (p384-verify (p384-point pk) (fx/flip m' 0) a)))))

(deftest a-generated-p384-key-is-in-the-rfc-encodings
  (let [{:keys [private-key public-key]} (p384-generate (SecureRandom.))
        m' (.getBytes "m'")]
    (is (= 64 (alength ^bytes private-key)))
    (is (= 97 (alength ^bytes public-key)))
    (is (some? (#'composite/p384-scalar private-key)))
    (is (true? (p384-verify public-key m' (p384-sign private-key m' (SecureRandom.)))))
    (testing "and its point is the one the scalar gives on every backend here"
      (doseq [backend (fx/backends)]
        (let [ec-public-key @(requiring-resolve (symbol (str "briko.composite." (if (= :openssl backend) "openssl" "bc"))
                                                        "ec-public-key"))]
          (is (= (hex public-key) (hex (ec-public-key "secp384r1" (fx/part private-key 7 55))))
              (name backend)))))))
