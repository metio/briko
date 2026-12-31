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
  (:import (java.math BigInteger)
           (java.util Arrays Base64 HexFormat)))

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

(defn unhex
  "The bytes of the hex text s."
  ^bytes [^String s]
  (.parseHex (HexFormat/of) s))

(def n
  "The order of the P-384 base point."
  (BigInteger. (str "ffffffffffffffffffffffffffffffffffffffffffffffff"
                    "c7634d81f4372ddf581a0db248b0a77aecec196accc52973")
               16))

(defn der-integer
  "The DER INTEGER i, of at most 127 octets."
  ^bytes [^BigInteger i]
  (let [b (.toByteArray i)]
    (cat-bytes (byte-array [(byte 2) (byte (alength b))]) b)))

(defn ecdsa-der
  "The Ecdsa-Sig-Value of r and s in exact DER."
  ^bytes [r s]
  (let [body (cat-bytes (der-integer r) (der-integer s))]
    (cat-bytes (byte-array [(byte 0x30) (byte (alength body))]) body)))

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

(defn verifiers
  "The implementations this runtime can check the ECDSA half with: the
   JDK everywhere, and libcrypto where the process selected it."
  []
  (cond-> [:jdk]
    (= :libcrypto (:verifier (composite/classical-verifier {:backend :bouncycastle}))) (conj :libcrypto)))

(defn p384-verify
  "What every implementation of `verifiers` answers for the ECDSA half sig
   over m' by the point q, or the map of answers by implementation when
   they disagree."
  [q m' sig]
  (let [answers (into {} (map (fn [v] [v (#'composite/p384-verify q m' sig v)])) (verifiers))]
    (if (apply = (vals answers))
      (:jdk answers)
      answers)))

(defn out-of-range-signatures
  "[what sig] for signatures in exact DER whose r or s lies outside
   [1, n-1], built from the r and s of a valid signature."
  [r s]
  (let [wide (.shiftLeft BigInteger/ONE 384)
        zero BigInteger/ZERO]
    [["r = 0" (ecdsa-der zero s)]
     ["s = 0" (ecdsa-der r zero)]
     ["r = s = 0" (ecdsa-der zero zero)]
     ["r = n" (ecdsa-der n s)]
     ["s = n" (ecdsa-der r n)]
     ["r = s = n" (ecdsa-der n n)]
     ["r = n + 1" (ecdsa-der (.add ^BigInteger n BigInteger/ONE) s)]
     ["r = 2^384, 49 octets" (ecdsa-der wide s)]
     ["s = 2^384, 49 octets" (ecdsa-der r wide)]
     ["r + 2^384, 49 octets" (ecdsa-der (.add ^BigInteger r wide) s)]]))

(def bad-points
  "[what point] for uncompressed encodings that are no P-384 public key."
  (let [zeros (str/join (repeat 96 "0"))
        p (str "fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffe"
               "ffffffff0000000000000000ffffffff")]
    [["(0,0)" (unhex (str "04" zeros zeros))]
     ["x = p" (unhex (str "04" p zeros))]
     ["x and y all ones, above p" (unhex (str "04" (str/join (repeat 192 "f"))))]
     ["(1,1), off the curve" (unhex (str "04" (subs zeros 1) "1" (subs zeros 1) "1"))]]))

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
