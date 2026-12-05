;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite.bc
  "The ML-DSA-87 half of briko.composite on BouncyCastle's lightweight
   API, for the JVM and the native image, and the derivation of a P-384
   public key from its private scalar. The JDK's ML-DSA takes no FIPS 204
   context string, which RFC 10073 needs; MLDSASigner takes one through
   ParametersWithContext.

   Requires org.bouncycastle/bcprov-jdk18on on the classpath, which the
   caller declares. babashka cannot load this namespace."
  (:import (java.math BigInteger)
           (java.security SecureRandom)
           (org.bouncycastle.asn1.x9 X9ECParameters)
           (org.bouncycastle.crypto.ec CustomNamedCurves)
           (org.bouncycastle.crypto.params MLDSAParameters
                                           MLDSAPrivateKeyParameters
                                           MLDSAPublicKeyParameters
                                           ParametersWithContext
                                           ParametersWithRandom)
           (org.bouncycastle.crypto.signers MLDSASigner)
           (org.bouncycastle.math.ec ECPoint FixedPointCombMultiplier)))

(set! *warn-on-reflection* true)

(defn- private-key
  "The ML-DSA-87 private key expanded from the 32-byte seed."
  ^MLDSAPrivateKeyParameters [^bytes seed]
  (MLDSAPrivateKeyParameters. MLDSAParameters/ml_dsa_87 seed))

(defn sign
  "The hedged ML-DSA-87 signature of the key expanded from the 32-byte
   `seed` over `message` with the context string `ctx`, its randomness
   drawn from `random`."
  ^bytes [^bytes seed ^bytes ctx ^bytes message ^SecureRandom random]
  (let [k (private-key seed)
        s (MLDSASigner.)]
    (try
      (.init s true (ParametersWithContext. (ParametersWithRandom. k random) ctx))
      (.update s message 0 (alength message))
      (.generateSignature s)
      (finally (.destroy k)))))

(defn verify
  "Whether `signature` is an ML-DSA-87 signature by the raw 2592-byte
   `public-key` over `message` with the context string `ctx`."
  [^bytes public-key ^bytes ctx ^bytes message ^bytes signature]
  (try
    (let [s (MLDSASigner.)]
      (.init s false (ParametersWithContext.
                      (MLDSAPublicKeyParameters. MLDSAParameters/ml_dsa_87 public-key)
                      ctx))
      (.update s message 0 (alength message))
      (.verifySignature s signature))
    (catch IllegalArgumentException _ false)))

(defn public-key
  "The raw 2592-byte ML-DSA-87 public key of the key expanded from the
   32-byte `seed`."
  ^bytes [^bytes seed]
  (let [k (private-key seed)]
    (try
      (.getEncoded (.getPublicKeyParameters k))
      (finally (.destroy k)))))

(defn ec-public-key
  "The uncompressed point of the private scalar `scalar` (big-endian
   bytes, in [1, n-1]) on the named `curve`, such as \"secp384r1\"."
  ^bytes [^String curve ^bytes scalar]
  (let [^X9ECParameters params (or (CustomNamedCurves/getByName curve)
                                   (throw (ex-info (str "unknown curve " curve)
                                                   {:type :briko.composite/backend :curve curve})))
        d (BigInteger. 1 scalar)]
    (when-not (and (pos? (.signum d)) (neg? (.compareTo d (.getN params))))
      (throw (ex-info "the private scalar is out of range" {:type :briko.composite/backend})))
    (let [^ECPoint q (.normalize (.multiply (FixedPointCombMultiplier.) (.getG params) d))]
      (.getEncoded q false))))
