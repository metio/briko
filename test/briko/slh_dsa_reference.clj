;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.slh-dsa-reference
  "SLH-DSA-SHA2-256s signing and verification on BouncyCastle, the
   reference briko.slh-dsa-test checks briko.slh-dsa against on the JVM.
   babashka cannot load this namespace."
  (:import (java.security SecureRandom)
           (org.bouncycastle.crypto AsymmetricCipherKeyPair)
           (org.bouncycastle.crypto.generators SLHDSAKeyPairGenerator)
           (org.bouncycastle.crypto.params ParametersWithContext ParametersWithRandom
                                           SLHDSAKeyGenerationParameters SLHDSAParameters
                                           SLHDSAPrivateKeyParameters SLHDSAPublicKeyParameters)
           (org.bouncycastle.crypto.signers SLHDSASigner)))

(set! *warn-on-reflection* true)

(defn key-pair
  "A fresh SLH-DSA-SHA2-256s key pair as {:private :public-key}, the
   public key in its 64-byte encoding."
  [^SecureRandom random]
  (let [g (doto (SLHDSAKeyPairGenerator.)
            (.init (SLHDSAKeyGenerationParameters. random SLHDSAParameters/sha2_256s)))
        ^AsymmetricCipherKeyPair kp (.generateKeyPair g)]
    {:private (.getPrivate kp)
     :public-key (.getEncoded ^SLHDSAPublicKeyParameters (.getPublic kp))}))

(defn sign
  "The hedged signature of the private key over message under ctx."
  ^bytes [^SLHDSAPrivateKeyParameters private ^bytes ctx ^bytes message ^SecureRandom random]
  (let [s (SLHDSASigner.)]
    (.init s true (ParametersWithContext. (ParametersWithRandom. private random) ctx))
    (.generateSignature s message)))

(defn verify
  "Whether signature is BouncyCastle's verdict for public-key, ctx and
   message."
  [^bytes public-key ^bytes ctx ^bytes message ^bytes signature]
  (let [s (SLHDSASigner.)]
    (.init s false (ParametersWithContext.
                    (SLHDSAPublicKeyParameters. SLHDSAParameters/sha2_256s public-key) ctx))
    (.verifySignature s message signature)))
