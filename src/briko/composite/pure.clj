;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite.pure
  "The ML-DSA-87 half of briko.composite in Clojure alone
   (briko.ml-dsa), for babashka and the JVM: verification only, with no
   program or library outside the JDK deciding the verdict. Signing and
   deriving public keys need secret data, which this backend does not
   handle, so they refuse."
  (:require [briko.ml-dsa :as ml-dsa]))

(set! *warn-on-reflection* true)

(defn- verify-only!
  "Refuses an operation that needs a private key."
  [what]
  (throw (ex-info (str "the pure ML-DSA backend only verifies; " what
                       " needs the :bouncycastle or :openssl backend")
                  {:type :briko.composite/backend :backend :pure})))

(defn verify
  "Whether `signature` is an ML-DSA-87 signature by the raw 2592-byte
   `public-key` over `message` with the context string `ctx`."
  [^bytes public-key ^bytes ctx ^bytes message ^bytes signature]
  (ml-dsa/verify-87 public-key ctx message signature))

(defn sign
  "Refuses: this backend does not sign."
  [_seed _ctx _message _random]
  (verify-only! "signing"))

(defn public-key
  "Refuses: this backend does not expand private keys."
  [_seed]
  (verify-only! "deriving a public key"))

(defn ec-public-key
  "Refuses: this backend does not derive EC public keys."
  [_curve _scalar]
  (verify-only! "deriving a public key"))
