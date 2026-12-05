;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite.openssl
  "The ML-DSA-87 half of briko.composite through the openssl program
   (3.5 or later), for babashka, which carries the JDK's ML-DSA without a
   way to pass a FIPS 204 context string and cannot load BouncyCastle;
   and the derivation of a P-384 public key from its private scalar.

   A private key reaches openssl on stdin only: the ML-DSA key as a
   seed-only PKCS#8 structure (RFC 9881), the EC key as a PKCS#8
   structure around its ECPrivateKey. Messages, public keys and
   signatures travel through files in a private temporary directory that
   is removed after each call."
  (:require [briko.fs :as fs]
            [briko.process :as proc]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream)
           (java.nio.file Files Paths)
           (java.security SecureRandom)
           (java.util Arrays)))

(set! *warn-on-reflection* true)

(defn- der-bytes
  "The bytes of xs, numbers from 0 to 255."
  ^bytes [xs]
  (byte-array (map unchecked-byte xs)))

(def ^:private spki-header
  "The DER prefix of an ML-DSA-87 SubjectPublicKeyInfo: the
   AlgorithmIdentifier id-ml-dsa-87 (2.16.840.1.101.3.4.3.19) and a
   2592-byte BIT STRING."
  (der-bytes [0x30 0x82 0x0a 0x32 0x30 0x0b 0x06 0x09 0x60 0x86 0x48
              0x01 0x65 0x03 0x04 0x03 0x13 0x03 0x82 0x0a 0x21 0x00]))

(def ^:private seed-pkcs8-header
  "The DER prefix of a seed-only ML-DSA-87 PKCS#8 private key (RFC 9881):
   version 0, id-ml-dsa-87, and the 32-byte seed as the [0] choice."
  (der-bytes [0x30 0x34 0x02 0x01 0x00 0x30 0x0b 0x06 0x09 0x60 0x86
              0x48 0x01 0x65 0x03 0x04 0x03 0x13 0x04 0x22 0x80 0x20]))

(def ^:private curves
  "Per named curve: the DER of its OID and the lengths of its scalar and
   of its uncompressed point."
  {"secp384r1" {:oid (der-bytes [0x06 0x05 0x2b 0x81 0x04 0x00 0x22])
                :scalar-bytes 48
                :point-bytes 97}})

(def ^:private timeout-ms 30000)

(defn- concat-bytes
  "The byte arrays of parts, one after the other."
  ^bytes [& parts]
  (let [out (ByteArrayOutputStream.)]
    (doseq [^bytes p parts] (.write out p 0 (alength p)))
    (.toByteArray out)))

(defn- tlv
  "The DER element of `tag` holding body, shorter than 128 bytes."
  ^bytes [tag ^bytes body]
  (concat-bytes (der-bytes [tag (alength body)]) body))

(defn- file
  "The path of the file called n in dir."
  [dir n]
  (str dir "/" n))

(defn- read-bytes
  "The bytes of the file at path."
  ^bytes [path]
  (Files/readAllBytes (Paths/get ^String path (make-array String 0))))

(defn- context-option
  "The pkeyopt that passes ctx as the context string."
  [^bytes ctx]
  (str "hexcontext-string:"
       (str/join (map #(format "%02x" (bit-and 0xff %)) ctx))))

(defn- refuse!
  "Throws a :briko.composite/backend refusal for the openssl run result."
  [what result]
  (throw (ex-info (str "openssl could not " what ": " (str/trim (str (:err result))))
                  (assoc (select-keys result [:exit :launched? :timed-out?])
                         :type :briko.composite/backend
                         :backend :openssl))))

(defn- public-key-of
  "The SubjectPublicKeyInfo openssl derives from the private key DER
   key-der, given on stdin."
  ^bytes [^bytes key-der]
  (fs/with-private-temp-dir
    {:prefix "briko-composite-"}
    (fn [dir]
      (let [r (proc/run ["openssl" "pkey" "-inform" "DER" "-pubout" "-outform" "DER"
                         "-out" (file dir "pk")]
                        {:in key-der :timeout-ms timeout-ms})]
        (when-not (zero? (long (:exit r))) (refuse! "derive a public key" r))
        (read-bytes (file dir "pk"))))))

(defn- strip-header
  "The last n bytes of spki after checking that it is header followed by
   n bytes, or a refusal."
  ^bytes [^bytes spki ^bytes header n]
  (let [n (long n)
        h (alength header)]
    (when-not (and (= (+ h n) (alength spki))
                   (Arrays/equals header (Arrays/copyOf spki (int h))))
      (throw (ex-info "openssl derived a public key of an unexpected form"
                      {:type :briko.composite/backend :backend :openssl})))
    (Arrays/copyOfRange spki (int h) (int (+ h n)))))

(defn sign
  "The hedged ML-DSA-87 signature of the key expanded from the 32-byte
   `seed` over `message` with the context string `ctx`. openssl draws the
   randomness itself, so `_random` is not used."
  ^bytes [^bytes seed ^bytes ctx ^bytes message ^SecureRandom _random]
  (fs/with-private-temp-dir
    {:prefix "briko-composite-"}
    (fn [dir]
      (let [key-der (concat-bytes seed-pkcs8-header seed)]
        (try
          (fs/write-private! (file dir "m") message)
          (let [r (proc/run ["openssl" "pkeyutl" "-sign" "-rawin"
                             "-inkey" "/dev/stdin" "-keyform" "DER"
                             "-in" (file dir "m") "-out" (file dir "sig")
                             "-pkeyopt" (context-option ctx)]
                            {:in key-der :timeout-ms timeout-ms})]
            (when-not (zero? (long (:exit r))) (refuse! "sign" r))
            (read-bytes (file dir "sig")))
          (finally (Arrays/fill key-der (byte 0))))))))

(defn verify
  "Whether `signature` is an ML-DSA-87 signature by the raw 2592-byte
   `public-key` over `message` with the context string `ctx`. openssl
   answers 1 both for a signature that does not verify and for input it
   cannot read, which is false here either way; a program that cannot be
   started or overruns its deadline is refused instead of answered."
  [^bytes public-key ^bytes ctx ^bytes message ^bytes signature]
  (fs/with-private-temp-dir
    {:prefix "briko-composite-"}
    (fn [dir]
      (fs/write-private! (file dir "pk") (concat-bytes spki-header public-key))
      (fs/write-private! (file dir "m") message)
      (fs/write-private! (file dir "sig") signature)
      (let [r (proc/run ["openssl" "pkeyutl" "-verify" "-rawin" "-pubin"
                         "-inkey" (file dir "pk") "-keyform" "DER"
                         "-in" (file dir "m") "-sigfile" (file dir "sig")
                         "-pkeyopt" (context-option ctx)]
                        {:timeout-ms timeout-ms})]
        (case (long (:exit r))
          0 true
          1 false
          (refuse! "verify" r))))))

(defn public-key
  "The raw 2592-byte ML-DSA-87 public key of the key expanded from the
   32-byte `seed`."
  ^bytes [^bytes seed]
  (let [key-der (concat-bytes seed-pkcs8-header seed)]
    (try
      (strip-header (public-key-of key-der) spki-header 2592)
      (finally (Arrays/fill key-der (byte 0))))))

(defn ec-public-key
  "The uncompressed point of the private scalar `scalar` (big-endian
   bytes) on the named `curve`, such as \"secp384r1\"."
  ^bytes [^String curve ^bytes scalar]
  (let [{:keys [^bytes oid scalar-bytes point-bytes]}
        (or (get curves curve)
            (throw (ex-info (str "unknown curve " curve)
                            {:type :briko.composite/backend :backend :openssl :curve curve})))
        _ (when-not (= (long scalar-bytes) (alength scalar))
            (throw (ex-info "the private scalar has the wrong length"
                            {:type :briko.composite/backend :backend :openssl})))
        ec-oid (der-bytes [0x06 0x07 0x2a 0x86 0x48 0xce 0x3d 0x02 0x01])
        algorithm (tlv 0x30 (concat-bytes ec-oid oid))
        ec-private-key (tlv 0x30 (concat-bytes (der-bytes [0x02 0x01 0x01])
                                               (tlv 0x04 scalar)))
        key-der (tlv 0x30 (concat-bytes (der-bytes [0x02 0x01 0x00])
                                        algorithm
                                        (tlv 0x04 ec-private-key)))
        spki-header (concat-bytes (der-bytes [0x30 (+ (alength algorithm) 3 point-bytes)])
                                  algorithm
                                  (der-bytes [0x03 (inc (long point-bytes)) 0x00]))]
    (try
      (strip-header (public-key-of key-der) spki-header point-bytes)
      (finally (Arrays/fill ec-private-key (byte 0))
               (Arrays/fill key-der (byte 0))))))
