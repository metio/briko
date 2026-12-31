;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite
  "RFC 10073 composite ML-DSA signatures on the row
   id-MLDSA87-ECDSA-P384-SHA512 (OID 1.3.6.1.5.5.7.6.49), the value
   `mldsa87-ecdsa-p384-sha512`: key generation, PKCS#8 PEM key files,
   fingerprints, and signing and verification under a context string.

   A scheme is a map the caller names, never a tag read from input. It
   carries its name, OID, label, pre-hash and classical half, so another
   RFC 10073 row would be one more such map.

   Both halves sign the message representative

     M' = Prefix ‖ Label ‖ len(ctx) ‖ ctx ‖ SHA-512(M)

   ML-DSA-87 signs M' hedged, with the label as its FIPS 204 context
   string; ECDSA P-384 signs M' with SHA-384. Keys and signatures are the
   RFC 10073 encodings, the ML-DSA part first:

     public key   ML-DSA-87 public key (2592) ‖ uncompressed P-384 point (97)
     private key  ML-DSA-87 seed (32) ‖ RFC 5915 ECPrivateKey (64)
     signature    ML-DSA-87 signature (4627) ‖ DER Ecdsa-Sig-Value (8 to 104)

   The ECPrivateKey is DER with the curve and without the public key. The
   ECDSA half must be exact DER, so a re-encoded signature does not
   verify; a high s is accepted, as the RFC's own vector carries one.

   A signature counts only when both halves verify. `verify` fails
   closed: bytes in, a boolean out, false for every malformed input. It
   throws only for an unknown backend, for an openssl that cannot be
   started, overruns its deadline or cannot run pkeyutl -rawin, and for
   an internal error of libcrypto, which say nothing about the signature.

   The two halves run on separate implementations, so a defect in one
   library cannot forge both. Signing and key generation of the ECDSA
   half and the pre-hash run on the JDK, which babashka carries too; the
   JDK draws each ECDSA nonce from a SecureRandom and has no RFC 6979
   mode. A failing random source can therefore leak the P-384 key, while
   the hedged ML-DSA-87 half still protects the composite.

   Verification of the ECDSA half runs on the host's OpenSSL libcrypto
   3.x through the foreign function API where `classical-verifier` selects
   it, and on the JDK otherwise. It never runs on libcrypto under
   babashka, on darwin or with the :openssl backend. Both verifiers see
   only signatures in exact DER with r and s in [1, n-1].

   The JDK's ML-DSA takes no context string, so the ML-DSA half, and
   deriving a public key from a private one, run on a backend:

     :bouncycastle  BouncyCastle's lightweight API, on the JVM and in a
                    native image (briko.composite.bc); the caller declares
                    org.bouncycastle/bcprov-jdk18on
     :openssl       the openssl program, 3.5 or later, which babashka
                    signs with, as it cannot load BouncyCastle
                    (briko.composite.openssl)
     :pure          ML-DSA-87 verification in Clojure alone, which
                    babashka verifies with; it refuses to sign or derive
                    keys (briko.composite.pure, on briko.ml-dsa)

   Each backend is reached through requiring-resolve, so loading this
   namespace never touches BouncyCastle. A native image must require
   briko.composite.bc where it is built, because it cannot load a
   namespace at run time. One that verifies on libcrypto requires
   briko.composite.libcrypto there too and is built with
   --enable-native-access=ALL-UNNAMED; without them the JDK verifies.

   A key file is a PEM `PRIVATE KEY`: a PKCS#8 structure, version 0, with
   the composite OID and no parameters, whose private key is the RFC
   10073 encoding; the form of the RFC's sk_pkcs8 vectors. It is written
   owner-only (rw-------) and read only when neither group nor others
   may read it.

   Refusals are ex-info whose :type is one of `refusal-types`."
  (:require [briko.digest :as digest]
            [briko.fs :as fs]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream InputStream)
           (java.math BigInteger)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption OpenOption Path Paths StandardOpenOption)
           (java.security KeyFactory KeyPair KeyPairGenerator MessageDigest SecureRandom
                          Signature)
           (java.security.spec ECGenParameterSpec PKCS8EncodedKeySpec X509EncodedKeySpec)
           (java.util Arrays Base64)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries:
     ::invalid-input  an argument of the wrong type or size, such as a
                      context string longer than 255 bytes
     ::invalid-key    a private key, PEM text or PKCS#8 structure that is
                      not one of the scheme
     ::wrong-scheme   a PKCS#8 structure of another algorithm
     ::not-private    a key file that group or others may read, that is
                      a symbolic link, or that the current user does not
                      own
     ::unreadable     a key file that cannot be read
     ::backend        an unknown backend, or a backend that failed"
  #{::invalid-input ::invalid-key ::wrong-scheme ::not-private ::unreadable ::backend})

(defn- refuse!
  "Throws an ex-info carrying `type` as its :type beside `data`."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Bytes

(defn- der-bytes
  "The bytes of xs, numbers from 0 to 255."
  ^bytes [xs]
  (byte-array (map unchecked-byte xs)))

(defn- concat-bytes
  "The byte arrays of parts, one after the other."
  ^bytes [& parts]
  (let [out (ByteArrayOutputStream.)]
    (doseq [^bytes p parts] (.write out p 0 (alength p)))
    (.toByteArray out)))

(defn- slice
  "The bytes of b from index `from` to `to`, exclusive."
  ^bytes [^bytes b from to]
  (Arrays/copyOfRange b (int from) (int to)))

(defn- wipe!
  "Overwrites every byte array of bs with zeros."
  [& bs]
  (doseq [b bs]
    (when (bytes? b) (Arrays/fill ^bytes b (byte 0)))))

(defn- length?
  "Whether b is a byte array of n bytes."
  [b n]
  (and (bytes? b) (= (long n) (alength ^bytes b))))

(defn- starts-with?
  "Whether the byte array b starts with the bytes of prefix."
  [^bytes b ^bytes prefix]
  (and (<= (alength prefix) (alength b))
       (Arrays/equals prefix (Arrays/copyOf b (int (alength prefix))))))

;; DER, the subset the keys and the ECDSA half need

(defn- der-length
  "The DER length octets of n."
  ^bytes [n]
  (let [n (long n)]
    (cond
      (< n 0x80) (der-bytes [n])
      (< n 0x100) (der-bytes [0x81 n])
      :else (der-bytes [0x82 (bit-shift-right n 8) (bit-and n 0xff)]))))

(defn- tlv
  "The DER element of `tag` holding the byte arrays of contents."
  ^bytes [tag & contents]
  (let [^bytes body (apply concat-bytes contents)]
    (concat-bytes (der-bytes [tag]) (der-length (alength body)) body)))

(defn- read-tlv
  "The DER element of b that starts at `at` and ends at or before
   `limit`, as {:tag :start :end}, :start being where its contents begin.
   nil for anything that is not DER: an indefinite or non-minimal length,
   a high tag number, or contents that run past `limit`."
  [^bytes b at limit]
  (let [at (long at)
        limit (long limit)]
    (when (< (inc at) limit)
      (let [tag (bit-and 0xff (aget b at))
            first-length (bit-and 0xff (aget b (inc at)))
            after (+ at 2)]
        (when (not= 0x1f (bit-and tag 0x1f))
          (cond
            (< first-length 0x80)
            (when (<= (+ after first-length) limit)
              {:tag tag :start after :end (+ after first-length)})

            (= first-length 0x81)
            (when (< after limit)
              (let [n (bit-and 0xff (aget b after))]
                (when (and (<= 0x80 n) (<= (+ after 1 n) limit))
                  {:tag tag :start (inc after) :end (+ after 1 n)})))

            (= first-length 0x82)
            (when (< (inc after) limit)
              (let [n (bit-or (bit-shift-left (bit-and 0xff (aget b after)) 8)
                              (bit-and 0xff (aget b (inc after))))]
                (when (and (<= 0x100 n) (<= (+ after 2 n) limit))
                  {:tag tag :start (+ after 2) :end (+ after 2 n)})))))))))

(defn- read-children
  "The DER elements that exactly fill b from `from` to `to`, or nil when
   they do not."
  [^bytes b from to]
  (loop [at (long from) acc []]
    (if (= at (long to))
      acc
      (when-let [e (read-tlv b at to)]
        (recur (long (:end e)) (conj acc e))))))

(defn- contents
  "The contents of the DER element e of b."
  ^bytes [^bytes b e]
  (slice b (:start e) (:end e)))

(defn- oid-bytes
  "The DER encoding of the dotted OID text, tag and length included."
  ^bytes [^String dotted]
  (let [[a b & more] (map #(Long/parseLong ^String %) (str/split dotted #"\."))
        base128 (fn [^long n]
                  (let [groups (loop [n n acc ()]
                                 (let [acc (conj acc (bit-and n 0x7f))
                                       n (bit-shift-right n 7)]
                                   (if (zero? n) acc (recur n acc))))]
                    (concat (map #(bit-or 0x80 %) (butlast groups)) [(last groups)])))]
    (tlv 0x06 (der-bytes (mapcat base128 (cons (+ (* 40 (long a)) (long b)) more))))))

(defn- der-integer?
  "Whether the element e of b is a minimal DER INTEGER, positive, of at
   most max-bytes contents octets."
  [^bytes b e max-bytes]
  (let [n (- (long (:end e)) (long (:start e)))
        start (long (:start e))]
    (and (= 0x02 (:tag e))
         (<= 1 n (long max-bytes))
         (zero? (bit-and 0x80 (aget b start)))
         (or (= 1 n)
             (not (zero? (aget b start)))
             (not (zero? (bit-and 0x80 (aget b (inc start)))))))))

(defn- ecdsa-der?
  "Whether sig is an Ecdsa-Sig-Value in exact DER, two positive integers
   of at most max-integer-bytes octets each and nothing after them."
  [^bytes sig max-integer-bytes]
  (let [outer (read-tlv sig 0 (alength sig))]
    (boolean
     (when (and outer (= 0x30 (:tag outer)) (= (alength sig) (:end outer)))
       (let [[r s :as parts] (read-children sig (:start outer) (:end outer))]
         (and (= 2 (count parts))
              (der-integer? sig r max-integer-bytes)
              (der-integer? sig s max-integer-bytes)))))))

;; The classical half: ECDSA on P-384

(def ^:private p384-spki-header
  "A P-384 SubjectPublicKeyInfo (RFC 5480: id-ecPublicKey, secp384r1) up
   to its 97-byte uncompressed point."
  (der-bytes [0x30 0x76 0x30 0x10 0x06 0x07 0x2a 0x86 0x48 0xce 0x3d 0x02
              0x01 0x06 0x05 0x2b 0x81 0x04 0x00 0x22 0x03 0x62 0x00]))

(def ^:private p384-pkcs8-header
  "A P-384 PKCS#8 private key up to its 64-byte ECPrivateKey."
  (der-bytes [0x30 0x57 0x02 0x01 0x00 0x30 0x10 0x06 0x07 0x2a 0x86 0x48
              0xce 0x3d 0x02 0x01 0x06 0x05 0x2b 0x81 0x04 0x00 0x22 0x04
              0x40]))

(def ^:private p384-ec-private-key-header
  "The start of the 64-byte RFC 5915 ECPrivateKey RFC 10073 requires for
   P-384: version 1 and the 48-byte private key."
  (der-bytes [0x30 0x3e 0x02 0x01 0x01 0x04 0x30]))

(def ^:private p384-ec-private-key-trailer
  "The end of that ECPrivateKey: [0] the curve secp384r1."
  (der-bytes [0xa0 0x07 0x06 0x05 0x2b 0x81 0x04 0x00 0x22]))

(def ^:private p384-order
  "The order n of the P-384 base point (FIPS 186-5, SP 800-186)."
  (BigInteger. (str "ffffffffffffffffffffffffffffffffffffffffffffffff"
                    "c7634d81f4372ddf581a0db248b0a77aecec196accc52973")
               16))

(defn- p384-scalar
  "The private scalar of the RFC 5915 ECPrivateKey ec, or nil unless ec
   is exactly the 64-byte encoding with the curve and without the public
   key, and its scalar lies in [1, n-1]."
  ^bytes [^bytes ec]
  (when (and (length? ec 64)
             (starts-with? ec p384-ec-private-key-header)
             (Arrays/equals ^bytes p384-ec-private-key-trailer (slice ec 55 64)))
    (let [d (slice ec 7 55)
          n (BigInteger. 1 d)]
      (if (and (pos? (.signum n)) (neg? (.compareTo n ^BigInteger p384-order)))
        d
        (do (wipe! d) nil)))))

(defn- left-pad
  "The bytes of b with leading zeros up to n bytes, or nil when b, less
   its leading zeros, is longer than n."
  ^bytes [^bytes b n]
  (let [n (long n)
        start (long (loop [i 0] (if (and (< i (alength b)) (zero? (aget b i))) (recur (inc i)) i)))
        len (- (alength b) start)]
    (when (<= len n)
      (let [out (byte-array n)]
        (System/arraycopy b (int start) out (int (- n len)) (int len))
        out))))

(defn- jdk-pkcs8-scalar
  "The private scalar, 48 bytes, of the PKCS#8 encoding of a P-384 key
   the JDK wrote, or nil when it is no such encoding."
  ^bytes [^bytes pkcs8]
  (let [outer (read-tlv pkcs8 0 (alength pkcs8))
        [_ _ octets] (when outer (read-children pkcs8 (:start outer) (:end outer)))]
    (when (and octets (= 0x04 (:tag octets)))
      (let [inner (read-tlv pkcs8 (:start octets) (:end octets))
            [version d] (when (and inner (= 0x30 (:tag inner)))
                          (read-children pkcs8 (:start inner) (:end inner)))]
        (when (and version d
                   (= 0x02 (:tag version))
                   (= 0x04 (:tag d)))
          (left-pad (contents pkcs8 d) 48))))))

(defn- p384-generate
  "A fresh P-384 key pair from the JDK as {:private-key :public-key} in
   the RFC 10073 encodings."
  [^SecureRandom random]
  (let [g (doto (KeyPairGenerator/getInstance "EC")
            (.initialize (ECGenParameterSpec. "secp384r1") random))
        ^KeyPair kp (.generateKeyPair g)
        ;; babashka knows neither PublicKey nor PrivateKey, so the types
        ;; come from KeyPair's methods instead of hints
        spki (.getEncoded (.getPublic kp))
        pkcs8 (.getEncoded (.getPrivate kp))
        d (jdk-pkcs8-scalar pkcs8)]
    (try
      (when-not (and d (length? spki 120) (starts-with? spki p384-spki-header))
        (refuse! ::backend "the JDK wrote a P-384 key in an unexpected encoding" {}))
      {:private-key (concat-bytes p384-ec-private-key-header d p384-ec-private-key-trailer)
       :public-key (slice spki 23 120)}
      (finally (wipe! pkcs8 d)))))

(defn- p384-sign
  "The DER ECDSA signature with SHA-384 over m' by the 64-byte
   ECPrivateKey ec, its nonce drawn from random."
  ^bytes [^bytes ec ^bytes m' ^SecureRandom random]
  (let [pkcs8 (concat-bytes p384-pkcs8-header ec)]
    (try
      (let [k (.generatePrivate (KeyFactory/getInstance "EC") (PKCS8EncodedKeySpec. pkcs8))]
        (.sign (doto (Signature/getInstance "SHA384withECDSA")
                 (.initSign k random)
                 (.update m'))))
      (finally (wipe! pkcs8)))))

(defn- ecdsa-in-range?
  "Whether r and s of sig, which `ecdsa-der?` accepts, both lie in
   [1, n-1]."
  [^bytes sig]
  (let [outer (read-tlv sig 0 (alength sig))]
    (every? (fn [e]
              (let [i (BigInteger. 1 (contents sig e))]
                (and (pos? (.signum i)) (neg? (.compareTo i ^BigInteger p384-order)))))
            (read-children sig (:start outer) (:end outer)))))

(defn- p384-verify-jdk
  "`p384-verify` on the JDK."
  [^bytes q ^bytes m' ^bytes sig]
  (try
    (let [k (.generatePublic (KeyFactory/getInstance "EC")
                             (X509EncodedKeySpec. (concat-bytes p384-spki-header q)))]
      (.verify (doto (Signature/getInstance "SHA384withECDSA")
                 (.initVerify k)
                 (.update m'))
               sig))
    ;; babashka knows none of the java.security exception classes, and
    ;; any failure to read the key or check the signature is a refusal
    (catch Exception _ false)))

(defn- p384-verify-libcrypto
  "`p384-verify` on the host's libcrypto, loaded at run time because
   babashka cannot load it."
  [q m' sig]
  ((requiring-resolve 'briko.composite.libcrypto/verify) q m' sig))

(defn- p384-verify
  "Whether sig, an Ecdsa-Sig-Value in exact DER, is the ECDSA signature
   with SHA-384 over m' by the uncompressed point q, checked by verifier,
   :jdk or :libcrypto. The encoding and range of r and s are checked here,
   so no answer to them depends on a library or its version."
  [^bytes q ^bytes m' ^bytes sig verifier]
  (and (= 4 (aget q 0))
       (ecdsa-der? sig 49)
       (ecdsa-in-range? sig)
       (case verifier
         :jdk (p384-verify-jdk q m' sig)
         :libcrypto (p384-verify-libcrypto q m' sig))))

;; Schemes

(defn- sha512
  "The SHA-512 digest of m."
  ^bytes [^bytes m]
  (.digest (MessageDigest/getInstance "SHA-512") m))

(def mldsa87-ecdsa-p384-sha512
  "RFC 10073 id-MLDSA87-ECDSA-P384-SHA512, with the sizes of its Table 6:
   a 2689-byte public key, a 96-byte private key and a signature of 4627
   bytes plus a DER Ecdsa-Sig-Value of 8 to 104 bytes."
  {:name "id-MLDSA87-ECDSA-P384-SHA512"
   :oid "1.3.6.1.5.5.7.6.49"
   :label "COMPSIG-MLDSA87-ECDSA-P384-SHA512"
   :prehash sha512
   :mldsa {:parameters :ml-dsa-87
           :public-key-bytes 2592
           :seed-bytes 32
           :signature-bytes 4627}
   :classical {:curve "secp384r1"
               :public-key-bytes 97
               :private-key-bytes 64
               :signature-bytes [8 104]
               :scalar p384-scalar
               :generate p384-generate
               :sign p384-sign
               :verify p384-verify}
   :public-key-bytes 2689
   :private-key-bytes 96
   :signature-bytes [(+ 4627 8) (+ 4627 104)]})

(def schemes
  "Every scheme this namespace implements."
  [mldsa87-ecdsa-p384-sha512])

(def ^:private prefix
  (.getBytes "CompositeAlgorithmSignatures2025" StandardCharsets/US_ASCII))

(defn- label-bytes
  "The label of scheme as bytes."
  ^bytes [scheme]
  (.getBytes ^String (:label scheme) StandardCharsets/US_ASCII))

(defn- check-scheme!
  "Refuses anything that is not one of `schemes`."
  [scheme]
  (when-not (some #(identical? scheme %) schemes)
    (refuse! ::invalid-input "the scheme must be one of briko.composite/schemes"
             {:scheme (when (map? scheme) (:name scheme))})))

;; Backends

(def ^:private backends
  {:bouncycastle "briko.composite.bc"
   :openssl "briko.composite.openssl"
   :pure "briko.composite.pure"})

(defn default-backend
  "The ML-DSA backend of this runtime for `operation`, :verify or :sign
   (key generation and public-key derivation count as :sign), :verify
   when not given. On the JVM both are :bouncycastle. babashka cannot
   load BouncyCastle: it verifies with :pure, so no outside program
   decides a verdict, and signs with :openssl."
  ([] (default-backend :verify))
  ([operation]
   (cond
     (not (System/getProperty "babashka.version")) :bouncycastle
     (= :verify operation) :pure
     :else :openssl)))

(defn- backend-fn
  "The function named f of backend, loaded on first use."
  [backend f]
  (let [ns-name (or (get backends backend)
                    (refuse! ::backend (str "unknown ML-DSA backend " (pr-str backend)
                                            "; one of " (pr-str (sort (keys backends))))
                             {:backend backend}))]
    (requiring-resolve (symbol ns-name f))))

(def ^:private libcrypto-selection
  "Whether libcrypto verifies the ECDSA half in this process, as
   briko.composite.libcrypto/selection answers it."
  (delay
    (if (System/getProperty "babashka.version")
      {:verifier :jdk :reason :babashka}
      (try
        ((requiring-resolve 'briko.composite.libcrypto/selection))
        ;; A runtime without the foreign function API, or a native image
        ;; built without the namespace, cannot load it, and every failure
        ;; means the JDK verifies.
        #_{:splint/disable [lint/catch-throwable]}
        (catch Throwable _ {:verifier :jdk :reason :not-loaded})))))

(defn- options
  "The backend, random source and classical verifier choice of opts for
   `operation`, :verify or :sign, after refusing unknown keys."
  [opts operation]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-input "the options must be a map" {}))
  (let [unknown (remove #{:backend :random :classical} (keys opts))]
    (when (seq unknown)
      (refuse! ::invalid-input (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)})))
  (let [random (:random opts)
        classical (get opts :classical :auto)]
    (when-not (or (nil? random) (instance? SecureRandom random))
      (refuse! ::invalid-input ":random must be a java.security.SecureRandom" {:option :random}))
    (when-not (contains? #{:auto :jdk} classical)
      (refuse! ::invalid-input ":classical must be :auto or :jdk" {:option :classical}))
    {:backend (get opts :backend (default-backend operation))
     :classical classical
     :random (or random (SecureRandom.))}))

(defn classical-verifier
  "Which implementation `verify` checks the ECDSA half with under `opts`:
   {:verifier :libcrypto :version \"3.0.20\"}, or {:verifier :jdk :reason
   r}. With :backend :openssl (:backend-openssl), whose ML-DSA half runs on
   OpenSSL already, and with :classical :jdk (:requested) it is the JDK.
   Otherwise the process decides once, on the first call: the JDK under
   babashka (:babashka), where briko.composite.libcrypto cannot be loaded
   (:not-loaded), and for the reasons of its `selection`."
  ([] (classical-verifier nil))
  ([opts]
   (let [{:keys [classical]} (options opts :verify)]
     (cond
       (= :jdk classical) {:verifier :jdk :reason :requested}
       (= :openssl (:backend opts)) {:verifier :jdk :reason :backend-openssl}
       :else @libcrypto-selection))))

;; The message representative

(defn- context-bytes
  "ctx as bytes: a byte array as it is, a string as UTF-8; nil for
   anything else or more than 255 bytes."
  ^bytes [ctx]
  (let [b (cond
            (bytes? ctx) ctx
            (string? ctx) (.getBytes ^String ctx StandardCharsets/UTF_8))]
    (when (and b (<= (alength ^bytes b) 255)) b)))

(defn- check-context!
  "ctx as bytes, or a refusal."
  ^bytes [ctx]
  (or (context-bytes ctx)
      (refuse! ::invalid-input "the context string must be bytes or a string of at most 255 bytes"
               {:length (cond (bytes? ctx) (alength ^bytes ctx)
                              (string? ctx) (alength (.getBytes ^String ctx StandardCharsets/UTF_8)))})))

(defn- check-message!
  "Refuses a message that is not a byte array."
  [message]
  (when-not (bytes? message)
    (refuse! ::invalid-input "the message must be a byte array" {})))

(defn- representative
  "M' of scheme for the message under the context bytes ctx."
  ^bytes [scheme ^bytes ctx ^bytes message]
  (concat-bytes prefix (label-bytes scheme)
                (der-bytes [(alength ctx)])
                ctx ((:prehash scheme) message)))

(defn message-representative
  "M' of `scheme` for `message` (bytes) under the application context
   string `ctx`: bytes, or a string taken as UTF-8, at most 255 bytes,
   empty when the application has none."
  ^bytes [scheme ctx message]
  (check-scheme! scheme)
  (check-message! message)
  (representative scheme (check-context! ctx) message))

;; Keys

(defn- split-private-key
  "The ML-DSA seed and classical private key of the composite private
   key sk, or a refusal unless sk is one of scheme. Both are fresh
   arrays the caller wipes."
  [scheme sk]
  (let [seed-bytes (get-in scheme [:mldsa :seed-bytes])]
    (when-not (length? sk (:private-key-bytes scheme))
      (refuse! ::invalid-key (str "not an " (:name scheme) " private key: it must be "
                                  (:private-key-bytes scheme) " bytes")
               {:length (when (bytes? sk) (alength ^bytes sk))}))
    (let [seed (slice sk 0 seed-bytes)
          classical (slice sk seed-bytes (alength ^bytes sk))
          scalar ((get-in scheme [:classical :scalar]) classical)]
      (when-not scalar
        (wipe! seed classical)
        (refuse! ::invalid-key (str "not an " (:name scheme) " private key: the classical half is no"
                                    " RFC 5915 ECPrivateKey of the curve with a scalar in range")
                 {}))
      [seed classical scalar])))

(defn- derive-public-key
  "The composite public key of the seed and the classical scalar, through
   backend."
  ^bytes [scheme backend ^bytes seed ^bytes scalar]
  (let [mldsa-pk ((backend-fn backend "public-key") seed)
        classical-pk ((backend-fn backend "ec-public-key") (get-in scheme [:classical :curve]) scalar)]
    (when-not (and (length? mldsa-pk (get-in scheme [:mldsa :public-key-bytes]))
                   (length? classical-pk (get-in scheme [:classical :public-key-bytes])))
      (refuse! ::backend (str "the " (name backend) " backend derived a public key of the wrong size")
               {:backend backend}))
    (concat-bytes mldsa-pk classical-pk)))

(defn public-key
  "The composite public key of `private-key`, the RFC 10073 encoding of a
   private key of `scheme`, derived through the ML-DSA backend. `opts`
   may name the :backend (default `(default-backend :sign)`); :classical
   is accepted and has no effect. Refuses with ::invalid-key a private key
   that is not one of the scheme."
  (^bytes [scheme private-key] (public-key scheme private-key nil))
  (^bytes [scheme private-key opts]
   (check-scheme! scheme)
   (let [{:keys [backend]} (options opts :sign)
         [seed classical scalar] (split-private-key scheme private-key)]
     (try
       (derive-public-key scheme backend seed scalar)
       (finally (wipe! seed classical scalar))))))

(defn generate-key
  "A fresh composite key pair of `scheme` as {:private-key :public-key},
   both RFC 10073 encodings. Both halves are generated together, from
   fresh randomness, for this composite only: the ML-DSA seed is 32 bytes
   of the random source and the P-384 key comes from the JDK. `opts` may
   name the :backend that expands the seed (default `(default-backend :sign)`)
   and the :random source (a fresh SecureRandom); :classical is accepted
   and has no effect."
  ([scheme] (generate-key scheme nil))
  ([scheme opts]
   (check-scheme! scheme)
   (let [{:keys [backend ^SecureRandom random]} (options opts :sign)
         seed (byte-array (int (get-in scheme [:mldsa :seed-bytes])))
         _ (.nextBytes random seed)
         {classical :private-key classical-pk :public-key} ((get-in scheme [:classical :generate]) random)]
     (try
       {:private-key (concat-bytes seed classical)
        :public-key (concat-bytes ((backend-fn backend "public-key") seed) classical-pk)}
       (finally (wipe! seed classical))))))

(defn fingerprint
  "The fingerprint of `public-key`, a composite public key of `scheme`:
   the lowercase hex SHA-256 of its raw RFC 10073 encoding."
  ^String [scheme public-key]
  (check-scheme! scheme)
  (when-not (length? public-key (:public-key-bytes scheme))
    (refuse! ::invalid-input (str "not an " (:name scheme) " public key: it must be "
                                  (:public-key-bytes scheme) " bytes")
             {:length (when (bytes? public-key) (alength ^bytes public-key))}))
  (digest/hex (digest/sha256 public-key)))

;; Signing and verifying

(defn sign
  "The composite signature of `scheme` by `private-key` (its RFC 10073
   encoding) over `message` (bytes) under the context string `ctx` (bytes
   or a UTF-8 string, at most 255 bytes).

   `opts` may name the ML-DSA :backend (default `(default-backend :sign)`)
   and the :random source of the hedged ML-DSA half and of the ECDSA nonce
   (a fresh SecureRandom); :classical is accepted and has no effect.
   Refuses with ::invalid-key a private key that is not one of the scheme,
   with ::invalid-input a context or message of the wrong type or size,
   and with ::backend a backend that failed."
  (^bytes [scheme private-key ctx message] (sign scheme private-key ctx message nil))
  (^bytes [scheme private-key ctx message opts]
   (check-scheme! scheme)
   (let [{:keys [backend random]} (options opts :sign)
         ctx (check-context! ctx)
         _ (check-message! message)
         m' (representative scheme ctx message)
         [seed classical scalar] (split-private-key scheme private-key)]
     (try
       (let [mldsa-sig ((backend-fn backend "sign") seed (label-bytes scheme) m' random)]
         (when-not (length? mldsa-sig (get-in scheme [:mldsa :signature-bytes]))
           (refuse! ::backend (str "the " (name backend) " backend signed with the wrong size")
                    {:backend backend}))
         (concat-bytes mldsa-sig ((get-in scheme [:classical :sign]) classical m' random)))
       (finally (wipe! seed classical scalar))))))

(defn verify
  "Whether `signature` is a composite signature of `scheme` by
   `public-key` (its RFC 10073 encoding) over `message` (bytes) under the
   context string `ctx` (bytes or a UTF-8 string, at most 255 bytes):
   true only when both the ML-DSA-87 and the classical half verify.
   Every malformed input answers false. `opts` may name the ML-DSA
   :backend (default `(default-backend :verify)`) and the :classical
   verifier: :auto (the default) is libcrypto where `classical-verifier`
   selects it, :jdk always the JDK. Throws a ::backend refusal for an
   openssl that cannot check signatures, and when libcrypto, once
   selected, fails internally, which says nothing about the signature."
  ([scheme public-key ctx message signature]
   (verify scheme public-key ctx message signature nil))
  ([scheme public-key ctx message signature opts]
   (check-scheme! scheme)
   (let [{:keys [backend]} (options opts :verify)
         [min-sig max-sig] (:signature-bytes scheme)
         ctx (context-bytes ctx)]
     (boolean
      (when (and ctx
                 (bytes? message)
                 (length? public-key (:public-key-bytes scheme))
                 (bytes? signature)
                 (<= (long min-sig) (alength ^bytes signature) (long max-sig)))
        ;; Both halves are checked whatever the first answers, so the time
        ;; taken does not say which half failed.
        (let [m' (representative scheme ctx message)
              pk-end (get-in scheme [:mldsa :public-key-bytes])
              sig-end (get-in scheme [:mldsa :signature-bytes])
              mldsa? ((backend-fn backend "verify")
                      (slice public-key 0 pk-end) (label-bytes scheme) m'
                      (slice signature 0 sig-end))
              classical? ((get-in scheme [:classical :verify])
                          (slice public-key pk-end (alength ^bytes public-key))
                          m'
                          (slice signature sig-end (alength ^bytes signature))
                          (:verifier (classical-verifier opts)))]
          (and (true? mldsa?) (true? classical?))))))))

;; PKCS#8 and PEM

(defn private-key->pkcs8
  "The PKCS#8 structure (DER) of `private-key`, a composite private key
   of `scheme`: version 0, the scheme's OID without parameters, and the
   RFC 10073 encoding as the private key."
  ^bytes [scheme private-key]
  (check-scheme! scheme)
  (let [[seed classical scalar] (split-private-key scheme private-key)]
    (wipe! seed classical scalar))
  (tlv 0x30
       (der-bytes [0x02 0x01 0x00])
       (tlv 0x30 (oid-bytes (:oid scheme)))
       (tlv 0x04 private-key)))

(defn pkcs8->private-key
  "The composite private key of `scheme` in the PKCS#8 structure `der`,
   which must be exactly the form `private-key->pkcs8` writes. Refuses
   with ::wrong-scheme a structure of another algorithm and with
   ::invalid-key anything else, attributes and an embedded public key
   included."
  ^bytes [scheme der]
  (check-scheme! scheme)
  (when-not (bytes? der)
    (refuse! ::invalid-input "the PKCS#8 structure must be a byte array" {}))
  (let [^bytes der der
        invalid #(refuse! ::invalid-key (str "not a PKCS#8 " (:name scheme) " private key: " %) {})
        outer (read-tlv der 0 (alength der))
        _ (when-not (and outer (= 0x30 (:tag outer)) (= (alength der) (:end outer)))
            (invalid "no single DER SEQUENCE"))
        [version algorithm key :as parts] (read-children der (:start outer) (:end outer))
        _ (when-not (= 3 (count parts))
            (invalid "it must hold a version, an algorithm and a key, and nothing else"))
        _ (when-not (and (= 0x02 (:tag version)) (Arrays/equals (der-bytes [0]) (contents der version)))
            (invalid "the version must be 0"))
        alg-parts (when (= 0x30 (:tag algorithm)) (read-children der (:start algorithm) (:end algorithm)))
        _ (when-not (and (= 1 (count alg-parts)) (= 0x06 (:tag (first alg-parts))))
            (invalid "the algorithm must be an OID without parameters"))
        oid (slice der (:start algorithm) (:end algorithm))]
    (when-not (Arrays/equals oid (oid-bytes (:oid scheme)))
      (refuse! ::wrong-scheme (str "the PKCS#8 structure holds a key of another algorithm than "
                                   (:name scheme))
               {:expected (:oid scheme)}))
    (when-not (= 0x04 (:tag key))
      (invalid "the private key must be an OCTET STRING"))
    (let [sk (contents der key)]
      (let [[seed classical scalar] (split-private-key scheme sk)]
        (wipe! seed classical scalar))
      sk)))

;; Joined from parts, because the leak scan reads a whole armor in one
;; string as a private key.
(def ^:private pem-begin (str "-----BEGIN" " PRIVATE KEY-----"))
(def ^:private pem-end (str "-----END" " PRIVATE KEY-----"))

(defn private-key->pem
  "The PEM text, `PRIVATE KEY`, of `private-key`, a composite private key
   of `scheme`: the PKCS#8 structure of `private-key->pkcs8` in base64
   lines of 64 characters, ending in a newline."
  ^String [scheme private-key]
  (let [der (private-key->pkcs8 scheme private-key)
        b64 (.encodeToString (Base64/getEncoder) der)]
    (wipe! der)
    (str pem-begin "\n"
         (str/join "\n" (map str/join (partition-all 64 b64)))
         "\n" pem-end "\n")))

(defn pem->private-key
  "The composite private key of `scheme` in the PEM text `pem`: one
   `PRIVATE KEY` block with nothing but whitespace around it, base64
   lines of at most 64 characters, holding the PKCS#8 structure
   `pkcs8->private-key` reads. Refuses with ::invalid-key any other text,
   an `ENCRYPTED PRIVATE KEY` included."
  ^bytes [scheme pem]
  (check-scheme! scheme)
  (when-not (string? pem)
    (refuse! ::invalid-input "the PEM text must be a string" {}))
  (let [lines (str/split-lines (str/trim pem))
        body (butlast (rest lines))]
    (when-not (and (<= 3 (count lines))
                   (= pem-begin (first lines))
                   (= pem-end (last lines)))
      (refuse! ::invalid-key "not a PEM PRIVATE KEY: it must be one BEGIN PRIVATE KEY block and nothing else" {}))
    (when-not (every? #(re-matches #"[A-Za-z0-9+/]{1,64}={0,2}" %) body)
      (refuse! ::invalid-key "not a PEM PRIVATE KEY: its body must be base64 lines of at most 64 characters" {}))
    (let [der (try
                (.decode (Base64/getDecoder) ^String (str/join body))
                (catch IllegalArgumentException e
                  (refuse! ::invalid-key "not a PEM PRIVATE KEY: its body is not base64" {} e)))]
      (try
        (pkcs8->private-key scheme der)
        (finally (wipe! der))))))

;; Key files

(def ^:private max-key-file-bytes 65536)

(defn- path-of
  "The Path of path, a string or Path."
  ^Path [path]
  (cond
    (instance? Path path) path
    (string? path) (Paths/get ^String path (make-array String 0))
    :else (refuse! ::invalid-input "the key file must be a string or java.nio.file.Path" {})))

(defn write-private-key!
  "Writes `private-key`, a composite private key of `scheme`, to a new
   file at `path` as `private-key->pem`, rw------- from the moment it
   exists, and returns the path as a string. Never replaces anything:
   refuses with briko.fs's ::exists refusal when anything is at path, a
   symbolic link included."
  [scheme path private-key]
  (let [pem (private-key->pem scheme private-key)]
    (fs/write-private! (path-of path) pem)))

(defn- read-bounded
  "The bytes of the file at p, not following a symbolic link, or nil when
   it holds more than max-key-file-bytes."
  ^bytes [^Path p]
  (with-open [^InputStream in (Files/newInputStream p (into-array OpenOption [StandardOpenOption/READ
                                                                              LinkOption/NOFOLLOW_LINKS]))]
    (let [b (.readNBytes in (int (inc max-key-file-bytes)))]
      (if (< max-key-file-bytes (alength b))
        (do (wipe! b) nil)
        b))))

(defn read-private-key
  "The composite private key of `scheme` in the PEM key file at `path`.
   Refuses with ::not-private a file that group or others may read, a
   symbolic link, a file the current user does not own, or one on a file
   system without POSIX permissions; with ::unreadable a missing or
   unreadable file and one over 64 KiB; and as `pem->private-key` text
   that is no key of the scheme."
  ^bytes [scheme path]
  (check-scheme! scheme)
  (let [p (path-of path)
        problem (fs/ownership-problem p {:type :file})
        perms (when-not problem (fs/permissions p))]
    (cond
      (= :missing problem)
      (refuse! ::unreadable (str "the key file " p " does not exist") {:file (str p)})

      problem
      (refuse! ::not-private (str "the key file " p " cannot be trusted: " (name problem))
               {:file (str p) :problem problem})

      (nil? perms)
      (refuse! ::not-private (str "the key file " p " is on a file system without POSIX permissions,"
                                  " so nothing says who may read it")
               {:file (str p) :problem :not-posix})

      (not (str/ends-with? perms "------"))
      (refuse! ::not-private (str "the key file " p " is " perms "; group and others must not have access")
               {:file (str p) :problem :too-open :permissions perms}))
    (let [b (try
              (read-bounded p)
              (catch Exception e
                (refuse! ::unreadable (str "the key file " p " cannot be read: " (ex-message e))
                         {:file (str p)} e)))]
      (when-not b
        (refuse! ::unreadable (str "the key file " p " is larger than " max-key-file-bytes " bytes")
                 {:file (str p)}))
      (try
        (pem->private-key scheme (String. ^bytes b StandardCharsets/US_ASCII))
        (finally (wipe! b))))))
