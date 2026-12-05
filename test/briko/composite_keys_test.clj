;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-keys-test
  "Composite key generation, public key derivation, fingerprints, PKCS#8
   and PEM encodings and key files of briko.composite."
  (:require [babashka.fs :as fs]
            [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.security MessageDigest)
           (java.util Arrays Base64 HexFormat)))

(def ^:private scheme fx/scheme)

;; The armor lines are joined from parts, because the leak scan reads a
;; whole armor in one string as a private key.
(def ^:private begin (str "-----BEGIN" " PRIVATE KEY-----"))
(def ^:private end (str "-----END" " PRIVATE KEY-----"))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-composite-test-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- refusal-type
  "The :type of the refusal (f) throws, or :none."
  [f]
  (try (f) :none
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- hex ^String [^bytes b] (.formatHex (HexFormat/of) b))

(defn- unhex ^bytes [^String s] (.parseHex (HexFormat/of) s))

;; Generation and derivation

(deftest a-generated-key-signs-and-verifies
  (fx/each-backend
   (fn [backend]
     (let [o (fx/opts backend)
           {:keys [private-key public-key]} (composite/generate-key scheme o)
           m (.getBytes "a message")]
       (testing (name backend)
         (is (= [96 2689] [(alength ^bytes private-key) (alength ^bytes public-key)]))
         (is (Arrays/equals ^bytes public-key (composite/public-key scheme private-key o))
             "the public key derives from the private key")
         (is (true? (composite/verify scheme public-key "tik-event" m
                                      (composite/sign scheme private-key "tik-event" m o) o))))))))

(deftest every-generated-key-is-new
  (fx/each-backend
   (fn [backend]
     (let [o (fx/opts backend)
           a (composite/generate-key scheme o)
           b (composite/generate-key scheme o)
           m (.getBytes "a message")]
       (testing (name backend)
         (is (not (Arrays/equals ^bytes (:private-key a) ^bytes (:private-key b))))
         (is (not (Arrays/equals (fx/part (:public-key a) 0 2592) (fx/part (:public-key b) 0 2592))))
         (is (not (Arrays/equals (fx/part (:public-key a) 2592 2689) (fx/part (:public-key b) 2592 2689))))
         (is (false? (composite/verify scheme (:public-key b) "" m (composite/sign scheme (:private-key a) "" m o) o))
             "a signature by one key does not verify under another"))))))

(deftest a-generated-private-key-has-the-rfc-5915-layout
  (fx/each-backend
   (fn [backend]
     (let [{:keys [private-key public-key]} (composite/generate-key scheme (fx/opts backend))
           ec (fx/part private-key 32 96)]
       (testing (name backend)
         (is (= "303e0201010430" (hex (fx/part ec 0 7))))
         (is (= "a00706052b81040022" (hex (fx/part ec 55 64))))
         (is (= 4 (aget ^bytes public-key 2592)) "the P-384 point is uncompressed"))))))

(deftest the-backends-derive-the-same-public-key
  (let [bs (fx/backends)]
    (if (< (count bs) 2)
      (is (<= (count bs) 1) "only one backend here, so there is nothing to compare")
      (let [{:keys [private-key]} (composite/generate-key scheme (fx/opts (first bs)))]
        (is (apply = (map #(hex (composite/public-key scheme private-key (fx/opts %))) bs)))))))

;; Fingerprints

(deftest a-fingerprint-is-the-sha-256-of-the-raw-public-key
  (let [{:keys [pk]} @fx/p384
        expected (hex (.digest (MessageDigest/getInstance "SHA-256") ^bytes pk))]
    (is (= expected (composite/fingerprint scheme pk)))
    (is (re-matches #"[0-9a-f]{64}" (composite/fingerprint scheme pk)))
    (is (not= expected (composite/fingerprint scheme (fx/flip pk 2688))) "another key, another fingerprint")))

(deftest a-fingerprint-needs-a-public-key-of-the-scheme
  (let [{:keys [pk sk]} @fx/p384]
    (is (= ::composite/invalid-input (refusal-type #(composite/fingerprint scheme (fx/part pk 0 2592)))))
    (is (= ::composite/invalid-input (refusal-type #(composite/fingerprint scheme sk))))
    (is (= ::composite/invalid-input (refusal-type #(composite/fingerprint scheme (str pk)))))))

;; Private keys

(deftest a-private-key-of-the-wrong-form-is-refused
  (let [{:keys [sk m ctx]} @fx/p384
        bad-curve (doto (Arrays/copyOf ^bytes sk 96) (aset 95 (unchecked-byte 0x23)))
        bad-version (doto (Arrays/copyOf ^bytes sk 96) (aset 36 (unchecked-byte 0x02)))
        with-scalar (fn [^String scalar-hex]
                      (fx/cat-bytes (fx/part sk 0 32) (unhex "303e0201010430") (unhex scalar-hex)
                                    (unhex "a00706052b81040022")))
        n-hex (str "ffffffffffffffffffffffffffffffffffffffffffffffff"
                   "c7634d81f4372ddf581a0db248b0a77aecec196accc52973")]
    (doseq [[what k] [["95 bytes" (byte-array 95)]
                      ["97 bytes" (byte-array 97)]
                      ["the curve is not secp384r1" bad-curve]
                      ["the ECPrivateKey version is not 1" bad-version]
                      ["a zero scalar" (with-scalar (str/join (repeat 96 \0)))]
                      ["the scalar n" (with-scalar n-hex)]
                      ["a scalar above n" (with-scalar (str/join (repeat 96 \f)))]
                      ["nil" nil]]]
      (is (= ::composite/invalid-key (refusal-type #(composite/sign scheme k ctx m {:backend :openssl})))
          (str "sign: " what))
      (is (= ::composite/invalid-key (refusal-type #(composite/public-key scheme k {:backend :openssl})))
          (str "public-key: " what))
      (is (= ::composite/invalid-key (refusal-type #(composite/private-key->pem scheme k)))
          (str "private-key->pem: " what)))))

(deftest a-private-key-with-the-scalar-n-minus-1-is-accepted
  ;; negative control for the range check above
  (let [{:keys [sk]} @fx/p384
        k (fx/cat-bytes (fx/part sk 0 32) (unhex "303e0201010430")
                        (unhex (str "ffffffffffffffffffffffffffffffffffffffffffffffff"
                                    "c7634d81f4372ddf581a0db248b0a77aecec196accc52972"))
                        (unhex "a00706052b81040022"))]
    (is (Arrays/equals ^bytes k (composite/pem->private-key scheme (composite/private-key->pem scheme k))))))

;; PKCS#8 and PEM

(deftest the-pkcs8-form-is-the-rfc-sk-pkcs8
  (let [{:keys [sk sk_pkcs8]} @fx/p384]
    (is (Arrays/equals ^bytes sk_pkcs8 (composite/private-key->pkcs8 scheme sk)))
    (is (Arrays/equals ^bytes sk (composite/pkcs8->private-key scheme sk_pkcs8)))))

(deftest a-pem-key-reads-back-as-itself
  (let [{:keys [sk sk_pkcs8]} @fx/p384
        pem (composite/private-key->pem scheme sk)
        lines (str/split-lines pem)]
    (is (= begin (first lines)))
    (is (= end (last lines)))
    (is (str/ends-with? pem "-----\n"))
    (is (every? #(<= 1 (count %) 64) (butlast (rest lines))))
    (is (= (.encodeToString (Base64/getEncoder) ^bytes sk_pkcs8) (str/join (butlast (rest lines)))))
    (is (Arrays/equals ^bytes sk (composite/pem->private-key scheme pem)))
    (is (Arrays/equals ^bytes sk (composite/pem->private-key scheme (str "\n  " (str/replace pem "\n" "\r\n"))))
        "CRLF line ends and surrounding whitespace")))

(deftest pkcs8-structures-of-other-forms-are-refused
  (let [{:keys [sk sk_pkcs8]} @fx/p384
        ^bytes der sk_pkcs8
        with-byte (fn [i v] (doto (Arrays/copyOf der (alength der)) (aset (int i) (unchecked-byte v))))
        ;; the structure with the outer length raised by the bytes appended inside
        extended (fn [^bytes extra]
                   (fx/cat-bytes (byte-array [(unchecked-byte 0x30) (unchecked-byte (+ 0x71 (alength extra)))])
                                 (fx/part der 2 (alength der)) extra))]
    (is (= 0x71 (bit-and 0xff (aget der 1))) "the vector's outer length, which the cases below adjust")
    (doseq [[what ^bytes bad type]
            [["version 1" (with-byte 4 1) ::composite/invalid-key]
             ["trailing bytes after the structure" (fx/cat-bytes der (byte-array 1)) ::composite/invalid-key]
             ["attributes [0]" (extended (unhex "a000")) ::composite/invalid-key]
             ["a public key [1]" (extended (unhex "810100")) ::composite/invalid-key]
             ["the key as a BIT STRING" (with-byte 17 0x03) ::composite/invalid-key]
             ["an indefinite length" (with-byte 1 0x80) ::composite/invalid-key]
             ["a long-form length that fits the short form"
              (fx/cat-bytes (unhex "3081") (fx/part der 1 (alength der))) ::composite/invalid-key]
             ["another OID" (with-byte 16 0x33) ::composite/wrong-scheme]
             ["the 96-byte key with a broken classical half"
              (with-byte (+ 19 32 2) 0x31) ::composite/invalid-key]
             ["empty" (byte-array 0) ::composite/invalid-key]]]
      (is (= type (refusal-type #(composite/pkcs8->private-key scheme bad))) what))
    (is (Arrays/equals ^bytes sk (composite/pkcs8->private-key scheme der)) "negative control: the vector itself")))

(deftest the-pkcs8-key-of-another-rfc-row-is-refused
  (doseq [tc ["id-MLDSA87-Ed448-SHAKE256" "id-MLDSA87-ECDSA-brainpoolP384r1-SHA512" "id-MLDSA65-ECDSA-P384-SHA512"]]
    (is (= ::composite/wrong-scheme
           (refusal-type #(composite/pkcs8->private-key scheme (:sk_pkcs8 (fx/row tc)))))
        tc)))

(deftest pem-texts-of-other-forms-are-refused
  (let [{:keys [sk]} @fx/p384
        pem (composite/private-key->pem scheme sk)
        body (->> (str/split-lines pem) rest butlast str/join)]
    (doseq [[what text] [["text before the block" (str "a key\n" pem)]
                         ["text after the block" (str pem "more\n")]
                         ["two blocks" (str pem pem)]
                         ["an ENCRYPTED PRIVATE KEY" (str/replace pem "PRIVATE KEY" "ENCRYPTED PRIVATE KEY")]
                         ["an EC PRIVATE KEY" (str/replace pem "PRIVATE KEY" "EC PRIVATE KEY")]
                         ["a line of 65 characters"
                          (str begin "\n" (subs body 0 65) "\n" (subs body 65)
                               "\n" end "\n")]
                         ["a character outside base64" (str/replace-first pem #"(?m)^M" "*")]
                         ["no body" (str begin "\n" end "\n")]
                         ["a body cut short" (str begin "\n" (subs body 0 60)
                                                  "\n" end "\n")]]]
      (is (= ::composite/invalid-key (refusal-type #(composite/pem->private-key scheme text))) what))
    (is (= ::composite/invalid-input (refusal-type #(composite/pem->private-key scheme (.getBytes pem)))))))

;; Key files

(deftest a-key-file-is-written-owner-only-and-reads-back
  (with-temp-dir [dir]
    (let [{:keys [sk]} @fx/p384
          path (str dir "/key")]
      (is (= path (composite/write-private-key! scheme path sk)))
      (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions path))))
      (is (= (composite/private-key->pem scheme sk) (slurp path)))
      (is (Arrays/equals ^bytes sk (composite/read-private-key scheme path)))
      (is (Arrays/equals ^bytes sk (composite/read-private-key scheme (fs/path path))) "a Path"))))

(deftest a-key-file-never-replaces-anything
  (with-temp-dir [dir]
    (let [{:keys [sk]} @fx/p384
          path (str dir "/key")
          target (str dir "/target")]
      (spit path "already here")
      (is (= :briko.fs/exists (refusal-type #(composite/write-private-key! scheme path sk))))
      (is (= "already here" (slurp path)))
      (fs/create-sym-link (str dir "/link") target)
      (is (= :briko.fs/exists (refusal-type #(composite/write-private-key! scheme (str dir "/link") sk))))
      (is (not (fs/exists? target)) "nothing was written through the link"))))

(deftest a-key-file-others-may-read-is-refused
  (with-temp-dir [dir]
    (let [{:keys [sk]} @fx/p384
          path (str dir "/key")]
      (composite/write-private-key! scheme path sk)
      (doseq [mode ["rw-r-----" "rw----r--" "rw-rw----" "rwx---r-x"]]
        (fs/set-posix-file-permissions path mode)
        (let [e (try (composite/read-private-key scheme path) nil
                     (catch clojure.lang.ExceptionInfo e e))]
          (is (= ::composite/not-private (:type (ex-data e))) mode)
          (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) "MIIB")) "the refusal carries no key")))
      (fs/set-posix-file-permissions path "r--------")
      (is (Arrays/equals ^bytes sk (composite/read-private-key scheme path)) "owner read-only is private"))))

(deftest a-key-file-behind-a-symbolic-link-is-refused
  (with-temp-dir [dir]
    (let [{:keys [sk]} @fx/p384
          path (str dir "/key")
          link (str dir "/link")]
      (composite/write-private-key! scheme path sk)
      (fs/create-sym-link link path)
      (is (= ::composite/not-private (refusal-type #(composite/read-private-key scheme link))))
      (is (Arrays/equals ^bytes sk (composite/read-private-key scheme path)) "negative control: the file itself"))))

(deftest a-missing-large-or-foreign-key-file-is-refused
  (with-temp-dir [dir]
    (let [big (str dir "/big")
          other (str dir "/other")]
      (is (= ::composite/unreadable (refusal-type #(composite/read-private-key scheme (str dir "/none")))))
      (spit big (str/join (repeat 70000 \A)))
      (fs/set-posix-file-permissions big "rw-------")
      (is (= ::composite/unreadable (refusal-type #(composite/read-private-key scheme big))))
      (spit other (str begin "\n"
                       (str/join "\n" (map str/join
                                           (partition-all 64 (.encodeToString (Base64/getEncoder)
                                                                              ^bytes (:sk_pkcs8 (fx/row "id-MLDSA87-Ed448-SHAKE256"))))))
                       "\n" end "\n"))
      (fs/set-posix-file-permissions other "rw-------")
      (is (= ::composite/wrong-scheme (refusal-type #(composite/read-private-key scheme other)))
          "the PEM key of id-MLDSA87-Ed448-SHAKE256")
      (is (= ::composite/not-private (refusal-type #(composite/read-private-key scheme dir)))
          "a directory"))))

;; Arguments

(deftest arguments-of-the-wrong-kind-are-refused
  (let [{:keys [sk pk m ctx s]} @fx/p384]
    (is (= ::composite/invalid-input (refusal-type #(composite/sign scheme sk (byte-array 256) m {:backend :openssl}))))
    (is (= ::composite/invalid-input (refusal-type #(composite/sign scheme sk (str/join (repeat 128 "é")) m {:backend :openssl})))
        "256 bytes of UTF-8 in 128 characters")
    (is (= ::composite/invalid-input (refusal-type #(composite/sign scheme sk 42 m {:backend :openssl}))))
    (is (= ::composite/invalid-input (refusal-type #(composite/sign scheme sk ctx "a string" {:backend :openssl}))))
    (is (= ::composite/invalid-input (refusal-type #(composite/sign (assoc scheme :label "x") sk ctx m))))
    (is (= ::composite/invalid-input (refusal-type #(composite/verify (assoc scheme :label "x") pk ctx m s))))
    (is (= ::composite/invalid-input (refusal-type #(composite/sign scheme sk ctx m {:rng 1}))))
    (is (= ::composite/invalid-input (refusal-type #(composite/sign scheme sk ctx m {:random (java.util.Random.)}))))
    (is (= ::composite/backend (refusal-type #(composite/sign scheme sk ctx m {:backend :jdk}))))
    (is (= ::composite/backend (refusal-type #(composite/verify scheme pk ctx m s {:backend :jdk}))))
    (testing "verify answers false for malformed input instead of refusing"
      (doseq [[what args] [["a 256-byte context" [pk (byte-array 256) m s]]
                           ["a number as context" [pk 42 m s]]
                           ["nil as context" [pk nil m s]]
                           ["a string as message" [pk ctx "m" s]]
                           ["nil as public key" [nil ctx m s]]
                           ["a public key one byte short" [(fx/part pk 0 2688) ctx m s]]
                           ["nil as signature" [pk ctx m nil]]]]
        (is (false? (apply composite/verify scheme (conj args {:backend :openssl}))) what)))))

(deftest a-context-of-255-bytes-is-the-longest
  (fx/each-backend
   (fn [backend]
     (let [{:keys [sk pk m]} @fx/p384
           o (fx/opts backend)
           ctx (byte-array 255 (byte 7))]
       (is (true? (composite/verify scheme pk ctx m (composite/sign scheme sk ctx m o) o)) (name backend))))))
