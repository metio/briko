;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-signers-property-test
  "Properties of briko.composite.signers: printed lines read back as the
   grant they print, and no change to a line widens what it grants."
  (:require [briko.composite.signers :as signers]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.util Arrays Base64)))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private name-char
  (gen/elements (vec "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._@+-")))

(def ^:private plain-name
  (gen/fmap str/join (gen/vector name-char 1 24)))

(def ^:private context-set
  (gen/fmap set (gen/vector plain-name 1 6)))

(def ^:private public-key
  (gen/fmap (fn [bs]
              (let [b (byte-array 2689)]
                (doseq [[i v] (map-indexed vector bs)] (aset b (int i) (byte v)))
                (aset b 2592 (byte 4))
                b))
            (gen/vector gen/byte 0 64)))

(def ^:private comment-text
  (gen/one-of [(gen/return nil)
               (gen/fmap #(str/join " " %) (gen/vector plain-name 1 3))]))

(def ^:private grant
  "A context set, a non-empty subset of it, a principal, a key and an
   optional comment."
  (gen/let [contexts context-set
            nss (gen/fmap set (gen/not-empty (gen/vector (gen/elements (vec contexts)))))
            principal plain-name
            pk public-key
            comment comment-text]
    {:contexts contexts :namespaces nss :principal principal :public-key pk :comment comment}))

(deftest a-printed-line-reads-back-as-its-grant
  (holds? 200
          (prop/for-all [{:keys [contexts namespaces principal public-key comment]} grant]
            (let [l (signers/signers-line principal namespaces public-key contexts comment)
                  r (signers/parse-line l contexts)]
              (and (= principal (:principal r))
                   (= namespaces (:namespaces r))
                   (Arrays/equals ^bytes public-key ^bytes (:public-key r))
                   (= (signers/fingerprint public-key) (:fingerprint r))
                   (= comment (:comment r))
                   (= l (signers/signers-line (:principal r) (:namespaces r) (:public-key r)
                                              contexts (:comment r))))))))

(deftest a-printed-public-key-line-reads-back-as-its-key
  (holds? 200
          (prop/for-all [pk public-key
                         comment comment-text]
            (Arrays/equals ^bytes pk ^bytes (signers/parse-public-key-line (signers/public-key-line pk comment))))))

(deftest a-key-is-granted-for-each-listed-context-and-no-other
  (holds? 200
          (prop/for-all [{:keys [contexts namespaces principal public-key]} grant
                         probe plain-name]
            (let [s (signers/read-signers (signers/signers-line principal namespaces public-key contexts) contexts)]
              (and (every? #(= 1 (count (signers/keys-for s principal %))) namespaces)
                   (= (contains? namespaces probe) (= 1 (count (signers/keys-for s principal probe)))))))))

(deftest a-granted-line-names-its-key
  (holds? 200
          (prop/for-all [{:keys [contexts namespaces public-key comment]} grant
                         principal (gen/one-of [plain-name (gen/return signers/key-type)])]
            (let [l (signers/signers-line principal namespaces public-key contexts comment)]
              (= {(signers/fingerprint public-key) [1]} (signers/named-keys l))))))

(deftest a-shrunken-context-set-never-widens-a-grant
  (holds? 200
          (prop/for-all [{:keys [contexts namespaces principal public-key]} grant
                         drop-one gen/nat]
            (let [l (signers/signers-line principal namespaces public-key contexts)
                  gone (nth (vec namespaces) (mod drop-one (count namespaces)))
                  smaller (disj contexts gone)]
              (or (empty? smaller)
                  (= ::signers/namespaces (:reason (signers/parse-line l smaller))))))))

(deftest a-grant-read-from-any-line-stays-within-the-rules
  ;; Whatever one changed character does to a printed line, a line that
  ;; still grants names one plain principal, only namespaces of the
  ;; caller's set and a key whose fingerprint it reports.
  (holds? 300
          (prop/for-all [{:keys [contexts namespaces principal public-key comment]} grant
                         pos gen/nat
                         c (gen/elements (vec "aZ09+/=,\"*!? \t-._@#\u0000"))]
            (let [l (signers/signers-line principal namespaces public-key contexts comment)
                  i (mod pos (count l))
                  changed (str (subs l 0 i) c (subs l (inc i)))
                  r (signers/parse-line changed contexts)]
              (or (nil? r)
                  (and (contains? signers/line-reasons (:reason r)) (string? (:error r)))
                  (and (signers/principal? (:principal r))
                       (seq (:namespaces r))
                       (every? contexts (:namespaces r))
                       (= (signers/fingerprint (:public-key r)) (:fingerprint r))))))))

(deftest base64-texts-other-than-the-canonical-one-are-refused
  (holds? 200
          (prop/for-all [pk public-key
                         pos gen/nat
                         c (gen/elements (vec "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/="))]
            (let [b64 (.encodeToString (Base64/getEncoder) ^bytes pk)
                  i (mod pos (count b64))
                  changed (str (subs b64 0 i) c (subs b64 (inc i)))
                  decoded (signers/decode-public-key changed)]
              (or (nil? decoded)
                  (= changed (.encodeToString (Base64/getEncoder) ^bytes decoded)))))))
