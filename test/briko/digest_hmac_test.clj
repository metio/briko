;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.digest-hmac-test
  (:require [briko.digest :as digest]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(set! *warn-on-reflection* true)

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- refusal [f]
  (try (f) :none (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

;; RFC 4231, section 4: test cases 1, 2 and 6 (a key longer than the block).
(deftest rfc-4231-vectors
  (is (= "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
         (digest/hmac-sha256-hex (byte-array (repeat 20 (unchecked-byte 0x0b))) "Hi There")))
  (is (= "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
         (digest/hmac-sha256-hex "Jefe" "what do ya want for nothing?")))
  (is (= "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54"
         (digest/hmac-sha256-hex (byte-array (repeat 131 (unchecked-byte 0xaa)))
                                 "Test Using Larger Than Block-Size Key - Hash Key First"))))

;; GitHub's documented example for X-Hub-Signature-256.
(deftest a-github-webhook-signature-matches
  (let [shared "It's a Secret to Everybody"
        payload "Hello, World!"
        header-hex "757107ea0eb2509fc211221cce984b8a37570b6d7586c22c46f4379c8b043e17"]
    (is (digest/hmac-sha256-matches? shared payload header-hex))
    (is (digest/hmac-sha256-matches? shared payload (str/upper-case header-hex)))
    (is (not (digest/hmac-sha256-matches? shared "Hello, World?" header-hex)))
    (is (not (digest/hmac-sha256-matches? "another" payload header-hex)))))

(deftest a-malformed-signature-is-false-never-a-refusal
  (doseq [sig [nil "" (str "sha256=" (str/join (repeat 64 "a"))) "757107ea"
               (str/join (repeat 64 "g")) (str/join (repeat 65 "a")) 42 (byte-array 32)]]
    (is (false? (digest/hmac-sha256-matches? "k" "m" sig)) (pr-str sig))))

(deftest an-empty-key-is-refused
  (is (= ::digest/invalid-input (refusal #(digest/hmac-sha256 "" "m"))))
  (is (= ::digest/invalid-input (refusal #(digest/hmac-sha256 (byte-array 0) "m"))))
  (is (= ::digest/invalid-input (refusal #(digest/hmac-sha256-matches? "" "m" (str/join (repeat 64 "a"))))))
  (doseq [bad [nil 1 :k ["k"]]]
    (is (= ::digest/invalid-input (refusal #(digest/hmac-sha256 bad "m"))) (pr-str bad))
    (is (= ::digest/invalid-input (refusal #(digest/hmac-sha256 "k" bad))) (pr-str bad))))

(defn- reference-hmac
  "HMAC-SHA256 written out from RFC 2104 over briko.digest/sha256, as an
   oracle independent of javax.crypto."
  ^bytes [^bytes k ^bytes m]
  (let [^bytes k (if (< 64 (alength k)) (digest/sha256 k) k)
        block (byte-array 64)
        _ (System/arraycopy k 0 block 0 (alength k))
        pad (fn [x] (map #(unchecked-byte (bit-xor (long %) (long x))) block))
        inner (digest/sha256 (byte-array (concat (pad 0x36) m)))]
    (digest/sha256 (byte-array (concat (pad 0x5c) inner)))))

(def ^:private some-bytes (gen/fmap byte-array (gen/vector gen/byte 0 200)))

(deftest hmac-agrees-with-rfc-2104-written-out
  (holds? 300
          (prop/for-all [k (gen/such-that #(pos? (alength ^bytes %)) some-bytes) m some-bytes]
            (= (seq (reference-hmac k m)) (seq (digest/hmac-sha256 k m))))))

(deftest strings-are-their-utf-8-bytes
  (holds? 200
          (prop/for-all [k (gen/such-that seq gen/string) m gen/string]
            (= (digest/hmac-sha256-hex k m)
               (digest/hmac-sha256-hex (.getBytes ^String k "UTF-8") (.getBytes ^String m "UTF-8"))))))

(deftest constant-time-equality-is-equality
  (holds? 500
          (prop/for-all [a gen/string b gen/string same? gen/boolean]
            (let [b (if same? a b)]
              (= (= a b) (digest/constant-time= a b)))))
  (is (digest/constant-time= (byte-array [1 2]) (byte-array [1 2])))
  (is (not (digest/constant-time= (byte-array [1 2]) (byte-array [1 2 0]))))
  (testing "a string and its UTF-8 bytes are equal"
    (is (digest/constant-time= "café" (.getBytes "café" "UTF-8"))))
  (is (= ::digest/invalid-input (refusal #(digest/constant-time= nil "a")))))

(deftest a-signature-matches-exactly-its-message-and-key
  (holds? 300
          (prop/for-all [k (gen/such-that seq gen/string-ascii) m gen/string other gen/string]
            (let [sig (digest/hmac-sha256-hex k m)]
              (and (digest/hmac-sha256-matches? k m sig)
                   (= (= m other) (digest/hmac-sha256-matches? k other sig)))))))
