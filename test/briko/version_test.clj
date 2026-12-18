;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.version-test
  (:require [briko.version :as version]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (version/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- sign [n] (Long/signum (long n)))

(deftest versions-order-by-their-numbers-and-words
  (doseq [[a b] [["1.9" "1.10"] ["2025.12" "2026.9"] ["1.0.0-rc1" "1.0.0"] ["1.0.0" "1.0.0.1"]
                 ["1.0.0" "1.0.0-patch1"] ["1.0.0-alpha" "1.0.0-beta"] ["1.0.0-beta.2" "1.0.0-beta.10"]
                 ["1.0.0-rc.1" "1.0.0-patch"] ["1" "1a"] ["v1.2" "1.2"] ["2026.11.29003259" "2026.11.29100600"]
                 ["0.9" "1"] ["1.2.3" "1.2.4"] ["1.0-SNAPSHOT" "1.0"] ["1.0-dev" "1.0-rc1"]
                 ["9" "10"] ["99999999999999999999999" "100000000000000000000000"]]]
    (is (neg? (version/compare a b)) (str a " < " b))
    (is (pos? (version/compare b a)) (str b " > " a))
    (is (version/older? a b))
    (is (not (version/older? b a)))
    (is (version/at-least? b a))
    (is (not (version/at-least? a b)))))

(deftest versions-that-differ-only-in-spelling-are-equal
  (doseq [[a b] [["1.01" "1.1"] ["1.0-RC1" "1.0.rc.1"] ["1_2+3" "1.2.3"] ["" ""] ["00" "0"] ["Release" "release"]]]
    (is (zero? (version/compare a b)) (str a " = " b))
    (is (version/at-least? a b))))

(deftest a-pre-release-word-sorts-below-every-other-word
  ;; with a pre-release word placed among other words by its text, 1.a <
  ;; 1.rc (a before r) while 1.rc < 1 < 1.a, a cycle
  (is (neg? (version/compare "1.rc" "1")))
  (is (neg? (version/compare "1" "1.a")))
  (is (neg? (version/compare "1.rc" "1.a"))))

(deftest words-fold-the-same-in-every-locale
  (let [before (java.util.Locale/getDefault)]
    (try
      (java.util.Locale/setDefault (java.util.Locale/forLanguageTag "tr-TR"))
      (is (neg? (version/compare "1.0-NIGHTLY" "1.0")) "NIGHTLY folds to nightly, a pre-release word")
      (is (zero? (version/compare "1.0-PREVIEW" "1.0-preview")))
      (finally (java.util.Locale/setDefault before)))))

(deftest a-component-of-any-length-is-ordered-without-overflow
  (let [big (str/join (repeat 200 "9"))]
    (is (neg? (version/compare (str "1." big) (str "1.1" big))))
    (is (pos? (version/compare (str "1." big "0") (str "1." big))))))

(deftest versions-are-bounded
  (is (= ::version/invalid-version (refusal #(version/compare (str/join (repeat 257 "1")) "1"))))
  (is (= ::version/invalid-version (refusal #(version/compare "1" (str/join (repeat 257 "1"))))))
  (is (zero? (version/compare (str/join (repeat 256 "1")) (str/join (repeat 256 "1")))))
  (doseq [bad [nil 1 :v ["1"]]]
    (is (= ::version/invalid-version (refusal #(version/compare bad "1"))) (pr-str bad))
    (is (= ::version/invalid-version (refusal #(version/older? "1" bad))) (pr-str bad)))
  (testing "a refusal does not repeat the version"
    (let [e (try (version/compare (str "secret" (str/join (repeat 300 "x"))) "1") (catch clojure.lang.ExceptionInfo e e))]
      (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) "secret"))))))

(deftest a-comparator-takes-its-own-bounds-and-words
  (let [c (version/comparator {:max-chars 1000 :pre-release-words #{"next"}})]
    (is (neg? (c "1.0-next" "1.0")))
    (is (pos? (c "1.0-rc1" "1.0")) "rc is an ordinary word here")
    (is (zero? (c (str/join (repeat 900 "1")) (str/join (repeat 900 "1"))))))
  (is (= ["1.0-rc1" "1.0" "1.0.1" "1.2" "1.10"]
         (sort (version/comparator) ["1.10" "1.0" "1.2" "1.0-rc1" "1.0.1"])))
  (is (= ["1.0-rc1" "1.0" "1.10"] (sort version/compare ["1.10" "1.0" "1.0-rc1"])))
  (doseq [opts [[] {:max-chars 0} {:max-chars 1.5} {:pre-release-words ["rc"]} {:pre-release-words #{"RC"}}
                {:pre-release-words #{:rc}} {:strict? true}]]
    (is (= ::version/invalid-options (refusal #(version/comparator opts))) (pr-str opts))))

(def ^:private version-gen
  (gen/fmap str/join
            (gen/vector (gen/one-of [(gen/fmap str (gen/choose 0 30))
                                     (gen/elements ["." "-" "+" "_" "rc" "RC" "alpha" "beta" "a" "z" "patch" "v" "00" "007"])])
                        0 7)))

(deftest compare-is-a-total-order
  (holds? 1000
          (prop/for-all [a version-gen b version-gen c version-gen]
            (let [ab (sign (version/compare a b))
                  b-a (sign (version/compare b a))
                  bc (sign (version/compare b c))
                  ac (sign (version/compare a c))]
              (and (= ab (- b-a))
                   (zero? (version/compare a a))
                   ;; transitivity: a <= b and b <= c give a <= c
                   (or (not (and (<= ab 0) (<= bc 0))) (<= ac 0))
                   (or (not (and (>= ab 0) (>= bc 0))) (>= ac 0))
                   ;; equality carries over
                   (or (not (zero? ab)) (= ac (sign (version/compare b c)))))))))

(deftest sorting-orders-any-arrangement-alike
  (holds? 300
          (prop/for-all [vs (gen/vector version-gen 0 10)]
            (let [sorted (sort version/compare vs)]
              (and (every? zero? (map version/compare sorted (sort version/compare (shuffle vs))))
                   (every? (fn [[x y]] (not (pos? (version/compare x y)))) (partition 2 1 sorted)))))))

(deftest numeric-reads-the-first-dotted-number
  (is (= [1 29 3] (version/numeric "Client Version: v1.29.3")))
  (is (= [10 2] (version/numeric "OpenSSH_10.2p1, OpenSSL 3.5.4 30 Sep 2025")))
  (is (= [1 23 4] (version/numeric "go version go1.23.4 linux/amd64")))
  (is (= [1 2 3 4] (version/numeric "1.2.3.4")))
  (is (= [7 0] (version/numeric "007.000")))
  (is (= [999999999999999999 1] (version/numeric "999999999999999999.1")))
  (is (= [1 2] (version/numeric "00000000000000000000001.2")) "leading zeros do not count")
  (testing "nothing readable gives nil"
    (doseq [s ["" "no version" "42" "1." ".1" "v1-2" "1..2"]]
      (is (nil? (version/numeric s)) s)))
  (testing "a part up to Long/MAX_VALUE fits"
    (is (= [1 Long/MAX_VALUE] (version/numeric "1.9223372036854775807")))
    (is (= [1000000000000000000 0] (version/numeric "1000000000000000000.0"))))
  (testing "a part beyond a long gives nil instead of an exception"
    (is (nil? (version/numeric "1.9223372036854775808")))
    (is (nil? (version/numeric "1.9999999999999999999")))
    (is (nil? (version/numeric (str "tool " (str/join (repeat 40 "9")) ".1")))))
  (testing "text longer than the bound gives nil"
    (is (nil? (version/numeric (str "1.2 " (str/join (repeat 4100 "x"))))))
    (is (= [1 2] (version/numeric (str "1.2 " (str/join (repeat 4000 "x")))))))
  (doseq [bad [nil 1 :v]]
    (is (= ::version/invalid-version (refusal #(version/numeric bad))) (pr-str bad))))

(deftest next-version-steps-the-last-number
  (is (= "1.10" (version/next-version "1.09")))
  (is (= "1.2.4" (version/next-version "1.2.3")))
  (is (= "v2.4-rc" (version/next-version "v2.3-rc")))
  (is (= "2026.11.30" (version/next-version "2026.11.29")))
  (is (= "100" (version/next-version "99")))
  (is (= "latest.1" (version/next-version "latest")))
  (is (= "" (str/replace (version/next-version "") ".1" "")))
  (is (= ::version/invalid-version (refusal #(version/next-version (str "1." (str/join (repeat 19 "9")))))))
  (is (= ::version/invalid-version (refusal #(version/next-version nil)))))

(deftest next-version-stays-within-the-length-compare-accepts
  (let [x (fn [n] (str/join (repeat n "x")))]
    (testing "a next version of 256 characters is returned"
      (is (= (str (x 254) "10") (version/next-version (str (x 254) "9"))))
      (is (= (str (x 254) ".1") (version/next-version (x 254))))
      (is (= (str (x 255) "2") (version/next-version (str (x 255) "1"))) "a run keeping its width"))
    (testing "one that would be longer is refused"
      (is (= ::version/invalid-version (refusal #(version/next-version (str (x 255) "9")))))
      (is (= ::version/invalid-version (refusal #(version/next-version (x 255)))))
      (is (= ::version/invalid-version (refusal #(version/next-version (x 256))))))))

(deftest next-version-sorts-above-the-version
  (holds? 300
          (prop/for-all [v version-gen]
            (version/older? v (version/next-version v)))))

(def ^:private long-version-gen
  "Versions of up to 256 characters, most of them near that bound."
  (gen/let [v version-gen
            pad (gen/choose 0 256)]
    (let [s (str (str/join (repeat pad "x")) "." v)]
      (subs s (max 0 (- (count s) 256))))))

(deftest next-version-of-a-long-version-sorts-above-it-or-is-refused
  (holds? 300
          (prop/for-all [v long-version-gen]
            (let [stepped (try (version/next-version v)
                               (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
              (if (= ::version/invalid-version stepped)
                (or (re-find #"[0-9]{19}[^0-9]*$" v)
                    (< 256 (+ (count v) (if (re-find #"[0-9]" v) 1 2))))
                (and (<= (count stepped) 256) (version/older? v stepped)))))))
