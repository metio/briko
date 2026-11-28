;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.loopback-property-test
  "Every token in these tests is a generated dummy value."
  (:require [briko.loopback :as loopback]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private token-char
  (gen/elements (map char "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~+/")))

(def ^:private dummy-token
  (gen/fmap str/join (gen/vector token-char 32 64)))

(def ^:private cfg (loopback/config {:host "127.0.0.1" :port 7270 :max-body-bytes 64}))

(deftest token-matches-exactly-when-the-credentials-are-equal
  (holds? 500
          (prop/for-all [expected dummy-token
                         other (gen/one-of [dummy-token gen/string gen/string-ascii])
                         same? gen/boolean]
            (let [credential (if same? expected other)]
              (= (= credential expected)
                 (loopback/token-matches? expected (str "Bearer " credential)))))))

(deftest a-token-that-differs-in-one-character-does-not-match
  (holds? 300
          (prop/for-all [expected dummy-token
                         i gen/nat
                         c token-char]
            (let [i (mod i (count expected))
                  changed (str (subs expected 0 i) c (subs expected (inc i)))]
              (= (= changed expected)
                 (loopback/token-matches? expected (str "Bearer " changed)))))))

(deftest a-random-host-passes-only-when-it-names-the-server
  (holds? 500
          (prop/for-all [host (gen/one-of [gen/string gen/string-ascii
                                           (gen/fmap #(str "127.0.0.1" %) gen/string-ascii)
                                           (gen/fmap #(str "localhost" %) gen/string-ascii)])]
            (= (contains? #{"127.0.0.1:7270" "localhost:7270"} (str/lower-case host))
               (nil? (loopback/host-refusal cfg {:headers {"host" host}}))))))

(deftest no-refusal-carries-request-bytes
  (holds? 300
          (prop/for-all [marker (gen/fmap #(str "zq" %) (gen/not-empty gen/string-alphanumeric))
                         expected dummy-token]
            (let [request {:headers {"host" (str marker ":7270")
                                     "origin" (str "http://" marker)
                                     "authorization" (str "Bearer " marker)
                                     "content-length" (str marker "1")}}
                  responses [(loopback/guard cfg request)
                             (loopback/origin-refusal cfg request)
                             (loopback/length-refusal 64 request)
                             (loopback/bearer-refusal expected request)]]
              (and (every? some? responses)
                   (not-any? #(str/includes? (pr-str %) marker) responses)
                   (not-any? #(str/includes? (pr-str %) expected) responses))))))
