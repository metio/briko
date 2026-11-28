;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.skill-catalog-property-test
  (:require [briko.skill-catalog :as catalog]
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

(defn- outcome
  "What frontmatter does with text: the pairs, or the refusal's :type."
  [text]
  (try (catalog/frontmatter text)
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(def ^:private yaml-ish
  (gen/fmap str/join (gen/vector (gen/elements ["---" "\n" "\r\n" "name" "description" ":" " " "a" "-" "\"" "'"
                                                "#" "|" ">" "[" "{" "&" "*" "!" "1" "." "true" "\t" "﻿" "é"])
                                 0 30)))

(deftest any-text-is-read-or-refused-as-frontmatter
  (holds? 1000 (prop/for-all [text (gen/one-of [gen/string yaml-ish (gen/fmap #(str "---\n" % "\n---\n") yaml-ish)])]
                 (let [r (outcome text)]
                   (or (= ::catalog/invalid-frontmatter r)
                       (and (vector? r) (every? #(and (= 2 (count %)) (every? string? %)) r)))))))

(def ^:private plain-word
  (gen/fmap str/join (gen/vector (gen/elements (seq "abcdefghijklmnopqrstuvwxyzABC/()_.,")) 1 12)))

(deftest a-value-read-is-the-text-of-the-line
  (holds? 500 (prop/for-all [words (gen/vector plain-word 1 6)]
                (let [v (str/join " " words)
                      r (outcome (str "---\nname: " v "\n---\n"))]
                  (or (= ::catalog/invalid-frontmatter r)
                      (= [["name" v]] r))))))
