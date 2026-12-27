;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.coordinates-test
  (:require [babashka.fs :as fs]
            [briko.coordinates :as coordinates]
            [briko.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private sha "063a0711706576c4f1619bda1f6d54612f8a65f3")

(def ^:private sha-256 (str/join (repeat 64 "a")))

(defn- refusal
  "The data of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (or (coordinates/refusal? e) (edn/refusal? e))
        (ex-data e)
        [:foreign (ex-message e)]))))

(defn- kinds
  "The kinds of the problems of a config whose only dependency has
   coordinate."
  [coordinate]
  (mapv :kind (coordinates/problems {:deps {'io.github.a/b coordinate}})))

(deftest kajeros-tik-coordinate-lacks-its-tag
  (let [coordinate {:git/sha sha}]
    (is (= [{:path [:deps 'io.github.metio/tik]
             :lib 'io.github.metio/tik
             :kind :missing-tag
             :coordinate coordinate}]
           (coordinates/problems {:deps {'io.github.metio/tik coordinate}})))
    (is (= [] (coordinates/problems
               {:deps {'io.github.metio/tik (assoc coordinate :git/tag "2026.12.3044025")}})))))

(deftest every-place-of-a-coordinate-is-read
  (let [deps {'io.github.a/b {:git/sha sha}}
        config {:deps {'io.github.z/z {:git/sha sha} 'io.github.a/b {:git/sha sha}}
                :aliases {:all {:extra-deps deps :replace-deps deps :override-deps deps
                                :default-deps deps :deps deps}
                          :text "deps"
                          :none {:extra-deps nil}}
                :tasks {:requires '([a.b :as b])
                        'build {:extra-deps deps}
                        'plain '(println 1)}}]
    (is (= [[:deps 'io.github.a/b]
            [:deps 'io.github.z/z]
            [:aliases :all :extra-deps 'io.github.a/b]
            [:aliases :all :replace-deps 'io.github.a/b]
            [:aliases :all :override-deps 'io.github.a/b]
            [:aliases :all :default-deps 'io.github.a/b]
            [:aliases :all :deps 'io.github.a/b]
            [:tasks 'build :extra-deps 'io.github.a/b]]
           (mapv :path (coordinates/problems config))))
    (is (= [] (coordinates/problems {})))))

(deftest each-kind-of-problem
  (testing "no sha"
    (is (= [:missing-sha] (kinds {:git/tag "v1"})))
    (is (= [:missing-sha] (kinds {:git/url "https://example.com/a/b"}))))
  (testing "a sha that is not a whole commit id"
    (doseq [partial-sha ["063a071" (str/upper-case sha) (subs sha-256 1) 7]]
      (is (= [:partial-sha] (kinds {:git/tag "v1" :git/sha partial-sha})) (pr-str partial-sha))))
  (testing "a SHA-256 commit id needs its tag"
    (is (= [] (kinds {:git/tag "v1" :git/sha sha-256})))
    (is (= [:missing-tag] (kinds {:git/sha sha-256}))))
  (testing "the legacy keys"
    (is (= [:missing-tag] (kinds {:sha sha})))
    (is (= [] (kinds {:sha sha :tag "v1"}))))
  (testing "a blank tag"
    (is (= [:missing-tag] (kinds {:git/sha sha :git/tag " "}))))
  (testing "coordinates of other kinds"
    (doseq [coordinate [{:mvn/version "1.0.0"} {:local/root "../b"} {}]]
      (is (= [] (kinds coordinate)) (pr-str coordinate))))
  (testing "values that are not maps"
    (is (= [:not-a-coordinate] (kinds "1.0.0")))
    (is (= [{:path [:deps] :lib nil :kind :not-a-coordinate :coordinate ['a/b]}]
           (coordinates/problems {:deps ['a/b]})))))

(deftest the-allow-list-exempts-only-the-tag
  (let [problems (fn [sha] (coordinates/problems {:deps {'io.example/fork {:git/url "https://example.com/fork"
                                                                           :git/sha sha}}}
                                                 {:allow {'io.example/fork "an untagged fork"}}))]
    (is (= [] (problems sha)))
    (is (= [:partial-sha] (mapv :kind (problems "063a071")))))
  (doseq [opts [{:allow {'a/b ""}} {:allow {'b "r"}} {:allow []} []]]
    (is (= ::coordinates/invalid-options (:type (refusal #(coordinates/problems {} opts)))) (pr-str opts)))
  (is (= ::coordinates/invalid-input (:type (refusal #(coordinates/problems []))))))

(deftest file-problems-reads-through-briko-edn
  (let [dir (fs/create-temp-dir {:prefix "briko-coordinates-"})
        file (str (fs/path dir "bb.edn"))
        refused (fn [text]
                  (spit file text)
                  (select-keys (refusal #(coordinates/file-problems file)) [:type :file]))]
    (try
      (is (= {:type ::edn/malformed :file file} (refused "{:tasks {t {:task (re-find #\"a\" \"a\")}}}")))
      (is (= {:type ::edn/unexpected :file file} (refused "[1]")))
      (is (= ::edn/not-a-file
             (:type (refusal #(coordinates/file-problems (str (fs/path dir "missing.edn")))))))
      (spit file (pr-str {:deps {'io.github.a/b {:git/sha sha}}}))
      (is (= [{:file file :path [:deps 'io.github.a/b] :lib 'io.github.a/b :kind :missing-tag
               :coordinate {:git/sha sha}}]
             (coordinates/file-problems file)))
      (is (= [] (coordinates/file-problems file {:allow {'io.github.a/b "an untagged fork"}})))
      (finally (fs/delete-tree dir)))))

(deftest briko-pins-its-own-git-dependencies-by-tag-and-sha
  (is (= [] (coordinates/file-problems "deps.edn")))
  (is (= [] (coordinates/file-problems "bb.edn"))))
