;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.skill-catalog-tree-property-test
  (:require [babashka.fs :as fs]
            [briko.skill-catalog.tree :as tree]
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

(def ^:private segment
  (gen/fmap str/join (gen/vector (gen/elements (seq "abcXYZ019._-")) 1 4)))

(def ^:private rel-path
  (gen/such-that (fn [p] (every? #(not (#{"." ".."} %)) (str/split p #"/")))
                 (gen/fmap #(str/join "/" %) (gen/vector segment 1 3))))

(def ^:private skill-name
  (gen/fmap #(str/join "-" %) (gen/vector (gen/fmap str/join (gen/vector (gen/elements (seq "abz09")) 1 3)) 1 2)))

(defn- consistent
  "The paths with SKILL.md added and every path dropped that is a prefix
   directory of another, so the set can exist as files on disk."
  [paths]
  (let [ps (conj (set paths) "SKILL.md")]
    (set (remove (fn [p] (some #(str/starts-with? % (str p "/")) ps)) ps))))

(def ^:private skills-gen
  (gen/fmap (fn [m] (update-vals m consistent))
            (gen/map skill-name (gen/vector rel-path 0 5) {:min-elements 1 :max-elements 3})))

(defn- write-skills!
  "The skills map written below dir, each file holding its own path."
  [dir skills]
  (doseq [[n paths] skills
          p paths
          :let [f (fs/path dir n p)]]
    (fs/create-dirs (fs/parent f))
    (spit (str f) (str n "/" p))))

(deftest a-generated-tree-lists-stages-and-reads-back-unchanged
  (holds? 25
          (prop/for-all [skills skills-gen]
            (let [dir (fs/create-temp-dir {:prefix "briko-skill-tree-prop-"})]
              (try
                (let [src (str (fs/path dir "skills"))
                      classes (str (fs/path dir "classes"))
                      _ (fs/create-dirs src)
                      _ (fs/create-dirs classes)
                      _ (write-skills! src skills)
                      expected (into (sorted-map) (update-vals skills (comp vec sort)))
                      index (tree/stage! src classes "staged")
                      reader (fn [rp] (let [f (fs/file classes rp)]
                                        (when (fs/regular-file? f) (fs/read-all-bytes f))))
                      staged (tree/read-staged (tree/read-staged-index "staged" reader) "staged" reader)]
                  (and (= expected (tree/skills src))
                       (= {:skills expected} index)
                       (= index (tree/read-index (tree/index-text index)))
                       (= expected (update-vals staged (comp vec keys)))
                       (every? (fn [[n files]] (every? (fn [[p ^bytes bs]] (= (str n "/" p) (String. bs "UTF-8"))) files))
                               staged)))
                (finally (fs/delete-tree dir)))))))

(deftest any-index-text-is-read-or-refused
  (holds? 200
          (prop/for-all [s (gen/one-of [gen/string
                                        (gen/fmap pr-str (gen/map gen/keyword (gen/one-of [gen/small-integer gen/string-ascii]) {:max-elements 3}))
                                        (gen/fmap #(pr-str {:skills %})
                                                  (gen/map (gen/one-of [skill-name gen/string])
                                                           (gen/vector (gen/one-of [rel-path gen/string]) 0 3)
                                                           {:max-elements 3}))])]
            (try
              (let [{:keys [skills]} (tree/read-index s)]
                (every? (fn [[_ paths]] (some #{"SKILL.md"} paths)) skills))
              (catch clojure.lang.ExceptionInfo e
                (tree/refusal? e))))))
