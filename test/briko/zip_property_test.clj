;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.zip-property-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [briko.zip :as zip]
            [briko.zip-fixture :as z]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.util Arrays)))

(defn- holds?
  "Asserts that property holds for num-tests generated cases."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- outcome
  "What (f) gives: [:ok result], [:refused type] for a refusal of
   briko.zip or briko.fs, or [:thrown e] for anything else."
  [f]
  (try
    [:ok (f)]
    (catch clojure.lang.ExceptionInfo e
      (if (or (zip/refusal? e) (bfs/refusal? e))
        [:refused (:type (ex-data e))]
        [:thrown e]))
    #_{:splint/disable [lint/catch-throwable]}
    (catch Throwable e [:thrown e])))

(def ^:private gen-name
  (gen/fmap #(str/join "/" %) (gen/vector (gen/elements ["a" "b" "über" "x.y"]) 1 4)))

(deftest files-read-back-as-written
  (holds? 100
          (prop/for-all [files (gen/vector-distinct-by :name (gen/hash-map :name gen-name :data gen/bytes
                                                                           :method (gen/elements [:stored :deflate])
                                                                           :mode (gen/elements [0100644 0100755 0100600]))
                                                       {:max-elements 10})]
            (let [names (map :name files)
                  ;; a name that is the parent of another is a conflict, which another test covers
                  clean? (not-any? (fn [n] (some #(str/starts-with? % (str n "/")) names)) names)
                  read (when clean? (zip/entries (z/archive files)))]
              (or (not clean?)
                  (and (= names (map :path read))
                       (every? true? (map #(Arrays/equals ^bytes (:data %1) ^bytes (:data %2)) files read))
                       (= (map #(bit-and (:mode %) 07777) files) (map :mode read))))))))

(def ^:private gen-hostile-entry
  (let [component (gen/elements ["a" "b" "." ".." "" "/" "\\" "c"])
        path (gen/fmap #(str/join "/" %) (gen/vector component 0 5))]
    (gen/one-of
     [(gen/hash-map :name path :data (gen/return "x"))
      (gen/hash-map :name path :data (gen/return "x") :mode (gen/elements [0100644 0120777 0020644]))
      (gen/hash-map :name (gen/fmap #(str % "/") path) :mode (gen/return 040755))])))

(defn- inside?
  "Whether the path p is root or lies below it."
  [root p]
  (let [root (str (fs/real-path root))
        p (str p)]
    (or (= root p) (str/starts-with? p (str root "/")))))

(deftest hostile-archives-never-write-outside-dest
  (let [base (str (fs/create-temp-dir {:prefix "briko-zip-prop-"}))]
    (try
      (holds? 200
              (prop/for-all [entries (gen/vector gen-hostile-entry 1 8)
                             strip (gen/elements [0 0 1])
                             link? gen/boolean]
                (let [dir (str (fs/create-temp-dir {:dir base}))
                      outside (str dir "/outside")
                      out (str dir "/out/root")]
                  (fs/create-dirs outside)
                  (fs/create-dirs out)
                  (when link? (fs/create-sym-link (str out "/a") outside))
                  (let [[kind] (outcome #(zip/unpack! (z/archive entries) out {:strip strip}))
                        everything (map str (fs/glob (str dir "/out") "**" {:hidden true}))]
                    (and (not= :thrown kind)
                         (empty? (fs/list-dir outside))
                         (every? #(inside? (str dir "/out") %) everything))))))
      (finally (fs/delete-tree base)))))

(deftest random-bytes-are-refused-not-thrown
  (holds? 300
          (prop/for-all [bs gen/bytes
                         tail? gen/boolean]
            (let [bs (if tail?
                       (byte-array (concat (seq bs) (seq (z/archive [{:name "a" :data "x"}]))))
                       bs)
                  [kind] (outcome #(zip/entries bs))]
              (not= :thrown kind)))))

(deftest flipped-bytes-are-refused-or-read-never-thrown
  (let [bs (z/archive [{:name "dir/" :mode 040755} {:name "dir/a" :data "alpha alpha alpha" :mode 0100644}
                       {:name "b" :data "beta" :method :stored}])]
    (holds? 500
            (prop/for-all [at (gen/choose 0 (dec (alength bs)))
                           v (gen/choose 0 255)]
              (let [copy (aclone ^bytes bs)]
                (aset-byte copy at (unchecked-byte v))
                (not= :thrown (first (outcome #(zip/entries copy)))))))))

(def ^:private gen-link-entry
  (let [component (gen/elements ["a" "b" "c"])
        target-part (gen/elements [".." "." "a" "b" "c" ""])
        path (gen/fmap #(str/join "/" %) (gen/vector component 1 3))]
    (gen/one-of
     [(gen/hash-map :name path :data (gen/fmap #(str/join "/" %) (gen/vector target-part 1 5)) :mode (gen/return 0120777))
      (gen/hash-map :name path :data (gen/return "x"))
      (gen/hash-map :name (gen/fmap #(str % "/") path) :mode (gen/return 040755))])))

(deftest links-never-resolve-outside-dest
  (let [base (str (fs/create-temp-dir {:prefix "briko-zip-links-"}))]
    (try
      (holds? 300
              (prop/for-all [entries (gen/vector gen-link-entry 1 8)
                             strip (gen/elements [0 0 1])]
                (let [dir (str (fs/create-temp-dir {:dir base}))
                      outside (str dir "/outside")
                      out (str dir "/out/root")]
                  (fs/create-dirs outside)
                  (spit (str outside "/secret") "s")
                  (fs/create-dirs out)
                  (let [[kind] (outcome #(zip/unpack! (z/archive entries) out {:strip strip}))
                        everything (fs/glob out "**" {:hidden true})]
                    (and (not= :thrown kind)
                         (= ["secret"] (map (comp str fs/file-name) (fs/list-dir outside)))
                         (every? (fn [p] (or (not (fs/exists? p)) (inside? out (fs/real-path p)))) everything))))))
      (finally (fs/delete-tree base)))))

(deftest a-link-is-admitted-exactly-when-briko-fs-admits-its-target
  (holds? 300
          (prop/for-all [path (gen/fmap #(str/join "/" %) (gen/vector (gen/elements ["a" "b"]) 1 4))
                         target (gen/fmap #(str/join "/" %) (gen/vector (gen/elements [".." "." "a" "b" ""]) 1 5))]
            (let [[kind] (outcome #(zip/entries (z/archive [{:name path :data target :mode 0120777}])))]
              (= (if (bfs/link-within? path target) :ok :refused) kind)))))
