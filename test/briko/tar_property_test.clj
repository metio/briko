;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.tar-property-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [briko.tar :as tar]
            [briko.tar-fixture :as t]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.util Arrays)))

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- outcome
  "What (f) gives: [:ok result], [:refused type] for a refusal of briko.tar
   or briko.fs, or [:thrown e] for anything else."
  [f]
  (try
    [:ok (f)]
    (catch clojure.lang.ExceptionInfo e
      (if (or (tar/refusal? e) (bfs/refusal? e))
        [:refused (:type (ex-data e))]
        [:thrown e]))
    #_{:splint/disable [lint/catch-throwable]}
    (catch Throwable e [:thrown e])))

(def ^:private gen-name
  (gen/fmap #(str/join "/" %) (gen/vector (gen/elements ["a" "b" "über" "x.y" "long-name-segment"]) 1 4)))

(def ^:private gen-file
  (gen/hash-map :name gen-name
                :data gen/bytes
                :mode (gen/elements [0644 0755 0600 0444 04755])))

(deftest files-read-back-as-written
  (holds? 200
          (prop/for-all [files (gen/vector-distinct-by :name gen-file {:max-elements 12})
                         gzip? gen/boolean]
            (let [bs (apply t/archive (map #(dissoc % :mode-bits) files))
                  bs (if gzip? (t/gzip bs) bs)
                  read (tar/entries bs)]
              (and (= (map :name files) (map :path read))
                   (every? true? (map #(Arrays/equals ^bytes (:data %1) ^bytes (:data %2)) files read))
                   (= (map :mode files) (map :mode read))
                   (every? #{:file} (map :type read)))))))

(def ^:private gen-hostile-member
  (let [component (gen/elements ["a" "b" "." ".." "" "/" "c"])
        path (gen/fmap #(str/join "/" %) (gen/vector component 0 5))]
    (gen/one-of
     [(gen/hash-map :name path :data (gen/return "x"))
      (gen/hash-map :name path :flag (gen/return \5))
      (gen/hash-map :name path :flag (gen/return \2) :link path)
      (gen/hash-map :name path :flag (gen/return \1) :link path)])))

(defn- inside?
  [root p]
  (let [root (str (fs/real-path root))
        p (str p)]
    (or (= root p) (str/starts-with? p (str root "/")))))

(deftest hostile-archives-never-write-outside-the-root
  (let [base (str (fs/create-temp-dir {:prefix "briko-tar-prop-"}))]
    (try
      (holds? 300
              (prop/for-all [members (gen/vector gen-hostile-member 1 8)
                             strip (gen/elements [0 0 1])]
                (let [dir (str (fs/create-temp-dir {:dir base}))
                      outside (str dir "/outside")
                      out (str dir "/out/root")
                      archive (str dir "/a.tar")]
                  (fs/create-dirs outside)
                  (fs/create-dirs out)
                  (fs/write-bytes archive (apply t/archive members))
                  (let [[kind] (outcome #(tar/unpack! archive out {:strip strip}))
                        created (fs/glob out "**" {:hidden true})]
                    (and (not= :thrown kind)
                         (empty? (fs/list-dir outside))
                         (= ["root"] (map (comp str fs/file-name) (fs/list-dir (str dir "/out"))))
                         (every? (fn [p]
                                   (or (not (fs/sym-link? p))
                                       (not (fs/exists? p))
                                       (inside? out (fs/real-path p))))
                                 created))))))
      (finally (fs/delete-tree base)))))

(def ^:private sample
  (t/archive (t/pax {"path" "pax/name.txt"})
             {:name "ignored" :data "pax data"}
             (t/gnu-long \L (str "long/" (str/join (repeat 120 "n"))))
             {:name "trunc" :data "long data" :format :gnu}
             {:name "d/" :flag \5}
             {:name "d/f" :data (str/join (repeat 700 "f"))}
             {:name "d/l" :flag \2 :link "f"}
             {:name "h" :flag \1 :link "d/f"}
             (t/sparse "s" 3000 [[0 "a"] [1000 "b"] [2000 "c"]])))

(deftest damaged-archives-are-refused-never-thrown
  (holds? 500
          (prop/for-all [flips (gen/vector (gen/tuple (gen/choose 0 (dec (alength ^bytes sample))) (gen/choose 1 255)) 1 6)
                         cut (gen/one-of [(gen/return nil) (gen/choose 0 (alength ^bytes sample))])
                         gzip? gen/boolean]
            (let [bs (aclone ^bytes sample)]
              (doseq [[at x] flips]
                (aset-byte bs at (unchecked-byte (bit-xor (aget bs at) (long x)))))
              (let [bs (if cut (Arrays/copyOf bs (int cut)) bs)
                    bs (if gzip? (t/gzip bs) bs)
                    [kind] (outcome #(tar/entries bs))]
                (not= :thrown kind))))))

(deftest damaged-gzip-streams-are-refused-never-thrown
  (let [gz (t/gzip sample)]
    (holds? 300
            (prop/for-all [flips (gen/vector (gen/tuple (gen/choose 0 (dec (alength ^bytes gz))) (gen/choose 1 255)) 1 3)]
              (let [bs (aclone ^bytes gz)]
                (doseq [[at x] flips]
                  (aset-byte bs at (unchecked-byte (bit-xor (aget bs at) (long x)))))
                (not= :thrown (first (outcome #(tar/entries bs)))))))))
