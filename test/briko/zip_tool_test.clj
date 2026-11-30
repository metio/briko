;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.zip-tool-test
  "Compares briko.zip with Info-ZIP's zip and unzip where they are on the
   PATH, and prints SKIPPED where they are not."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.digest :as digest]
            [briko.fs :as bfs]
            [briko.zip :as zip]
            [briko.zip-fixture :as z]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- tool?
  "Whether the program named name runs."
  [name]
  (try
    (zero? (:exit (process/shell {:out :string :err :string :continue true} name "-v")))
    (catch Exception _ false)))

(defn- sh!
  "Runs argv in dir and asserts it succeeded."
  [dir & argv]
  (let [{:keys [exit err]} (apply process/shell {:dir dir :out :string :err :string :continue true} argv)]
    (is (zero? exit) (str argv ": " err))))

(defn- source-tree!
  "A directory under dir with an executable, a private file, a non-ASCII
   name, an empty directory, a deep path and incompressible data, and
   returns it."
  [dir]
  (let [src (str dir "/src")]
    (fs/create-dirs (str src "/release/bin"))
    (fs/create-dirs (str src "/release/empty"))
    (fs/create-dirs (str src "/release/a/b/c/d"))
    (spit (str src "/release/bin/tool") "#!/bin/sh\necho tool\n")
    (fs/set-posix-file-permissions (str src "/release/bin/tool") "rwxr-xr-x")
    (spit (str src "/release/secret") "private\n")
    (fs/set-posix-file-permissions (str src "/release/secret") "rw-------")
    (spit (str src "/release/übersicht.txt") "ü\n")
    (spit (str src "/release/a/b/c/d/deep.txt") (str/join "\n" (repeat 2000 "deep line")))
    (fs/write-bytes (str src "/release/random.bin") (let [bs (byte-array 300000)] (.nextBytes (java.util.Random. 7) bs) bs))
    src))

(defn- listing
  "Path -> [type permissions digest] of everything below dir."
  [dir]
  (into (sorted-map)
        (map (fn [p]
               (let [dir? (fs/directory? p {:nofollow-links true})]
                 [(str (fs/relativize dir p))
                  [(if dir? :dir :file) (bfs/permissions p) (when-not dir? (digest/sha256-hex-file (str p)))]])))
        (fs/glob dir "**" {:hidden true})))

(deftest unpacks-like-unzip
  (z/in-temp-dir
   (fn [dir]
     (let [src (source-tree! dir)
           archive (str dir "/a.zip")
           ours (str dir "/ours")
           theirs (str dir "/theirs")]
       (fs/create-dirs ours)
       (fs/create-dirs theirs)
       (if-not (and (tool? "zip") (tool? "unzip"))
         (do (println "SKIPPED unpacks-like-unzip: zip or unzip is missing")
             (fs/write-bytes archive (z/archive [{:name "release/x" :data "x"}]))
             (is (= {:entries 1 :bytes 1} (zip/unpack! archive ours))))
         (do (sh! src "zip" "-q" "-r" archive "release")
             (is (= {:entries 12 :bytes 320030} (select-keys (zip/unpack! archive ours) [:entries :bytes])))
             (sh! dir "unzip" "-q" archive "-d" theirs)
             (is (= (listing theirs) (listing ours)))
             (is (= "rwxr-xr-x" (bfs/permissions (str ours "/release/bin/tool"))))
             (is (= "rw-------" (bfs/permissions (str ours "/release/secret"))))
             (testing "with ZIP64 records forced"
               (let [z64 (str dir "/z64.zip")
                     out (str dir "/z64")]
                 (fs/create-dirs out)
                 (sh! src "zip" "-q" "-r" "-fz" z64 "release")
                 (zip/unpack! z64 out)
                 (is (= (listing theirs) (listing out)))))
             (testing "with :strip 1, as unzip -j cannot, compared by content"
               (let [out (str dir "/stripped")]
                 (fs/create-dirs out)
                 (zip/unpack! archive out {:strip 1})
                 (is (= (listing (str theirs "/release")) (listing out)))))))))))

(deftest unzip-reads-the-fixture-archives
  (z/in-temp-dir
   (fn [dir]
     (let [archive (str dir "/fixture.zip")
           bs (z/archive [{:name "d/" :mode 040755} {:name "d/a" :data "alpha" :mode 0100644}
                          {:name "b" :data "beta" :method :stored}])]
       (fs/write-bytes archive bs)
       (is (= 3 (count (zip/entries archive))))
       (if-not (tool? "unzip")
         (println "SKIPPED unzip-reads-the-fixture-archives: unzip is missing")
         (sh! dir "unzip" "-tq" archive))))))

(deftest a-link-unzip-would-create-is-refused
  (z/in-temp-dir
   (fn [dir]
     (let [archive (str dir "/link.zip")]
       (if-not (tool? "zip")
         (do (println "SKIPPED a-link-unzip-would-create-is-refused: zip is missing")
             (fs/write-bytes archive (z/archive [{:name "link" :data "/etc/passwd" :mode 0120777}])))
         (do (fs/create-sym-link (str dir "/link") "/etc/passwd")
             (sh! dir "zip" "-q" "-y" archive "link")))
       (is (= {:type ::zip/unsupported-type :entry-type :symlink}
              (select-keys (try (zip/entries archive) nil (catch clojure.lang.ExceptionInfo e (ex-data e)))
                           [:type :entry-type])))))))
