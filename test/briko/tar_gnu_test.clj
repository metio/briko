;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.tar-gnu-test
  "Compares briko.tar with GNU tar, which must be on the PATH, over the
   archive formats GNU tar writes."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.digest :as digest]
            [briko.tar :as tar]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-tar-gnu-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(def ^:private long-name
  (str "release/" (str/join "/" (repeat 12 "a-rather-long-directory")) "/file.txt"))

(defn- tree!
  "A directory under dir with an executable, a plain file, a symbolic
   link, a hard link, an empty directory, a non-ASCII name and a path
   longer than a ustar name holds, and returns it."
  [dir]
  (let [src (str dir "/src")]
    (fs/create-dirs (str src "/release/bin"))
    (fs/create-dirs (str src "/release/empty"))
    (fs/create-dirs (fs/parent (str src "/" long-name)))
    (spit (str src "/release/bin/tool") "#!/bin/sh\necho tool\n")
    (fs/set-posix-file-permissions (str src "/release/bin/tool") "rwxr-xr-x")
    (spit (str src "/release/README") "read me\n")
    (spit (str src "/release/übersicht.txt") "ü\n")
    (spit (str src "/" long-name) "deep\n")
    (fs/create-sym-link (str src "/release/tool") "bin/tool")
    (fs/create-sym-link (str src "/release/bin/up") "../README")
    (fs/create-link (str src "/release/README.hard") (str src "/release/README"))
    src))

(defn- gnu-tar!
  [& args]
  (apply process/shell {:out :string :err :string} "tar" args))

(defn- snapshot
  "Every entry under dir as relative path -> [kind detail]: a link's
   target, a file's digest and executable bit."
  [dir]
  (into (sorted-map)
        (for [f (fs/glob dir "**" {:hidden true})]
          [(str (fs/relativize dir f))
           (cond
             (fs/sym-link? f) [:link (str (fs/read-link f))]
             (fs/directory? f) [:dir]
             :else [:file (digest/sha256-hex-file (str f)) (fs/executable? f)])])))

(defn- both
  "The snapshots of archive unpacked by GNU tar and by briko.tar with
   strip."
  [dir archive strip]
  (let [gnu (str dir "/gnu-" (fs/file-name archive) "-" strip)
        ours (str dir "/ours-" (fs/file-name archive) "-" strip)]
    (fs/create-dirs gnu)
    (fs/create-dirs ours)
    (gnu-tar! "--extract" "--file" archive "--directory" gnu (str "--strip-components=" strip))
    (tar/unpack! archive ours {:strip strip})
    [(snapshot gnu) (snapshot ours)]))

(deftest unpacks-like-gnu-tar
  (with-temp-dir [dir]
    (let [src (tree! dir)]
      (doseq [[name flags member strips] [["gnu.tar.gz" ["--gzip" "--format=gnu"] "release" [0 1]]
                                          ["pax.tar.gz" ["--gzip" "--format=pax"] "release" [0 1]]
                                          ["dot.tar" [] "./release" [0 1 2]]]
              :let [archive (str dir "/" name)]]
        (apply gnu-tar! (concat ["--create" "--file" archive] flags ["--directory" src member]))
        (doseq [strip strips]
          (testing (str name " with strip " strip)
            (is (tar/readable? archive))
            (let [[gnu ours] (both dir archive strip)]
              (is (seq ours))
              (is (= gnu ours)))))
        (when (= "release" member)
          (testing (str name " with strip 2, where bin/up -> ../README points above the root")
            (let [out (str dir "/ours-" name "-2")]
              (fs/create-dirs out)
              (is (= :briko.tar/escapes
                     (try (tar/unpack! archive out {:strip 2}) nil
                          (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))
      (testing "ustar, whose names hold at most 255 bytes"
        (fs/delete-tree (str src "/release/a-rather-long-directory"))
        (let [archive (str dir "/short.tar")]
          (gnu-tar! "--create" "--format=ustar" "--file" archive "--directory" src "release")
          (doseq [strip [0 1]]
            (let [[gnu ours] (both dir archive strip)]
              (is (= gnu ours)))))))))

(deftest unpacks-gnu-sparse-files-like-gnu-tar
  (with-temp-dir [dir]
    (let [src (str dir "/sparse-src")
          holes (str src "/release/holes")
          archive (str dir "/sparse.tar.gz")]
      (fs/create-dirs (fs/parent holes))
      (with-open [out (java.io.RandomAccessFile. holes "rw")]
        (doseq [at (range 0 (* 30 65536) 65536)]
          (.seek out (long at))
          (.write out (.getBytes (str "chunk at " at))))
        (.setLength out (* 31 65536)))
      (gnu-tar! "--create" "--gzip" "--format=gnu" "--sparse" "--file" archive "--directory" src "release/holes")
      (is (= :file (:type (first (tar/entries (fs/read-all-bytes archive) {:max-entry-bytes (* 4 1024 1024)})))))
      (is (seq (:sparse (first (tar/entries (fs/read-all-bytes archive))))))
      (doseq [strip [0 1]]
        (let [[gnu ours] (both dir archive strip)]
          (is (= gnu ours)))))))
