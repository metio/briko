;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.paths-find-up-test
  (:require [babashka.fs :as fs]
            [briko.fs.fake :as fake]
            [briko.paths :as paths]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- in-temp-dir
  "Calls (f dir) with a fresh private temporary directory, its real path,
   removed afterwards."
  [f]
  (let [dir (str (fs/real-path (fs/create-temp-dir {:prefix "briko-find-up-"})))]
    (try (f dir)
         (finally (fs/delete-tree dir)))))

(defn- env
  "Options naming home as the home directory and cwd as user.dir."
  [home cwd]
  {:getenv {"HOME" home}
   :getprop {"user.dir" cwd}})

(defn- refusal-type
  [f]
  (try (f) :none
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(def ^:private marker (paths/files-named [".tool.edn" ".tool.local.edn"]))

(deftest the-nearest-directory-with-a-marker-wins
  (in-temp-dir
   (fn [home]
     (let [project (str home "/p")
           deep (str project "/a/b")]
       (fs/create-dirs deep)
       (spit (str project "/.tool.edn") "{}")
       (spit (str home "/.tool.edn") "{}")
       (is (= {:dir project :files [(str project "/.tool.edn")] :refused []}
              (paths/find-up deep marker (env home "/"))))
       (spit (str deep "/.tool.local.edn") "{}")
       (is (= deep (:dir (paths/find-up deep marker (env home "/")))))
       (testing "a start that does not exist yet"
         (is (= deep (:dir (paths/find-up (str deep "/x/y") marker (env home "/"))))))
       (testing "a relative start is resolved against user.dir"
         (is (= deep (:dir (paths/find-up "a/b" marker (env home project)))))
         (is (= deep (:dir (paths/find-up "." marker (env home deep))))))))))

(deftest the-ceiling-is-tried-and-never-passed
  (in-temp-dir
   (fn [dir]
     (let [home (str dir "/home")
           deep (str home "/p/q")]
       (fs/create-dirs deep)
       (spit (str dir "/.tool.edn") "{}")
       (is (nil? (paths/find-up deep marker (env home "/"))) "above home is never searched")
       (spit (str home "/.tool.edn") "{}")
       (is (= home (:dir (paths/find-up deep marker (env home "/")))) "home itself is")
       (is (nil? (paths/find-up deep marker (assoc (env home "/") :ceiling (str home "/p")))))
       (fs/delete (str home "/.tool.edn"))
       (is (= dir (:dir (paths/find-up (str home "/p") marker (assoc (env home "/") :ceiling dir))))
           "an explicit ceiling above home")
       (is (= dir (:dir (paths/find-up deep marker (assoc (env home "/") :ceiling :root))))
           ":root walks on, up to the first directory that is not ours")))))

(deftest the-ceiling-matches-under-another-spelling
  (in-temp-dir
   (fn [dir]
     (let [real-home (str dir "/var-home/seb")
           alias (str dir "/home")]
       (fs/create-dirs real-home)
       (fs/create-dirs (str real-home "/p"))
       (fs/create-sym-link alias (str dir "/var-home"))
       (spit (str dir "/var-home/.tool.edn") "{}")
       (testing "home spelled through the link, start spelled for real"
         (is (nil? (paths/find-up (str real-home "/p") marker (env (str alias "/seb") "/")))))
       (testing "and the reverse"
         (is (nil? (paths/find-up (str alias "/seb/p") marker (env real-home "/")))))))))

(deftest a-start-outside-the-ceiling-stops-at-the-first-foreign-directory
  (testing "/tmp is shared, so nothing above a directory in it is read"
    (let [dir (str (fs/create-temp-dir {:prefix "briko-find-up-tmp-"}))]
      (try
        (let [seen (atom [])]
          (paths/find-up dir (fn [d] (swap! seen conj d) nil) {:getenv {"HOME" "/nonexistent-home"}})
          (is (= [dir] @seen) "the walk ends below /tmp"))
        (finally (fs/delete-tree dir))))))

(deftest foreign-and-writable-directories-end-the-walk
  (in-temp-dir
   (fn [home]
     (let [shared (str home "/shared")
           deep (str shared "/p")]
       (fs/create-dirs deep)
       (spit (str shared "/.tool.edn") "{}")
       (spit (str home "/.tool.edn") "{}")
       (testing "group-writable"
         (fs/set-posix-file-permissions shared "rwxrwxr-x")
         (is (nil? (paths/find-up deep marker (env home "/")))))
       (testing "world-writable"
         (fs/set-posix-file-permissions shared "rwxr-xrwx")
         (is (nil? (paths/find-up deep marker (env home "/")))))
       (fs/set-posix-file-permissions shared "rwxr-xr-x")
       (is (= shared (:dir (paths/find-up deep marker (env home "/")))))
       (testing "owned by another user"
         (let [inspect (fake/inspect {shared (fake/owned-by-other :directory)})]
           (is (nil? (paths/find-up deep marker (assoc (env home "/") :inspect inspect))))
           (testing "unless the caller turns the check off"
             (is (= shared (:dir (paths/find-up deep marker (assoc (env home "/") :inspect inspect
                                                                   :owner-check? false))))))))
       (testing "the start itself"
         (let [inspect (fake/inspect {deep (fake/owned-by-other :directory)})
               seen (atom 0)]
           (is (nil? (paths/find-up deep (fn [_] (swap! seen inc)) (assoc (env home "/") :inspect inspect))))
           (is (zero? @seen) "pred never sees a refused directory")))))))

(deftest a-start-through-a-link-keeps-its-spelling-unless-canonical
  (in-temp-dir
   (fn [home]
     (let [real (str home "/real")
           link (str home "/link")]
       (fs/create-dirs real)
       (spit (str real "/.tool.edn") "{}")
       (fs/create-sym-link link real)
       (is (= link (:dir (paths/find-up link marker (env home "/")))))
       (is (= real (:dir (paths/find-up link marker (assoc (env home "/") :canonical? true)))))))))

(deftest files-named-reports-refused-files
  (in-temp-dir
   (fn [home]
     (let [shared (str home "/.tool.edn")
           local (str home "/.tool.local.edn")]
       (spit shared "{}")
       (spit local "{}")
       (fs/set-posix-file-permissions local "rw-r--rw-")
       (is (= {:dir home :files [shared] :refused [{:file local :problem :world-writable}]}
              (paths/find-up home marker (env home "/"))))
       (testing "a file owned by another user"
         (let [inspect (fake/inspect {shared (fake/owned-by-other :file "rw-r--r--")})]
           (is (= [{:file shared :problem :foreign-owner} {:file local :problem :world-writable}]
                  (:refused ((paths/files-named [".tool.edn" ".tool.local.edn"] {:inspect inspect}) home))))))
       (testing "a link to a file is judged by the file"
         (let [target (str home "/target.edn")]
           (fs/delete local)
           (spit target "{}")
           (fs/create-sym-link local target)
           (is (= [shared local] (:files (marker home))))))
       (testing "a directory with the name is no marker"
         (let [d (str home "/d")]
           (fs/create-dirs (str d "/.tool.edn"))
           (is (nil? (marker d)))))))))

(deftest refusals
  (is (= ::paths/invalid-input (refusal-type #(paths/find-up "" marker))))
  (is (= ::paths/invalid-input (refusal-type #(paths/find-up "/" 3 {:getenv {} :getprop {}}))))
  (is (= ::paths/invalid-options (refusal-type #(paths/find-up "/" marker {:ceiling 3}))))
  (is (= ::paths/invalid-options (refusal-type #(paths/find-up "/" marker {:owner-check? :yes}))))
  (is (= ::paths/invalid-options (refusal-type #(paths/find-up "/" marker {:inspect {}}))))
  (is (= ::paths/invalid-options (refusal-type #(paths/find-up "/" marker {:unknown 1}))))
  (is (= ::paths/no-home (refusal-type #(paths/find-up "/" marker {:getenv {} :getprop {}}))))
  (is (= ::paths/invalid-input (refusal-type #(paths/find-up "rel" marker {:getenv {"HOME" "/h"} :getprop {}}))))
  (doseq [names [[] ["a/b"] [".."] [""] "x" nil]]
    (is (= ::paths/invalid-input (refusal-type #(paths/files-named names))))))

(deftest find-up-never-answers-above-the-ceiling
  (is (:pass?
       (tc/quick-check
        30
        (prop/for-all [depth (gen/choose 0 5)
                       ceiling-at (gen/choose 0 5)
                       marker-at (gen/choose 0 6)]
          (in-temp-dir
           (fn [root]
             (let [dirs (vec (reductions (fn [p i] (str p "/d" i)) root (range depth)))
                   start (peek dirs)
                   ceiling (nth dirs (min ceiling-at depth))
                   marked (nth dirs (min marker-at depth))]
               (fs/create-dirs start)
               (spit (str marked "/.tool.edn") "{}")
               (let [found (:dir (paths/find-up start marker {:getenv {"HOME" ceiling} :getprop {}}))]
                 (if (str/starts-with? (str marked "/") (str ceiling "/"))
                   (= marked found)
                   (nil? found)))))))))))
