;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.git-query-real-test
  "Runs the queries of briko.git against the real git in temporary
   repositories, for what the fake cannot prove: that git answers each
   argv as the query reads it. Each test reads a config of its own, never
   the host's."
  (:require [babashka.fs :as fs]
            [briko.git :as git]
            [clojure.test :refer [deftest is testing]]))

(defn- in-temp-repo
  "Calls f with the path of a fresh repository holding one commit on
   main and the options of a query that reads no system or global
   config, and deletes the directory after."
  [f]
  (let [dir (str (fs/canonicalize (fs/create-temp-dir {:prefix "briko-git-query-test-"})))
        repo (str (fs/path dir "repo"))
        opts {:env {}
              :extra-env {"GIT_CONFIG_NOSYSTEM" "1"
                          "GIT_CONFIG_GLOBAL" "/dev/null"
                          "GIT_AUTHOR_NAME" "briko" "GIT_AUTHOR_EMAIL" "briko@example.org"
                          "GIT_COMMITTER_NAME" "briko" "GIT_COMMITTER_EMAIL" "briko@example.org"}}]
    (try
      (fs/create-dirs repo)
      (git/git! ["-C" repo "init" "--quiet" "--initial-branch=main"] opts)
      (spit (str (fs/path repo "a")) "a\n")
      (git/git! ["-C" repo "add" "--" "a"] opts)
      (git/git! ["-C" repo "commit" "--quiet" "--message=first"] opts)
      (f dir repo opts)
      (finally (fs/delete-tree dir)))))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- commit!
  "Commits everything in repo with message."
  [repo opts message]
  (git/git! ["-C" repo "add" "--all"] opts)
  (git/git! ["-C" repo "commit" "--quiet" (str "--message=" message)] opts))

(deftest rev-names-objects-and-nil-for-none
  (in-temp-repo
   (fn [_ repo opts]
     (let [head (git/rev repo "HEAD" opts)]
       (is (re-matches #"[0-9a-f]{40}" head))
       (is (= head (git/rev repo "main" opts)))
       (is (= head (git/rev repo "HEAD^{commit}" opts)))
       (is (re-matches #"[0-9a-f]{40}" (git/rev repo "HEAD^{tree}" opts)))
       (is (nil? (git/rev repo "no-such-ref" opts)))
       (is (nil? (git/rev repo "HEAD^" opts)) "the root commit has no parent")
       (testing "a revision starting with - is a name, not an option"
         (doseq [spec ["--all" "-n" "--output=x" "--git-dir"]]
           (is (nil? (git/rev repo spec opts)))
           (is (not (fs/exists? (fs/path repo "x"))))))
       (git/git! ["-C" repo "update-ref" "refs/heads/-x" head] opts)
       (is (= head (git/rev repo "refs/heads/-x" opts)))
       (is (= head (git/rev repo "-x" opts)) "a ref named -x is looked up by its name")))))

(deftest current-branch-reads-detached-and-tag-shadowed-branches
  (in-temp-repo
   (fn [_ repo opts]
     (is (= "main" (git/current-branch repo opts)))
     (git/git! ["-C" repo "tag" "v1"] opts)
     (git/git! ["-C" repo "switch" "--quiet" "-c" "v1"] opts)
     (is (= "v1" (git/current-branch repo opts)) "a branch a tag shadows reads as its name")
     (git/git! ["-C" repo "switch" "--quiet" "-c" "feature/x"] opts)
     (is (= "feature/x" (git/current-branch repo opts)))
     (git/git! ["-C" repo "switch" "--quiet" "--detach"] opts)
     (is (nil? (git/current-branch repo opts)))
     (testing "a branch without commits is named"
       (let [fresh (str (fs/path repo ".." "fresh"))]
         (git/git! ["init" "--quiet" "--initial-branch=trunk" fresh] opts)
         (is (= "trunk" (git/current-branch fresh opts)))
         (is (nil? (git/rev fresh "HEAD" opts))))))))

(deftest common-dir-and-work-tree-across-worktrees-and-bare-repositories
  (in-temp-repo
   (fn [dir repo opts]
     (let [linked (str (fs/path dir "linked"))
           bare (str (fs/path dir "bare.git"))]
       (git/git! ["-C" repo "worktree" "add" "--quiet" "-b" "side" linked] opts)
       (git/git! ["clone" "--quiet" "--bare" repo bare] opts)
       (is (= (str (fs/path repo ".git")) (git/common-dir repo opts)))
       (is (= (str (fs/path repo ".git")) (git/common-dir linked opts)))
       (is (= bare (git/common-dir bare opts)))
       (is (= "side" (git/current-branch linked opts)))
       (is (true? (git/work-tree? repo opts)))
       (is (true? (git/work-tree? (str (fs/path repo)) opts)))
       (is (true? (git/work-tree? linked opts)))
       (is (false? (git/work-tree? bare opts)))
       (is (false? (git/work-tree? (str (fs/path repo ".git")) opts)))
       (let [outside (str (fs/path dir "outside"))]
         (fs/create-dirs outside)
         (is (false? (git/work-tree? outside (update opts :extra-env assoc "GIT_CEILING_DIRECTORIES" dir))))
         (is (= ::git/not-a-repository
                (refusal #(git/rev outside "HEAD" (update opts :extra-env assoc "GIT_CEILING_DIRECTORIES" dir))))))
       (is (= ::git/failed (refusal #(git/work-tree? (str (fs/path dir "missing")) opts)))
           "a directory that does not exist is a failure, not a no")))))

(deftest a-query-answers-about-its-directory-whatever-git-dir-says
  (in-temp-repo
   (fn [dir repo opts]
     (let [other (str (fs/path dir "other"))]
       (git/git! ["init" "--quiet" "--initial-branch=elsewhere" other] opts)
       (is (= "main" (git/current-branch repo (assoc opts :env {"GIT_DIR" (str (fs/path other ".git"))}))))
       (testing "the caller can still point git elsewhere through :extra-env"
         (is (= "elsewhere" (git/current-branch repo (update opts :extra-env assoc "GIT_DIR" (str (fs/path other ".git")))))))))))

(deftest ancestor-reads-history
  (in-temp-repo
   (fn [_ repo opts]
     (let [first-commit (git/rev repo "HEAD" opts)]
       (spit (str (fs/path repo "b")) "b\n")
       (commit! repo opts "second")
       (is (true? (git/ancestor? repo first-commit "HEAD" opts)))
       (is (true? (git/ancestor? repo "HEAD" "HEAD" opts)))
       (is (false? (git/ancestor? repo "HEAD" first-commit opts)))
       (is (= ::git/failed (refusal #(git/ancestor? repo "no-such-ref" "HEAD" opts))))
       (is (= ::git/failed (refusal #(git/ancestor? repo "--all" "HEAD" opts))))))))

(deftest changes-lists-renames-untracked-and-ignored-paths
  (in-temp-repo
   (fn [_ repo opts]
     (is (= [] (git/changes repo opts)))
     (is (true? (git/clean? repo opts)))
     (spit (str (fs/path repo ".gitignore")) "*.log\n")
     (commit! repo opts "ignore logs")
     (git/git! ["-C" repo "mv" "--" "a" "renamed a"] opts)
     (spit (str (fs/path repo "new\nline")) "x\n")
     (fs/create-dirs (fs/path repo "d"))
     (spit (str (fs/path repo "d" "u")) "u\n")
     (spit (str (fs/path repo "x.log")) "log\n")
     (is (= #{{:status "R " :path "renamed a" :from "a"}
              {:status "??" :path "new\nline"}
              {:status "??" :path "d/u"}}
            (set (git/changes repo opts))))
     (is (= #{{:status "R " :path "renamed a" :from "a"}
              {:status "??" :path "new\nline"}
              {:status "??" :path "d/"}}
            (set (git/changes repo (assoc opts :untracked :normal)))))
     (is (= [{:status "R " :path "renamed a" :from "a"}] (git/changes repo (assoc opts :untracked :no))))
     (is (some #{{:status "!!" :path "x.log"}} (git/changes repo (assoc opts :ignored? true))))
     (is (false? (git/clean? repo opts)))
     (testing "status.renames false in the config does not change the answer"
       (git/git! ["-C" repo "config" "status.renames" "false"] opts)
       (is (some #{{:status "R " :path "renamed a" :from "a"}} (git/changes repo opts)))))))

(deftest changes-takes-no-index-lock
  (in-temp-repo
   (fn [_ repo opts]
     (let [a (fs/path repo "a")
           index (fs/path repo ".git" "index")
           before (fs/last-modified-time index)]
       (fs/set-last-modified-time a (java.nio.file.attribute.FileTime/fromMillis (+ (System/currentTimeMillis) 5000)))
       (is (= [] (git/changes repo opts)))
       (is (= before (fs/last-modified-time index)) "the index on disk was not refreshed")
       (testing "positive control: a plain status refreshes the index"
         (git/git! ["-C" repo "status" "--porcelain"] opts)
         (is (not= before (fs/last-modified-time index))))))))

(deftest tracked-matches-paths-literally
  (in-temp-repo
   (fn [_ repo opts]
     (doseq [name ["a b" "-n" "line\nbreak"]]
       (spit (str (fs/path repo name)) "x\n"))
     (fs/create-dirs (fs/path repo "dir"))
     (spit (str (fs/path repo "dir" "f")) "f\n")
     (commit! repo opts "more")
     (spit (str (fs/path repo "*")) "star\n")
     (spit (str (fs/path repo "untracked")) "u\n")
     (doseq [p ["a" "a b" "-n" "line\nbreak" "dir" "dir/f"]]
       (is (true? (git/tracked? repo p opts)) (pr-str p)))
     (doseq [p ["*" "untracked" "?" ":(glob)*" "missing"]]
       (is (false? (git/tracked? repo p opts)) (pr-str p)))
     (is (= ::git/failed (refusal #(git/tracked? repo "../outside" opts)))))))
