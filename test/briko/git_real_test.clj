;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.git-real-test
  "Runs the real git once for what the fake cannot prove: that git reads
   the arguments and the variables briko.git passes as intended. Each test
   reads a config of its own, never the host's."
  (:require [babashka.fs :as fs]
            [briko.git :as git]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- in-temp-dir
  "Calls f with a fresh directory and the options of a git call that
   reads no system or global config, and deletes the directory after."
  [f]
  (let [dir (str (fs/canonicalize (fs/create-temp-dir {:prefix "briko-git-test-"})))]
    (try
      (f dir {:dir dir
              :env {}
              :extra-env {"GIT_CONFIG_NOSYSTEM" "1" "GIT_CONFIG_GLOBAL" "/dev/null"}})
      (finally (fs/delete-tree dir)))))

(defn- script!
  "Writes an executable shell script named name into dir that appends its
   arguments, one per line, to the file log in dir and exits with exit."
  [dir name exit]
  (let [path (str (fs/path dir name))]
    (spit path (str "#!/bin/sh\nfor a in \"$@\"; do printf '%s\\n' \"$a\"; done >> \"" dir "/log\"\nexit " exit "\n"))
    (fs/set-posix-file-permissions path "rwxr-xr-x")
    path))

(defn- refusal-data
  "The data of the ex-info (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest git-reads-the-arguments-and-returns-stdout
  (in-temp-dir
   (fn [dir opts]
     (git/git! ["init" "--quiet" "--initial-branch=main"] opts)
     (spit (str (fs/path dir "-n")) "x\n")
     (git/git! ["add" "--" "-n"] opts)
     (git/git! ["-c" "user.name=briko" "-c" "user.email=briko@example.org" "commit" "--quiet" "--message=first"] opts)
     (is (re-matches #"[0-9a-f]{40}\n" (git/git! ["rev-parse" "HEAD"] opts)))
     (is (= "-n\u0000" (git/git! ["ls-files" "-z"] opts)) "a path after -- is a path, though it starts with -")
     (is (= ::git/truncated (:type (refusal-data #(git/git! ["rev-parse" "HEAD"] (assoc opts :max-out-bytes 8))))))
     (let [data (refusal-data #(git/git! ["rev-parse" "--verify" "--quiet" "no-such-ref"] opts))]
       (is (= {:type ::git/failed :exit 1 :subcommand "rev-parse"} (select-keys data [:type :exit :subcommand])))))))

(deftest git-sees-the-non-interactive-variables
  (in-temp-dir
   (fn [_ opts]
     (is (= ":\n" (git/git! ["var" "GIT_EDITOR"] opts)))
     (is (= "cat\n" (git/git! ["var" "GIT_PAGER"] opts)))
     (is (str/starts-with? (:err (git/git ["no-such-command"] opts)) "git: 'no-such-command' is not a git command")
         "LC_ALL=C keeps the messages in English"))))

(deftest no-askpass-program-runs-and-git-fails-instead-of-prompting
  (in-temp-dir
   (fn [dir opts]
     (let [askpass (script! dir "askpass" 0)
           fill (fn [o] (git/git ["-c" (str "core.askPass=" askpass) "-c" "credential.helper=" "credential" "fill"]
                                 (assoc o :in "protocol=https\nhost=example.org\n\n")))
           result (fill (assoc-in opts [:extra-env "SSH_ASKPASS"] askpass))]
       (is (= 128 (:exit result)))
       (is (str/includes? (:err result) "terminal prompts disabled"))
       (is (not (fs/exists? (fs/path dir "log"))) "neither core.askPass nor SSH_ASKPASS ran")
       (testing "positive control: the same call with the caller's GIT_ASKPASS runs it"
         (is (zero? (:exit (fill (assoc-in opts [:extra-env "GIT_ASKPASS"] askpass)))))
         (is (fs/exists? (fs/path dir "log"))))))))

(deftest ssh-runs-in-batch-mode-unless-core-ssh-command-says-otherwise
  (in-temp-dir
   (fn [dir opts]
     (let [bin (str (fs/create-dirs (fs/path dir "bin")))
           _ (script! dir "bin/ssh" 1)
           other (script! dir "other-ssh" 1)
           opts (assoc-in opts [:extra-env "PATH"] (str bin ":" (System/getenv "PATH")))
           log (str (fs/path dir "log"))
           logged (fn [] (let [lines (str/split-lines (slurp log))] (fs/delete log) lines))]
       (git/git ["ls-remote" "ssh://example.invalid/a/b"] opts)
       (is (= ["-o" "BatchMode=yes"] (take 2 (logged))) "the default ssh command")
       (git/git ["-c" (str "core.sshCommand=" other) "ls-remote" "ssh://example.invalid/a/b"] opts)
       (is (not-any? #{"BatchMode=yes"} (logged)) "core.sshCommand on the command line")
       (git/git ["clone" "ssh://example.invalid/a/b" "c" "-c" (str "core.sshCommand=" other)] opts)
       (is (not-any? #{"BatchMode=yes"} (logged)) "core.sshCommand among clone's own config values")
       (git/git ["clone" "-c" (str "core.sshCommand=" other) "--no-config" "ssh://example.invalid/a/b" "c"] opts)
       (is (= ["-o" "BatchMode=yes"] (take 2 (logged))) "--no-config drops clone's earlier values")
       (git/git! ["init" "--quiet"] opts)
       (git/git! ["config" "core.sshCommand" other] opts)
       (git/git ["ls-remote" "ssh://example.invalid/a/b"] opts)
       (is (not-any? #{"BatchMode=yes"} (logged)) "core.sshCommand of the repository in :dir")))))
