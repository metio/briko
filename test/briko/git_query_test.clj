;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.git-query-test
  "The read-only queries of briko.git against briko.process.fake: the
   argv each one runs, how it reads each exit, and what it refuses."
  (:require [briko.git :as git]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(defn- refusal-data
  "The data and message of the ex-info (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (assoc (ex-data e) :message (ex-message e)))))

(def ^:private id-1 (str/join (repeat 40 "a")))
(def ^:private id-256 (str/join (repeat 64 "b")))

(def ^:private not-a-repository
  {:exit 128 :err "fatal: not a git repository (or any of the parent directories): .git\n"})

(defn- answering
  "A fake answering every call with response, and the options of a query
   through it."
  [response]
  (let [r (fake/runner [[(constantly true) response]])]
    [r {:runner r :env {}}]))

(defn- only-call
  "The one call r recorded."
  [r]
  (let [calls (fake/calls r)]
    (is (= 1 (count calls)) "a query runs git once, without a core.sshCommand lookup")
    (first calls)))

(deftest rev-runs-rev-parse-verify-with-the-revision-after-end-of-options
  (let [[r opts] (answering {:out (str id-1 "\n")})]
    (is (= id-1 (git/rev "/repo" "HEAD" opts)))
    (is (= ["git" "-C" "/repo" "rev-parse" "--verify" "--quiet" "--end-of-options" "HEAD"] (:argv (only-call r)))))
  (testing "a SHA-256 object id"
    (let [[_ opts] (answering {:out (str id-256 "\n")})]
      (is (= id-256 (git/rev "/repo" "HEAD" opts))))))

(deftest a-revision-starting-with-a-dash-stays-an-operand
  (doseq [spec ["-x" "--all" "--output=/tmp/x" "-"]]
    (let [[r opts] (answering {:exit 1})]
      (is (nil? (git/rev "/repo" spec opts)))
      (let [argv (:argv (only-call r))]
        (is (= spec (last argv)))
        (is (= "--end-of-options" (last (butlast argv))))))
    (let [[r opts] (answering {:exit 1})]
      (is (false? (git/ancestor? "/repo" spec "main" opts)))
      (is (= ["--end-of-options" spec "main"] (take-last 3 (:argv (only-call r))))))))

(deftest rev-reads-exit-1-as-no-object
  (let [[_ opts] (answering {:exit 1})]
    (is (nil? (git/rev "/repo" "no-such-ref" opts)))))

(deftest a-query-tells-no-repository-from-other-failures
  (let [[_ opts] (answering not-a-repository)]
    (doseq [f [#(git/rev "/x" "HEAD" opts)
               #(git/current-branch "/x" opts)
               #(git/common-dir "/x" opts)
               #(git/ancestor? "/x" "a" "b" opts)
               #(git/changes "/x" opts)
               #(git/clean? "/x" opts)
               #(git/tracked? "/x" "a" opts)]]
      (is (= ::git/not-a-repository (refusal f)))))
  (testing "another exit 128, such as a repository of another owner, is a failure"
    (let [[_ opts] (answering {:exit 128 :err "fatal: detected dubious ownership in repository at '/x'\n"})]
      (doseq [f [#(git/rev "/x" "HEAD" opts) #(git/work-tree? "/x" opts) #(git/tracked? "/x" "a" opts)]]
        (is (= ::git/failed (refusal f))))))
  (testing "an exit git does not document as no is a failure, whatever the query"
    (let [[_ opts] (answering {:exit 2 :err "boom"})]
      (doseq [f [#(git/rev "/x" "HEAD" opts)
                 #(git/current-branch "/x" opts)
                 #(git/ancestor? "/x" "a" "b" opts)
                 #(git/tracked? "/x" "a" opts)]]
        (is (= ::git/failed (refusal f))))))
  (testing "exit 1 is a failure for the queries without a no"
    (let [[_ opts] (answering {:exit 1})]
      (is (= ::git/failed (refusal #(git/common-dir "/x" opts))))
      (is (= ::git/failed (refusal #(git/changes "/x" opts))))
      (is (= ::git/failed (refusal #(git/work-tree? "/x" opts)))))))

(deftest a-timeout-or-a-missing-git-is-a-failure-never-a-no
  (doseq [response [(fake/timed-out) (fake/not-launched "no such file")]]
    (let [[_ opts] (answering response)]
      (is (= ::git/failed (refusal #(git/rev "/x" "HEAD" opts))))
      (is (= ::git/failed (refusal #(git/work-tree? "/x" opts))))
      (is (= ::git/failed (refusal #(git/ancestor? "/x" "a" "b" opts)))))))

(deftest a-failure-names-the-subcommand-and-a-printable-excerpt-of-stderr
  (let [[_ opts] (answering {:exit 2 :err (str "bad\u001b[31m thing\n" (str/join (repeat 5000 "y")))})
        data (refusal-data #(git/rev "/x" "HEAD" opts))]
    (is (= "rev-parse" (:subcommand data)))
    (is (= 2 (:exit data)))
    (is (not (str/includes? (:err data) "\u001b")))
    (is (<= (count (:err data)) 2001))
    (is (not (str/includes? (:message data) "HEAD")) "the revision is not echoed")))

(deftest an-answer-of-the-wrong-shape-is-refused
  (doseq [out ["" "abc\n" id-1 (str id-1 "\nextra\n") (str (str/upper-case id-1) "\n")]]
    (let [[_ opts] (answering {:out out})]
      (is (= ::git/unexpected-output (refusal #(git/rev "/x" "HEAD" opts))) (pr-str out))))
  (doseq [out ["main\n" "refs/heads/\n" "refs/tags/v1\n" "refs/heads/main"]]
    (let [[_ opts] (answering {:out out})]
      (is (= ::git/unexpected-output (refusal #(git/current-branch "/x" opts))) (pr-str out))))
  (doseq [out ["relative/.git\n" "\n" "/abs/.git"]]
    (let [[_ opts] (answering {:out out})]
      (is (= ::git/unexpected-output (refusal #(git/common-dir "/x" opts))) (pr-str out))))
  (doseq [out ["yes\n" "true" ""]]
    (let [[_ opts] (answering {:out out})]
      (is (= ::git/unexpected-output (refusal #(git/work-tree? "/x" opts))) (pr-str out)))))

(deftest a-truncated-answer-is-refused
  (let [[_ opts] (answering {:out (str id-1 "\n") :out-truncated? true})]
    (is (= ::git/truncated (refusal #(git/rev "/x" "HEAD" opts)))))
  (let [[_ opts] (answering {:out " M a\u0000" :out-truncated? true})]
    (is (= ::git/truncated (refusal #(git/changes "/x" opts)))))
  (testing "tracked? reads the exit alone, so a long listing of a directory is no refusal"
    (let [[_ opts] (answering {:out "a\u0000" :out-truncated? true})]
      (is (true? (git/tracked? "/x" "dir" opts))))))

(deftest current-branch-reads-the-full-ref
  (let [[r opts] (answering {:out "refs/heads/feature/x\n"})]
    (is (= "feature/x" (git/current-branch "/repo" opts)))
    (is (= ["git" "-C" "/repo" "symbolic-ref" "--quiet" "HEAD"] (:argv (only-call r)))))
  (let [[_ opts] (answering {:out "refs/heads/v1.0\n"})]
    (is (= "v1.0" (git/current-branch "/repo" opts))))
  (testing "exit 1 is a detached HEAD"
    (let [[_ opts] (answering {:exit 1})]
      (is (nil? (git/current-branch "/repo" opts))))))

(deftest common-dir-returns-the-absolute-path-git-writes
  (let [[r opts] (answering {:out "/home/u/repo with space/.git\n"})]
    (is (= "/home/u/repo with space/.git" (git/common-dir "/repo" opts)))
    (is (= ["git" "-C" "/repo" "rev-parse" "--path-format=absolute" "--git-common-dir"] (:argv (only-call r))))))

(deftest work-tree-reads-true-false-and-no-repository
  (let [[r opts] (answering {:out "true\n"})]
    (is (true? (git/work-tree? "/repo" opts)))
    (is (= ["git" "-C" "/repo" "rev-parse" "--is-inside-work-tree"] (:argv (only-call r)))))
  (let [[_ opts] (answering {:out "false\n"})]
    (is (false? (git/work-tree? "/repo/.git" opts))))
  (let [[_ opts] (answering not-a-repository)]
    (is (false? (git/work-tree? "/tmp" opts)))))

(deftest ancestor-reads-exit-0-and-1
  (let [[r opts] (answering {})]
    (is (true? (git/ancestor? "/repo" "a" "b" opts)))
    (is (= ["git" "-C" "/repo" "merge-base" "--is-ancestor" "--end-of-options" "a" "b"] (:argv (only-call r)))))
  (let [[_ opts] (answering {:exit 1})]
    (is (false? (git/ancestor? "/repo" "a" "b" opts))))
  (let [[_ opts] (answering {:exit 128 :err "fatal: Not a valid object name a\n"})]
    (is (= ::git/failed (refusal #(git/ancestor? "/repo" "a" "b" opts))))))

(deftest changes-reads-nul-separated-porcelain
  (let [[r opts] (answering {:out (str " M a b.txt\u0000"
                                       "R  new\nname\u0000old name\u0000"
                                       "C  copy\u0000orig\u0000"
                                       "?? \"quoted\"\u0000"
                                       "A  -n\u0000")})]
    (is (= [{:status " M" :path "a b.txt"}
            {:status "R " :path "new\nname" :from "old name"}
            {:status "C " :path "copy" :from "orig"}
            {:status "??" :path "\"quoted\""}
            {:status "A " :path "-n"}]
           (git/changes "/repo" opts)))
    (is (= ["git" "-C" "/repo" "status" "--porcelain=v1" "-z" "--renames" "--untracked-files=all"]
           (:argv (only-call r)))))
  (let [[_ opts] (answering {:out ""})]
    (is (= [] (git/changes "/repo" opts)))
    (is (true? (git/clean? "/repo" opts))))
  (let [[_ opts] (answering {:out "?? x\u0000"})]
    (is (false? (git/clean? "/repo" opts)))))

(deftest changes-passes-its-own-options-as-flags-and-not-to-the-process
  (doseq [[untracked flag] [[:all "--untracked-files=all"] [:normal "--untracked-files=normal"] [:no "--untracked-files=no"]]]
    (let [[r opts] (answering {:out ""})]
      (git/changes "/repo" (assoc opts :untracked untracked :ignored? true))
      (let [{:keys [argv] popts :opts} (only-call r)]
        (is (= [flag "--ignored=matching"] (take-last 2 argv)))
        (is (not-any? #(contains? popts %) [:untracked :ignored?])))))
  (let [[r opts] (answering {:out ""})]
    (git/changes "/repo" opts)
    (is (= (:max-out-bytes git/defaults) (:max-out-bytes (:opts (only-call r)))))))

(deftest changes-refuses-malformed-records
  (doseq [out [" M a" "XY a\u0000" " Ma\u0000" "M\u0000" "R  new\u0000" "R  new\u0000\u0000" "\u0000"]]
    (let [[_ opts] (answering {:out out})]
      (is (= ::git/unexpected-output (refusal #(git/changes "/repo" opts))) (pr-str out)))))

(deftest changes-refuses-unknown-option-values
  (let [[r opts] (answering {:out ""})]
    (is (= ::git/invalid-arguments (refusal #(git/changes "/repo" (assoc opts :untracked :some)))))
    (is (= ::git/invalid-arguments (refusal #(git/changes "/repo" (assoc opts :untracked "all")))))
    (is (= ::git/invalid-arguments (refusal #(git/changes "/repo" (assoc opts :ignored? "yes")))))
    (is (empty? (fake/calls r)))))

(deftest tracked-passes-the-path-after-a-double-dash
  (doseq [path ["a b" "-n" "*" ":(glob)**" "line\nbreak"]]
    (let [[r opts] (answering {:out (str path "\u0000")})]
      (is (true? (git/tracked? "/repo" path opts)))
      (is (= ["git" "-C" "/repo" "ls-files" "--error-unmatch" "-z" "--" path] (:argv (only-call r))))))
  (let [[_ opts] (answering {:exit 1 :err "error: pathspec 'x' did not match any file(s) known to git\n"})]
    (is (false? (git/tracked? "/repo" "x" opts))))
  (let [[r opts] (answering {})]
    (git/tracked? (java.io.File. "/repo") (java.nio.file.Path/of "a" (into-array String ["b"])) opts)
    (is (= ["git" "-C" "/repo" "ls-files" "--error-unmatch" "-z" "--" "a/b"] (:argv (only-call r))))))

(deftest every-query-reads-the-repository-at-the-directory
  (let [[r opts] (answering {:out "true\n"})]
    (git/work-tree? "/repo" (assoc opts :extra-env {"X" "1"} :unset-env ["Y"]))
    (let [{popts :opts} (only-call r)]
      (is (= git/query-environment (select-keys (:extra-env popts) (keys git/query-environment))))
      (is (= git/non-interactive (select-keys (:extra-env popts) (keys git/non-interactive))))
      (is (= "1" (get-in popts [:extra-env "X"])))
      (is (every? (set (:unset-env popts)) (concat ["Y" "SSH_ASKPASS"] git/repository-variables)))
      (is (= 60000 (:timeout-ms popts)))
      (is (= 65536 (:max-out-bytes popts)))))
  (testing "the caller's :extra-env wins, and a variable it sets is not removed"
    (let [[r opts] (answering {:out "true\n"})]
      (git/work-tree? "/repo" (assoc opts :extra-env {"GIT_DIR" "/elsewhere/.git" "GIT_OPTIONAL_LOCKS" "1"}
                                     :timeout-ms 5))
      (let [{popts :opts} (only-call r)]
        (is (= "/elsewhere/.git" (get-in popts [:extra-env "GIT_DIR"])))
        (is (= "1" (get-in popts [:extra-env "GIT_OPTIONAL_LOCKS"])))
        (is (not (contains? (set (:unset-env popts)) "GIT_DIR")))
        (is (= 5 (:timeout-ms popts)))))))

(deftest queries-refuse-invalid-arguments-before-running-git
  (let [[r opts] (answering {})]
    (doseq [f [#(git/rev "" "HEAD" opts)
               #(git/rev nil "HEAD" opts)
               #(git/rev 7 "HEAD" opts)
               #(git/rev "/repo" "" opts)
               #(git/rev "/repo" nil opts)
               #(git/rev "/repo" :HEAD opts)
               #(git/rev "/repo" "a\nb" opts)
               #(git/rev "/repo" "a\u0000b" opts)
               #(git/rev "/repo" (str/join (repeat 4097 "a")) opts)
               #(git/ancestor? "/repo" "a" "" opts)
               #(git/tracked? "/repo" "" opts)
               #(git/tracked? "/repo" nil opts)
               #(git/tracked? "/repo" "a\u0000b" opts)
               #(git/rev "/repo" "HEAD" [:runner r])
               #(git/changes "/repo" "opts")]]
      (is (= ::git/invalid-arguments (refusal f))))
    (is (empty? (fake/calls r))))
  (testing "a refusal does not echo the revision"
    (let [secret "refs/heads/token-abc\u0007"
          data (refusal-data #(git/rev "/repo" secret {:runner (fake/runner []) :env {}}))]
      (is (not (str/includes? (:message data) "token-abc"))))))

(deftest the-new-refusals-are-refusals
  (is (every? git/refusal? [(ex-info "" {:type ::git/not-a-repository}) (ex-info "" {:type ::git/unexpected-output})])))
