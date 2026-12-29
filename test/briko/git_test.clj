;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.git-test
  (:require [babashka.fs :as fs]
            [briko.git :as git]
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

(def ^:private lookup ["git" "config" "--get" "core.sshCommand"])

(defn- lookup?
  "Whether argv asks for core.sshCommand."
  [argv]
  (= (take-last 3 lookup) (take-last 3 argv)))

(defn- runner
  "A fake answering every core.sshCommand lookup with exit 1 (not set),
   then rules."
  [& rules]
  (fake/runner (into [[lookup? {:exit 1}]] rules)))

(defn- call-of
  "The call of runner whose argv is argv."
  [runner argv]
  (some #(when (= argv (:argv %)) %) (fake/calls runner)))

(deftest a-call-runs-git-with-the-arguments-through-the-runner
  (let [r (runner [["git" "-C" "/repo" "status" "--porcelain"] {:out " M a\n"}])
        result (git/git ["-C" "/repo" "status" "--porcelain"] {:runner r :env {}})]
    (is (zero? (:exit result)))
    (is (= " M a\n" (:out result)))
    (is (= ["git" "-C" "/repo" "status" "--porcelain"] (:argv (last (fake/calls r)))))))

(deftest a-call-has-no-deadline-and-bounded-output-unless-the-caller-says-otherwise
  (let [r (runner [["git" "status"] {}])]
    (git/git ["status"] {:runner r :env {}})
    (is (= git/defaults (select-keys (:opts (call-of r ["git" "status"])) (keys git/defaults)))))
  (let [r (runner [["git" "push"] {}])]
    (git/git ["push"] {:runner r :env {} :timeout-ms 500 :max-out-bytes 8 :dir "/repo"})
    (is (= {:timeout-ms 500 :max-out-bytes 8 :dir "/repo"}
           (select-keys (:opts (call-of r ["git" "push"])) [:timeout-ms :max-out-bytes :dir])))))

(deftest stdout-to-a-file-and-inherited-stderr-drop-their-limits
  (let [dir (fs/create-temp-dir {:prefix "briko-git-test-"})
        file (str (fs/path dir "x.bundle"))
        r (runner [["git" "bundle" "create" "-" "HEAD"] {:out "bundle"}])]
    (try
      (is (zero? (:exit (git/git ["bundle" "create" "-" "HEAD"] {:runner r :env {} :out {:file file} :inherit-err? true}))))
      (let [opts (:opts (call-of r ["git" "bundle" "create" "-" "HEAD"]))]
        (is (= {:file file} (:out opts)))
        (is (true? (:inherit-err? opts))))
      (finally (fs/delete-tree dir)))))

(deftest paths-and-files-are-arguments
  (let [r (runner [["git" "-C" "/repo" "add" "--" "/repo/a"] {}])]
    (git/git ["-C" (fs/path "/repo") "add" "--" (java.io.File. "/repo/a")] {:runner r :env {}})
    (is (= ["git" "-C" "/repo" "add" "--" "/repo/a"] (:argv (last (fake/calls r)))))))

(deftest every-call-adds-the-non-interactive-variables
  (let [r (runner [["git" "fetch"] {}])
        opts (:opts (do (git/git ["fetch"] {:runner r :env {}}) (call-of r ["git" "fetch"])))]
    (is (= git/non-interactive (select-keys (:extra-env opts) (keys git/non-interactive))))
    (is (= "" (get-in opts [:extra-env "GIT_ASKPASS"])))
    (is (= "0" (get-in opts [:extra-env "GIT_TERMINAL_PROMPT"])))
    (is (= ["SSH_ASKPASS"] (:unset-env opts)))))

(deftest the-callers-variables-win
  (testing "an :extra-env value replaces the namespace's"
    (let [r (runner [["git" "fetch"] {}])]
      (git/git ["fetch"] {:runner r :env {} :extra-env {"GIT_TERMINAL_PROMPT" "1" "GIT_AUTHOR_NAME" "Ada"}})
      (is (= {"GIT_TERMINAL_PROMPT" "1" "GIT_AUTHOR_NAME" "Ada"}
             (select-keys (:extra-env (:opts (call-of r ["git" "fetch"]))) ["GIT_TERMINAL_PROMPT" "GIT_AUTHOR_NAME"])))))
  (testing "an :unset-env name is not added"
    (let [r (runner [["git" "fetch"] {}])]
      (git/git ["fetch"] {:runner r :env {} :unset-env ["LC_ALL"]})
      (let [opts (:opts (call-of r ["git" "fetch"]))]
        (is (not (contains? (:extra-env opts) "LC_ALL")))
        (is (= ["LC_ALL" "SSH_ASKPASS"] (:unset-env opts))))))
  (testing "SSH_ASKPASS the caller sets is not removed"
    (let [r (runner [["git" "fetch"] {}])]
      (git/git ["fetch"] {:runner r :env {} :extra-env {"SSH_ASKPASS" "/bin/askpass"}})
      (is (= [] (:unset-env (:opts (call-of r ["git" "fetch"]))))))))

(deftest ssh-runs-in-batch-mode-where-the-user-chose-no-ssh-command
  (let [r (runner [["git" "fetch"] {}])]
    (git/git ["fetch"] {:runner r :env {"GIT_SSH_COMMAND" "  "}})
    (is (= git/batch-ssh (get-in (call-of r ["git" "fetch"]) [:opts :extra-env "GIT_SSH_COMMAND"])))
    (is (= [lookup ["git" "fetch"]] (map :argv (fake/calls r))) "the config is asked first")))

(deftest a-users-ssh-command-in-the-environment-decides
  (doseq [env [{"GIT_SSH_COMMAND" "ssh -i key"} {"GIT_SSH" "/usr/bin/plink"}]]
    (let [r (fake/runner [[["git" "fetch"] {}]])]
      (git/git ["fetch"] {:runner r :env env})
      (is (= [["git" "fetch"]] (map :argv (fake/calls r))) "no config lookup")
      (is (not (contains? (get-in (call-of r ["git" "fetch"]) [:opts :extra-env]) "GIT_SSH_COMMAND"))))))

(deftest the-callers-ssh-command-decides
  (let [r (fake/runner [[["git" "fetch"] {}]])]
    (git/git ["fetch"] {:runner r :env {} :extra-env {"GIT_SSH_COMMAND" "ssh -F cfg"}})
    (is (= [["git" "fetch"]] (map :argv (fake/calls r))))
    (is (= "ssh -F cfg" (get-in (call-of r ["git" "fetch"]) [:opts :extra-env "GIT_SSH_COMMAND"]))))
  (testing "a caller's GIT_SSH_COMMAND outranks the environment's GIT_SSH"
    (let [r (fake/runner [[["git" "fetch"] {}]])]
      (git/git ["fetch"] {:runner r :env {"GIT_SSH" "plink"} :extra-env {"GIT_SSH_COMMAND" "ssh -F cfg"}})
      (is (= "ssh -F cfg" (get-in (call-of r ["git" "fetch"]) [:opts :extra-env "GIT_SSH_COMMAND"])))))
  (testing "a caller that unsets GIT_SSH_COMMAND gets no default"
    (let [r (fake/runner [[["git" "fetch"] {}]])]
      (git/git ["fetch"] {:runner r :env {"GIT_SSH_COMMAND" "x"} :unset-env ["GIT_SSH_COMMAND"]})
      (is (not (contains? (get-in (call-of r ["git" "fetch"]) [:opts :extra-env]) "GIT_SSH_COMMAND"))))))

(deftest a-configured-core-ssh-command-decides
  (let [argv ["git" "-C" "/repo" "--git-dir=/repo/.git" "-c" "core.sshCommand=ssh -i k" "--no-pager" "fetch" "-C"]
        lookup-argv ["git" "-C" "/repo" "--git-dir=/repo/.git" "-c" "core.sshCommand=ssh -i k" "config" "--get" "core.sshCommand"]
        r (fake/runner [[lookup-argv {:out "ssh -i k\n"}] [argv {}]])]
    (git/git (rest argv) {:runner r :env {} :dir "/work"})
    (is (= [lookup-argv argv] (map :argv (fake/calls r))) "the lookup reads the config the call reads")
    (is (= "/work" (get-in (call-of r lookup-argv) [:opts :dir])))
    (is (not (contains? (get-in (call-of r argv) [:opts :extra-env]) "GIT_SSH_COMMAND")))))

(deftest a-clone-config-value-for-core-ssh-command-decides
  (doseq [args [["-c" "core.sshCommand=ssh -i k" "u" "d"]
                ["-ccore.sshCommand=ssh -i k" "u" "d"]
                ["--config" "core.sshCommand=ssh -i k" "u" "d"]
                ["--config=core.sshCommand=ssh -i k" "u" "d"]
                ["--conf=core.sshCommand=ssh -i k" "u" "d"]
                ["-qc" "core.sshCommand=ssh -i k" "u" "d"]
                ["u" "d" "-c" "core.sshCommand=ssh -i k"]
                ["-c" "CORE.SSHCOMMAND=ssh -i k" "u" "d"]
                ["-c" "core.sshCommand=ssh -i k" "-o" "-c" "u" "d"]
                ["--recurse-submodules" "-c" "core.sshCommand=ssh -i k" "u" "d"]
                ["--no-config" "-c" "core.sshCommand=ssh -i k" "u" "d"]]]
    (testing (pr-str args)
      (let [argv (into ["git" "clone"] args)
            r (runner [argv {}])]
        (git/git (rest argv) {:runner r :env {}})
        (is (= [argv] (map :argv (fake/calls r))) "no config lookup")
        (is (not (contains? (get-in (call-of r argv) [:opts :extra-env]) "GIT_SSH_COMMAND")))))))

(deftest clone-values-that-do-not-set-core-ssh-command-keep-batch-mode
  (doseq [args [["clone" "-c" "user.name=x" "u" "d"]
                ["clone" "-c" "core.sshCommandX=y" "u" "d"]
                ["clone" "-c" "core.sshCommand" "u" "d"]
                ["clone" "u" "d" "-c"]
                ["clone" "--" "u" "d" "-c" "core.sshCommand=x"]
                ["clone" "--end-of-options" "u" "-c" "core.sshCommand=x"]
                ["clone" "-c" "core.sshCommand=x" "--no-config" "u" "d"]
                ["clone" "-c" "core.sshCommand=x" "--no-conf" "u" "d"]
                ["clone" "-b" "-ccore.sshCommand=x" "u" "d"]
                ["clone" "--depth" "-ccore.sshCommand=x" "u" "d"]
                ["clone" "--reference" "-ccore.sshCommand=x" "u" "d"]
                ["clone" "--c" "core.sshCommand=x" "u" "d"]
                ["fetch" "-c" "core.sshCommand=x"]]]
    (testing (pr-str args)
      (let [argv (into ["git"] args)
            r (runner [argv {}])]
        (git/git args {:runner r :env {}})
        (is (= git/batch-ssh (get-in (call-of r argv) [:opts :extra-env "GIT_SSH_COMMAND"])))))))

(deftest a-variable-the-call-unsets-does-not-choose-the-ssh-command
  (doseq [opts [{:env {"GIT_SSH" "/x"}}
                {:env {} :extra-env {"GIT_SSH" "/x"}}]]
    (testing (pr-str opts)
      (let [r (runner [["git" "fetch"] {}])]
        (git/git ["fetch"] (assoc opts :runner r :unset-env ["GIT_SSH"]))
        (let [{:keys [extra-env unset-env]} (:opts (call-of r ["git" "fetch"]))]
          (is (= git/batch-ssh (get extra-env "GIT_SSH_COMMAND")))
          (is (not (contains? extra-env "GIT_SSH")))
          (is (some #{"GIT_SSH"} unset-env)))))))

(deftest a-lookup-that-cannot-answer-keeps-batch-mode
  (doseq [answer [(fake/not-launched) (fake/timed-out) {:exit 128}]]
    (let [r (fake/runner [[lookup answer] [["git" "fetch"] {}]])]
      (git/git ["fetch"] {:runner r :env {}})
      (is (= git/batch-ssh (get-in (call-of r ["git" "fetch"]) [:opts :extra-env "GIT_SSH_COMMAND"]))))))

(deftest the-lookup-carries-none-of-the-calls-stdin-or-callbacks
  (let [r (runner [["git" "hash-object" "--stdin"] {}])
        started (atom 0)]
    (git/git ["hash-object" "--stdin"] {:runner r :env {} :in "x" :on-start (fn [_] (swap! started inc))})
    (is (nil? (get-in (call-of r lookup) [:opts :in])))
    (is (= 1 @started))))

(deftest git!-returns-stdout-as-it-came
  (let [r (runner [["git" "ls-files" "-z"] {:out " a \u0000b\u0000"}])]
    (is (= " a \u0000b\u0000" (git/git! ["ls-files" "-z"] {:runner r :env {}})))))

(def ^:private token-url
  "A URL carrying a dummy password, assembled so that secret scanners do
   not read the source as a leak."
  (str "https://user" ":" "tok3n@example.org"))

(deftest git!-throws-failed-with-the-exit-and-a-stderr-excerpt
  (let [r (runner [(constantly true) {:exit 128 :err (str "fatal: could not read from remote " token-url "\n")}])
        e (try (git/git! ["--git-dir" "/x" "fetch" (str token-url "/a")] {:runner r :env {}})
               nil
               (catch clojure.lang.ExceptionInfo e e))
        data (ex-data e)]
    (is (= ::git/failed (:type data)))
    (is (= 128 (:exit data)))
    (is (= "fetch" (:subcommand data)))
    (is (true? (:launched? data)))
    (is (str/starts-with? (:err data) "fatal: could not read"))
    (is (not (str/includes? (str (ex-message e) (pr-str (dissoc data :err))) "/a")) "the arguments are not named")))

(deftest git!-throws-failed-for-a-timeout-and-a-git-that-cannot-start
  (let [timed (ex-data (try (git/git! ["fetch"] {:runner (runner [["git" "fetch"] (fake/timed-out)]) :env {}})
                            (catch clojure.lang.ExceptionInfo e e)))
        missing (ex-data (try (git/git! ["fetch"] {:runner (fake/runner [] {:unmatched (fake/not-launched "no git")}) :env {}})
                              (catch clojure.lang.ExceptionInfo e e)))]
    (is (= {:type ::git/failed :exit 124 :timed-out? true} (select-keys timed [:type :exit :timed-out?])))
    (is (= {:type ::git/failed :exit 127 :launched? false} (select-keys missing [:type :exit :launched?])))))

(deftest git!-throws-truncated-for-cut-stdout-whatever-the-exit
  (let [r (runner [["git" "log"] {:out "abc" :out-truncated? true}])
        data (ex-data (try (git/git! ["log"] {:runner r :env {} :max-out-bytes 3})
                           (catch clojure.lang.ExceptionInfo e e)))]
    (is (= {:type ::git/truncated :subcommand "log" :max-out-bytes 3} data)))
  (let [r (runner [["git" "log"] {:out "abc" :out-truncated? true}])]
    (is (= {:type ::git/truncated :subcommand "log" :max-out-bytes (:max-out-bytes git/defaults)}
           (ex-data (try (git/git! ["log"] {:runner r :env {}}) (catch clojure.lang.ExceptionInfo e e)))))))

(deftest the-excerpt-is-bounded-and-printable
  (let [excerpt #'git/excerpt
        long-err (str (str/join (repeat 5000 "x")) "fatal: the end")]
    (is (= 2000 (count (excerpt long-err))) "2000 columns, the ellipsis included")
    (is (str/starts-with? (excerpt long-err) "…"))
    (is (str/ends-with? (excerpt long-err) "fatal: the end"))
    (is (= "ab c d \\u202E" (excerpt "  a\u001b[2Jb\nc\td\r\u202e\n"))
        "escape sequences removed, line breaks spaced, hidden code points shown")
    (is (= "" (excerpt nil)))))

(deftest the-subcommand-follows-the-leading-options
  (let [subcommand #'git/subcommand]
    (is (= "status" (subcommand ["status"])))
    (is (= "log" (subcommand ["-C" "d" "--git-dir=x" "-c" "a=b" "--no-pager" "log" "-1"])))
    (is (= "fetch" (subcommand ["--git-dir" "x" "fetch"])))
    (is (nil? (subcommand ["--version" "--"])))
    (is (nil? (subcommand [])))))

(deftest invalid-arguments-are-refused
  (doseq [[args opts] [["status" {}]
                       [nil {}]
                       [["status" 1] {}]
                       [["status" nil] {}]
                       [["status"] []]
                       [["status"] {:env {"A" 1}}]
                       [["status"] {:env "A=1"}]
                       [["status"] {:env {} :extra-env ["A" "1"]}]
                       [["status"] {:env {} :unset-env "A"}]]]
    (is (= ::git/invalid-arguments (refusal #(git/git args opts))) (pr-str args opts))
    (is (= ::git/invalid-arguments (refusal #(git/git! args opts))) (pr-str args opts))))

(deftest briko-process-refusals-pass-through
  (is (= :briko.process/invalid-options
         (refusal #(git/git ["status"] {:runner (runner) :env {} :timeout-millis 5})))))

(deftest without-env-the-process-environment-is-read
  (let [r (fake/runner [[(constantly true) {}]])]
    (is (zero? (:exit (git/git ["status"] {:runner r}))))
    (is (zero? (:exit (git/git ["status"] {:runner r :dir "/"}))))))

(deftest an-operand-cannot-be-read-as-an-option
  (is (= "main" (git/operand "main")))
  (is (= "a-b" (git/operand "a-b")))
  (is (= "refs/heads/x" (git/operand "refs/heads/x")))
  (doseq [bad ["-x" "--upload-pack=touch /tmp/x" "" nil :main 1]]
    (is (= ::git/option-like (refusal #(git/operand bad))) (pr-str bad)))
  (is (not (str/includes? (ex-message (try (git/operand "--secret") (catch clojure.lang.ExceptionInfo e e))) "secret"))))

(deftest remote-urls-read-into-host-and-path
  (doseq [[url parts] [["git@github.com:metio/briko.git" {:scheme "ssh" :user "git" :host "github.com" :port nil :path "metio/briko"}]
                       ["github.com:metio/briko" {:scheme "ssh" :user nil :host "github.com" :port nil :path "metio/briko"}]
                       ["GitHub.com:Metio/Briko/" {:scheme "ssh" :user nil :host "github.com" :port nil :path "Metio/Briko"}]
                       ["host:/srv/git/repo.git" {:scheme "ssh" :user nil :host "host" :port nil :path "srv/git/repo"}]
                       ["git@host:a:b" {:scheme "ssh" :user "git" :host "host" :port nil :path "a:b"}]
                       ["ssh://git@host.example:2222/group/sub/repo.git" {:scheme "ssh" :user "git" :host "host.example" :port 2222 :path "group/sub/repo"}]
                       ["git+ssh://host/a/b" {:scheme "ssh" :user nil :host "host" :port nil :path "a/b"}]
                       ["ssh+git://host/a/b" {:scheme "ssh" :user nil :host "host" :port nil :path "a/b"}]
                       ["ssh://host/~user/repo" {:scheme "ssh" :user nil :host "host" :port nil :path "~user/repo"}]
                       ["https://github.com/metio/briko" {:scheme "https" :user nil :host "github.com" :port nil :path "metio/briko"}]
                       ["https://oauth2@gitlab.example:8443/g/r.git/" {:scheme "https" :user "oauth2" :host "gitlab.example" :port 8443 :path "g/r"}]
                       ["https://10.0.0.1/a/b" {:scheme "https" :user nil :host "10.0.0.1" :port nil :path "a/b"}]]]
    (is (= parts (git/parse-url url)) url)))

(deftest local-urls-need-allow-local
  (doseq [url ["/srv/repo.git" "./repo" "repo" "../repo" "a/b:c" "file:///srv/repo.git" "C/x"]]
    (is (= ::git/refused-url (refusal #(git/parse-url url))) url))
  (is (= {:scheme "file" :user nil :host nil :port nil :path "/srv/repo.git"}
         (git/parse-url "/srv/repo.git" {:allow-local? true})))
  (is (= {:scheme "file" :user nil :host nil :port nil :path "/srv/repo.git"}
         (git/parse-url "file:///srv/repo.git" {:allow-local? true})))
  (is (= {:scheme "file" :user nil :host nil :port nil :path "a/b:c"}
         (git/parse-url "a/b:c" {:allow-local? true}))))

(deftest urls-that-run-a-program-or-travel-unencrypted-are-refused
  (doseq [url ["ext::sh -c touch% /tmp/pwned" "fd::17" "ext::ssh -o ProxyCommand=x host %S" "transport::https://host/a"
               "http://host/a" "git://host/a" "ftp://host/a" "ftps://host/a"
               "HTTPS://host/a" "foo://host/a" "persistent-https://host/a"
               (str "https://user" ":" "secret@host/a") (str "user" ":" "secret@host:a")]]
    (is (= ::git/refused-url (refusal #(git/parse-url url {:allow-local? true}))) url)))

(deftest malformed-urls-are-refused
  (doseq [url ["" nil :x 1 "-oProxyCommand=touch /tmp/x" "--upload-pack=x"
               "ssh://-oProxyCommand=x/a" "user@-oProxyCommand=x:a" "ssh://host:0/a" "ssh://host:65536/a"
               "ssh://host:x/a" "ssh://host/" "ssh://host" "host:" "host:/" "https:///a"
               "host:../etc" "host:a/../../b" "host:a//b" "host:./a" "host:a\u0000b" "host:a b" "host\nx:a"
               "[::1]:a" "ssh://[::1]/a" "a@b@c:x" "us er@host:a" ".host:a" "_host"]]
    (let [t (refusal #(git/parse-url url))]
      (is (contains? #{::git/invalid-url ::git/refused-url} t) (pr-str url t))
      (is (not= :no-refusal t)))))

(deftest refusals-of-urls-do-not-echo-them
  (doseq [url [(str "https://user" ":" "s3cr3t@host/a") "ext::s3cr3t" "host:s3cr3t/../x" "http://s3cr3t/a"]]
    (let [e (try (git/parse-url url) nil (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) "s3cr3t")) url))))

(deftest clone-urls-of-repository-records
  (is (= "github.com:metio/briko" (git/clone-url {:host "github.com" :path "metio/briko"})))
  (is (= "GitHub.com:metio/briko.git" (git/clone-url {:host "GitHub.com" :path "metio/briko.git"})) "kept as given")
  (is (= "https://github.com/metio/briko" (git/clone-url {:url "https://github.com/metio/briko" :host "ignored" :path "x"})))
  (is (= "/srv/upstream.git" (git/clone-url {:url "/srv/upstream.git"} {:allow-local? true})))
  (is (= ::git/refused-url (refusal #(git/clone-url {:url "/srv/upstream.git"}))))
  (is (= ::git/refused-url (refusal #(git/clone-url {:url "ext::sh -c x"} {:allow-local? true}))))
  (doseq [record [{:host "-oProxyCommand=x" :path "a/b"}
                  {:host "github.com" :path "-a/b"}
                  {:host "github.com" :path "../b"}
                  {:host "git@github.com" :path "a/b"}
                  {:host "a/b" :path "c"}
                  {:host "github.com"}
                  {:path "a/b"}
                  {}]]
    (is (= ::git/invalid-url (refusal #(git/clone-url record))) (pr-str record))))

(deftest every-refusal-type-is-listed
  (is (= #{::git/invalid-arguments ::git/failed ::git/truncated ::git/option-like ::git/invalid-url ::git/refused-url
           ::git/not-a-repository ::git/unexpected-output}
         git/refusal-types))
  (is (git/refusal? (try (git/operand "-x") (catch clojure.lang.ExceptionInfo e e))))
  (is (not (git/refusal? (ex-info "other" {:type ::other}))))
  (is (not (git/refusal? (Exception. "plain")))))
