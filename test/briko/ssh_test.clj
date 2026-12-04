;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh-test
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.shell :as shell]
            [briko.ssh :as ssh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (or (ssh/refusal? e) (shell/refusal? e)) (:type (ex-data e)) [:foreign (ex-message e)]))))

(deftest destinations-are-host-or-user-at-host
  (doseq [ok ["host" "git.example.org" "10.0.0.1" "admin@host" "a.b-c_d@h-1" "user.name@h" "_h"]]
    (is (ssh/destination? ok) ok))
  (doseq [bad ["" "-oProxyCommand=x" "user@-oProxyCommand=x" "-user@host" "us er@host" "user@ho st"
               "user@" "@host" "a@b@c" "host\n" "user\t@host" "[::1]" "host:22" nil 1 :host]]
    (is (not (ssh/destination? bad)) (pr-str bad))))

(deftest the-argv-runs-unattended-and-quotes-the-remote-command
  (is (= ["ssh" "-T" "-a" "-x"
          "-o" "BatchMode=yes" "-o" "ConnectTimeout=5" "-o" "ServerAliveInterval=15" "-o" "ServerAliveCountMax=3"
          "-o" "ControlMaster=no" "-o" "ControlPath=none"
          "--" "admin@node-1" "vtysh -c 'show evpn mac vni 4208'"]
         (ssh/exec-argv "admin@node-1" ["vtysh" "-c" "show evpn mac vni 4208"])))
  (is (= ["ssh" "-T" "-a" "-x" "-q" "-F" "/home/u/.ssh/config" "-p" "2222"
          "-o" "BatchMode=yes" "-o" "ConnectTimeout=10" "-o" "ServerAliveInterval=0" "-o" "ServerAliveCountMax=4"
          "--" "node" "sudo -n true"]
         (ssh/exec-argv "node" ["sudo" "-n" "true"]
                        {:quiet? true :config "/home/u/.ssh/config" :port 2222 :connect-timeout-s 10
                         :server-alive-interval-s 0 :server-alive-count-max 4 :multiplex? true}))))

(deftest an-unknown-remote-shell-is-refused-typed
  (doseq [shell [:bash nil "posix" 1]]
    (is (= ::ssh/invalid-options (refusal #(ssh/remote-command ["ls"] shell))) (pr-str shell)))
  (is (= ::ssh/invalid-options (refusal #(ssh/remote-command [] :bash))) "the shell is checked first"))

(deftest the-remote-command-is-quoted-for-the-remote-shell
  (is (= "cat '/etc/a b' '$(id)' ';' 'it'\\''s'" (ssh/remote-command ["cat" "/etc/a b" "$(id)" ";" "it's"] :posix)))
  (is (= "'FOO=bar' id" (ssh/remote-command ["FOO=bar" "id"] :posix)) "the remote shell runs the first word as the command")
  (is (= "'if' x" (ssh/remote-command ["if" "x"] :posix)))
  (is (= "'cat' '/etc/a b' '$(id)' 'it\\'s' 'a\\\\'" (ssh/remote-command ["cat" "/etc/a b" "$(id)" "it's" "a\\"] :fish)))
  (is (= ["--" "h" "'x'"] (take-last 3 (ssh/exec-argv "h" ["x"] {:remote-shell :fish})))))

(deftest what-ssh-must-not-read-is-refused
  (doseq [bad ["-oProxyCommand=touch /tmp/x" "host -v" nil]]
    (is (= ::ssh/invalid-destination (refusal #(ssh/exec-argv bad ["true"]))) (pr-str bad)))
  (doseq [bad [[] nil "uptime" #{"uptime"}]]
    (is (= ::ssh/invalid-command (refusal #(ssh/exec-argv "h" bad))) (pr-str bad)))
  (is (= ::shell/invalid-word (refusal #(ssh/exec-argv "h" ["echo" "a\u0000b"]))))
  (doseq [opts [[] {:port 0} {:port 65536} {:port "22"} {:config ""} {:config "a\nb"} {:config 1}
                {:connect-timeout-s 0} {:server-alive-interval-s -1} {:server-alive-count-max 0}
                {:multiplex? "yes"} {:quiet? nil} {:remote-shell :csh} {:proxy-command "x"}]]
    (is (= ::ssh/invalid-options (refusal #(ssh/exec-argv "h" ["true"] opts))) (pr-str opts)))
  (testing "a refusal repeats neither the destination nor the command"
    (let [e (try (ssh/exec-argv "-osecret" ["hunter2"]) (catch clojure.lang.ExceptionInfo e e))]
      (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) "secret"))))))

;; The remote shell's view

(def ^:private hostile-word
  (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
            (gen/vector (gen/one-of [(gen/elements (map int "'\"\\$`!*?[]{}()<>|&;~=# \t\n-"))
                                     (gen/choose 1 0x7f)
                                     (gen/choose 0x80 0xd7ff)])
                        0 10)))

(deftest the-remote-shell-splits-the-command-back-into-the-argv
  ;; sshd runs the command line through `<login shell> -c`, so a local sh
  ;; reading the last argument shows what the remote host would run.
  (let [sh (some-> (fs/which "sh") str)
        result (tc/quick-check
                60
                (prop/for-all [words (gen/vector hostile-word 1 5)]
                  (let [line (last (ssh/exec-argv "h" (into ["printf" "%s\\000"] words)))
                        {:keys [exit out]} (process/run [sh "-c" line] {:timeout-ms 10000})]
                    (and (zero? (long exit))
                         (= words (vec (butlast (str/split (str out "x") #"\u0000"))))))))]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))
