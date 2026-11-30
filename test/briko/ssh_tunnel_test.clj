;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh-tunnel-test
  "The ssh argv, and opening, closing and holding a forward with
   briko.process.fake standing in for ssh. One test forwards through a
   real sshd started for it on loopback, and is skipped with a SKIPPED
   line where sshd or ssh-keygen is missing."
  (:require [babashka.fs :as fs]
            [briko.net.fake :as net-fake]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [briko.ssh-sign :as ssh-sign]
            [briko.ssh-tunnel :as tunnel]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.io BufferedReader InputStreamReader PrintWriter)
           (java.net InetAddress InetSocketAddress ServerSocket Socket)))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(defn- thrown
  "The ex-info (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- holds?
  "Whether the property holds for n trials, reporting the shrunk failure."
  [n property]
  (let [result (tc/quick-check n property)]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (fs/create-temp-dir {:prefix "briko-ssh-tunnel-test-"})]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(def ^:private forge {:ssh "admin@git.example.org" :target "localhost:443"})

(def ^:private fixed-options
  ["ssh" "-N" "-a" "-x"
   "-o" "BatchMode=yes" "-o" "ExitOnForwardFailure=yes"
   "-o" "ServerAliveInterval=15" "-o" "ServerAliveCountMax=3"
   "-o" "ControlMaster=no" "-o" "ControlPath=none"])

(defn- forwarded-port
  "The local port of the `-L` argument of an ssh argv."
  [argv]
  (parse-long (second (str/split (second (drop-while #(not= "-L" %) argv)) #":"))))

(defn- accepting
  "A fake response for ssh that accepts on the port its argv forwards."
  [argv _]
  {:ports #{(forwarded-port argv)}})

(defn- recording
  "A Runner that starts programs through runner and conjes :close onto
   the atom log each time a program is closed."
  [runner log]
  (reify process/Runner
    (-run [_ argv opts] (process/-run runner argv opts))
    (-start [_ argv opts]
      (let [p (process/-start runner argv opts)]
        (reify process/Program
          (-pid [_] (process/-pid p))
          (-alive? [_] (process/-alive? p))
          (-exit [_] (process/-exit p))
          (-output [_] (process/-output p))
          (-watch [_ stream pattern matched] (process/-watch p stream pattern matched))
          (-accepts? [_ host port timeout-ms] (process/-accepts? p host port timeout-ms))
          (-close [_] (swap! log conj :close) (process/-close p)))))))

;; The command

(deftest the-forward-binds-loopback-only-and-takes-no-option-from-the-tunnel
  (is (= (into fixed-options ["-L" "127.0.0.1:4711:localhost:443" "--" "admin@git.example.org"])
         (tunnel/command forge 4711)))
  (testing "the SSH port"
    (is (= (into fixed-options ["-p" "2222" "-L" "127.0.0.1:4711:localhost:443" "--" "admin@git.example.org"])
           (tunnel/command (assoc forge :ssh-port 2222) 4711))))
  (testing "hosts, addresses and IPv6 targets"
    (is (= ["-L" "127.0.0.1:1:[::1]:8080" "--" "bastion"]
           (take-last 4 (tunnel/command {:ssh "bastion" :target "[::1]:8080"} 1)))
        "the -L, -- and destination close the argv")
    (is (= "127.0.0.1:65535:10.0.0.7:22" (nth (tunnel/command {:ssh "u_1@10.0.0.1" :target "10.0.0.7:22"} 65535) (inc (count fixed-options)))))))

(deftest a-tunnel-that-could-inject-an-option-is-refused
  (doseq [ssh [nil "" " " "-oProxyCommand=touch /tmp/x" "-v" "user@-oProxyCommand=x" "-user@host"
               "user@" "@host" "a b" "host\n" "host\u0000" "ssh://host" "a@b@c" "host name" :host]]
    (is (= ::tunnel/invalid-tunnel (refusal #(tunnel/command (assoc forge :ssh ssh) 4711))) (pr-str ssh)))
  (doseq [target [nil "" "localhost" "-oProxyCommand=x:22" "localhost:0" "localhost:65536" "localhost:22:33"
                  "localhost:http" "[::1]" "[x]:22" "[::1]:0" ":22" "a b:22" "local\nhost:22" 443]]
    (is (= ::tunnel/invalid-tunnel (refusal #(tunnel/command (assoc forge :target target) 4711))) (pr-str target)))
  (doseq [ssh-port [0 65536 "22" -1 2.0]]
    (is (= ::tunnel/invalid-tunnel (refusal #(tunnel/command (assoc forge :ssh-port ssh-port) 4711))) (pr-str ssh-port)))
  (testing "ssh options are not a tunnel key"
    (is (= ::tunnel/invalid-tunnel (refusal #(tunnel/command (assoc forge :ssh-options ["-o" "ProxyCommand=x"]) 4711)))))
  (testing "not a map"
    (doseq [t [nil "admin@host" [:ssh "h"]]]
      (is (= ::tunnel/invalid-tunnel (refusal #(tunnel/command t 4711))) (pr-str t))))
  (testing "the local port"
    (doseq [port [nil 0 65536 "4711" 47.11]]
      (is (= ::tunnel/invalid-options (refusal #(tunnel/command forge port))) (pr-str port)))))

(def ^:private untrusted-string
  (gen/one-of [gen/string
               gen/string-ascii
               (gen/fmap #(str "-" %) gen/string-alphanumeric)
               (gen/fmap (fn [[u h]] (str u "@" h)) (gen/tuple gen/string-ascii gen/string-ascii))
               (gen/fmap (fn [[h p]] (str h ":" p)) (gen/tuple gen/string-ascii gen/nat))
               (gen/elements ["-oProxyCommand=x" "localhost:22" "admin@git.example.org" "[::1]:443"
                              "-L" "--" "x -o y" "h:22\n-oX"])]))

(deftest no-untrusted-tunnel-reaches-ssh-as-an-option
  (holds? 2000
          (prop/for-all [ssh untrusted-string
                         target untrusted-string]
            (let [argv (try (tunnel/command {:ssh ssh :target target} 4711)
                            (catch clojure.lang.ExceptionInfo e
                              (if (= ::tunnel/invalid-tunnel (:type (ex-data e))) ::refused (throw e))))]
              (or (= ::refused argv)
                  (and (= fixed-options (take (count fixed-options) argv))
                       (= ["-L" (str "127.0.0.1:4711:" target) "--" ssh] (drop (count fixed-options) argv))
                       (not (str/starts-with? ssh "-"))
                       (not (str/starts-with? target "-"))
                       (not-any? #(re-find #"[\s\p{Cc}]" %) argv)))))))

(deftest connect-to-reaches-the-local-end
  (is (= {:connect-to {:host "127.0.0.1" :port 4711}} (tunnel/connect-to 4711)))
  (is (= {} (tunnel/connect-to nil))))

;; Opening, with a fake ssh

(deftest open-forwards-a-free-loopback-port-until-closed
  (let [log (atom [])
        runner (fake/runner [[#(= "ssh" (first %)) accepting]])
        t (tunnel/open forge {:runner (recording runner log) :settle-ms 0})
        [call :as calls] (fake/calls runner)]
    (is (= 1 (count calls)))
    (is (= :start (:op call)))
    (is (= (tunnel/command forge (:port t)) (:argv call)))
    (is (process/alive? (:process t)))
    (is (= 137 (tunnel/close t)))
    (is (= [:close] @log))
    (is (not (process/alive? (:process t))))
    (testing "a second close does nothing"
      (is (= 137 (tunnel/close t))))))

(deftest a-refused-login-fails-at-once-with-the-end-of-stderr
  (let [runner (fake/runner [[#(= "ssh" (first %))
                              {:exit 255 :err "Warning: Permanently added host.\r\nadmin@git.example.org: Permission denied (publickey).\r\n"}]])
        e (thrown #(tunnel/open forge {:runner runner}))]
    (is (= ::tunnel/exited (:type (ex-data e))))
    (is (tunnel/refusal? e))
    (is (= "ssh admin@git.example.org ended before forwarding localhost:443: admin@git.example.org: Permission denied (publickey)."
           (ex-message e)))
    (is (= 255 (:exit (ex-data e))))
    (is (str/includes? (:err (ex-data e)) "Permanently added"))
    (is (= 1 (count (fake/calls runner))) "a refused login is not repeated")))

(deftest a-banner-reaches-the-message-printable
  (let [runner (fake/runner [[#(= "ssh" (first %)) {:exit 255 :err "\u001b]0;owned\u0007\u001b[31mdenied\u202e\n"}]])
        message (ex-message (thrown #(tunnel/open forge {:runner runner})))]
    (is (str/ends-with? message ": denied\\u202E") "escape sequences removed, hidden code points shown")
    (is (not (re-find #"[\p{Cc}\p{Cf}]" message))))
  (testing "a long line is cut"
    (let [runner (fake/runner [[#(= "ssh" (first %)) {:exit 255 :err (str/join (repeat 5000 "x"))}]])
          message (ex-message (thrown #(tunnel/open forge {:runner runner})))]
      (is (< (count message) 400)))))

(deftest a-missing-ssh-is-an-exit
  (let [runner (fake/runner [[#(= "ssh" (first %)) (fake/not-launched "could not run the program: ssh: not found")]])
        e (thrown #(tunnel/open forge {:runner runner}))]
    (is (= ::tunnel/exited (:type (ex-data e))))
    (is (= 127 (:exit (ex-data e))))
    (is (str/ends-with? (ex-message e) "localhost:443: could not run the program: ssh: not found"))))

(defn- losing
  "A fake response function for ssh that loses the bind race the first n
   times and accepts afterwards."
  [n]
  (let [tries (atom 0)]
    (fn [argv opts]
      (if (<= (swap! tries inc) n)
        {:exit 255 :err (str "bind [127.0.0.1]:" (forwarded-port argv) ": Address already in use\r\n"
                             "channel_setup_fwd_listener_tcpip: cannot listen to port: " (forwarded-port argv) "\r\n"
                             "Could not request local forwarding.\r\n")}
        (accepting argv opts)))))

(deftest a-lost-bind-race-is-retried-on-a-fresh-port
  (let [runner (fake/runner [[#(= "ssh" (first %)) (losing 2)]])
        t (tunnel/open forge {:runner runner :settle-ms 0})
        calls (fake/calls runner)]
    (is (= 3 (count calls)))
    (is (= (forwarded-port (:argv (last calls))) (:port t)))
    (tunnel/close t)))

(deftest a-bind-race-lost-three-times-fails
  (let [runner (fake/runner [[#(= "ssh" (first %)) (losing 3)]])
        e (thrown #(tunnel/open forge {:runner runner :settle-ms 0}))]
    (is (= ::tunnel/exited (:type (ex-data e))))
    (is (= "ssh admin@git.example.org could not bind a local port for localhost:443 in 3 attempts" (ex-message e)))
    (is (= 255 (:exit (ex-data e))))
    (is (str/includes? (:err (ex-data e)) "Address already in use"))
    (is (= 3 (count (fake/calls runner))))))

(deftest a-port-that-never-accepts-times-out-and-stops-ssh
  (let [log (atom [])
        runner (fake/runner [[#(= "ssh" (first %)) {}]])
        started (System/nanoTime)
        e (thrown #(tunnel/open forge {:runner (recording runner log) :timeout-ms 200}))]
    (is (= ::tunnel/timeout (:type (ex-data e))))
    (is (= "ssh admin@git.example.org did not forward localhost:443 within 200 ms" (ex-message e)))
    (is (>= (- (System/nanoTime) started) 200000000))
    (is (= [:close] @log))))

(deftest an-ssh-that-exits-while-settling-fails
  (let [runner (fake/runner [[#(= "ssh" (first %)) (fn [argv _] {:ports #{(forwarded-port argv)} :exit 255 :err "gone"})]])]
    (is (= ::tunnel/exited (refusal #(tunnel/open forge {:runner runner}))))))

(deftest invalid-arguments-to-open-are-refused-before-ssh-starts
  (let [runner (fake/runner [])]
    (is (= ::tunnel/invalid-tunnel (refusal #(tunnel/open (assoc forge :ssh "-oX") {:runner runner}))))
    (doseq [opts [[] {:deadline-ms 1} {:timeout-ms 0} {:timeout-ms "1"} {:settle-ms -1} {:settle-ms 1.5}]]
      (is (= ::tunnel/invalid-options (refusal #(tunnel/open forge (if (map? opts) (assoc opts :runner runner) opts))))
          (pr-str opts)))
    (is (= ::process/invalid-options (refusal #(tunnel/open forge {:runner :not-a-runner}))))
    (is (empty? (fake/calls runner)))))

;; Holding a tunnel for a call

(deftest with-tunnel-holds-the-forward-for-the-call
  (let [log (atom [])
        runner (recording (fake/runner [[#(= "ssh" (first %)) accepting]]) log)
        seen (atom nil)]
    (is (= :answer (tunnel/with-tunnel forge {:runner runner :settle-ms 0}
                     (fn [port]
                       (reset! seen port)
                       (is (empty? @log) "control: the forward runs during the call")
                       :answer))))
    (is (int? @seen))
    (is (= [:close] @log))))

(deftest with-tunnel-closes-when-the-call-throws
  (let [log (atom [])
        runner (recording (fake/runner [[#(= "ssh" (first %)) accepting]]) log)]
    (is (thrown-with-msg? Exception #"listing failed"
                          (tunnel/with-tunnel forge {:runner runner :settle-ms 0}
                            (fn [_] (throw (ex-info "listing failed" {}))))))
    (is (= [:close] @log))))

(deftest without-a-tunnel-the-call-gets-nil-and-nothing-starts
  (let [runner (fake/runner [])]
    (is (= {} (tunnel/with-tunnel nil {:runner runner} tunnel/connect-to)))
    (is (= [nil] (tunnel/with-tunnel nil vector)))
    (is (empty? (fake/calls runner)))))

;; A real sshd

(defn- program-path
  "The absolute path of the first of names that is an executable file."
  [& names]
  (some (fn [n] (when-let [p (if (str/starts-with? n "/") (when (fs/executable? n) n) (fs/which n))] (str p)))
        names))

(defn- free-port
  "A loopback port that was free a moment ago."
  []
  (with-open [s (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
    (.getLocalPort s)))

(defn- greeter
  "A loopback server socket that writes `greeting` and a newline to each
   connection; close it to stop."
  ^ServerSocket [greeting]
  (let [server (ServerSocket. 0 50 (InetAddress/getByName "127.0.0.1"))]
    (future
      (try
        (loop []
          (with-open [^Socket client (.accept server)]
            (doto (PrintWriter. (.getOutputStream client) true) (.println ^String greeting)))
          (recur))
        (catch Exception _ nil)))
    server))

(defn- read-greeting
  "The first line the server on loopback port answers."
  [port]
  (with-open [socket (Socket. "127.0.0.1" (int port))]
    (.setSoTimeout socket 5000)
    (.readLine (BufferedReader. (InputStreamReader. (.getInputStream socket))))))

(defn- accepts?
  "Whether loopback port accepts a connection within 200 ms."
  [port]
  (try
    (with-open [socket (Socket.)]
      (.connect socket (InetSocketAddress. "127.0.0.1" (int port)) 200)
      true)
    (catch Exception _ false)))

(defn- with-config
  "A Runner that runs ssh with `-F config`, the client configuration of
   the test's sshd, and everything else unchanged."
  [config]
  (reify process/Runner
    (-run [_ argv opts] (process/-run process/local-runner argv opts))
    (-start [_ argv opts]
      (process/-start process/local-runner
                      (if (= "ssh" (first argv)) (into ["ssh" "-F" (str config)] (rest argv)) argv)
                      opts))))

(defn- with-sshd
  "Calls (f runner) with a Runner whose ssh reaches a fresh sshd on
   loopback as the host `tunnel-test`, or prints SKIPPED and returns nil
   where sshd, ssh or ssh-keygen is missing or sshd does not start."
  [test-name dir f]
  (let [sshd (program-path "/usr/sbin/sshd" "/usr/bin/sshd" "sshd")
        keygen (program-path "ssh-keygen")
        ssh (program-path "ssh")]
    (if-not (and sshd keygen ssh)
      (println "SKIPPED" test-name "- needs sshd, ssh and ssh-keygen; found" (pr-str {:sshd sshd :ssh ssh :ssh-keygen keygen}))
      (let [port (free-port)
            p #(str (fs/path dir %))]
        (doseq [n ["host_key" "user_key"]]
          (ssh-sign/generate-key! dir {:name n :ssh-keygen keygen}))
        (fs/copy (p "user_key.pub") (p "authorized_keys"))
        (spit (p "sshd_config")
              (str/join "\n" [(str "Port " port) "ListenAddress 127.0.0.1" (str "HostKey " (p "host_key"))
                              (str "AuthorizedKeysFile " (p "authorized_keys")) "PasswordAuthentication no"
                              "KbdInteractiveAuthentication no" "StrictModes no" "PidFile none"
                              "AllowTcpForwarding local" ""]))
        (spit (p "known_hosts") (str "[127.0.0.1]:" port " " (slurp (p "host_key.pub"))))
        (spit (p "ssh_config")
              (str/join "\n" ["Host tunnel-test" "  HostName 127.0.0.1" (str "  Port " port)
                              (str "  IdentityFile " (p "user_key")) "  IdentitiesOnly yes"
                              (str "  UserKnownHostsFile " (p "known_hosts")) "  GlobalKnownHostsFile /dev/null" ""]))
        (let [daemon (process/start [sshd "-D" "-e" "-f" (p "sshd_config")])]
          (try
            (if-let [refused (try (process/wait-ready daemon {:pattern #"Server listening" :stream :err :timeout-ms 10000})
                                  nil
                                  (catch clojure.lang.ExceptionInfo e e))]
              (println "SKIPPED" test-name "- sshd did not start:" (ex-message refused)
                       (pr-str (:err (process/output daemon))))
              (f (with-config (p "ssh_config"))))
            (finally (process/close daemon))))))))

(deftest a-real-ssh-forwards-to-the-target-for-the-call-and-stops-after
  (with-temp-dir [dir]
    (with-open [target (greeter "forwarded")]
      (with-sshd "a-real-ssh-forwards-to-the-target-for-the-call-and-stops-after" dir
        (fn [runner]
          (let [seen (atom nil)
                answer (tunnel/with-tunnel {:ssh "tunnel-test" :target (str "127.0.0.1:" (.getLocalPort target))}
                         {:runner runner :settle-ms 300}
                         (fn [port]
                           (reset! seen port)
                           (read-greeting port)))]
            (is (= "forwarded" answer))
            (is (not (accepts? @seen)) "the forward ends with the call"))
          (testing "a refused login fails with ssh's own words"
            (let [e (thrown #(tunnel/open {:ssh "briko-no-such-user@tunnel-test" :target "127.0.0.1:1"}
                                          {:runner runner}))]
              (is (= ::tunnel/exited (:type (ex-data e))))
              (is (re-find #"Permission denied" (ex-message e))))))))))

(deftest the-free-port-comes-from-the-ports-seam
  (let [ports (net-fake/ports {:free [41001 41002 41003]})
        runner (fake/runner [[#(= "ssh" (first %)) (losing 2)]])
        t (tunnel/open forge {:runner runner :ports ports :settle-ms 0})]
    (is (= 41003 (:port t)))
    (is (= [41001 41002 41003] (mapv (comp forwarded-port :argv) (fake/calls runner))))
    (tunnel/close t)))

(deftest a-ports-value-that-is-no-ports-is-refused
  (is (= ::tunnel/invalid-options (:type (ex-data (thrown #(tunnel/open forge {:ports :local})))))))
