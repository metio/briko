;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh
  "The argv of an ssh command that runs one command on a remote host,
   unattended, and the checks of a destination that briko.ssh-tunnel
   shares.

   ssh does not hand the remote host an argv. It joins everything after
   the destination into one string, and the remote login shell splits
   that string again, expanding whatever it finds. `exec-argv` therefore
   quotes each word of the remote command with briko.shell before ssh
   sees it, so a word with spaces, quotes, `$`, `;` or a line break
   arrives at the remote program as exactly that word. Without the
   quoting, a value taken from a cluster, an inventory or a user would be
   remote command injection.

   No ssh option comes from the caller's text: the destination is
   refused when it starts with `-` or holds whitespace or control
   characters, and it follows `--` all the same; the options are built
   from validated numbers and a config path. The defaults run ssh with
   BatchMode (fail instead of prompting), a connect timeout, keepalives
   (a vanished peer ends the command instead of hanging it), no
   terminal, no agent and no X11 forwarding, and no connection sharing.

   `exec-argv` is pure; run the argv with briko.process, whose Runner a
   test replaces with briko.process.fake. Every refusal is an ex-info
   whose data carries a stable :type, one of `refusal-types`; a word
   briko.shell cannot quote is refused with its ::briko.shell/invalid-word."
  (:require [briko.shell :as shell]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-destination ::invalid-options ::invalid-command})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Destinations

(def ^:private host-name
  "A host as ssh reads it on the command line: a name or IPv4 address
   that does not start with `-`."
  #"[A-Za-z0-9_.][A-Za-z0-9_.-]*")

(def ^:private user-name
  "A login name that does not start with `-`, holding no whitespace,
   control character or `@`."
  #"[^\s\p{Cc}@-][^\s\p{Cc}@]*")

(defn host?
  "Whether x is a host name or IPv4 address as ssh reads it on the
   command line: letters, digits, `_`, `.` and `-`, not starting with
   `-`."
  [x]
  (boolean (and (string? x) (re-matches host-name x))))

(defn destination?
  "Whether x is an SSH destination, `host` or `user@host`: the host as
   `host?` accepts it, the user not starting with `-` and holding no
   whitespace, control character or `@`."
  [x]
  (and (string? x)
       (let [[user host] (if (str/includes? x "@") (str/split x #"@" 2) [nil x])]
         (and (or (nil? user) (boolean (re-matches user-name user)))
              (host? host)))))

;; The remote command

(def exec-defaults
  "The options `exec-argv` uses where the caller gives none.

   - :port, the SSH server's port, an int from 1 to 65535, or nil for the
     one the SSH configuration names.
   - :config, the path of the SSH configuration file ssh reads instead
     of the user's and the system's (`-F`), or nil for ssh's own choice.
   - :connect-timeout-s, seconds to wait for the connection, 1 to 3600: 5.
   - :server-alive-interval-s, seconds of silence after which ssh asks the
     server for a sign of life, 0 (never) to 86400: 15.
   - :server-alive-count-max, unanswered asks after which ssh gives up, 1
     to 1000: 3.
   - :multiplex?, whether the SSH configuration may share a connection
     (ControlMaster): false, so the command runs in its own connection
     and ends with it.
   - :quiet?, whether ssh keeps its own warnings and diagnostics to
     itself (`-q`): false.
   - :remote-shell, the remote user's login shell, which reads the
     command: :posix (sh, bash, dash, zsh) or :fish."
  {:port nil
   :config nil
   :connect-timeout-s 5
   :server-alive-interval-s 15
   :server-alive-count-max 3
   :multiplex? false
   :quiet? false
   :remote-shell :posix})

(defn- int-in?
  "Whether x is an int from low to high."
  [x low high]
  (and (int? x) (<= (long low) (long x) (long high))))

(def ^:private option-checks
  {:port [#(or (nil? %) (int-in? % 1 65535)) "nil or an int from 1 to 65535"]
   :config [#(or (nil? %) (and (string? %) (not (str/blank? %)) (not (re-find #"\p{Cc}" %))))
            "nil or a path without control characters"]
   :connect-timeout-s [#(int-in? % 1 3600) "an int from 1 to 3600"]
   :server-alive-interval-s [#(int-in? % 0 86400) "an int from 0 to 86400"]
   :server-alive-count-max [#(int-in? % 1 1000) "an int from 1 to 1000"]
   :multiplex? [boolean? "true or false"]
   :quiet? [boolean? "true or false"]
   :remote-shell [#{:posix :fish} ":posix or :fish"]})

(defn- exec-options
  "opts merged over `exec-defaults`, refusing what is not a map, an
   unknown key and a value out of range with ::invalid-options."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys exec-defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge exec-defaults opts)]
    (doseq [[k [valid? wanted]] option-checks]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    opts))

(defn remote-command
  "The command line the remote login shell reads to run remote-argv, a
   non-empty sequential collection of words: each word quoted for
   shell (:posix by `briko.shell/command-line`, :fish by
   `briko.shell/quote-fish`), joined by spaces. Refuses an empty or
   non-sequential remote-argv with ::invalid-command, a shell other than
   :posix or :fish with ::invalid-options, and a word briko.shell
   refuses with ::briko.shell/invalid-word."
  [remote-argv shell]
  (when-not (contains? #{:posix :fish} shell)
    (refuse! ::invalid-options "the remote shell must be :posix or :fish" {:option :remote-shell}))
  (when-not (and (sequential? remote-argv) (seq remote-argv))
    (refuse! ::invalid-command "the remote command must be a non-empty sequential collection of words" {}))
  (case shell
    :posix (shell/command-line remote-argv)
    :fish (str/join " " (map shell/quote-fish remote-argv))))

(defn exec-argv
  "The ssh argv that runs remote-argv on destination: `ssh`, the options
   of opts (see `exec-defaults`), `--`, the destination and the remote
   command as one argument, quoted by `remote-command` for the remote
   login shell. The defaults add `-T -a -x`, BatchMode=yes, the
   ConnectTimeout and the ServerAlive options, and ControlMaster=no with
   ControlPath=none unless :multiplex? is true.

   Refuses a destination `destination?` refuses with
   ::invalid-destination, options that are not a map of those keys within
   their ranges with ::invalid-options, and a remote-argv as
   `remote-command` refuses it. Nothing a refusal carries repeats the
   destination or the command."
  ([destination remote-argv] (exec-argv destination remote-argv nil))
  ([destination remote-argv opts]
   (when-not (destination? destination)
     (refuse! ::invalid-destination "the destination must be host or user@host, not starting with -" {}))
   (let [{:keys [port config connect-timeout-s server-alive-interval-s server-alive-count-max
                 multiplex? quiet? remote-shell]} (exec-options opts)
         command (remote-command remote-argv remote-shell)]
     (-> ["ssh" "-T" "-a" "-x"]
         (into (when quiet? ["-q"]))
         (into (when config ["-F" config]))
         (into (when port ["-p" (str port)]))
         (into ["-o" "BatchMode=yes"
                "-o" (str "ConnectTimeout=" connect-timeout-s)
                "-o" (str "ServerAliveInterval=" server-alive-interval-s)
                "-o" (str "ServerAliveCountMax=" server-alive-count-max)])
         (into (when-not multiplex? ["-o" "ControlMaster=no" "-o" "ControlPath=none"]))
         (into ["--" destination command])))))
