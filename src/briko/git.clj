;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.git
  "Runs git non-interactively through `briko.process`, and reads remote
   URLs into a host and a path without letting one name a local path or a
   command by surprise.

   `git` runs git with an argv and returns the result map of
   `briko.process/run`; `git!` returns stdout, or throws ::failed for a
   non-zero exit (a timeout and a git that cannot be started included)
   and ::truncated for stdout cut at its limit, since parsing it would
   read an incomplete answer as a complete one. Every call goes through
   the caller's :runner, so tests script git with briko.process.fake.

   A call can never wait for a human. Stdin is closed, and the variables
   below are added to the environment, each overridable through the
   caller's :extra-env:

     - GIT_TERMINAL_PROMPT=0: git fails instead of asking on the terminal
       for a user name or password.
     - GIT_ASKPASS set empty: git then consults neither core.askPass nor
       SSH_ASKPASS, so no askpass program opens a window. Credential
       helpers still answer, since a user relies on them for tokens.
     - SSH_ASKPASS_REQUIRE=never, and SSH_ASKPASS removed: ssh never
       starts an askpass program, also under an ssh command the user
       configured. An OpenSSH too old to know the first may still start
       its built-in default askpass program where DISPLAY is set and no
       terminal is attached; batch mode rules that out for the default
       ssh command.
     - GCM_INTERACTIVE=never: Git Credential Manager answers from its
       store or fails, without opening a browser or a dialog.
     - GIT_EDITOR=: (the shell's no-op): a command that would open an
       editor, such as a merge without --no-edit, keeps git's message.
     - GIT_PAGER=cat: no pager, whatever core.pager says.
     - LC_ALL=C: git's messages in English, so stderr reads the same on
       every host. Paths and commit messages are bytes to git and are not
       affected.
     - GIT_SSH_COMMAND=ssh -o BatchMode=yes, unless the user chose how
       git runs ssh: GIT_SSH or GIT_SSH_COMMAND in the environment, or
       core.sshCommand in a config git reads for the call. Batch mode
       makes ssh fail instead of asking for a passphrase or a host key
       confirmation. The user's choice then decides about prompts.
       Finding core.sshCommand costs one `git config` call before the
       call itself, with the same repository options (-C, -c,
       --git-dir, --config-env) and :dir; a caller sets GIT_SSH_COMMAND
       in :extra-env to skip it.

   The system and global git config stay in effect: a user's credential
   helper, proxy, URL rewrites and safe.directory come from there. A
   caller that wants git to read neither passes GIT_CONFIG_NOSYSTEM and
   GIT_CONFIG_GLOBAL in :extra-env.

   The environment these decisions read is the :env option, a map of
   variable names to values, the process environment when absent. The
   program itself inherits the process environment as briko.process
   gives it, with the variables above added.

   An argument that starts with `-` is read by git as an option. A ref,
   remote or URL from untrusted input goes through `operand`, which
   refuses such a value; a path goes after a `--` argument, which git
   reads as the end of the options.

   `parse-url` reads a remote URL (scp-style `[user@]host:path`, ssh://,
   git+ssh://, https://) into {:scheme :user :host :port :path}, and
   `clone-url` writes the URL of a repository record. Local paths and
   file:// are refused unless :allow-local? is true; http://, git:// and
   ftp:// travel unencrypted and are refused; a `<transport>::<address>`
   URL such as ext:: and any other scheme name a remote helper program,
   ext:: one that runs a command, and are refused; a password in a URL is
   refused, since git would store it in the config in clear text.

   A function that cannot do its job throws an ex-info whose :type is in
   `refusal-types`."
  (:require [briko.process :as process]
            [briko.text :as text]
            [clojure.string :as str])
  (:import (java.io File)
           (java.nio.file Path)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-arguments ::failed ::truncated ::option-like ::invalid-url ::refused-url})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Arguments

(defn operand
  "s, a ref, remote name, URL or other value git reads as an operand,
   when it cannot be read as an option: a string that is not empty and
   does not start with `-`. Refuses anything else with ::option-like,
   without echoing the value."
  [s]
  (if (and (string? s) (seq s) (not (str/starts-with? s "-")))
    s
    (refuse! ::option-like "the operand must be a non-empty string that does not start with -" {})))

(defn- argument
  "a as a string: a string as it is, a Path or File as its path. Refuses
   anything else with ::invalid-arguments."
  [a]
  (cond
    (string? a) a
    (or (instance? Path a) (instance? File a)) (str a)
    :else (refuse! ::invalid-arguments "every git argument must be a string, a Path or a File" {})))

(defn- arguments
  "args, a sequential collection of git arguments, as a vector of
   strings. Refuses anything else with ::invalid-arguments."
  [args]
  (when-not (sequential? args)
    (refuse! ::invalid-arguments "the git arguments must be a sequential collection" {}))
  (mapv argument args))

(def ^:private valued-options
  "The options before the subcommand that take the next argument as
   their value."
  #{"-C" "-c" "--git-dir" "--work-tree" "--namespace" "--config-env" "--exec-path" "--super-prefix"})

(def ^:private repository-options
  "The options before the subcommand that change which config git
   reads."
  #{"-C" "-c" "--git-dir" "--config-env"})

(defn- split-leading
  "[options rest]: the options of args before the subcommand as
   [option value] pairs, value nil for an option without one, and the
   arguments from the subcommand on. A `--name=value` option is split at
   its first `=`, and `--` ends the options."
  [args]
  (loop [args (seq args)
         found []]
    (let [[a & more] args]
      (cond
        (or (nil? a) (= "--" a) (not (str/starts-with? a "-"))) [found (vec args)]
        (and (valued-options a) more) (recur (next more) (conj found [a (first more)]))
        (str/includes? a "=") (recur more (conj found (str/split a #"=" 2)))
        :else (recur more (conj found [a nil]))))))

(defn- subcommand
  "The subcommand of args, the first argument after the leading options,
   or nil when there is none."
  [args]
  (let [[_ [a]] (split-leading args)]
    (when-not (= "--" a) a)))

(defn- repository-arguments
  "The arguments of args that select the config git reads: -C, -c,
   --git-dir and --config-env before the subcommand, in their order."
  [args]
  (into []
        (comp (filter (comp repository-options first))
              (mapcat (fn [[k v]] (if (str/starts-with? k "--") [(str k "=" v)] [k v]))))
        (first (split-leading args))))

;; Environment

(def non-interactive
  "The variables every call adds, before the ssh command is chosen."
  {"GIT_TERMINAL_PROMPT" "0"
   "GIT_ASKPASS" ""
   "SSH_ASKPASS_REQUIRE" "never"
   "GCM_INTERACTIVE" "never"
   "GIT_EDITOR" ":"
   "GIT_PAGER" "cat"
   "LC_ALL" "C"})

(def batch-ssh
  "The ssh command a call uses where the user chose none."
  "ssh -o BatchMode=yes")

(def defaults
  "The briko.process options a git call uses where the caller gives
   none: no deadline, since a clone, fetch or maintenance of a large
   repository legitimately runs for minutes; 64 MiB of stdout, which
   holds an ls-remote of hundreds of thousands of tags; and the last
   64 KiB of stderr, where git puts its fatal line."
  {:timeout-ms :none
   :max-out-bytes (* 64 1024 1024)
   :max-err-bytes (* 64 1024)
   :err-keep :tail})

(defn- effective
  "The value the variable named k has for the call: the caller's
   :extra-env value when it sets k, else env's, nil when blank."
  [k given env]
  (let [v (if (contains? given k) (get given k) (get env k))]
    (when-not (str/blank? v) v)))

(defn- ssh-configured?
  "Whether a config git reads for args sets core.sshCommand, asked
   through `git config` with the repository options of args, the
   :runner, :dir and :unset-env of popts, and the variables vars. A
   lookup that cannot answer counts as no, which keeps the batch-mode
   default."
  [args popts vars]
  (let [argv (-> ["git"] (into (repository-arguments args)) (into ["config" "--get" "core.sshCommand"]))
        lookup (-> (select-keys popts [:runner :dir :unset-env])
                   (assoc :extra-env vars :timeout-ms 60000))]
    (zero? (long (:exit (process/run argv lookup))))))

(defn- call-options
  "The briko.process options of a call with args and the git options
   opts: `defaults` under opts without :env (less the stdout limits when
   stdout goes to a file and the stderr ones when stderr is inherited,
   which briko.process refuses there), with :extra-env the
   variables of `non-interactive` under the caller's, GIT_SSH_COMMAND
   set to `batch-ssh` where the user chose no ssh command, and
   SSH_ASKPASS added to :unset-env unless the caller sets it. A variable
   in the caller's :unset-env is not added."
  [args opts]
  (let [env (:env opts)
        given (:extra-env opts {})
        unset (set (:unset-env opts))
        popts (merge (cond-> defaults
                       (:out opts) (dissoc :max-out-bytes)
                       (:inherit-err? opts) (dissoc :max-err-bytes :err-keep))
                     (dissoc opts :env))
        vars (apply dissoc (merge non-interactive given) unset)
        vars (if (or (unset "GIT_SSH_COMMAND")
                     (effective "GIT_SSH_COMMAND" given env)
                     (effective "GIT_SSH" given env)
                     (ssh-configured? args popts vars))
               vars
               (assoc vars "GIT_SSH_COMMAND" batch-ssh))]
    (assoc popts
           :extra-env vars
           :unset-env (cond-> (vec (distinct (:unset-env opts)))
                        (not (or (contains? vars "SSH_ASKPASS") (unset "SSH_ASKPASS"))) (conj "SSH_ASKPASS")))))

(defn- process-environment
  "This process's environment as a map."
  []
  (into {} (System/getenv)))

(defn- git-options
  "opts with :env defaulted to the process environment, refused with
   ::invalid-arguments when opts is not a map, :env not a map of
   strings, :extra-env not a map or :unset-env not a collection. The
   values inside :extra-env and :unset-env are checked by
   briko.process."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-arguments "the options must be a map" {}))
  (let [opts (if (contains? opts :env) opts (assoc opts :env (process-environment)))
        env (:env opts)]
    (when-not (and (map? env) (every? (fn [[k v]] (and (string? k) (string? v))) env))
      (refuse! ::invalid-arguments ":env must be a map from variable name to string value" {:option :env}))
    (when-not (or (nil? (:extra-env opts)) (map? (:extra-env opts)))
      (refuse! ::invalid-arguments ":extra-env must be a map" {:option :extra-env}))
    (when-not (or (nil? (:unset-env opts)) (and (coll? (:unset-env opts)) (not (map? (:unset-env opts)))))
      (refuse! ::invalid-arguments ":unset-env must be a collection of names" {:option :unset-env}))
    opts))

;; Running git

(defn git
  "Runs git with args, strings or Paths or Files, and returns the result
   map of `briko.process/run`: {:exit :out :err :timed-out? :launched?
   :out-truncated? :err-truncated?}. opts are briko.process options over
   `defaults`, :runner included, plus :env, the environment the call's
   decisions read (see the namespace docstring), the process environment
   when absent. A caller that parses :out checks :out-truncated?, or
   calls `git!`. Refuses arguments or options that are not valid with
   ::invalid-arguments, and passes the refusals of briko.process on."
  ([args] (git args nil))
  ([args opts]
   (let [args (arguments args)
         opts (git-options opts)]
     (process/run (into ["git"] args) (call-options args opts)))))

(def ^:private excerpt-chars
  "How many characters of stderr a ::failed refusal carries."
  2000)

(defn- excerpt
  "The end of s, at most `excerpt-chars` of its characters, prefixed with
   an ellipsis when cut, made one printable line by
   `briko.text/printable`: escape sequences removed, line breaks turned
   into spaces and every hidden code point written as \\uXXXX, so it
   prints on a terminal without moving the cursor or hiding text."
  [s]
  (let [s (str/trim (str s))]
    (if (> (count s) excerpt-chars)
      (str "…" (text/printable (subs s (- (count s) excerpt-chars))))
      (text/printable s))))

(defn git!
  "Runs git as `git` does and returns its stdout as it came, untrimmed,
   so NUL-separated output keeps every byte. Throws ::failed for a
   non-zero exit, with :subcommand, :exit, :timed-out?, :launched? and
   :err, the `excerpt` of stderr, and ::truncated, with :subcommand and
   :max-out-bytes, when stdout overran its limit, whatever the exit.
   Neither names the other arguments, which may hold a URL with a token."
  ([args] (git! args nil))
  ([args opts]
   (let [args (arguments args)
         {:keys [exit out err timed-out? launched? out-truncated?]} (git args opts)
         sub (subcommand args)]
     (cond
       (not (zero? (long exit)))
       (refuse! ::failed
                (str "git " sub " failed with exit " exit ": " (excerpt err))
                {:subcommand sub :exit exit :timed-out? timed-out? :launched? launched? :err (excerpt err)})

       out-truncated?
       (refuse! ::truncated
                (str "the output of git " sub " exceeds its limit")
                {:subcommand sub :max-out-bytes (:max-out-bytes opts (:max-out-bytes defaults))})

       :else out))))

;; Remote URLs

(def ^:private host-pattern
  "A host name or IPv4 address: letters, digits, dots, hyphens and
   underscores, starting with a letter or digit."
  #"[A-Za-z0-9][A-Za-z0-9._-]*")

(def ^:private user-pattern
  "A user name in a URL, without a password."
  #"[A-Za-z0-9._~%+-]+")

(def ^:private secure-schemes
  "The schemes a remote URL may use, to the scheme reported."
  {"ssh" "ssh" "git+ssh" "ssh" "ssh+git" "ssh" "https" "https"})

(def ^:private insecure-schemes
  #{"http" "git" "ftp" "ftps"})

(defn- refuse-url!
  "Throws ::refused-url with message, without echoing the URL."
  [message]
  (refuse! ::refused-url message {}))

(defn- invalid-url!
  "Throws ::invalid-url with message, without echoing the URL."
  [message]
  (refuse! ::invalid-url message {}))

(defn- repository-path
  "p, the path part of a remote URL, without a leading or trailing slash
   and a trailing .git, so github.com's metio/briko.git reads metio/briko.
   Refuses an empty path, a `.` or `..` segment, an empty segment, and a
   control or space character with ::invalid-url."
  [p]
  (let [p (-> p (str/replace #"^/+" "") (str/replace #"/+$" "") (str/replace #"\.git$" ""))
        segments (str/split p #"/" -1)]
    (cond
      (str/blank? p) (invalid-url! "the URL names no repository path")
      (re-find #"[\p{Cc}\p{Cf}\s]" p) (invalid-url! "the repository path holds a control or space character")
      (some #{"" "." ".."} segments) (invalid-url! "the repository path holds an empty, . or .. segment")
      :else p)))

(defn- checked-host
  "h in lower case when it is a host name, else a refusal with
   ::invalid-url."
  [h]
  (if (and (string? h) (re-matches host-pattern h))
    (str/lower-case h)
    (invalid-url! "the URL names no valid host")))

(defn- checked-user
  "u when it is nil or a user name without a password, else a refusal:
   ::refused-url for a password, ::invalid-url otherwise."
  [u]
  (cond
    (nil? u) nil
    (str/includes? u ":") (refuse-url! "the URL carries a password")
    (re-matches user-pattern u) u
    :else (invalid-url! "the URL names no valid user")))

(defn- checked-port
  "p, digits naming a port from 1 to 65535, as a long, nil for nil, else
   a refusal with ::invalid-url."
  [p]
  (when (some? p)
    (let [n (when (re-matches #"[0-9]{1,5}" p) (parse-long p))]
      (if (and n (<= 1 n 65535))
        n
        (invalid-url! "the URL names no valid port")))))

(defn- scheme-url
  "The parts of url, a URL with a scheme and an authority, or a refusal."
  [scheme url]
  (let [[_ authority p] (or (re-matches #"[A-Za-z][A-Za-z0-9+.-]*://([^/]*)(/.*)?" url)
                            (invalid-url! "the URL is not scheme://host/path"))
        [_ user hostport] (re-matches #"(?:(.*)@)?(.*)" authority)
        [_ host port] (or (re-matches #"([^:]*)(?::([^:]*))?" hostport)
                          (invalid-url! "the URL names no valid host"))]
    {:scheme (secure-schemes scheme)
     :user (checked-user user)
     :host (checked-host host)
     :port (checked-port port)
     :path (repository-path (or p ""))}))

(defn- local-url
  "The parts of url, a local path or file:// URL, when allow-local? is
   true, else a refusal with ::refused-url."
  [url allow-local?]
  (when-not allow-local?
    (refuse-url! "the URL names a local path, which needs :allow-local? true"))
  (let [p (str/replace-first url #"^file://" "")]
    (when (str/blank? p) (invalid-url! "the URL names no path"))
    {:scheme "file" :user nil :host nil :port nil :path p}))

(defn parse-url
  "The parts of url, a git remote URL, as {:scheme :user :host :port
   :path}: :scheme \"ssh\" or \"https\" (\"file\" for a local one),
   :host in lower case, :port a long or nil, and :path without leading
   or trailing slashes and without a trailing .git, so
   git@github.com:metio/briko.git reads {:host \"github.com\" :path
   \"metio/briko\"}. scp-style `[user@]host:path` and the ssh://,
   git+ssh://, ssh+git:// and https:// schemes are read.

   With {:allow-local? true}, a local path or file:// URL reads as
   {:scheme \"file\" :path p}, p as given. Refuses with ::refused-url a
   local path or file:// without :allow-local?, http://, git://, ftp://
   and ftps://, any other scheme and every `<transport>::<address>` URL,
   since they run a remote helper program, and a password in the URL.
   Refuses with ::invalid-url a value that is not a string, is empty or
   starts with `-`, holds a control character, or names no valid host,
   port or path. No refusal echoes the URL."
  ([url] (parse-url url nil))
  ([url {:keys [allow-local?]}]
   (when-not (and (string? url) (seq url))
     (invalid-url! "the URL must be a non-empty string"))
   (when (str/starts-with? url "-")
     (invalid-url! "the URL starts with -, which git reads as an option"))
   (when (re-find #"[\p{Cc}]" url)
     (invalid-url! "the URL holds a control character"))
   ;; git compares scheme names exactly: HTTPS:// names a remote helper.
   (let [scheme (some-> (re-find #"^([A-Za-z][A-Za-z0-9+.-]*)://" url) second)
         colon (str/index-of url ":")
         slash (str/index-of url "/")]
     (cond
       (re-find #"^[A-Za-z0-9+.-]+::" url) (refuse-url! "a transport::address URL runs a remote helper program")
       (= "file" scheme) (local-url url allow-local?)
       (secure-schemes scheme) (scheme-url scheme url)
       (insecure-schemes scheme) (refuse-url! "the URL's scheme travels unencrypted")
       scheme (refuse-url! "the URL's scheme names a remote helper program")
       ;; git reads a colon before any slash as scp-style ssh, and
       ;; everything else as a local path.
       (and colon (or (nil? slash) (< (long colon) (long slash))))
       (let [[_ user host p] (re-matches #"(?:([^@]*)@)?([^:]*):(.*)" url)]
         (when (str/starts-with? host "[")
           (invalid-url! "the URL names no valid host"))
         {:scheme "ssh" :user (checked-user user) :host (checked-host host) :port nil :path (repository-path p)})
       :else (local-url url allow-local?)))))

(defn clone-url
  "The URL to clone the repository record {:url :host :path} from: :url
   when given, checked by `parse-url` with opts and returned as it is,
   else the scp-style host:path, both as given. host must be a host name
   and path a repository path that does not start with `-` and holds no
   `.` or `..` segment. Refuses as `parse-url`
   does."
  ([record] (clone-url record nil))
  ([{:keys [url host path]} opts]
   (if (some? url)
     (do (parse-url url opts) url)
     (do
       (checked-host host)
       (when-not (string? path) (invalid-url! "the record names no repository path"))
       (when (str/starts-with? path "-") (invalid-url! "the repository path starts with -"))
       (repository-path path)
       (str host ":" path)))))
