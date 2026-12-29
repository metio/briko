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
       core.sshCommand in a config git reads for the call or among the
       config values `git clone` writes into the new repository (its
       -c or --config in any spelling git reads, before or after the
       URL, up to `--`, less those a later --no-config drops). A
       variable named in :unset-env counts as unset, and
       GIT_SSH_COMMAND named there is never added. Batch mode makes
       ssh fail instead of asking for a passphrase or a host key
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

   The queries answer read-only questions about the repository at a
   directory: `rev` (the object a revision names, or nil),
   `current-branch` (nil when detached), `common-dir`, `work-tree?`,
   `ancestor?`, `changes` (the entries of `git status`), `clean?` and
   `tracked?`. Each runs `git -C dir …` through `git`, with its :runner,
   and tells a \"no\" (nil or false, from the exit git documents for it)
   apart from a failure: ::not-a-repository when dir lies in no
   repository, ::failed for anything else, ::unexpected-output for an
   answer of a shape it does not read. A revision goes after
   --end-of-options and a path after `--`, so neither is read as an
   option. A query has a deadline of 60 s unless the caller gives one,
   takes no optional locks, never fetches missing objects of a partial
   clone, reads pathspecs literally, and drops GIT_DIR, GIT_WORK_TREE and
   the other variables that would point git at another repository than
   dir's (`query-environment`, `repository-variables`).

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
  #{::invalid-arguments ::failed ::truncated ::option-like ::invalid-url ::refused-url
    ::not-a-repository ::unexpected-output})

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

;; The config values of git clone

(def ^:private clone-long-options
  "How each long option of `git clone`, without its dashes, reads its
   argument: :value takes one, as :config does, :optional takes one only
   after `=`, :no-config drops the config values before it, and :flag
   takes none."
  (let [valued ["jobs" "template" "reference" "reference-if-able" "origin" "branch" "revision"
                "upload-pack" "depth" "shallow-since" "shallow-exclude" "separate-git-dir"
                "ref-format" "server-option" "filter" "bundle-uri"]
        optional ["recurse-submodules" "recursive"]
        flags ["verbose" "quiet" "progress" "reject-shallow" "checkout" "bare" "mirror" "local"
               "hardlinks" "shared" "dissociate" "single-branch" "tags" "shallow-submodules"
               "also-filter-submodules" "remote-submodules" "sparse"]]
    (-> {"config" :config "no-config" :no-config "ipv4" :flag "ipv6" :flag}
        (into (map #(vector (str "no-" %) :flag)) (concat valued optional flags))
        (into (map #(vector % :flag)) flags)
        (into (map #(vector % :optional)) optional)
        (into (map #(vector % :value)) valued))))

(def ^:private clone-short-options
  "How each short option of `git clone` reads its argument, as in
   `clone-long-options`."
  {\v :flag \q :flag \n :flag \l :flag \s :flag \4 :flag \6 :flag
   \j :value \o :value \b :value \u :value
   \c :config})

(defn- clone-long-option
  "How the long option spelled name reads its argument. git accepts a
   prefix that starts one option only, and refuses any other name before
   it connects, so such a name reads as :flag."
  [name]
  (or (clone-long-options name)
      (let [[kind & others] (keep (fn [[k v]] (when (str/starts-with? k name) v)) clone-long-options)]
        (if (or (nil? kind) others) :flag kind))))

(defn- clone-option
  "[kind value] of a, an argument of `git clone`: how it reads its
   argument, and the value a itself carries, or nil. In a cluster of
   short options the first that takes a value takes the rest of the
   cluster. An operand reads as :flag."
  [a]
  (cond
    (str/starts-with? a "--") (let [[name value] (str/split (subs a 2) #"=" 2)]
                                [(clone-long-option name) value])
    (str/starts-with? a "-") (loop [letters (seq (subs a 1))]
                               (let [[letter & more] letters
                                     kind (clone-short-options letter :flag)]
                                 (cond
                                   (not= :flag kind) [kind (when more (str/join more))]
                                   more (recur more)
                                   :else [:flag nil])))
    :else [:flag nil]))

(defn- clone-config-values
  "The values the config option takes in args, the arguments after
   `clone`, in order. Options are read after operands too, since git
   permutes the arguments, up to `--` or `--end-of-options`. The value of
   another option is never read as an option: a value mistaken for a
   config value would turn batch mode off."
  [args]
  (loop [args (seq args)
         found []]
    (let [[a & more] args]
      (if (or (nil? a) (= "--" a) (= "--end-of-options" a))
        found
        (let [[kind own] (clone-option a)
              takes-next? (and (nil? own) (contains? #{:value :config} kind))
              value (if takes-next? (first more) own)]
          (recur (if takes-next? (next more) more)
                 (case kind
                   :config (cond-> found value (conj value))
                   :no-config []
                   found)))))))

(defn- clone-sets-ssh-command?
  "Whether args run `git clone` with a config value of its own for
   core.sshCommand, whose name git compares without regard to case. A key
   without `=` sets no command."
  [args]
  (let [[_ [sub & more]] (split-leading args)]
    (and (= "clone" sub)
         (boolean (some #(str/starts-with? (str/lower-case %) "core.sshcommand=")
                        (clone-config-values more))))))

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
   :extra-env value when it sets k, else env's, nil when blank or when
   the call removes k, one of the names in the set unset."
  [k given env unset]
  (let [v (if (contains? given k) (get given k) (get env k))]
    (when-not (or (unset k) (str/blank? v)) v)))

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
   set to `batch-ssh` where the user chose no ssh command, in a config
   value of `git clone` included, and SSH_ASKPASS added to :unset-env
   unless the caller sets it. A variable in the caller's :unset-env is
   not added and chooses no ssh command."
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
                     (effective "GIT_SSH_COMMAND" given env unset)
                     (effective "GIT_SSH" given env unset)
                     (clone-sets-ssh-command? args)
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

(defn- excerpt
  "The end of s, where git says what went wrong, as `briko.text/excerpt`
   writes it: one printable line of at most 2000 columns, an ellipsis
   marking the cut, so it prints on a terminal without moving the cursor
   or hiding text."
  [s]
  (text/excerpt s {:from :tail :max-columns 2000}))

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

;; Queries

(def query-environment
  "The variables every query adds to `non-interactive`, under the
   caller's :extra-env: no optional locks, so `changes` never refreshes
   the index on disk; no lazy fetch of objects missing from a partial
   clone, so a query never reaches the network (git 2.44 and later;
   older versions ignore it); pathspecs read literally, so a path holding
   `*` names that path alone; and the batch ssh command, which also
   spares the core.sshCommand lookup a query has no use for."
  {"GIT_OPTIONAL_LOCKS" "0"
   "GIT_NO_LAZY_FETCH" "1"
   "GIT_LITERAL_PATHSPECS" "1"
   "GIT_SSH_COMMAND" batch-ssh})

(def repository-variables
  "The variables a query removes from the environment unless the
   caller's :extra-env sets them, since each would make git answer about
   another repository, index or object store than the one at the
   directory asked about."
  ["GIT_DIR" "GIT_WORK_TREE" "GIT_COMMON_DIR" "GIT_INDEX_FILE" "GIT_OBJECT_DIRECTORY"
   "GIT_ALTERNATE_OBJECT_DIRECTORIES" "GIT_NAMESPACE" "GIT_PREFIX"])

(def query-defaults
  "The briko.process options a query uses where the caller gives none: a
   deadline of 60 s, and 64 KiB of stdout for the queries that answer
   one line. `changes` keeps the 64 MiB of `defaults`."
  {:timeout-ms 60000
   :max-out-bytes 65536})

(def ^:private max-revision-chars
  "The longest revision a query passes to git."
  4096)

(defn- directory
  "dir, the directory a query asks about, as a string. Refuses an empty
   one, which `git -C` would read as the current directory, and anything
   that is no string, Path or File, with ::invalid-arguments."
  [dir]
  (let [d (when (or (string? dir) (instance? Path dir) (instance? File dir)) (str dir))]
    (if (seq d)
      d
      (refuse! ::invalid-arguments "the directory of a query must be a non-empty string, Path or File" {}))))

(defn- revision
  "spec, a revision for git, when it is a non-empty string of at most
   `max-revision-chars` characters without a control character. Refuses
   anything else with ::invalid-arguments, without echoing it."
  [spec]
  (if (and (string? spec)
           (<= 1 (count spec) max-revision-chars)
           (not (re-find #"\p{Cc}" spec)))
    spec
    (refuse! ::invalid-arguments
             (str "a revision must be a non-empty string of at most " max-revision-chars
                  " characters without control characters")
             {})))

(defn- path-operand
  "p, a path for git, as a string. Refuses an empty one, one holding a
   NUL, and anything that is no string, Path or File, with
   ::invalid-arguments."
  [p]
  (let [s (when (or (string? p) (instance? Path p) (instance? File p)) (str p))]
    (if (and (seq s) (not (str/includes? s "\u0000")))
      s
      (refuse! ::invalid-arguments "a path must be a non-empty string, Path or File without NUL" {}))))

(defn- query-options
  "The git options of a query: opts without the query's own keys, over
   `query-defaults` and max-out-bytes, with `query-environment` under
   the caller's :extra-env and `repository-variables` added to
   :unset-env unless :extra-env sets them. Refuses opts that are not a
   map with ::invalid-arguments."
  [opts own-keys max-out-bytes]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-arguments "the options must be a map" {}))
  (let [given (:extra-env opts)
        given (if (map? given) given {})
        unset (:unset-env opts)]
    (cond-> (merge query-defaults {:max-out-bytes max-out-bytes} (apply dissoc opts own-keys))
      true (assoc :extra-env (merge query-environment given))
      (or (nil? unset) (and (coll? unset) (not (map? unset))))
      (assoc :unset-env (into (vec unset) (remove #(contains? given %)) repository-variables)))))

(defn- not-a-repository?
  "Whether result is git's answer that its directory lies in no
   repository."
  [{:keys [exit err]}]
  (boolean (and (= 128 exit) (re-find #"(?m)^fatal: not a git repository" (str err)))))

(defn- query
  "Runs git with args in dir as a query and returns its result, or
   throws when it failed: ::not-a-repository when dir lies in no
   repository, ::failed for any exit other than 0 and those in no-exits
   (a timeout, a git that cannot be started and dubious ownership
   included), ::truncated when parse? and stdout overran its limit. The
   refusals carry :subcommand, :exit, :timed-out?, :launched? and :err,
   the `excerpt` of stderr, as `git!`'s do."
  [dir args opts {:keys [own-keys max-out-bytes no-exits parse?]
                  :or {max-out-bytes (:max-out-bytes query-defaults) no-exits #{}}}]
  (let [dir (directory dir)
        qopts (query-options opts own-keys max-out-bytes)
        sub (first args)
        {:keys [exit err timed-out? launched? out-truncated?] :as result} (git (into ["-C" dir] args) qopts)
        data {:subcommand sub :exit exit :timed-out? timed-out? :launched? launched? :err (excerpt err)}]
    (cond
      (not-a-repository? result)
      (refuse! ::not-a-repository (str "git " sub " found no repository at the directory") data)

      (not (or (zero? (long exit)) (and launched? (not timed-out?) (contains? no-exits exit))))
      (refuse! ::failed (str "git " sub " failed with exit " exit ": " (:err data)) data)

      (and parse? (zero? (long exit)) out-truncated?)
      (refuse! ::truncated (str "the output of git " sub " exceeds its limit")
               {:subcommand sub :max-out-bytes (:max-out-bytes qopts)})

      :else result)))

(defn- unexpected!
  "Throws ::unexpected-output for an answer of git subcommand sub that
   does not have the shape the query reads, without echoing it."
  [sub]
  (refuse! ::unexpected-output (str "git " sub " answered in a shape the query does not read") {:subcommand sub}))

(defn- line
  "out without its one trailing newline, refused with ::unexpected-output
   for subcommand sub when it has none."
  [sub out]
  (if (str/ends-with? out "\n")
    (subs out 0 (dec (count out)))
    (unexpected! sub)))

(defn rev
  "The object id that spec, a revision such as HEAD, a branch or
   `origin/main^{commit}`, names in the repository at dir, lowercase hex
   of 40 (SHA-1) or 64 (SHA-256) digits, or nil when it names no object.
   Runs `git -C dir rev-parse --verify --quiet --end-of-options spec`,
   so a spec starting with `-` is looked up as a name and never read as
   an option.

   opts are the options of `git`, :runner and :env included, over
   `query-defaults`; see the namespace docstring for the environment of
   a query. Refuses a spec that is not a non-empty string of at most
   4096 characters without control characters with ::invalid-arguments,
   and a directory in no repository with ::not-a-repository; every other
   failure throws ::failed, and an answer that is no object id
   ::unexpected-output."
  ([dir spec] (rev dir spec nil))
  ([dir spec opts]
   (let [spec (revision spec)
         {:keys [exit out]} (query dir ["rev-parse" "--verify" "--quiet" "--end-of-options" spec] opts
                                   {:no-exits #{1} :parse? true})]
     (when (zero? (long exit))
       (let [id (line "rev-parse" out)]
         (if (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" id) id (unexpected! "rev-parse")))))))

(defn current-branch
  "The branch checked out at dir without refs/heads/, such as main or
   feature/x, or nil when HEAD is detached. Reads the full ref through
   `git symbolic-ref --quiet HEAD`, since the short form of rev-parse
   --abbrev-ref writes heads/x for a branch whose name a tag shares. A
   branch without commits yet is named too. opts and refusals as `rev`."
  ([dir] (current-branch dir nil))
  ([dir opts]
   (let [{:keys [exit out]} (query dir ["symbolic-ref" "--quiet" "HEAD"] opts {:no-exits #{1} :parse? true})]
     (when (zero? (long exit))
       (let [ref (line "symbolic-ref" out)]
         (if (and (str/starts-with? ref "refs/heads/") (< (count "refs/heads/") (count ref)))
           (subs ref (count "refs/heads/"))
           (unexpected! "symbolic-ref")))))))

(defn common-dir
  "The absolute path of the directory holding the repository shared by
   every worktree of the one at dir, as git writes it: the .git of a
   plain clone, the repository itself for a bare one, the main
   repository's for a linked worktree. Symbolic links are not resolved;
   a caller that compares paths canonicalizes both. opts and refusals as
   `rev`; a relative answer is refused with ::unexpected-output."
  ([dir] (common-dir dir nil))
  ([dir opts]
   (let [{:keys [out]} (query dir ["rev-parse" "--path-format=absolute" "--git-common-dir"] opts {:parse? true})
         p (line "rev-parse" out)]
     (if (and (seq p) (.isAbsolute (File. ^String p)))
       p
       (unexpected! "rev-parse")))))

(defn work-tree?
  "Whether dir lies inside the work tree of a repository: false for a
   directory in no repository, inside a .git directory or in a bare
   repository. Runs `git -C dir rev-parse --is-inside-work-tree`. opts as
   `rev`; a git that cannot answer, such as one that refuses a
   repository of another owner, throws ::failed rather than answering
   false."
  ([dir] (work-tree? dir nil))
  ([dir opts]
   (let [result (try
                  (query dir ["rev-parse" "--is-inside-work-tree"] opts {:parse? true})
                  (catch clojure.lang.ExceptionInfo e
                    (when-not (= ::not-a-repository (:type (ex-data e))) (throw e))))]
     (case (some->> result :out (line "rev-parse"))
       nil false
       "true" true
       "false" false
       (unexpected! "rev-parse")))))

(defn ancestor?
  "Whether the commit revision a names is an ancestor of the one b names
   in the repository at dir, a commit counting as its own ancestor.
   Runs `git -C dir merge-base --is-ancestor --end-of-options a b`. A
   revision that names no commit throws ::failed. opts and the other
   refusals as `rev`."
  ([dir a b] (ancestor? dir a b nil))
  ([dir a b opts]
   (let [a (revision a)
         b (revision b)
         {:keys [exit]} (query dir ["merge-base" "--is-ancestor" "--end-of-options" a b] opts {:no-exits #{1}})]
     (zero? (long exit)))))

(def ^:private status-codes
  "The characters of the two status columns of porcelain v1."
  #{\space \M \T \A \D \R \C \U \? \!})

(defn- parse-changes
  "The entries of out, the output of `git status --porcelain=v1 -z`:
   records `XY path` ended by NUL, a rename or copy followed by the path
   it came from. Refuses anything else with ::unexpected-output."
  [^String out]
  (when-not (or (empty? out) (str/ends-with? out "\u0000"))
    (unexpected! "status"))
  (loop [fields (butlast (str/split out #"\u0000" -1))
         entries []]
    (if-let [[^String f & more] fields]
      (do
        (when-not (and (<= 4 (count f))
                       (= \space (.charAt f 2))
                       (status-codes (.charAt f 0))
                       (status-codes (.charAt f 1)))
          (unexpected! "status"))
        (let [xy (subs f 0 2)
              entry {:status xy :path (subs f 3)}]
          (if (some #{\R \C} xy)
            (let [[from & rest-fields] more]
              (when-not (seq from) (unexpected! "status"))
              (recur rest-fields (conj entries (assoc entry :from from))))
            (recur more (conj entries entry)))))
      entries)))

(def untracked-modes
  "The values `changes` takes as :untracked."
  #{:all :normal :no})

(defn changes
  "The changes git reports for the work tree at dir, a vector of
   {:status :path}, plus :from for a rename or copy: :status is the
   two-column code of `git status --porcelain=v1` (\" M\" changed in the
   work tree, \"A \" added to the index, \"??\" untracked, \"!!\"
   ignored, …), :path the path relative to the top of the work tree as
   git stores it, :from the path a rename or copy came from. Reads
   NUL-separated output, so no path is quoted, and asks for rename
   detection explicitly, whatever status.renames says.

   Besides the options of `git`, opts take :untracked, one of
   `untracked-modes`, how untracked files are listed: each one (:all,
   the default), a directory of them as the directory (:normal, git's
   default), or not at all (:no); and :ignored?, whether ignored files
   are listed as \"!!\" too (false). stdout is kept up to the 64 MiB of
   `defaults` unless :max-out-bytes says otherwise, and an answer cut at
   that limit throws ::truncated. Refuses other values of the two with
   ::invalid-arguments, and fails as `rev` does otherwise."
  ([dir] (changes dir nil))
  ([dir opts]
   (let [untracked (get opts :untracked :all)
         ignored? (get opts :ignored? false)]
     (when-not (contains? untracked-modes untracked)
       (refuse! ::invalid-arguments ":untracked must be :all, :normal or :no" {:option :untracked}))
     (when-not (boolean? ignored?)
       (refuse! ::invalid-arguments ":ignored? must be a boolean" {:option :ignored?}))
     (let [args (cond-> ["status" "--porcelain=v1" "-z" "--renames" (str "--untracked-files=" (name untracked))]
                  ignored? (conj "--ignored=matching"))
           {:keys [out]} (query dir args opts {:own-keys [:untracked :ignored?]
                                               :max-out-bytes (:max-out-bytes defaults)
                                               :parse? true})]
       (parse-changes out)))))

(defn clean?
  "Whether `changes` reports nothing for the work tree at dir with opts:
   by default untracked files count as changes and ignored ones do not."
  ([dir] (clean? dir nil))
  ([dir opts]
   (empty? (changes dir opts))))

(defn tracked?
  "Whether the index of the repository at dir holds path, a file path
   relative to dir, or a file below it when path names a directory. Runs
   `git -C dir ls-files --error-unmatch -z -- path` with literal
   pathspecs, so `*` or `:(glob)` in path match nothing but themselves.
   Refuses an empty path or one holding a NUL with ::invalid-arguments;
   a path outside the repository throws ::failed. opts and the other
   refusals as `rev`."
  ([dir path] (tracked? dir path nil))
  ([dir path opts]
   (let [path (path-operand path)
         {:keys [exit]} (query dir ["ls-files" "--error-unmatch" "-z" "--" path] opts {:no-exits #{1}})]
     (zero? (long exit)))))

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
