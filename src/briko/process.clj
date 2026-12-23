;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process
  "Runs a program as an argv, never through a shell, and comes back with an
   answer within a deadline unless the caller explicitly declares the run
   unbounded.

   `run` returns {:exit :out :err :timed-out? :launched? :out-truncated?
   :err-truncated?}, plus :out-bytes and :out-error when stdout goes to a
   file. It does not throw when the program cannot be started or overruns
   its deadline:

     - a program that cannot be launched (missing, not executable, a
       working directory that does not exist, a stdin or stdout file that
       cannot be opened) answers exit 127, the shell's convention for
       'command not found', with the reason in :err and :launched? false;
     - a program still running at the deadline, or whose output is still
       open then, answers exit 124, the convention of coreutils `timeout`,
       with :timed-out? true. Its whole process tree is stopped first,
       as the paragraph on stopping below describes.

   The deadline covers the program and its output: a run is finished once
   the program has exited and every process holding its stdout or stderr
   has closed it, so a background child that keeps stdout open answers
   124 at the deadline, every time. The output travels through named pipes
   in a private temporary directory, read by this process alone: Java's
   own process pipes are closed by the JDK as soon as the program exits,
   whatever a descendant still holds, which would turn the outcome into a
   race between that exit and the reading thread. Creating the pipes needs
   `mkfifo` on the PATH; a run that cannot create them answers exit 127
   with :launched? false, as for a program that cannot be launched. On a
   JVM with native access enabled for our code (for example
   --enable-native-access=ALL-UNNAMED), they are created in this process
   through mkfifo(3) instead, which saves starting a program per run.

   Stdout written to a file ({:out {:file path}}) travels through the same
   pipe and is copied into the file by this process, so a detached child
   holding stdout makes the run 124 exactly as when stdout is captured,
   and nothing reaches the file after `run` returned.

   With {:timeout-ms :none} the run has no deadline: it lasts until the
   program and every holder of its output are done, or until the waiting
   thread is interrupted, which kills the tree as a timeout would.

   An :on-start function is called once the program has started, on the
   thread that called `run`, with a handle {:pid :stop}: the program's
   pid and a function that stops the program, its tree and every holder
   of its output exactly as a timeout does, from any thread, such as a
   JVM shutdown hook. A stopped run returns with the program's exit
   (137 after SIGKILL, 143 when SIGTERM ended it, or what its own
   handler chose) and :stopped? true. :stop is idempotent and does
   nothing once the run has timed out, been interrupted or returned. A
   callback that throws has the program stopped the same way, and `run`
   refuses with ::on-start-failed, the callback's exception as cause.

   Stopping. A timeout, an interruption, :stop, an output callback that
   throws, `close` and the JVM's exit all stop a program the same way.
   With :stop-grace-ms 0, the default, the program is killed with
   SIGKILL, then every descendant seen while it ran, then, where /proc
   exists, every process still holding one of its output pipes, also one
   started and detached between two samples. With a grace, the same
   processes are first sent SIGTERM, the program first, and SIGKILL
   follows for whatever is still alive once the program, every
   descendant and every holder of the output have exited or the grace
   has passed, whichever comes first. A program that cleans up when it
   is asked to, such as one removing its temporary files from a JVM
   shutdown hook or a shell trap, can do so; one that ignores SIGTERM
   costs the whole grace. A deadline therefore ends a run after at most
   :timeout-ms plus :stop-grace-ms, and the JVM's exit waits for the
   longest grace of the programs it stops, whose SIGTERMs all go out
   before the first wait. Descendants are sampled while the program
   runs, first after 10 ms and then at doubling intervals up to every
   500 ms, and during the grace, so a child the program starts to clean
   up is waited for and killed with it. A descendant that was detached
   between two samples, or before the first, and does not hold the
   output is out of reach, because Java cannot put the program in a
   process group of its own; it neither delays the run nor is killed by
   it.

   Captured output is kept up to a byte limit per stream, its first bytes
   by default or its last ones with :out-keep or :err-keep :tail. Past the
   limit the stream is still read, so the program never blocks on a full
   pipe, but the excess is discarded and :out-truncated? or
   :err-truncated? is set. Output is decoded as UTF-8, replacing malformed
   bytes; a tail that was cut starts at the first whole character.

   `start` runs a program alongside the caller, such as an SSH tunnel or a
   port-forward, through the same named pipes, and returns a handle:
   `alive?`, `output` (the bounded end of each stream, or stdout in a
   file), `wait-ready` (until a line of output matches a regex or a
   loopback port accepts, within a deadline) and `close` (kills the tree
   and every holder of the output, idempotent, returns the exit). Every
   run in flight and started program still running is stopped by one
   JVM shutdown hook, also on SIGTERM or SIGHUP, unless the caller opts
   out with :stop-on-exit? false. While the JVM is shutting down, such as
   from a shutdown hook, a run is not registered and its deadline alone
   bounds it, and `start` answers a program that did not start, exit
   127, unless :stop-on-exit? is false.

   A run can also keep the terminal: {:in :inherit :out :inherit :err
   :inherit} lets an interactive program talk to the operator, with the
   deadline, the tree kill and the shutdown hook still in force; :out and
   :err :discard send output to the null device, so a daemon a program
   leaves behind, such as a clipboard server, cannot hold the run open.
   :on-out-line and :on-err-line hand each line of a captured stream to a
   function as it arrives, bounded by :max-line-bytes, :on-out-text and
   :on-err-text each piece of its text as soon as it was read, so a
   progress line or a prompt without a line end can be relayed at once,
   and :env gives the program exactly the environment named and nothing
   more.

   Both take the `Runner` that runs the program as the :runner option,
   `local-runner` when it is nil. The argv and options are checked before
   the runner is called, so a scripted runner such as briko.process.fake
   refuses exactly the calls `local-runner` refuses, and a test hands its
   fake to the one call under test instead of redefining a function for
   every caller in the process.

   Invalid arguments are a programming error and throw an ex-info whose
   :type is in `refusal-types`; an unknown option is refused, so a
   misspelt :timeout-ms cannot fall back to the default unnoticed, and so
   is a limit or keep option for a stream that is not captured. A thread
   interrupted while it waits kills the tree and rethrows the
   InterruptedException with its interrupt flag set."
  (:require [briko.protocol :as protocol]
            [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.clock :as clock]
            [briko.exit :as exit]
            [briko.net :as net]
            [briko.process.output :as po]
            [clojure.string :as str])
  (:import (java.io File FileInputStream IOException InputStream OutputStream RandomAccessFile)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption Path)
           (java.util List)
           (java.util.concurrent TimeUnit)))

(set! *warn-on-reflection* true)

(def max-stop-grace-ms
  "The longest :stop-grace-ms: ten minutes."
  600000)

(def defaults
  "The options a run uses where the caller gives none.

   - :timeout-ms, the deadline from launch in milliseconds, or :none for a
     run without one: 60000. Long enough for a password manager waiting on
     a hardware key, short enough that a wedged tool cannot hold a
     scheduled run for minutes.
   - :extra-env, variables added to the inherited environment: none.
   - :unset-env, variables removed from it: none.
   - :env, the program's whole environment, a map from name to value, or
     nil to inherit this process's with :extra-env and :unset-env
     applied: nil. A given :env rules out :extra-env and :unset-env, so
     nothing of this process's environment, a token included, reaches
     the program unless the map names it.
   - :dir, the working directory: the current one.
   - :in, what the program reads on stdin: nil closes stdin at once, so a
     program waiting for input reads end of file instead of hanging. A
     string or byte array is written and stdin closed after it; {:file
     path} reads the regular file at path; :tty reads /dev/tty, the
     controlling terminal, and answers 127 where there is none; :inherit
     reads this process's own stdin.
   - :out, where stdout goes: nil captures it into :out; {:file path}
     writes it into the file at path, created owner-only or truncated, and
     refused when path is a symbolic link or not a regular file; :inherit
     writes it to this process's stdout, such as a terminal; :discard
     sends it to the null device. Inherited and discarded output does not
     pass through this process, so a daemon the program leaves behind
     holding it does not hold the run open: the run ends with the program.
   - :err, where stderr goes: nil captures it into :err; :inherit and
     :discard as for :out.
   - :on-out-line and :on-err-line, a function called with each line of
     stdout or stderr as it arrives, without its line end, on the thread
     reading the stream, or nil: nil. A last line without a newline is
     handed over at end of output. Capture limits still apply to :out and
     :err. A stream needs to pass through this process for its lines: a
     captured one or stdout to a file. A callback that throws gets no
     further line, and the program is stopped as by :on-start's :stop;
     `run` then refuses with ::on-line-failed. A slow callback slows the
     program down once its pipe is full.
   - :on-out-text and :on-err-text, a function called with each piece of
     stdout or stderr as a string as soon as it was read, decoded as
     UTF-8, on the thread reading the stream, or nil: nil. How the text
     is cut into pieces depends on how the program wrote it and how the
     pipe delivered it; the pieces joined are the whole stream. The bytes
     of a character split between two reads are held back until it is
     complete, malformed bytes become U+FFFD, and so does a character left
     incomplete at end of output. It may be given beside a line callback
     for the same stream. Capture limits still apply to :out and :err. A
     stream needs to pass through this process for its text, as for its
     lines, and a callback that throws gets no further text and is
     treated as a line callback that throws: the program is stopped and
     `run` refuses with ::on-line-failed. A slow callback slows the
     program down once its pipe is full.
   - :max-line-bytes, the longest line a callback receives, in bytes: 64
     KiB. A longer line is cut at a whole UTF-8 character and the rest of
     it dropped.
   - :max-out-bytes, the stdout captured: 1 MiB.
   - :max-err-bytes, the stderr captured: 64 KiB.
   - :out-keep and :err-keep, which part of a stream past its limit is
     kept: :head, its first bytes, or :tail, its last ones: :head.
   - :out-raw?, whether captured stdout comes back in :out as a byte
     array, not decoded, for a caller that decodes it strictly: false.
   - :inherit-err?, whether stderr goes to this process's stderr instead
     of being captured, the same as :err :inherit: false.
   - :on-start, a function called with the handle {:pid :stop} once the
     program has started, or nil: nil. With one, the result also carries
     :stopped?, whether :stop took effect before the run finished.
   - :stop-on-exit?, whether the program is stopped as by :stop when the
     JVM shuts down, also on SIGTERM or SIGHUP, while the run lasts:
     true. One shutdown hook serves every run and started program; with
     false the program may outlive this JVM. While the JVM is shutting
     down, such as from a shutdown hook, a run is not registered and its
     deadline alone bounds it.
   - :stop-grace-ms, how long a program being stopped may take to exit
     after SIGTERM before SIGKILL ends what is left, an int from 0 to
     `max-stop-grace-ms`: 0, SIGKILL at once. It applies to every way a
     run is stopped: its deadline, an interruption, :stop, a line
     callback that throws and the JVM's exit. The namespace docstring
     describes how a program is stopped.
   - :runner, the `Runner` that runs the program, or nil for
     `local-runner`, which runs it on this host: nil."
  {:timeout-ms 60000
   :extra-env {}
   :unset-env []
   :env nil
   :dir nil
   :in nil
   :out nil
   :err nil
   :max-out-bytes 1048576
   :max-err-bytes 65536
   :out-keep :head
   :err-keep :head
   :out-raw? false
   :inherit-err? false
   :on-out-line nil
   :on-err-line nil
   :on-out-text nil
   :on-err-text nil
   :max-line-bytes 65536
   :on-start nil
   :stop-on-exit? true
   :stop-grace-ms 0
   :runner nil})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-argv ::invalid-options ::on-start-failed ::on-line-failed ::invalid-handle ::exited-before-ready ::ready-timeout})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Seams

(defprotocol Runner
  "What runs the programs of `run` and `start`: `local-runner` on this
   host, briko.process.fake from a script, or a caller's own, such as a
   wrapper that logs every argv before it hands the call on to
   `local-runner`. `run` and `start` check the argv and the options before
   they call a Runner, so an implementation receives a valid argv and the
   options merged over `defaults` or `start-defaults`, without :runner, and
   applies no checks of its own. Call `run` and `start`, not these methods."
  (-run [runner argv opts]
    "Runs argv to its end as `run` documents and returns its result map.")
  (-start [runner argv opts]
    "Starts argv as `start` documents and returns its `Program`, whose
     -pid is nil when the program could not be launched."))

(defprotocol Program
  "A program a `Runner` started, behind the handle `start` returns. The
   functions `alive?`, `output`, `wait-ready` and `close` reach it only
   through these methods."
  (-pid [program]
    "Its pid, or nil when it was never launched.")
  (-alive? [program]
    "Whether it runs.")
  (-exit [program]
    "Its exit once it ended, nil while it runs.")
  (-output [program]
    "What `output` answers for it.")
  (-watch [program stream pattern matched]
    "Delivers true to the promise matched once a line of stream, :out or
     :err, matches the regex pattern, looking at its latest lines first.
     Returns a function of no arguments that stops watching.")
  (-accepts? [program host port timeout-ms]
    "Whether a TCP connection to port on the loopback address host is
     accepted within timeout-ms.")
  (-close [program]
    "Ends it as `close` documents and returns its exit. Idempotent."))

;; Arguments

(defn- no-nul?
  "Whether s holds no NUL character."
  [^String s]
  (neg? (.indexOf s (int 0))))

(defn- env-name?
  "Whether x is a string usable as an environment variable name."
  [x]
  (and (string? x) (not (str/blank? x)) (no-nul? x) (not (str/includes? x "="))))

(defn- int-at-most?
  "Whether x is an int from 0 to limit."
  [limit x]
  (and (int? x) (<= 0 (long x) (long limit))))

(defn- path-like?
  "Whether p names a file: a non-blank string without NUL, a File or a
   Path."
  [p]
  (or (and (string? p) (not (str/blank? p)) (no-nul? p))
      (instance? File p)
      (instance? Path p)))

(defn- file-spec?
  "Whether x is {:file path} and nothing else."
  [x]
  (and (map? x) (= #{:file} (set (keys x))) (path-like? (:file x))))

(def ^:private option-checks
  {:timeout-ms [(fn [x] (or (= :none x) (and (int-at-most? Integer/MAX_VALUE x) (pos? (long x)))))
                "a positive int of at most Integer/MAX_VALUE milliseconds, or :none"]
   :extra-env [(fn [m] (and (map? m) (every? (fn [[k v]] (and (env-name? k) (string? v) (no-nul? v))) m)))
               "a map from variable name to string value"]
   :unset-env [(fn [xs] (and (coll? xs) (not (map? xs)) (every? env-name? xs)))
               "a collection of variable names"]
   :dir [(fn [d] (or (nil? d) (string? d) (instance? File d) (instance? Path d)))
         "nil, a string, a File or a Path"]
   :env [(fn [m] (or (nil? m) (and (map? m) (every? (fn [[k v]] (and (env-name? k) (string? v) (no-nul? v))) m))))
         "nil or a map from variable name to string value"]
   :in [(fn [x] (or (nil? x) (string? x) (bytes? x) (#{:tty :inherit} x) (file-spec? x)))
        "nil, a string, a byte array, :tty, :inherit or {:file path}"]
   :out [(fn [x] (or (nil? x) (#{:inherit :discard} x) (file-spec? x))) "nil, :inherit, :discard or {:file path}"]
   :err [(fn [x] (or (nil? x) (#{:inherit :discard} x))) "nil, :inherit or :discard"]
   :on-out-line [(fn [f] (or (nil? f) (ifn? f))) "nil or a function of one argument"]
   :on-err-line [(fn [f] (or (nil? f) (ifn? f))) "nil or a function of one argument"]
   :on-out-text [(fn [f] (or (nil? f) (ifn? f))) "nil or a function of one argument"]
   :on-err-text [(fn [f] (or (nil? f) (ifn? f))) "nil or a function of one argument"]
   :max-line-bytes [(fn [x] (and (int? x) (<= 1 (long x) 67108864))) "an int from 1 to 67108864"]
   :max-out-bytes [(partial int-at-most? (dec Integer/MAX_VALUE)) "an int from 0 below Integer/MAX_VALUE"]
   :max-err-bytes [(partial int-at-most? (dec Integer/MAX_VALUE)) "an int from 0 below Integer/MAX_VALUE"]
   :out-keep [#{:head :tail} ":head or :tail"]
   :out-raw? [boolean? "a boolean"]
   :err-keep [#{:head :tail} ":head or :tail"]
   :inherit-err? [boolean? "a boolean"]
   :on-start [(fn [f] (or (nil? f) (fn? f))) "nil or a function of one argument"]
   :stop-on-exit? [boolean? "a boolean"]
   :stop-grace-ms [(partial int-at-most? max-stop-grace-ms) "an int from 0 to max-stop-grace-ms milliseconds"]
   :runner [(fn [r] (or (nil? r) (protocol/implements? Runner r))) "nil or a briko.process/Runner"]})

(def ^:private contradictions
  "[option given, options it rules out, why], each refused when given
   together, because the second would be silently ignored."
  [[:out #{:max-out-bytes :out-keep :out-raw?} "stdout that goes elsewhere is not captured"]
   [:inherit-err? #{:max-err-bytes :err-keep :err :on-err-line :on-err-text} "inherited stderr is not captured"]
   [:err #{:max-err-bytes :err-keep :on-err-line :on-err-text} "stderr that goes elsewhere is not captured"]
   [:env #{:extra-env :unset-env} "the environment is given whole"]])

(defn- checked-options
  "opts merged over defaults, refused when an option is unknown to
   defaults, invalid, or ruled out by another one given."
  [opts defaults contradictions]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [given opts
        opts (merge defaults opts)]
    (doseq [[k [valid? wanted]] option-checks
            :when (contains? defaults k)]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    (when-let [both (seq (filter (set (:unset-env opts)) (keys (:extra-env opts))))]
      (refuse! ::invalid-options (str "variables both set and unset: " (pr-str (vec both))) {:option :unset-env}))
    (doseq [k [:on-out-line :on-out-text]]
      (when (and (contains? given k) (#{:inherit :discard} (:out opts)))
        (refuse! ::invalid-options (str ":out " (:out opts) " rules out [" k "]: stdout does not pass through this process")
                 {:option k})))
    (when (and (contains? given :max-line-bytes) (not (or (:on-out-line opts) (:on-err-line opts))))
      (refuse! ::invalid-options ":max-line-bytes needs :on-out-line or :on-err-line" {:option :max-line-bytes}))
    (doseq [[k ruled-out why] contradictions
            :when (get opts k)
            :let [clash (sort (filter (partial contains? given) ruled-out))]
            :when (seq clash)]
      (refuse! ::invalid-options (str k " rules out " (pr-str (vec clash)) ": " why) {:option (first clash)}))
    opts))

(defn- options
  "The run options opts merged over `defaults`, or a refusal."
  [opts]
  (checked-options opts defaults contradictions))

(defn- check-argv!
  "Refuses with ::invalid-argv unless argv is a non-empty sequence of
   strings without NUL whose first element is not blank."
  [argv]
  (when-not (and (sequential? argv)
                 (seq argv)
                 (every? string? argv)
                 (every? no-nul? argv)
                 (not (str/blank? (first argv))))
    ;; The argv is not echoed: it may carry a value the caller considers
    ;; private.
    (refuse! ::invalid-argv
             "the argv must be a non-empty sequence of strings without NUL, starting with a program name"
             {})))

(defn- environment
  "The program's environment: :env when given, else this process's
   environment with :extra-env added and :unset-env removed."
  [{:keys [env extra-env unset-env]}]
  (or env (apply dissoc (merge (into {} (System/getenv)) extra-env) unset-env)))

;; Deadlines

(defn- deadline-of
  "The deadline timeout-ms from now on the system clock, or nil for
   :none. A run of a real program waits in real time, so its deadlines
   are read on `briko.clock/system`; a test that wants no real time
   hands the call a briko.process.fake runner instead."
  [timeout-ms]
  (clock/deadline clock/system timeout-ms))

(defn- remaining-ms
  "Milliseconds until deadline, rounded up so that a partial millisecond
   still counts as time left and zero means the deadline has passed;
   Long/MAX_VALUE without one."
  ^long [deadline]
  (clock/remaining-ms deadline))

(def ^:private setup-ms
  "The bound on creating the pipes of a run without a deadline."
  60000)

;; Streams

(defn- daemon!
  "Starts f on a daemon thread, so a thread blocked on a pipe that some
   detached grandchild holds open never keeps the JVM from exiting."
  ^Thread [f]
  (doto (Thread. ^Runnable f)
    (.setDaemon true)
    (.start)))

(defn- drain!
  "Reads in to its end on a daemon thread, handing every chunk to the
   sink's consume, until it answers false, then calls the sink's :eof, if
   it has one."
  ^Thread [^InputStream in {:keys [consume eof]}]
  (daemon!
   (fn []
     (let [buf (byte-array 8192)]
       (try
         (loop []
           (let [n (.read in buf)]
             (when (and (pos? n) (consume buf n))
               (recur))))
         (catch IOException _ nil)
         (finally
           (try (.close in) (catch IOException _ nil))
           (when eof (eof))))))))

(defn- feed!
  "Writes input to the program's stdin on a daemon thread and closes it. A
   program that exits without reading closes the pipe; that is its
   choice, not an error."
  ^Thread [^OutputStream stdin input]
  (daemon!
   (fn []
     (try
       (when (or (string? input) (bytes? input))
         (.write stdin (if (string? input) (.getBytes ^String input StandardCharsets/UTF_8) ^bytes input))
         (.flush stdin))
       (catch IOException _ nil)
       (finally
         (try (.close stdin) (catch IOException _ nil)))))))

;; Files

(def ^:private tty-path
  "The controlling terminal, read by {:in :tty}."
  "/dev/tty")

(defn- input-file
  "The File the program reads stdin from, or nil when stdin is a pipe.
   Throws an IOException naming the reason when it is not a regular file,
   because opening a named pipe or a device other than the terminal could
   block before the deadline is armed."
  ^File [in]
  (cond
    (= :tty in) (File. ^String tty-path)
    (map? in) (let [f (fs/file (:file in))]
                (when-not (Files/isRegularFile (.toPath f) (make-array LinkOption 0))
                  (throw (IOException. (str "the stdin file " f " is not a regular file"))))
                f)
    :else nil))

;; Output pipes

(def ^:private mkfifo-program
  "The program that creates the named pipes where they are not created
   in this process."
  "mkfifo")

(def ^:private native-mkfifo
  "A function creating one owner-only named pipe in this process, from
   briko.mkfifo, or nil where that cannot be used without a warning or
   at all: under babashka, on a JVM without native access enabled for
   our code, and where the foreign function API is missing."
  (delay
    (when-not (System/getProperty "babashka.version")
      (try
        ((requiring-resolve 'briko.mkfifo/maker))
        ;; A runtime without the foreign function API fails with an Error
        ;; (a native image), and every failure means the program is used.
        #_{:splint/disable [lint/catch-throwable]}
        (catch Throwable _ nil)))))

(defn- run-mkfifo!
  "Creates a named pipe, readable and writable by the owner only, at each
   of paths with the mkfifo program, within the deadline. Returns nil, or
   the reason it could not."
  [paths deadline]
  (try
    (let [proc (.start (doto (ProcessBuilder. ^List (into [mkfifo-program "-m" "600"] paths))
                         (.redirectErrorStream true)))]
      (.close (.getOutputStream proc))
      (if (.waitFor proc (max 1 (remaining-ms deadline)) TimeUnit/MILLISECONDS)
        (when-not (zero? (.exitValue proc))
          (str "mkfifo failed: " (str/trim (String. (.readAllBytes (.getInputStream proc)) StandardCharsets/UTF_8))))
        (do (.destroyForcibly proc)
            "mkfifo overran the deadline")))
    (catch IOException e
      (str "mkfifo could not run: " (ex-message e)))))

(defn- make-fifos!
  "Creates a named pipe, readable and writable by the owner only, at each
   of paths, in this process where native-mkfifo is available and with
   the mkfifo program within the deadline otherwise. Returns nil, or the
   reason it could not."
  [paths deadline]
  (if-let [make! @native-mkfifo]
    (some make! paths)
    (run-mkfifo! paths deadline)))

(defn- open-reader
  "Opens the read end of the named pipe at path. A writer must hold the
   pipe already, or the open blocks until one arrives."
  ^InputStream [^String path]
  (FileInputStream. path))

(defn- open-keeper
  "Opens the named pipe at path for reading and writing, which does not
   block. While it is open, the program's redirect can open the pipe for
   writing and the reader can open it for reading, neither waiting for
   the other, and the pipe cannot reach end of file before the reader
   holds it."
  ^RandomAccessFile [^String path]
  (RandomAccessFile. path "rw"))

(defn- close-quietly
  "Closes c, when there is one, ignoring an IOException."
  [^java.io.Closeable c]
  (when c
    (try (.close c) (catch IOException _ nil))))

(defn- output-holders
  "The pids of other processes holding a file below dir open, read from
   /proc; empty where /proc does not exist or a process's descriptors are
   not ours to read."
  [^String dir]
  (let [self (.pid (java.lang.ProcessHandle/current))
        prefix (str dir File/separator)]
    (distinct
     (for [^File proc-dir (or (.listFiles (File. "/proc")) [])
           :let [pid (parse-long (.getName proc-dir))]
           :when (and pid (not= pid self))
           ^File fd (or (.listFiles (File. proc-dir "fd")) [])
           :let [target (try (str (Files/readSymbolicLink (.toPath fd))) (catch Exception _ ""))]
           :when (str/starts-with? target prefix)]
       pid))))

(defn- kill-holders!
  "Kills every process holding a file below dir open with SIGKILL, looking
   again while a round still found one, so a holder that forked before it
   died is found too."
  [dir]
  (loop [rounds 5]
    (let [pids (output-holders dir)]
      (when (and (seq pids) (pos? rounds))
        (doseq [pid pids]
          (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
            (when (.isPresent h)
              (.destroyForcibly ^java.lang.ProcessHandle (.get h)))))
        (Thread/sleep 20)
        (recur (dec rounds))))))

;; The process tree

(def ^:private children-files?
  "Whether Linux lists each task's children in /proc/<pid>/task/<tid>/children,
   which it does when built with CONFIG_PROC_CHILDREN."
  (delay
    (let [pid (.pid (java.lang.ProcessHandle/current))]
      (.isFile (File. (str "/proc/" pid "/task/" pid "/children"))))))

(defn- child-pids
  "The pids /proc lists as children of any thread of the process pid;
   empty once it has exited. Throws an IOException when a thread's list
   cannot be read."
  [pid]
  (into []
        (comp (mapcat (fn [^File task]
                        (-> (Files/readAllBytes (.toPath (File. task "children")))
                            (String. StandardCharsets/US_ASCII)
                            str/trim
                            (str/split #" "))))
              (keep parse-long))
        (.listFiles (File. (str "/proc/" pid "/task")))))

(defn- children-in-proc
  "The live children of handle, from /proc. A pid is kept only when the
   process now holding it names handle as its parent, so a pid reused
   after its process exited is never taken for a child."
  [^java.lang.ProcessHandle handle]
  (keep (fn [pid]
          (let [^java.util.Optional child (java.lang.ProcessHandle/of (long pid))]
            (when (.isPresent child)
              (let [^java.lang.ProcessHandle child (.get child)
                    ^java.util.Optional parent (.parent child)]
                (when (and (.isPresent parent) (= handle (.get parent)))
                  child)))))
        (child-pids (.pid handle))))

(defn- descendants-of
  "The program's live descendants. Where /proc lists children, walking the
   program's own tree costs a few file reads per descendant;
   ProcessHandle.descendants reads every process on the host, which takes
   milliseconds per sample with hundreds of processes, and is used where
   /proc lists no children or a list could not be read."
  [^Process proc]
  (or (when @children-files?
        (try
          (loop [found [] pending [(.toHandle proc)]]
            (if-let [h (first pending)]
              (let [children (children-in-proc h)]
                (recur (into found children) (into (subvec pending 1) children)))
              found))
          ;; A thread that exited between listing and reading, or a list
          ;; that cannot be read: this sample walks the process table.
          (catch IOException _ nil)))
      (iterator-seq (.iterator (.descendants (.toHandle proc))))))

(defn- sample!
  "Adds the program's live descendants to seen, an atom holding a set of
   ProcessHandles, and drops those that have exited, so a long run that
   starts many short children does not accumulate them."
  [^Process proc seen]
  (let [live (descendants-of proc)]
    (swap! seen (fn [s]
                  (into (into #{} (filter (fn [^java.lang.ProcessHandle h] (.isAlive h))) s)
                        live)))))

(defn- kill-tree!
  "Kills the program and every descendant seen or alive now with SIGKILL,
   the program first, so it starts no further child."
  [^Process proc seen]
  (sample! proc seen)
  (.destroyForcibly proc)
  (run! (fn [^java.lang.ProcessHandle h] (.destroyForcibly h)) @seen))

(defn- kill-all!
  "Kills the program's tree and every process holding one of its output
   pipes below pipe-dir with SIGKILL: how every stop ends."
  [proc seen pipe-dir]
  (kill-tree! proc seen)
  (kill-holders! pipe-dir))

(defn- terminate-all!
  "Asks the program, every descendant seen or alive now and every process
   holding one of its output pipes below pipe-dir to exit, with SIGTERM.
   The program goes first, so a shell that traps the signal runs its trap
   while its children are being asked too."
  [^Process proc seen pipe-dir]
  (sample! proc seen)
  (.destroy proc)
  (run! (fn [^java.lang.ProcessHandle h] (.destroy h)) @seen)
  (doseq [pid (output-holders pipe-dir)]
    (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
      (when (.isPresent h)
        (.destroy ^java.lang.ProcessHandle (.get h))))))

(defn- all-gone?
  "Whether the program and every descendant seen have exited and no
   process holds one of its output pipes below pipe-dir any more."
  [^Process proc seen pipe-dir]
  (and (not (.isAlive proc))
       (not-any? (fn [^java.lang.ProcessHandle h] (.isAlive h)) @seen)
       (empty? (output-holders pipe-dir))))

(def ^:private stop-poll-ms
  "How often a graceful stop looks whether everything it asked has exited."
  20)

(defn- stop-tree!
  "Ends the program's tree and every holder of its output: with a grace
   of 0 by SIGKILL at once, otherwise by SIGTERM to all of them and
   SIGKILL to whatever is left once all are gone or grace-ms passed.
   Children the program starts while it cleans up are sampled into its
   tree, so they are waited for and killed with it. An interruption
   while it waits ends the grace at once, and the thread's interrupt
   flag is set again after the kill."
  [^Process proc seen pipe-dir grace-ms]
  (let [interrupted? (volatile! false)]
    (when (pos? (long grace-ms))
      (terminate-all! proc seen pipe-dir)
      (let [grace (deadline-of grace-ms)]
        (try
          (loop []
            (sample! proc seen)
            (when-not (or (all-gone? proc seen pipe-dir) (zero? (remaining-ms grace)))
              (let [step (max 1 (min (long stop-poll-ms) (remaining-ms grace)))]
                (if (.isAlive proc)
                  (.waitFor proc step TimeUnit/MILLISECONDS)
                  (Thread/sleep step)))
              (recur)))
          (catch InterruptedException _
            (vreset! interrupted? true)))))
    (kill-all! proc seen pipe-dir)
    (when @interrupted?
      (.interrupt (Thread/currentThread)))))

(defn- controller
  "The state of one launched run and the only way to end it early. Every
   transition runs under one lock: :running becomes :done when the run
   finished, or :stopped, :timed-out, :interrupted or :on-start-failed,
   each of which stops the tree and the holders while the lock is held,
   within the grace, so the run cannot return and remove its pipes in the
   middle of a stop, and a second caller, such as the shutdown hook,
   waits until the stop is complete. `halt!` answers whether this call
   ended the run; `terminate!` only sends SIGTERM to a running one."
  [proc seen pipe-dir grace-ms]
  (let [lock (Object.)
        state (volatile! :running)]
    {:state (fn [] @state)
     :terminate! (fn []
                   (when (and (pos? (long grace-ms)) (= :running @state))
                     (terminate-all! proc seen pipe-dir)))
     :halt! (fn [to]
              (locking lock
                (when (= :running @state)
                  (vreset! state to)
                  (stop-tree! proc seen pipe-dir grace-ms)
                  true)))
     :done! (fn []
              (locking lock
                (when (= :running @state)
                  (vreset! state :done))
                @state))}))

(def ^:private grace-ms
  "How long a timed-out run waits for the output its killed tree wrote."
  200)

(defn- await!
  "Waits until the program has exited and both output threads finished, or
   the deadline passed, or stopped? answers true, sampling descendants with
   a growing interval while the program runs. Returns :finished,
   :deadline or :stopped.

   The first sample is taken only after the program ran for one interval:
   the samples serve only to kill a tree that outlives its deadline or is
   stopped, which a program that has exited cannot, and where /proc lists
   no children a sample walks the whole process table, about 15 ms with
   600 processes."
  [^Process proc ^Thread out-thread ^Thread err-thread deadline seen stopped?]
  (loop [interval 10]
    (let [left (remaining-ms deadline)
          step (min left (long interval))]
      (cond
        (stopped?)
        :stopped

        (and (not (.isAlive proc)) (not (.isAlive out-thread)) (not (.isAlive err-thread)))
        :finished

        (zero? left)
        :deadline

        :else
        (do (if (.isAlive proc)
              (when-not (.waitFor proc step TimeUnit/MILLISECONDS)
                (sample! proc seen))
              (.join (if (.isAlive out-thread) out-thread err-thread) step))
            (recur (min 500 (* 2 interval))))))))

(def ^:private null-device
  "Where discarded output goes."
  "/dev/null")

(defn- pipe-paths
  "The named pipes a program's output travels through under opts, below
   pipe-dir: {:out path} for a piped stdout and {:err path} for a piped
   stderr; empty when neither passes through this process."
  [opts ^String pipe-dir]
  (cond-> {}
    (po/piped? (po/out-mode opts)) (assoc :out (str pipe-dir File/separator "out"))
    (po/piped? (po/err-mode opts)) (assoc :err (str pipe-dir File/separator "err"))))

(defn- create-pipes!
  "Creates the named pipes of paths, a map from stream to path, within
   deadline. Returns nil, or the reason it could not."
  [paths deadline]
  (when (seq paths)
    (make-fifos! (vec (vals paths)) deadline)))

(defn- redirect
  "What babashka.process connects a stream in mode to: its pipe at path,
   this process's own stream, or the null device."
  [mode path]
  (case mode
    :inherit :inherit
    :discard (File. ^String null-device)
    (File. ^String path)))

(defn- launch
  "Starts the program with each piped stream redirected to its named pipe
   in paths, the others inherited or discarded, and opens the read ends
   of the pipes. Returns {:proc :readers}, :readers a map from stream to
   InputStream, or {:failure reason} when it did not start."
  [argv {:keys [dir in] :as opts} paths]
  (let [keepers (mapv open-keeper (vals paths))
        started (try
                  (process/process (cond-> {:cmd (vec argv)
                                            :env (environment opts)
                                            :shutdown nil
                                            :out (redirect (po/out-mode opts) (:out paths))
                                            :err (redirect (po/err-mode opts) (:err paths))}
                                     dir (assoc :dir (str dir))
                                     (= :inherit in) (assoc :in :inherit)
                                     (input-file in) (assoc :in (input-file in))))
                  (catch Exception e e))]
    (if (instance? Exception started)
      (do (run! close-quietly keepers)
          {:failure (str "could not run the program: " (po/reason started))})
      (let [^Process proc (:proc started)]
        (try
          {:proc proc :readers (update-vals paths open-reader)}
          (catch Exception e
            (.destroyForcibly proc)
            (throw e))
          (finally
            (run! close-quietly keepers)))))))

(defn- callback-sink
  "sink, with the line and text callbacks opts names for stream, :out or
   :err; a callback that throws is handed to failed!."
  [sink stream opts failed!]
  (po/with-callbacks sink stream opts failed!))

(defn- reader-thread
  "A thread draining the reader of stream into sink, or one that has
   finished already when the stream does not pass through this process."
  ^Thread [readers stream sink]
  (if-let [r (get readers stream)]
    (drain! r sink)
    (daemon! (fn []))))

;; Stopping on JVM exit

(defonce ^:private registry
  ;; id -> {:kill!}, plus :program for a started one, of every run or
  ;; started program on this host with :stop-on-exit? true that has
  ;; neither returned, been closed nor finished on its own.
  (atom {}))

(defn- stop!
  "Stops the programs of entries: sends SIGTERM to every one that has a
   grace first, so their graces run at the same time, then stops each,
   then closes each started one; a run collects its own result."
  [entries]
  (let [entries (vec entries)]
    (doseq [{:keys [terminate!]} entries]
      #_{:splint/disable [lint/catch-throwable]}
      (try (terminate!) (catch Throwable _ nil)))
    (doseq [{:keys [kill!]} entries]
      #_{:splint/disable [lint/catch-throwable]}
      (try (kill!) (catch Throwable _ nil)))
    (doseq [{:keys [program]} entries]
      #_{:splint/disable [lint/catch-throwable]}
      (when program
        (try (-close program) (catch Throwable _ nil))))))

(defn- stop-all!
  "Stops every registered program. What the shutdown hook runs."
  []
  (stop! (vals @registry)))

(def ^:private exit-cleanup-name
  "The name stop-all! is registered under in briko.exit."
  "briko.process: stop the programs that asked to stop on exit")

(defonce ^:private shutdown-hook
  ;; One cleanup for every registered program, registered with briko.exit
  ;; on the first run or start that asks for it. SIGTERM and SIGHUP run
  ;; shutdown hooks and halt the JVM without unwinding any thread, so no
  ;; finally of the caller runs. stop-all! is bounded by the
  ;; longest :stop-grace-ms, the kills and one collection grace per
  ;; program. Holds the briko.exit handle once registered, nil before.
  (atom nil))

(defn- hooked?
  "Whether stop-all! is registered with briko.exit and the JVM is not
   shutting down, registering it on the first call that can. It runs
   before anything is launched, so a program that could not be stopped
   on exit is never started."
  []
  (and (not (exit/exiting?))
       (locking shutdown-hook
         (or (some? @shutdown-hook)
             (try
               (reset! shutdown-hook (exit/register! stop-all! {:name exit-cleanup-name}))
               true
               (catch clojure.lang.ExceptionInfo e
                 (if (= ::exit/exiting (:type (ex-data e)))
                   false
                   (throw e))))))))

(defn- register-for-exit!
  "Registers entry under id to be stopped on exit. When the JVM began
   shutting down since `hooked?` answered, the hook may have read the
   registry before entry was in it, so entry is stopped here instead."
  [id entry]
  (swap! registry assoc id entry)
  (when (exit/exiting?)
    (stop! [entry])))

(defn- run-with-pipes
  "Runs argv with opts, its piped output on named pipes created below
   pipe-dir, until it finished, deadline passed or it was stopped, and
   returns its result."
  [argv {:keys [in max-err-bytes err-keep on-start stop-on-exit? stop-grace-ms] :as opts} deadline ^String pipe-dir]
  (let [hooked (and stop-on-exit? (hooked?))
        paths (pipe-paths opts pipe-dir)
        failure (create-pipes! paths (or deadline (deadline-of setup-ms)))
        out-sink (when-not failure (po/stdout-sink opts))
        {:keys [^Process proc readers] :as launched} (when-not (or failure (:failure out-sink))
                                                       (launch argv opts paths))]
    (if-let [reason (or (some->> failure (str "could not create the output pipes: "))
                        (:failure out-sink)
                        (:failure launched))]
      (do (when-let [finish (:finish out-sink)] (finish))
          (po/launch-failure reason opts))
      (let [err-sink (if (= :capture (po/err-mode opts))
                       (po/capture-sink err-keep max-err-bytes)
                       (po/discard-sink))
            seen (atom #{})
            {:keys [state halt! done! terminate!]} (controller proc seen pipe-dir stop-grace-ms)
            line-error (atom nil)
            ;; The stop runs on a thread of its own, so the reader that
            ;; called the callback keeps draining the pipe during the grace.
            failed! (fn [t]
                      (when (compare-and-set! line-error nil t)
                        (daemon! (fn [] (halt! :on-line-failed)))))
            out-lines (callback-sink out-sink :out opts failed!)
            err-lines (callback-sink err-sink :err opts failed!)
            id (Object.)
            _ (when hooked
                (register-for-exit! id {:kill! (fn [] (halt! :stopped)) :terminate! terminate!}))
            _ (feed! (.getOutputStream proc) in)
            out-thread (reader-thread readers :out out-lines)
            err-thread (reader-thread readers :err err-lines)
            collect! (fn []
                       ;; The pipes close once the killed processes are
                       ;; gone; a short grace collects what they wrote
                       ;; before. A pipe a process out of reach still holds
                       ;; is abandoned to its daemon thread, whose sink no
                       ;; longer accepts bytes once finished.
                       (let [grace (deadline-of grace-ms)]
                         (.waitFor proc (max 1 (remaining-ms grace)) TimeUnit/MILLISECONDS)
                         (.join out-thread (max 1 (remaining-ms grace)))
                         (.join err-thread (max 1 (remaining-ms grace)))))
            interrupted! (fn [^InterruptedException e]
                           (halt! :interrupted)
                           ((:finish out-sink))
                           (.interrupt (Thread/currentThread))
                           (throw e))]
        (try
          (when on-start
            (try
              (on-start {:pid (.pid proc) :stop (fn [] (boolean (halt! :stopped)))})
              (catch InterruptedException e
                (interrupted! e))
              ;; Whatever the callback threw, the program must not outlive it.
              #_{:splint/disable [lint/catch-throwable]}
              (catch Throwable e
                (halt! :on-start-failed)
                (collect!)
                ((:finish out-sink))
                ((:finish err-sink))
                (throw (ex-info "the :on-start callback threw; the program was stopped"
                                {:type ::on-start-failed}
                                e)))))
          (let [outcome (try
                          (await! proc out-thread err-thread deadline seen #(#{:stopped :on-line-failed} (state)))
                          (catch InterruptedException e
                            (interrupted! e)))
                timed-out? (and (= :deadline outcome) (halt! :timed-out))]
            (when-not (= :finished outcome)
              (collect!))
            (let [final (done!)
                  exit (cond
                         timed-out? 124
                         ;; A killed program not reaped within the grace.
                         (.isAlive proc) 137
                         :else (.exitValue proc))
                  result (po/result exit (boolean timed-out?) opts ((:finish out-sink)) ((:finish err-sink)))]
              (when-let [t @line-error]
                (throw (ex-info "an output callback threw; the program was stopped"
                                {:type ::on-line-failed :exit exit}
                                t)))
              (cond-> result
                on-start (assoc :stopped? (= :stopped final)))))
          (finally
            (done!)
            (swap! registry dissoc id)))))))

(defn- run-local
  "Runs argv on this host with opts, already checked, and returns its
   result: what `local-runner` does for `run`."
  [argv opts]
  ;; Realized before the deadline is armed: the first call may load a
  ;; namespace.
  @native-mkfifo
  (let [deadline (deadline-of (:timeout-ms opts))
        pipe-dir (try
                   (str (fs/real-path (fs/create-temp-dir {:prefix "briko-process-"})))
                   (catch IOException e e))]
    (if (instance? IOException pipe-dir)
      (po/launch-failure (str "could not create the output pipes: " (po/reason pipe-dir)) opts)
      (try
        (run-with-pipes argv opts deadline pipe-dir)
        (finally
          (try (fs/delete-tree pipe-dir) (catch IOException _ nil)))))))

(declare local-runner)

(defn run
  "Runs argv, a non-empty sequence of strings whose first element is the
   program, with the options in `defaults`, and returns
   {:exit :out :err :timed-out? :launched? :out-truncated? :err-truncated?},
   with :out nil and :out-bytes and :out-error added when stdout goes to a
   file. A program that cannot be launched answers exit 127, one that
   overruns :timeout-ms answers exit 124 after its process tree was stopped.
   A run whose :out-error is set left an incomplete file, whatever its
   exit. With :on-start the result also carries :stopped?, and a callback
   that throws makes `run` refuse with ::on-start-failed after the
   program was stopped. The argv and options are checked here, before
   the :runner sees them, so every Runner refuses the same calls."
  ([argv] (run argv nil))
  ([argv opts]
   (check-argv! argv)
   (let [{:keys [runner] :as opts} (options opts)]
     (-run (or runner local-runner) argv (dissoc opts :runner)))))

;; Started programs

(def start-defaults
  "The options `start` uses where the caller gives none.

   - :extra-env, :unset-env, :env, :dir, :in, :err, :inherit-err?,
     :on-out-line, :on-err-line, :on-out-text, :on-err-text and
     :max-line-bytes as for `run`. A line or text callback that throws
     stops the program, and `output` then carries :on-line-failed? true.
   - :out, where stdout goes: nil keeps its last bytes; {:file path}
     writes it into the file at path, created owner-only or truncated,
     and refused when path is a symbolic link or not a regular file;
     :inherit and :discard as for `run`.
   - :max-out-bytes, the end of stdout kept: 64 KiB.
   - :max-err-bytes, the end of stderr kept: 64 KiB.
   - :stop-on-exit?, whether the program is stopped when the JVM shuts
     down, also on SIGTERM or SIGHUP: true. With false the caller alone
     decides when it ends, and it may outlive the JVM. While the JVM is
     shutting down, a program with true is not started: `start` answers
     one that did not start, exit 127, with the reason in its stderr.
   - :stop-grace-ms, as for `run`: how long `close`, a throwing line
     callback and the JVM's exit wait after SIGTERM before SIGKILL: 0.
   - :runner, the `Runner` that starts the program, or nil for
     `local-runner`: nil."
  {:extra-env {}
   :unset-env []
   :env nil
   :dir nil
   :in nil
   :out nil
   :err nil
   :max-out-bytes 65536
   :max-err-bytes 65536
   :inherit-err? false
   :on-out-line nil
   :on-err-line nil
   :on-out-text nil
   :on-err-text nil
   :max-line-bytes 65536
   :stop-on-exit? true
   :stop-grace-ms 0
   :runner nil})

(def ^:private start-contradictions
  [[:out #{:max-out-bytes} "stdout that goes elsewhere is not kept"]
   [:inherit-err? #{:max-err-bytes :err :on-err-line :on-err-text} "inherited stderr is not kept"]
   [:err #{:max-err-bytes :on-err-line :on-err-text} "stderr that goes elsewhere is not kept"]
   [:env #{:extra-env :unset-env} "the environment is given whole"]])

(def wait-ready-defaults
  "The options `wait-ready` uses where the caller gives none.

   - :pattern, a regex found in a line of the program's output, or :port,
     a TCP port on the loopback interface that accepts a connection:
     exactly one of them is required.
   - :stream, the output :pattern is looked for in, :out or :err: :out.
   - :host, the loopback address :port is tried on, \"127.0.0.1\" or
     \"::1\": \"127.0.0.1\".
   - :timeout-ms, the deadline in milliseconds: 30000. There is no
     unbounded wait.
   - :settle-ms, how long the program must still run once it became
     ready: 0. A port can accept because another program bound it; a
     program that exits on its own failed bind is told apart this way.
   - :close-on-refusal?, whether a refused or interrupted wait closes
     the program: true."
  {:pattern nil
   :port nil
   :stream :out
   :host "127.0.0.1"
   :timeout-ms 30000
   :settle-ms 0
   :close-on-refusal? true})

(def ^:private wait-ready-checks
  {:pattern [(fn [x] (or (nil? x) (instance? java.util.regex.Pattern x))) "nil or a regex"]
   :port [(fn [x] (or (nil? x) (and (int? x) (<= 1 (long x) 65535)))) "nil or an int from 1 to 65535"]
   :stream [#{:out :err} ":out or :err"]
   :host [#{"127.0.0.1" "::1"} "\"127.0.0.1\" or \"::1\""]
   :timeout-ms [(fn [x] (and (int-at-most? Integer/MAX_VALUE x) (pos? (long x))))
                "a positive int of at most Integer/MAX_VALUE milliseconds"]
   :settle-ms [(partial int-at-most? Integer/MAX_VALUE) "an int from 0 to Integer/MAX_VALUE milliseconds"]
   :close-on-refusal? [boolean? "a boolean"]})

;; Starting

(defn- start-with-pipes
  "Launches argv with its piped output on named pipes below pipe-dir.
   Returns the parts of a started program, or {:failure reason}.
   line-failed! is called with what an output line or text callback
   threw."
  [argv {:keys [in max-err-bytes] :as opts} ^String pipe-dir line-failed!]
  (let [paths (pipe-paths opts pipe-dir)
        failure (create-pipes! paths (deadline-of setup-ms))
        out-sink (when-not failure (po/stdout-sink (assoc opts :out-keep :tail)))
        launched (when-not (or failure (:failure out-sink))
                   (launch argv opts paths))]
    (if-let [reason (or (some->> failure (str "could not create the output pipes: "))
                        (:failure out-sink)
                        (:failure launched))]
      (do (when-let [finish (:finish out-sink)] (finish))
          {:failure reason})
      (let [^Process proc (:proc launched)
            readers (:readers launched)
            err-sink (if (= :capture (po/err-mode opts))
                       (po/tail-sink max-err-bytes)
                       (po/discard-sink))
            out-log (po/line-log)
            err-log (po/line-log)
            out-sink (po/watched out-sink out-log)
            err-sink (po/watched err-sink err-log)]
        (feed! (.getOutputStream proc) in)
        {:proc proc
         :out-sink out-sink
         :err-sink err-sink
         :out-log out-log
         :err-log err-log
         :out-thread (reader-thread readers :out (callback-sink out-sink :out opts line-failed!))
         :err-thread (reader-thread readers :err (callback-sink err-sink :err opts line-failed!))}))))

(defn- failed-program
  "The Program of a program that did not start: never alive, closed with
   127, its reason in the stderr of `output`."
  [reason opts]
  (let [output (dissoc (po/launch-failure reason opts) :exit :timed-out? :launched?)]
    (reify Program
      (-pid [_] nil)
      (-alive? [_] false)
      (-exit [_] 127)
      (-output [_] output)
      (-watch [_ _ _ _] (fn []))
      (-accepts? [_ _ _ _] false)
      (-close [_] 127))))

(defn- started-program
  "The Program of a program started on this host. One lock orders its
   states: :running becomes :finished when the program exited and its
   output closed, or :killed when close or the shutdown hook killed it;
   both end in :closed once close collected what was left. Its kill is
   delivered to kill-box, for an output callback that throws; such
   a throw, held in line-error, shows in `output` as :on-line-failed?."
  [{:keys [^Process proc out-sink err-sink out-log err-log ^Thread out-thread ^Thread err-thread]}
   {:keys [stop-on-exit? stop-grace-ms] :as opts} pipe-dir line-error kill-box]
  (let [lock (Object.)
        state (volatile! :running)
        exit (volatile! nil)
        seen (atom #{})
        id (Object.)
        finish-sinks! (fn [] ((:finish out-sink)) ((:finish err-sink)))
        unregister! (fn [] (swap! registry dissoc id))
        terminate! (fn []
                     (when (and (pos? (long stop-grace-ms)) (= :running @state))
                       (terminate-all! proc seen pipe-dir)))
        kill! (fn []
                (locking lock
                  (when (= :running @state)
                    (vreset! state :killed)
                    (stop-tree! proc seen pipe-dir stop-grace-ms))))
        close! (fn []
                 (locking lock
                   (when (= :running @state)
                     (vreset! state :killed)
                     (stop-tree! proc seen pipe-dir stop-grace-ms))
                   (when (= :killed @state)
                     ;; The pipes close once the killed processes are
                     ;; gone; a pipe a process out of reach still holds
                     ;; is abandoned to its daemon thread, whose sink no
                     ;; longer accepts bytes once finished.
                     (let [grace (deadline-of grace-ms)]
                       (.waitFor proc (max 1 (remaining-ms grace)) TimeUnit/MILLISECONDS)
                       (.join out-thread (max 1 (remaining-ms grace)))
                       (.join err-thread (max 1 (remaining-ms grace))))
                     (vreset! exit (if (.isAlive proc) 137 (.exitValue proc)))
                     (finish-sinks!)
                     (unregister!))
                   (vreset! state :closed)
                   @exit))
        monitor (fn []
                  (try
                    ;; Descendants are sampled while the program runs, so
                    ;; a kill reaches children it detached since.
                    (loop [interval 10]
                      (when-not (.waitFor proc interval TimeUnit/MILLISECONDS)
                        (sample! proc seen)
                        (recur (min 1000 (* 2 interval)))))
                    (.join out-thread)
                    (.join err-thread)
                    (locking lock
                      (when (= :running @state)
                        (vreset! exit (.exitValue proc))
                        (finish-sinks!)
                        (vreset! state :finished)
                        (unregister!)))
                    (catch InterruptedException _ nil)))
        program (reify Program
                  (-pid [_] (.pid proc))
                  (-alive? [_] (.isAlive proc))
                  (-exit [_] (when-not (.isAlive proc) (.exitValue proc)))
                  (-output [_] (cond-> (po/output-of opts ((:peek out-sink)) ((:peek err-sink)))
                                 @line-error (assoc :on-line-failed? true)))
                  (-watch [_ stream pattern matched]
                    (po/watch! (if (= :err stream) err-log out-log) pattern matched))
                  (-accepts? [_ host port timeout-ms] (net/accepts? port {:host host :timeout-ms (max 1 (min 60000 (long timeout-ms)))}))
                  (-close [_] (close!)))]
    ;; Registered before the monitor starts, so a program that finishes at
    ;; once is unregistered after it was registered, never before.
    (when stop-on-exit?
      (register-for-exit! id {:program program :kill! kill! :terminate! terminate!}))
    (deliver kill-box kill!)
    (daemon! monitor)
    program))

(defn- start-local
  "Starts argv on this host with opts, already checked, and returns its
   Program: what `local-runner` does for `start`."
  [argv opts]
  (let [pipe-dir (delay (try
                          (str (fs/real-path (fs/create-temp-dir {:prefix "briko-process-"})))
                          (catch IOException e e)))]
    (cond
      (and (:stop-on-exit? opts) (not (hooked?)))
      (failed-program "the JVM is shutting down; a program that stops on exit cannot be started now" opts)

      (instance? IOException @pipe-dir)
      (failed-program (str "could not create the output pipes: " (po/reason @pipe-dir)) opts)

      :else
      (let [pipe-dir @pipe-dir
            line-error (atom nil)
            kill-box (promise)
            line-failed! (fn [t]
                           (when (compare-and-set! line-error nil t)
                             (when (realized? kill-box)
                               (daemon! @kill-box))))
            parts (try
                    (start-with-pipes argv opts pipe-dir line-failed!)
                    (finally
                      ;; Both ends of every pipe are open now, so the
                      ;; names can go: nothing is left on disk whatever
                      ;; becomes of this JVM. /proc still names a removed
                      ;; pipe by its old path, which the holder kill
                      ;; relies on.
                      (try (fs/delete-tree pipe-dir) (catch IOException _ nil))))]
        (if-let [reason (:failure parts)]
          (failed-program reason opts)
          (let [program (started-program parts opts pipe-dir line-error kill-box)]
            ;; A callback that threw before the kill was delivered.
            (when @line-error (@kill-box))
            program))))))

(def local-runner
  "The `Runner` that runs programs on this host, as the namespace
   docstring describes: what `run` and `start` use when :runner is nil."
  (reify Runner
    (-run [_ argv opts] (run-local argv opts))
    (-start [_ argv opts] (start-local argv opts))))

(defn start
  "Starts argv, a non-empty sequence of strings whose first element is
   the program, to run alongside the caller, with the options in
   `start-defaults`, and returns a handle {:pid :launched?} for `alive?`,
   `output`, `wait-ready` and `close`.

   The program runs without a deadline until it exits or `close` ends it;
   with :stop-on-exit? true, the default, it is also stopped when the JVM
   shuts down. Its output is read all the time, so it never blocks on a
   full pipe, and only the last :max-out-bytes and :max-err-bytes are
   kept. A program that cannot be launched, also for want of `mkfifo`,
   gives a handle with :pid nil and :launched? false that is never alive,
   whose `output` carries the reason in :err and whose `close` answers
   127. Invalid arguments are refused as for `run`, before the :runner
   sees them."
  ([argv] (start argv nil))
  ([argv opts]
   (check-argv! argv)
   (let [{:keys [runner] :as opts} (checked-options opts start-defaults start-contradictions)
         opts (dissoc opts :runner)
         program (-start (or runner local-runner) argv opts)
         pid (-pid program)]
     {:pid pid :launched? (some? pid) ::opts opts ::program program})))

(defn- check-handle!
  "Refuses with ::invalid-handle unless h is a handle `start` returned."
  [h]
  (when-not (and (map? h) (protocol/implements? Program (::program h)))
    (refuse! ::invalid-handle "not a handle returned by start" {})))

(defn alive?
  "Whether the started program is running."
  [h]
  (check-handle! h)
  (boolean (-alive? (::program h))))

(defn output
  "What the started program wrote so far, kept as `start` was told:
   {:out :err :out-truncated? :err-truncated?}, with :out nil and
   :out-bytes and :out-error instead when stdout goes to a file. A set
   :out-error means the file is incomplete. The truncated flags say the
   stream was longer than its limit, so its start is gone."
  [h]
  (check-handle! h)
  (-output (::program h)))

(defn close
  "Ends the started program: stops it, every descendant seen while it
   ran and every process holding its output, within its :stop-grace-ms
   as the namespace docstring describes, waits a short grace for its
   last output, and returns its exit: 137 after SIGKILL, 143 or what its
   handler chose when SIGTERM ended it, its own exit when it had exited
   before, 127 when it never started. Idempotent: a later
   call returns the same exit and kills nothing."
  [h]
  (check-handle! h)
  (-close (::program h)))

(defn- wait-options
  "The options of `wait-ready` for the handle h, merged over
   `wait-ready-defaults`, or a refusal with ::invalid-options."
  [opts h]
  (let [given opts
        _ (when-not (or (nil? opts) (map? opts))
            (refuse! ::invalid-options "the options must be a map" {}))
        _ (when-let [unknown (seq (remove (set (keys wait-ready-defaults)) (keys opts)))]
            (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
        opts (merge wait-ready-defaults opts)]
    (doseq [[k [valid? wanted]] wait-ready-checks]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    (when-not (= 1 (count (filter some? [(:pattern opts) (:port opts)])))
      (refuse! ::invalid-options "exactly one of :pattern and :port must be given" {:option :pattern}))
    (when (and (:pattern opts) (contains? given :host))
      (refuse! ::invalid-options ":pattern rules out [:host]: no port is tried" {:option :host}))
    (when (and (:port opts) (contains? given :stream))
      (refuse! ::invalid-options ":port rules out [:stream]: no output is watched" {:option :stream}))
    (when (and (:pattern opts) (= :err (:stream opts)) (:launched? h) (not= :capture (po/err-mode (::opts h))))
      (refuse! ::invalid-options "stderr does not pass through this process and cannot be watched" {:option :stream}))
    (when (and (:pattern opts) (= :out (:stream opts)) (:launched? h) (#{:inherit :discard} (po/out-mode (::opts h))))
      (refuse! ::invalid-options "stdout does not pass through this process and cannot be watched" {:option :stream}))
    opts))

(defn wait-ready
  "Waits until the started program is ready, with the options in
   `wait-ready-defaults`, and returns the handle: until a line of its
   output matches :pattern, or :port on the loopback interface accepts a
   connection, and the program still runs :settle-ms later.

   A pattern is matched against the lines that arrive while it waits and
   the latest lines before, up to 64 per stream, each up to its first
   4096 bytes; call it soon after `start`, before a chatty program pushes
   its ready line out.

   Refuses with ::exited-before-ready, whose data carries :exit, when the
   program is not running, and with ::ready-timeout when the deadline
   passes; with :close-on-refusal? true, the default, the program is
   closed first. Neither message nor data carries the program's output;
   `output` still holds it. An interrupted wait closes the program the
   same way and rethrows the InterruptedException with the flag set."
  ([h opts]
   (check-handle! h)
   (let [{:keys [pattern port stream host timeout-ms settle-ms close-on-refusal?]} (wait-options opts h)
         program (::program h)
         deadline (deadline-of timeout-ms)
         settle-ns (* 1000000 (long settle-ms))
         matched (promise)
         unwatch (when pattern (-watch program stream pattern matched))
         ready? (fn []
                  (if pattern
                    (realized? matched)
                    (-accepts? program host port (max 1 (min 200 (remaining-ms deadline))))))]
     (try
       (loop [ready-since nil]
         (let [ready-since (or ready-since (when (ready?) (clock/mono-ns clock/system)))]
           (cond
             (not (-alive? program))
             (let [exit (if close-on-refusal? (close h) (-exit program))]
               (refuse! ::exited-before-ready "the program is not running and was not ready" {:exit exit}))

             (and ready-since (>= (unchecked-subtract (clock/mono-ns clock/system) (long ready-since)) settle-ns))
             h

             (zero? (remaining-ms deadline))
             (do (when close-on-refusal? (close h))
                 (refuse! ::ready-timeout (str "the program was not ready within " timeout-ms " ms")
                          {:timeout-ms timeout-ms}))

             :else
             (let [step (max 1 (min 50 (remaining-ms deadline)))]
               (if (and pattern (not ready-since))
                 (deref matched step nil)
                 (Thread/sleep step))
               (recur ready-since)))))
       (catch InterruptedException e
         (when close-on-refusal? (close h))
         (.interrupt (Thread/currentThread))
         (throw e))
       (finally
         (when unwatch (unwatch)))))))
