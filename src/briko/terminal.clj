;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.terminal
  "Decides how to write to a terminal: whether a stream is one, whether to
   colour it, and how many columns to fill.

   Every decision reads the world through a `Terminal`: the environment,
   whether a standard stream is a terminal, and the size of the
   controlling terminal. `system` reads the real ones, afresh on every
   call; `briko.terminal.fake/terminal` answers from a map, so each
   decision is testable without a terminal. Nothing is read once and kept:
   a caller that wants a decision to hold for a run keeps its result.

   Every function takes an optional map of options:

     :terminal  the Terminal to read; `system` by default

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.process :as process]
            [clojure.string :as str])
  (:import (java.io File IOException)
           (java.nio.file Files)))

(set! *warn-on-reflection* true)

(defprotocol Terminal
  "What a decision reads about the terminal a program writes to."
  (env [terminal name]
    "The value of the environment variable name, or nil when it is unset.")
  (tty? [terminal stream]
    "Whether the standard stream (:stdin, :stdout or :stderr) is a
     terminal: true, false, or nil when that cannot be told.")
  (window-size [terminal]
    "The size of the controlling terminal as [rows columns], or nil when
     there is none or it cannot be read.")
  (console? [terminal]
    "Whether the runtime reports a console for this process (for the JVM,
     System/console is not nil). Its meaning varies by runtime: from Java
     22 on, a JVM may report a console when the standard streams are
     redirected, so it is consulted only where a stream's kind cannot be
     told and the caller asked for it (see `attended?`)."))

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-stream})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; The real terminal

(def ^:private descriptors
  {:stdin 0 :stdout 1 :stderr 2})

(defn terminal-device?
  "Whether target, the path a file descriptor points at, names a terminal
   device: a pseudo-terminal (/dev/pts/…), a terminal line (/dev/tty…) or
   the console. /dev/null and other devices, pipes, sockets and files are
   not."
  [target]
  (boolean (some #(str/starts-with? (str target) %) ["/dev/pts/" "/dev/tty" "/dev/console"])))

(defn- descriptor-target
  "What /proc says the file descriptor fd of this process points at, or nil
   where there is no /proc, as on macOS, or it cannot be read."
  [fd]
  (let [link (.toPath (File. (str "/proc/self/fd/" fd)))]
    (when (Files/isSymbolicLink link)
      (try
        (str (Files/readSymbolicLink link))
        (catch IOException _ nil)))))

(defn- proc-available?
  "Whether this process can see its file descriptors in /proc."
  []
  (.isDirectory (File. "/proc/self/fd")))

(defn parse-size
  "The [rows columns] `stty size` printed as out, two positive integers
   separated by whitespace, or nil for anything else."
  [out]
  (when-let [[_ rows columns] (re-matches #"\s*(\d{1,5})\s+(\d{1,5})\s*" (str out))]
    (let [rows (parse-long rows)
          columns (parse-long columns)]
      (when (and (pos? rows) (pos? columns))
        [rows columns]))))

(defrecord SystemTerminal []
  Terminal
  (env [_ name] (System/getenv ^String name))
  (tty? [_ stream]
    (when (proc-available?)
      (terminal-device? (descriptor-target (descriptors stream)))))
  (window-size [_]
    (let [{:keys [exit out]} (process/run ["stty" "size"] {:in :tty :timeout-ms 2000})]
      (when (zero? (long exit))
        (parse-size out))))
  (console? [_]
    (some? (System/console))))

(def system
  "The Terminal of this process. The environment is System/getenv. A stream
   is a terminal when /proc/self/fd says its descriptor points at a terminal
   device; without /proc that is unknown (nil). The size is what
   `stty size` prints with the controlling terminal as its stdin, run
   through briko.process within 2 seconds, or nil when there is no
   controlling terminal or stty fails. It reports a console when
   System/console is not nil. It is a record, because babashka
   stops counting a reify as satisfying a protocol once a record extends
   that protocol."
  (->SystemTerminal))

;; Options

(def ^:private defaults
  {:terminal system})

(defn- options
  "opts merged over defaults plus extra, refused when an option is
   unknown or its value invalid."
  ([opts] (options opts {} {}))
  ([opts extra checks]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (let [allowed (merge defaults extra)]
     (when-let [unknown (seq (remove (set (keys allowed)) (keys opts)))]
       (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
     (let [opts (merge allowed opts)]
       (when-not (satisfies? Terminal (:terminal opts))
         (refuse! ::invalid-options ":terminal must satisfy briko.terminal/Terminal" {:option :terminal}))
       (doseq [[k [valid? wanted]] checks]
         (when-not (valid? (get opts k))
           (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
       opts))))

(defn- check-stream!
  "Refuses stream with ::invalid-stream unless it is :stdin, :stdout or
   :stderr."
  [stream]
  (when-not (contains? descriptors stream)
    (refuse! ::invalid-stream "the stream must be :stdin, :stdout or :stderr" {:stream stream})))

;; Decisions

(defn terminal?
  "Whether the standard stream (:stdin, :stdout or :stderr) is a terminal.
   A stream whose kind cannot be told counts as no terminal, so nothing
   meant for a terminal reaches an unknown destination. Refuses another
   stream with ::invalid-stream."
  ([stream] (terminal? stream nil))
  ([stream opts]
   (check-stream! stream)
   (true? (tty? (:terminal (options opts)) stream))))

(defn- set-non-empty?
  "Whether the variable name is set and not empty, as no-color.org and
   force-color.org read NO_COLOR and FORCE_COLOR."
  [terminal name]
  (let [v (env terminal name)]
    (and (string? v) (not (.isEmpty ^String v)))))

(defn color?
  "Whether to write ANSI colour to the standard stream, decided in this
   order: FORCE_COLOR set and not empty forces colour (force-color.org);
   NO_COLOR set and not empty turns it off (no-color.org), as does
   TERM=dumb; otherwise colour is on when the stream is a terminal (see
   `terminal?`). An empty NO_COLOR or FORCE_COLOR counts as unset. A flag
   such as --no-color is the caller's to apply on top. Refuses a stream
   other than :stdin, :stdout or :stderr with ::invalid-stream."
  ([stream] (color? stream nil))
  ([stream opts]
   (check-stream! stream)
   (let [{:keys [terminal]} (options opts)]
     (cond
       (set-non-empty? terminal "FORCE_COLOR") true
       (or (set-non-empty? terminal "NO_COLOR") (= "dumb" (env terminal "TERM"))) false
       :else (true? (tty? terminal stream))))))

(def max-columns
  "The widest width `width` takes from a variable or the terminal; a larger
   value counts as unset, so a stray variable cannot make a caller draw a
   rule of millions of columns."
  10000)

(defn- columns-value
  "The width the text v names, a positive integer of at most max-columns,
   or nil."
  [v]
  (when-let [digits (and (string? v) (re-matches #"\s*(\d{1,5})\s*" v))]
    (let [n (parse-long (second digits))]
      (when (<= 1 n max-columns) n))))

(defn width
  "The number of columns to fill: the first of the :env variables (COLUMNS
   by default) that holds a positive integer of at most `max-columns`, else
   the columns of the controlling terminal (see `window-size`), else :fallback (80
   by default, nil allowed). Whether the stream written to is a terminal is
   the caller's to check first: output that is captured usually wants a
   fixed width. Refuses invalid options with ::invalid-options."
  ([] (width nil))
  ([opts]
   (let [{:keys [terminal fallback] variables :env}
         (options opts
                  {:env ["COLUMNS"] :fallback 80}
                  {:env [(fn [xs] (and (sequential? xs) (every? #(and (string? %) (not (str/blank? %))) xs)))
                         "a sequence of variable names"]
                   :fallback [(fn [n] (or (nil? n) (and (int? n) (<= 1 (long n) max-columns))))
                              (str "nil or an int from 1 to " max-columns)]})]
     (or (some #(columns-value (env terminal %)) variables)
         (when-let [[_ columns] (window-size terminal)]
           (when (<= 1 (long columns) max-columns) columns))
         fallback))))

(def ^:private unknown-policies
  #{:unattended :console})

(defn attended?
  "Whether an operator is at a terminal to answer: stdin, where an answer
   is read, and stderr, where a question and a picker are drawn, are both
   terminals. Either stream known not to be one (a pipe, a file,
   /dev/null) makes the answer false, whatever else holds.

   Where a stream's kind cannot be told (no /proc, as on macOS), the
   answer is false by default, because the unsafe mistake is to start a
   confirmation, a picker or a shared session nobody watches. The option
   :when-unknown :console lets the runtime's console decide instead (see
   `console?`); a caller that takes it accepts that a JVM from Java 22 on
   may report a console for redirected streams.

   Options: :terminal, and :when-unknown, :unattended (the default) or
   :console. Refuses anything else with ::invalid-options."
  ([] (attended? nil))
  ([opts]
   (let [{:keys [terminal when-unknown]}
         (options opts
                  {:when-unknown :unattended}
                  {:when-unknown [unknown-policies ":unattended or :console"]})
         in (tty? terminal :stdin)
         err (tty? terminal :stderr)]
     (cond
       (or (false? in) (false? err)) false
       (and (true? in) (true? err)) true
       (= :console when-unknown) (true? (console? terminal))
       :else false))))
