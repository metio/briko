;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.shell
  "Words and lines for a shell to read back literally: a string quoted so
   that sh, bash, zsh or fish read it as exactly one word holding exactly
   that text, a command line of such words, and a line that exports a
   variable.

   Use it wherever text reaches a shell parser: a reproducer an operator
   pastes, a generated script, the remote command ssh hands to the login
   shell. Running a program never needs it; an argv passed to
   briko.process reaches the program without a shell.

   Every function here quotes for literal reading. Nothing writes a word
   in double quotes, where `$VAR`, `$(...)` and backquotes would still
   expand, because expansion in text from elsewhere is command injection.

   A word cannot hold NUL, which no argv or environment can carry, nor a
   surrogate standing alone, which has no encoding the shell could read
   back; both are refused with ::invalid-word rather than written as
   something the shell reads differently. Every refusal is an ex-info
   whose data carries a stable :type, one of `refusal-types`."
  (:require [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-word ::invalid-name ::invalid-argv})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- lone-surrogate?
  "Whether s holds a surrogate that is not half of a pair."
  [^String s]
  (let [n (.length s)]
    (loop [i 0]
      (if (< i n)
        (let [c (.charAt s i)]
          (cond
            (Character/isHighSurrogate c)
            (if (and (< (inc i) n) (Character/isLowSurrogate (.charAt s (inc i))))
              (recur (+ i 2))
              true)
            (Character/isLowSurrogate c) true
            :else (recur (inc i))))
        false))))

(defn- word!
  "word as a string: a string as it is, a number printed. Refuses
   anything else, a string holding NUL and one holding a surrogate
   standing alone with ::invalid-word."
  ^String [word]
  (let [s (cond (string? word) word
                (number? word) (str word)
                :else (refuse! ::invalid-word "a shell word must be a string or a number" {}))]
    (when (str/includes? s "\u0000")
      (refuse! ::invalid-word "a shell word cannot hold NUL" {}))
    (when (lone-surrogate? s)
      (refuse! ::invalid-word "a shell word cannot hold a surrogate standing alone" {}))
    s))

(defn quote-sh
  "word as one single-quoted word for POSIX sh, bash, dash and zsh,
   which read everything between single quotes literally; a ' inside is
   written '\\''. The result is always quoted, so generated scripts look
   the same whatever they hold: `'a b'`, `''` for the empty string,
   `'it'\\''s'`. Takes a string or a number; refuses anything else, NUL
   and a surrogate standing alone with ::invalid-word."
  [word]
  (str "'" (str/replace (word! word) "'" "'\\''") "'"))

(def ^:private bare-word
  "A word every POSIX shell reads as itself unquoted as an argument:
   letters, digits and _ @ % + = : , . / -, not starting with = or ~
   (zsh expands a word starting with = to a command's path, and every
   shell a leading ~ to a home directory). Where a command begins, some
   such words are assignments or syntax; see `quote-command-name`."
  #"[A-Za-z0-9_@%+:,./-][A-Za-z0-9_@%+=:,./-]*")

(defn quote-sh-if-needed
  "word as one word for POSIX sh, bash, dash and zsh: as it is when it is
   not empty and holds only letters, digits and _ @ % + = : , . / - (and
   does not start with = or ~), else as `quote-sh` writes it. A recorded
   command line stays readable this way. A bare word is read as itself
   as an argument; the first word of a command line needs
   `command-line`, which also quotes an assignment or a reserved word
   there. Refuses what `quote-sh` refuses."
  [word]
  (let [s (word! word)]
    (if (re-matches bare-word s) s (quote-sh s))))

(defn quote-fish
  "word as one single-quoted word for fish, which reads \\\\ and \\' as
   escapes inside single quotes and everything else literally: `'a b'`,
   `''`, `'it\\'s'`. Refuses what `quote-sh` refuses."
  [word]
  (str "'" (-> (word! word) (str/replace "\\" "\\\\") (str/replace "'" "\\'")) "'"))

(def ^:private reserved-words
  "The words sh, bash, dash or zsh read as syntax instead of as a
   command name when they stand unquoted where a command begins. Only
   those made of the characters of `bare-word` matter here, because
   `quote-sh-if-needed` quotes the others anyway."
  #{"!" "{" "}" "[[" "]]" "case" "do" "done" "elif" "else" "esac" "fi" "for" "if" "in"
    "then" "until" "while" "function" "select" "time" "coproc" "foreach" "end" "repeat"
    "nocorrect" "declare" "export" "float" "integer" "local" "readonly" "typeset"})

(defn- quote-command-name
  "word as the first word of a command line: as `quote-sh-if-needed`
   writes it, but always quoted when it holds = or is one of
   `reserved-words`. Unquoted, the shell would read `FOO=bar` or
   `FOO+=bar` as a variable assignment for the word after it, and `if`
   or `time` as syntax; a quoted word is neither, so the shell runs the
   command of that name."
  [word]
  (let [s (word! word)]
    (if (or (str/includes? s "=") (contains? reserved-words s))
      (quote-sh s)
      (quote-sh-if-needed s))))

(defn command-line
  "argv, a non-empty sequential collection of words, as one line for a
   POSIX shell: each word as `quote-sh-if-needed` writes it, joined by
   single spaces, so the shell splits it back into exactly argv and runs
   its first word as the command. That first word is also quoted when it
   holds = or is a reserved word of sh, bash, dash or zsh, which the
   shell would otherwise read as an assignment or as syntax:
   `'FOO=bar' printf x`, `'if' x`. Refuses an argv that is not such a
   collection with ::invalid-argv and a word `quote-sh` refuses with
   ::invalid-word."
  [argv]
  (when-not (and (sequential? argv) (seq argv))
    (refuse! ::invalid-argv "the argv must be a non-empty sequential collection of words" {}))
  (str/join " " (cons (quote-command-name (first argv)) (map quote-sh-if-needed (rest argv)))))

(def ^:private variable-name
  "A name every shell accepts for a variable."
  #"[A-Za-z_][A-Za-z0-9_]*")

(defn- name!
  "variable as a string when it is a valid variable name, else a
   ::invalid-name refusal that does not repeat it."
  ^String [variable]
  (when-not (and (string? variable) (re-matches variable-name variable))
    (refuse! ::invalid-name "a variable name must match [A-Za-z_][A-Za-z0-9_]*" {}))
  variable)

(defn export-sh
  "The POSIX shell line `export NAME='value'` that sets the variable
   variable to value, the value quoted by `quote-sh`. Refuses a name that
   is not [A-Za-z_][A-Za-z0-9_]* with ::invalid-name and a value
   `quote-sh` refuses with ::invalid-word."
  [variable value]
  (str "export " (name! variable) "=" (quote-sh value)))

(defn export-fish
  "The fish line `set --global --export NAME 'value'` that sets the
   variable variable to value, the value quoted by `quote-fish`. Refuses
   what `export-sh` refuses."
  [variable value]
  (str "set --global --export " (name! variable) " " (quote-fish value)))
