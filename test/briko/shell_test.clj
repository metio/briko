;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.shell-test
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.shell :as shell]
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
      (if (shell/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(deftest quote-sh-always-single-quotes
  (is (= "'abc'" (shell/quote-sh "abc")))
  (is (= "''" (shell/quote-sh "")))
  (is (= "'a b'" (shell/quote-sh "a b")))
  (is (= "'it'\\''s'" (shell/quote-sh "it's")))
  (is (= "'$HOME `id` $(id) \\ \"x\"'" (shell/quote-sh "$HOME `id` $(id) \\ \"x\"")))
  (is (= "'42'" (shell/quote-sh 42))))

(deftest quote-sh-if-needed-leaves-safe-words-bare
  (doseq [w ["abc" "a/b.c" "user@host:22" "--flag=value" "50%" "a+b" "x,y" "-"]]
    (is (= w (shell/quote-sh-if-needed w)) w))
  (doseq [[w quoted] [["" "''"] ["a b" "'a b'"] ["it's" "'it'\\''s'"] ["$x" "'$x'"] ["*" "'*'"]
                      ["=cmd" "'=cmd'"] ["~root" "'~root'"] ["a~b" "'a~b'"] ["a\nb" "'a\nb'"]
                      ["Größe" "'Größe'"] ["!x" "'!x'"] ["a;b" "'a;b'"] ["{a,b}" "'{a,b}'"]]]
    (is (= quoted (shell/quote-sh-if-needed w)) (pr-str w))))

(deftest quote-fish-escapes-backslash-and-quote
  (is (= "'abc'" (shell/quote-fish "abc")))
  (is (= "''" (shell/quote-fish "")))
  (is (= "'it\\'s'" (shell/quote-fish "it's")))
  (is (= "'a\\\\b'" (shell/quote-fish "a\\b")))
  (is (= "'ends\\\\'" (shell/quote-fish "ends\\")))
  (is (= "'$HOME (id)'" (shell/quote-fish "$HOME (id)"))))

(deftest command-line-joins-quoted-words
  (is (= "kubectl get pods -o 'jsonpath={.items[*].metadata.name}'"
         (shell/command-line ["kubectl" "get" "pods" "-o" "jsonpath={.items[*].metadata.name}"])))
  (is (= "vtysh -c 'show evpn mac vni 4208'" (shell/command-line ["vtysh" "-c" "show evpn mac vni 4208"])))
  (is (= "printf ''" (shell/command-line ["printf" ""])))
  (testing "a first word the shell would read as an assignment or as syntax is quoted"
    (is (= "'FOO=bar' printf x" (shell/command-line ["FOO=bar" "printf" "x"])))
    (is (= "'FOO+=bar' x" (shell/command-line ["FOO+=bar" "x"])))
    (is (= "'if' x" (shell/command-line ["if" "x"])))
    (is (= "'time' true" (shell/command-line ["time" "true"])))
    (is (= "env FOO=bar if" (shell/command-line ["env" "FOO=bar" "if"])) "control: later words stay bare"))
  (doseq [bad [[] nil "ls -la" #{"ls"}]]
    (is (= ::shell/invalid-argv (refusal #(shell/command-line bad))) (pr-str bad))))

(deftest export-lines-name-a-checked-variable
  (is (= "export PATH='/a b:/c'" (shell/export-sh "PATH" "/a b:/c")))
  (is (= "set --global --export PATH '/a b:/c'" (shell/export-fish "PATH" "/a b:/c")))
  (doseq [bad ["" "1A" "A-B" "A=B" "A B" "A;rm" nil :PATH "Ä"]]
    (is (= ::shell/invalid-name (refusal #(shell/export-sh bad "v"))) (pr-str bad))
    (is (= ::shell/invalid-name (refusal #(shell/export-fish bad "v"))) (pr-str bad))))

(deftest words-no-shell-can-read-back-are-refused
  (doseq [bad ["a\u0000b" "\u0000" "a\ud800" "\udc00b" "\udc00\ud800" nil :kw ["a"] {:a 1}]
          f [shell/quote-sh shell/quote-sh-if-needed shell/quote-fish]]
    (is (= ::shell/invalid-word (refusal #(f bad))) (pr-str bad)))
  (is (= ::shell/invalid-word (refusal #(shell/command-line ["echo" "a\u0000"]))))
  (is (= ::shell/invalid-word (refusal #(shell/export-sh "A" "a\u0000"))))
  (is (= "'😀'" (shell/quote-sh "😀")) "a surrogate pair is a character like any other"))

;; Round trips through real shells

(def ^:private hostile-char
  "Code points that matter to a shell parser, and others; never NUL or a
   surrogate."
  (gen/one-of [(gen/elements (map int "'\"\\$`!*?[]{}()<>|&;~=#% \t\n\r-.,:@^"))
               (gen/choose 1 0x7f)
               (gen/choose 0x80 0xd7ff)
               (gen/choose 0xe000 0xfffd)
               (gen/choose 0x10000 0x10ffff)]))

(def ^:private hostile-word
  (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
            (gen/vector hostile-char 0 12)))

(defn- program
  "The absolute path of the program named, or nil when it is not
   installed."
  [name]
  (some-> (fs/which name) str))

(defn- printed
  "The words a shell prints for a printf over the given script, split at
   NUL."
  [shell-path script]
  (let [{:keys [exit out err]} (process/run [shell-path "-c" script] {:timeout-ms 10000})]
    (if (zero? (long exit))
      (vec (butlast (str/split (str out "x") #"\u0000")))
      [:failed exit err])))

(defn- round-trips
  "The property that words quoted by quote and given to printf through
   shell-path come back as they went in."
  [shell-path quote]
  (prop/for-all [words (gen/vector hostile-word 1 6)]
    (= words (printed shell-path (str "printf '%s\\000' " (str/join " " (map quote words)))))))

(deftest posix-quoting-round-trips-through-sh-and-bash
  (doseq [name ["sh" "bash" "dash" "zsh"]]
    (if-let [path (program name)]
      (testing name
        (holds? 60 (round-trips path shell/quote-sh))
        (holds? 60 (round-trips path shell/quote-sh-if-needed))
        (holds? 30 (prop/for-all [words (gen/vector hostile-word 1 5)]
                     (= words (printed path (shell/command-line (into ["printf" "%s\\000"] words)))))))
      (println "SKIPPED posix-quoting-round-trips-through-sh-and-bash:" name "is not installed"))))

(deftest fish-quoting-round-trips-through-fish
  (if-let [path (program "fish")]
    (holds? 60 (round-trips path shell/quote-fish))
    (do (println "SKIPPED fish-quoting-round-trips-through-fish: fish is not installed")
        (is (nil? (program "fish")) "fish was looked up and not found"))))

(deftest an-export-line-sets-the-value-it-names
  (let [sh (program "sh")]
    (holds? 40 (prop/for-all [value hostile-word]
                 (= [value] (printed sh (str (shell/export-sh "BRIKO_VALUE" value) "\nprintf '%s\\000' \"$BRIKO_VALUE\"")))))
    (if-let [fish (program "fish")]
      (holds? 40 (prop/for-all [value hostile-word]
                   (= [value] (printed fish (str (shell/export-fish "BRIKO_VALUE" value) "; printf '%s\\000' \"$BRIKO_VALUE\"")))))
      (println "SKIPPED an-export-line-sets-the-value-it-names under fish: fish is not installed"))))

(deftest the-round-trip-can-fail
  (testing "a quote that forgets the single quote inside lets the shell read something else"
    (let [broken (fn [w] (str "'" w "'"))
          result (tc/quick-check 200 (round-trips (program "sh") broken) :seed 11)]
      (is (false? (:pass? result)) "the round trip property catches a broken quote"))))

;; The first word of a command line

(def ^:private reserved-words
  "The reserved words of sh, bash, dash and zsh."
  ["!" "{" "}" "[[" "]]" "case" "do" "done" "elif" "else" "esac" "fi" "for" "if" "in"
   "then" "until" "while" "function" "select" "time" "coproc" "foreach" "end" "repeat"
   "nocorrect" "declare" "export" "float" "integer" "local" "readonly" "typeset"])

(def ^:private builtin-words
  "The reserved words that are also builtins of bash or zsh, so the shell
   runs its builtin for them, quoted or not, before it looks on PATH."
  #{"declare" "export" "float" "integer" "local" "readonly" "typeset"})

(def ^:private assignment-word
  "A word a shell reads as a variable assignment where a command begins."
  (gen/let [head (gen/elements (seq "abcxyzABCXYZ_"))
            tail (gen/vector (gen/elements (seq "abzAZ09_")) 0 6)
            op (gen/elements ["=" "+="])
            value (gen/vector (gen/elements (seq "abz09_@%+=:,.-")) 0 6)]
    (str head (str/join tail) op (str/join value))))

(defn- with-argv-printers
  "Calls f with a fresh directory and a function that writes a program
   of the given name into it, a script printing its own name and its
   arguments, each followed by NUL. The directory is deleted afterwards."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "briko-shell-"})]
    (try
      (f (str dir)
         (fn [name]
           (let [path (fs/path dir name)]
             (spit (str path) "#!/bin/sh\nprintf '%s\\000' \"${0##*/}\" \"$@\"\n")
             (fs/set-posix-file-permissions path "rwx------"))))
      (finally (fs/delete-tree dir)))))

(defn- runs
  "What shell-path prints when it reads the command line of argv with
   dir first on PATH."
  [shell-path dir argv]
  (printed shell-path (str "PATH=" (shell/quote-sh dir) ":\"$PATH\"\n" (shell/command-line argv))))

(deftest a-command-line-runs-its-first-word-as-the-command
  (doseq [name ["sh" "bash" "dash" "zsh"]]
    (if-let [path (program name)]
      (testing name
        (with-argv-printers
          (fn [dir write!]
            (doseq [command (concat ["argv-printer" "FOO=bar" "FOO+=bar" "_x=" "a=b=c"]
                                    (remove builtin-words reserved-words))]
              (write! command)
              (let [argv [command "if" "FOO=bar" "a b" "$HOME"]]
                (is (= argv (runs path dir argv)) (pr-str command))))
            (holds? 40 (prop/for-all [command (gen/one-of [(gen/elements (remove builtin-words reserved-words)) assignment-word])
                                      args (gen/vector hostile-word 0 4)]
                         (write! command)
                         (= (into [command] args) (runs path dir (into [command] args))))))))
      (println "SKIPPED a-command-line-runs-its-first-word-as-the-command:" name "is not installed"))))
