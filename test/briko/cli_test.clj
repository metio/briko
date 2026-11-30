;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.cli-test
  (:require [briko.cli :as cli]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private spec
  {:usage "tool [OPTIONS] COMMAND [ARGS]"
   :commands [{:name "fetch" :usage "fetch [SOURCE...]" :desc "Fetch the sources"}
              {:name "list" :desc "List what was fetched"}
              {:name "run" :usage "run COMMAND [ARG...]" :desc "Run a command" :pass-through? true}]
   :options [{:name :config :aliases [:c] :ref "FILE" :desc "The config file"}
             {:name :jobs :coerce :long :default 4 :desc "Parallel jobs"}
             {:name :label :repeat? true :ref "K=V" :desc "A label"}
             {:name :output :coerce #{"json" "text"} :desc "The output format"}
             {:name :dry-run :coerce :boolean :desc "Change nothing"}
             {:name :no-repo :coerce :boolean :desc "Outside a repository"}
             {:name :help :aliases [:h] :coerce :boolean}]
   :notes "Paragraph one.\n\nParagraph two."})

(def ^:private plain
  "A spec without commands."
  {:options [{:name :key} {:name :yes :coerce :boolean}]})

(defn- refusal
  "The ex-data of the refusal (parse argv s), or nil when it parses."
  ([argv] (refusal argv spec))
  ([argv s]
   (try (cli/parse argv s) nil
        (catch clojure.lang.ExceptionInfo e (assoc (ex-data e) :message (ex-message e))))))

(deftest options-are-read-anywhere-around-the-command-and-its-arguments
  (is (= {:command "fetch" :args ["a" "b"] :opts {:config "x" :dry-run true :jobs 4}}
         (cli/parse ["--config" "x" "fetch" "a" "--dry-run" "b"] spec)))
  (is (= {:command "fetch" :args ["a" "b"] :opts {:config "x" :dry-run true :jobs 4}}
         (cli/parse ["fetch" "a" "b" "--dry-run" "-c" "x"] spec))))

(deftest a-valued-option-takes-the-next-token-or-the-text-after-the-equals-sign
  (is (= {:config "a=b" :jobs 4} (:opts (cli/parse ["--config=a=b"] spec))))
  (is (= {:config "" :jobs 4} (:opts (cli/parse ["--config="] spec))))
  (is (= {:config "-x" :jobs 4} (:opts (cli/parse ["-c=-x"] spec))))
  (is (= {:config "-" :jobs 4} (:opts (cli/parse ["--config" "-"] spec)))
      "a lone - is a value, standing for stdin"))

(deftest a-lone-dash-is-a-positional
  (is (= ["-"] (:args (cli/parse ["list" "-"] spec)))))

(deftest a-double-dash-ends-the-options-and-positionals-keep-their-order
  (is (= {:command "fetch" :args ["b" "--dry-run" "--" "-c"] :opts {:jobs 4 :config "a"}}
         (cli/parse ["fetch" "-c" "a" "b" "--" "--dry-run" "--" "-c"] spec)))
  (is (= {:command "list" :args [] :opts {:jobs 4}} (cli/parse ["--" "list"] spec))
      "the command may follow the double dash"))

(deftest a-switch-is-true-when-present-and-false-when-negated
  (is (true? (:dry-run (:opts (cli/parse ["--dry-run"] spec)))))
  (is (false? (:dry-run (:opts (cli/parse ["--no-dry-run"] spec)))))
  (is (not (contains? (:opts (cli/parse [] spec)) :dry-run))))

(deftest an-option-named-like-a-negation-is-that-option
  (is (= {:no-repo true :jobs 4} (:opts (cli/parse ["--no-repo"] spec)))))

(deftest aliases-stand-for-their-option
  (is (true? (:help (:opts (cli/parse ["-h"] spec)))))
  (is (= "f" (:config (:opts (cli/parse ["-c" "f"] spec))))))

(deftest a-repeatable-option-collects-every-value-in-order
  (is (= ["a=1" "b=2" "c=3"] (:label (:opts (cli/parse ["--label" "a=1" "list" "--label=b=2" "--label" "c=3"] spec))))))

(deftest values-are-coerced
  (is (= 12 (:jobs (:opts (cli/parse ["--jobs" "12"] spec)))))
  (is (= -3 (:jobs (:opts (cli/parse ["--jobs=-3"] spec)))))
  (is (= "json" (:output (:opts (cli/parse ["--output" "json"] spec)))))
  (is (= :json (:output (:opts (cli/parse ["--output" "json"] {:options [{:name :output :coerce {"json" :json}}]})))))
  (is (= 5 (:n (:opts (cli/parse ["--n" "5"] {:options [{:name :n :coerce parse-long}]}))))))

(deftest defaults-apply-only-to-absent-options
  (is (= 4 (:jobs (:opts (cli/parse [] spec)))))
  (is (= 1 (:jobs (:opts (cli/parse ["--jobs" "1"] spec)))))
  (is (= ["x"] (:label (:opts (cli/parse [] {:options [{:name :label :repeat? true :default ["x"]}]}))))))

(deftest the-command-is-nil-when-argv-names-none
  (is (= {:command nil :args [] :opts {:jobs 4 :help true}} (cli/parse ["-h"] spec))))

(deftest without-commands-every-positional-is-an-argument
  (is (= {:args ["probe" "x"] :opts {:yes true}} (cli/parse ["probe" "--yes" "x"] plain)))
  (is (= {:args [] :opts {}} (cli/parse nil plain)))
  (is (= {:args ["a"] :opts {}} (cli/parse (list "a") plain))))

(deftest a-pass-through-command-hands-on-everything-from-its-first-argument
  (is (= {:command "run" :args ["make" "--jobs" "x" "--" "-c"] :opts {:dry-run true :jobs 4}}
         (cli/parse ["run" "--dry-run" "make" "--jobs" "x" "--" "-c"] spec)))
  (is (= {:command "run" :args ["--dry-run"] :opts {:jobs 4}}
         (cli/parse ["run" "--" "--dry-run"] spec))))

(deftest an-unknown-option-is-refused-without-its-value
  (let [r (refusal ["--passphrase=hunter2"])]
    (is (= ::cli/unknown-option (:type r)))
    (is (= "--passphrase" (:option r)))
    (is (not (str/includes? (pr-str r) "hunter2"))))
  (is (= ::cli/unknown-option (:type (refusal ["-x"]))))
  (is (= ::cli/unknown-option (:type (refusal ["-ch"]))) "short options do not cluster")
  (is (= ::cli/unknown-option (:type (refusal ["--no-config"]))) "only a switch negates")
  (is (= ::cli/unknown-option (:type (refusal ["--=x"])))))

(deftest an-unknown-option-is-named-in-printable-text
  (let [r (refusal [(str "--evil" (char 27) "[2J" (str/join (repeat 100 "a")))])]
    (is (= ::cli/unknown-option (:type r)))
    (is (not (str/includes? (:option r) (str (char 27)))))
    (is (str/starts-with? (:option r) "--evilaaa"))
    (is (str/ends-with? (:option r) "…"))
    (is (<= (count (:option r)) 64)))
  (testing "hidden code points are shown, not dropped"
    (is (= "--conf\\u200Big" (:option (refusal [(str "--conf" (char 0x200b) "ig")]))))))

(deftest an-unknown-option-or-command-offers-the-nearest-names
  (let [r (refusal ["--configs=x"])]
    (is (= ["--config"] (:suggestions r)))
    (is (= "unknown option --configs; did you mean --config?" (:message r))))
  (let [r (refusal ["--dry-rn"])]
    (is (= ["--dry-run"] (:suggestions r))))
  (let [r (refusal ["fetc"])]
    (is (= ["fetch"] (:suggestions r)))
    (is (= "unknown command fetc; did you mean fetch?" (:message r))))
  (testing "nothing near offers nothing"
    (let [r (refusal ["--zzzzzzzz"])]
      (is (not (contains? r :suggestions)))
      (is (= "unknown option --zzzzzzzz" (:message r)))))
  (testing "a token too long to compare offers nothing and is still refused"
    (let [r (refusal [(str "--" (str/join (repeat 5000 "c")))])]
      (is (= ::cli/unknown-option (:type r)))
      (is (not (contains? r :suggestions))))))

(deftest a-missing-value-is-refused
  (let [r (refusal ["list" "--config"])]
    (is (= ::cli/missing-value (:type r)))
    (is (= "--config" (:option r)))
    (is (= "--config needs a value" (:message r))))
  (testing "the next token looks like an option, so it is not taken as the value"
    (let [r (refusal ["--config" "--dry-run"])]
      (is (= ::cli/missing-value (:type r)))
      (is (str/includes? (:message r) "--config=VALUE")))
    (is (= ::cli/missing-value (:type (refusal ["--jobs" "-3"]))))))

(deftest a-value-given-to-a-switch-is-refused
  (doseq [argv [["--dry-run=false"] ["--dry-run="] ["--no-dry-run=true"] ["-h=1"]]]
    (let [r (refusal argv)]
      (is (= ::cli/unexpected-value (:type r)) (pr-str argv))
      (is (not (str/includes? (:message r) "false"))))))

(deftest a-repeated-option-is-refused-unless-it-repeats
  (doseq [argv [["--config" "a" "--config" "b"] ["-c" "a" "--config=b"]
                ["--dry-run" "--dry-run"] ["--dry-run" "--no-dry-run"]]]
    (let [r (refusal argv)]
      (is (= ::cli/repeated-option (:type r)) (pr-str argv))
      (is (not (str/includes? (:message r) "a\"")))))
  (is (= "--config" (:option (refusal ["--config" "a" "-c" "b"])))))

(deftest a-value-its-coercion-refuses-is-refused-without-the-value
  (doseq [[argv option] [[["--jobs" "many"] "--jobs"]
                         [["--jobs" "4.5"] "--jobs"]
                         [["--jobs" "+4"] "--jobs"]
                         [["--jobs" "99999999999999999999"] "--jobs"]
                         [["--jobs" "٣"] "--jobs"]
                         [["--output" "secretformat"] "--output"]]]
    (let [r (refusal argv)]
      (is (= ::cli/invalid-value (:type r)) (pr-str argv))
      (is (= option (:option r)))
      (is (not (str/includes? (pr-str r) (last argv))))))
  (is (= ::cli/invalid-value (:type (refusal ["--n" "x"] {:options [{:name :n :coerce (fn [_] (throw (Exception. "x")))}]})))))

(deftest an-unknown-command-is-refused
  (let [r (refusal ["fetchall"])]
    (is (= ::cli/unknown-command (:type r)))
    (is (= "fetchall" (:command r)))))

(deftest argv-must-be-a-sequence-of-strings
  (is (= ::cli/invalid-argv (:type (refusal "fetch"))))
  (is (= ::cli/invalid-argv (:type (refusal {:a 1}))))
  (let [r (refusal ["list" :x])]
    (is (= ::cli/invalid-argv (:type r)))
    (is (= 1 (:index r)))))

(deftest a-malformed-spec-is-refused
  (doseq [s [nil
             []
             {:options {:config {}}}
             {:options [{:name "config"}]}
             {:options [{:name :-x}]}
             {:options [{:name :a :aliases [:ab]}]}
             {:options [{:name :a :aliases :a}]}
             {:options [{:name :a :aliases [:1]}]}
             {:options [{:name :a :coerce :int}]}
             {:options [{:name :a :coerce [:string]}]}
             {:options [{:name :a :coerce :boolean :repeat? true}]}
             {:options [{:name :a} {:name :a}]}
             {:options [{:name :a :aliases [:x]} {:name :b :aliases [:x]}]}
             {:commands [{:name :run}]}
             {:commands [{:name "run"} {:name "run"}]}
             {:commands [{:name "-run"}]}]]
    (is (= ::cli/invalid-spec (:type (refusal [] s))) (pr-str s))
    (is (= ::cli/invalid-spec (try (cli/help s) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))) (pr-str s))))

(deftest every-refusal-type-is-listed
  (is (= cli/refusal-types
         (conj (set (map (comp :type refusal)
                         [["--x"] ["--config"] ["--dry-run=1"] ["-h" "-h"] ["--jobs" "x"] ["nope"] [1]]))
               (:type (refusal [] nil))
               (try (cli/help spec {:width 0}) nil
                    (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))

(deftest the-help-text-is-rendered-from-the-spec
  (is (= (str "Usage: tool [OPTIONS] COMMAND [ARGS]\n"
              "\n"
              "Commands:\n"
              "  fetch [SOURCE...]     Fetch the sources\n"
              "  list                  List what was fetched\n"
              "  run COMMAND [ARG...]  Run a command\n"
              "\n"
              "Options:\n"
              "  -c, --config FILE    The config file\n"
              "      --jobs JOBS      Parallel jobs (default: 4)\n"
              "      --label K=V...   A label (repeatable)\n"
              "      --output OUTPUT  The output format\n"
              "      --dry-run        Change nothing\n"
              "      --no-repo        Outside a repository\n"
              "  -h, --help\n"
              "\n"
              "Paragraph one.\n"
              "\n"
              "Paragraph two.\n")
         (cli/help spec {:width 80}))))

(deftest a-left-column-wider-than-half-the-width-puts-its-description-below
  (is (= (str "Commands:\n"
              "  fetch [SOURCE...]\n"
              "                    Fetch the sources\n"
              "  list              List what was\n"
              "                    fetched\n")
         (cli/help {:commands (take 2 (:commands spec))} {:width 40}))))

(deftest the-help-text-wraps-descriptions-to-the-width
  (let [s {:options [{:name :config :desc "The configuration file that every command of the tool reads first"}]}]
    (is (= (str "Options:\n"
                "  --config CONFIG  The configuration\n"
                "                   file that every\n"
                "                   command of the tool\n"
                "                   reads first\n")
           (cli/help s {:width 40})))
    (is (every? #(<= (count %) 40) (str/split-lines (cli/help s {:width 40}))))))

(deftest the-help-text-lists-a-switch-that-defaults-to-true-by-its-negation
  (is (= "Options:\n  --no-install  Install what is missing\n"
         (cli/help {:options [{:name :install :coerce :boolean :default true :desc "Install what is missing"}]}))))

(deftest the-help-text-keeps-a-word-longer-than-the-width-whole
  (is (= "Usage: a\n       verylongword\n" (cli/help {:usage "a verylongword"} {:width 10}))))

(deftest the-help-text-of-an-empty-spec-is-a-newline
  (is (= "\n" (cli/help {}))))

(deftest help-defaults-to-eighty-columns
  (let [s {:notes (str/join " " (repeat 40 "word"))}]
    (is (= (cli/help s {:width 80}) (cli/help s)))))
