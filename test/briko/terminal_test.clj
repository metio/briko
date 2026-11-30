;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.terminal-test
  (:require [briko.terminal :as terminal]
            [briko.terminal.fake :as fake]
            [clojure.test :refer [deftest is testing]]))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (terminal/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- with
  "The options naming a fake terminal scripted by script."
  [script]
  {:terminal (fake/terminal script)})

(deftest terminal-asks-about-the-one-stream
  (let [opts (with {:tty {:stdout true :stderr false :stdin nil}})]
    (is (true? (terminal/terminal? :stdout opts)))
    (is (false? (terminal/terminal? :stderr opts)))
    (is (false? (terminal/terminal? :stdin opts)) "a stream that cannot be told counts as no terminal")
    (is (= [[:tty? :stdout] [:tty? :stderr] [:tty? :stdin]] (fake/calls (:terminal opts)))))
  (is (false? (terminal/terminal? :stdout (with {}))) "a stream the script leaves out is no terminal"))

(deftest color-follows-force-no-color-term-and-tty
  (testing "a terminal is coloured, anything else is not"
    (is (true? (terminal/color? :stdout (with {:tty {:stdout true}}))))
    (is (false? (terminal/color? :stdout (with {:tty {:stdout false}}))))
    (is (false? (terminal/color? :stdout (with {:tty {:stdout nil}}))) "unknown counts as no terminal")
    (is (false? (terminal/color? :stderr (with {:tty {:stdout true}}))) "per stream"))
  (testing "NO_COLOR set and not empty turns colour off"
    (is (false? (terminal/color? :stdout (with {:tty {:stdout true} :env {"NO_COLOR" "1"}}))))
    (is (false? (terminal/color? :stdout (with {:tty {:stdout true} :env {"NO_COLOR" "0"}}))) "any value")
    (is (false? (terminal/color? :stdout (with {:tty {:stdout true} :env {"NO_COLOR" " "}}))) "a blank value is not empty"))
  (testing "an empty NO_COLOR counts as unset, as no-color.org asks"
    (is (true? (terminal/color? :stdout (with {:tty {:stdout true} :env {"NO_COLOR" ""}})))))
  (testing "FORCE_COLOR set and not empty forces colour, over NO_COLOR, TERM=dumb and a pipe"
    (is (true? (terminal/color? :stdout (with {:tty {:stdout false} :env {"FORCE_COLOR" "1"}}))))
    (is (true? (terminal/color? :stdout (with {:env {"FORCE_COLOR" "1" "NO_COLOR" "1" "TERM" "dumb"}}))))
    (is (false? (terminal/color? :stdout (with {:tty {:stdout false} :env {"FORCE_COLOR" ""}}))) "an empty one is unset"))
  (testing "TERM=dumb turns colour off"
    (is (false? (terminal/color? :stdout (with {:tty {:stdout true} :env {"TERM" "dumb"}}))))
    (is (true? (terminal/color? :stdout (with {:tty {:stdout true} :env {"TERM" "xterm-256color"}}))))))

(deftest width-prefers-variables-then-the-terminal
  (is (= 132 (terminal/width (with {:env {"COLUMNS" "132"} :size [50 200]}))))
  (is (= 200 (terminal/width (with {:size [50 200]}))))
  (is (= 80 (terminal/width (with {}))) "the fallback")
  (is (= 40 (terminal/width (merge (with {}) {:fallback 40}))))
  (is (nil? (terminal/width (merge (with {}) {:fallback nil}))))
  (testing "the variables are read in the order given"
    (let [script {:env {"TOOL_WIDTH" "90" "COLUMNS" "132"}}]
      (is (= 90 (terminal/width (merge (with script) {:env ["TOOL_WIDTH" "COLUMNS"]}))))
      (is (= 132 (terminal/width (merge (with (update script :env dissoc "TOOL_WIDTH")) {:env ["TOOL_WIDTH" "COLUMNS"]}))))))
  (testing "a value that is not a positive integer up to max-columns counts as unset"
    (doseq [bad ["" " " "abc" "0" "-5" "12.5" "80x" "10001" "99999999999999999999"]]
      (is (= 200 (terminal/width (with {:env {"COLUMNS" bad} :size [50 200]}))) (pr-str bad)))
    (is (= 100 (terminal/width (with {:env {"COLUMNS" " 100 "}}))) "surrounding whitespace is ignored")
    (is (= 10000 (terminal/width (with {:env {"COLUMNS" "10000"}}))))
    (is (= 80 (terminal/width (with {:size [50 20000]}))) "a terminal size beyond max-columns too"))
  (testing "the terminal is not asked when a variable answers"
    (let [t (fake/terminal {:env {"COLUMNS" "100"} :size [1 2]})]
      (terminal/width {:terminal t})
      (is (= [[:env "COLUMNS"]] (fake/calls t))))))

(deftest parse-size-reads-stty-output
  (is (= [24 80] (terminal/parse-size "24 80\n")))
  (is (= [50 211] (terminal/parse-size "  50\t211  ")))
  (doseq [bad [nil "" "80" "0 80" "24 0" "a b" "24 80 1" "-1 80" "123456 80"]]
    (is (nil? (terminal/parse-size bad)) (pr-str bad))))

(deftest terminal-device-names-terminals-only
  (is (every? terminal/terminal-device? ["/dev/pts/3" "/dev/tty" "/dev/tty1" "/dev/ttyS0" "/dev/console"]))
  (is (not-any? terminal/terminal-device? [nil "" "/dev/null" "/dev/zero" "pipe:[1234]" "socket:[99]" "/tmp/out.log" "/dev/ptmx"])))

(deftest the-system-terminal-reads-the-real-world
  (is (satisfies? terminal/Terminal terminal/system))
  (is (= (System/getenv "PATH") (terminal/env terminal/system "PATH")))
  (is (nil? (terminal/env terminal/system "BRIKO_TERMINAL_TEST_SURELY_UNSET")))
  (doseq [stream [:stdin :stdout :stderr]]
    (is (contains? #{true false nil} (terminal/tty? terminal/system stream)) stream))
  (testing "a size, when there is one, is two positive integers"
    (let [size (terminal/window-size terminal/system)]
      (is (or (nil? size) (and (vector? size) (every? pos-int? size))) (pr-str size))))
  (is (int? (terminal/width)))
  (is (boolean? (terminal/color? :stdout))))

(defrecord QuietTerminal []
  terminal/Terminal
  (env [_ _] nil)
  (tty? [_ _] true)
  (window-size [_] nil)
  (console? [_] false))

(deftest a-record-extending-the-protocol-leaves-the-others-usable
  (is (satisfies? terminal/Terminal terminal/system))
  (is (boolean? (terminal/color? :stdout)))
  (is (true? (terminal/color? :stdout {:terminal (->QuietTerminal)})))
  (is (false? (terminal/color? :stdout (with {})))))

(deftest refusals
  (doseq [bad [:out 1 "stdout" nil]]
    (is (= ::terminal/invalid-stream (refusal #(terminal/terminal? bad (with {})))) (pr-str bad))
    (is (= ::terminal/invalid-stream (refusal #(terminal/color? bad (with {})))) (pr-str bad)))
  (doseq [bad [[] {:term nil} {:terminal "no"} {:terminal nil}]]
    (is (= ::terminal/invalid-options (refusal #(terminal/color? :stdout bad))) (pr-str bad))
    (is (= ::terminal/invalid-options (refusal #(terminal/width bad))) (pr-str bad)))
  (is (= ::terminal/invalid-options (refusal #(terminal/terminal? :stdout {:fallback 3}))) "an option of another function")
  (doseq [bad [{:env "COLUMNS"} {:env [""]} {:env [nil]} {:fallback 0} {:fallback "80"} {:fallback 10001}]]
    (is (= ::terminal/invalid-options (refusal #(terminal/width (merge (with {}) bad)))) (pr-str bad)))
  (is (= #{::terminal/invalid-options ::terminal/invalid-stream} terminal/refusal-types)))

(deftest attended-needs-stdin-and-stderr-to-be-terminals
  (is (true? (terminal/attended? (with {:tty {:stdin true :stderr true}}))))
  (is (true? (terminal/attended? (with {:tty {:stdin true :stderr true :stdout false}})))
      "stdout may be piped, as in a run whose report is captured")
  (doseq [tty [{:stdin true :stderr false} {:stdin false :stderr true} {:stdin false :stderr false} {}]]
    (is (false? (terminal/attended? (with {:tty tty}))) (pr-str tty))))

(deftest attended-is-false-where-a-stream-cannot-be-told
  (doseq [tty [{:stdin nil :stderr nil} {:stdin true :stderr nil} {:stdin nil :stderr true}]]
    (is (false? (terminal/attended? (with {:tty tty :console true}))) (pr-str tty))
    (testing "unless the caller lets the console decide"
      (is (true? (terminal/attended? (merge (with {:tty tty :console true}) {:when-unknown :console}))))
      (is (false? (terminal/attended? (merge (with {:tty tty}) {:when-unknown :console})))))))

(deftest a-stream-known-to-be-redirected-wins-over-the-console
  (doseq [tty [{:stdin false :stderr nil} {:stdin nil :stderr false}]]
    (let [t (fake/terminal {:tty tty :console true})]
      (is (false? (terminal/attended? {:terminal t :when-unknown :console})) (pr-str tty))
      (is (not-any? #{[:console?]} (fake/calls t)) "the console is not asked"))))

(deftest attended-checks-its-options
  (doseq [bad [{:when-unknown :yes} {:when-unknown nil} {:if-unknown :console} {:terminal :system}]]
    (is (= ::terminal/invalid-options (refusal #(terminal/attended? (merge (with {}) bad)))) (pr-str bad))))

(deftest the-system-terminal-answers-console
  (is (boolean? (terminal/console? terminal/system)))
  (is (boolean? (terminal/attended?))))
