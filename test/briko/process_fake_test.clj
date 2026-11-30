;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process-fake-test
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.nio.file Files LinkOption)
           (java.nio.file.attribute PosixFilePermissions)))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (fs/create-temp-dir {:prefix "briko-fake-test-"})]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- holds?
  "Whether the property holds for n trials, reporting the shrunk failure."
  [n property]
  (let [result (tc/quick-check n property)]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

;; The same shape as the real runner

(deftest a-fake-result-has-the-keys-of-a-real-one
  (with-temp-dir [dir]
    (let [script (fake/runner [[["sh" "-c" "printf hi"] {:out "hi"}]
                               [["/nonexistent/briko-no-such-program"] (fake/not-launched)]
                               [["sleep" "5"] (fake/timed-out)]])
          cases [["captured" ["sh" "-c" "printf hi"] {}]
                 ["stdout to a file" ["sh" "-c" "printf hi"] {:out {:file (str (fs/path dir "out"))}}]
                 ["with :on-start" ["sh" "-c" "printf hi"] {:on-start (fn [_])}]
                 ["inherited stderr" ["sh" "-c" "printf hi"] {:inherit-err? true}]
                 ["discarded stdout" ["sh" "-c" "printf hi"] {:out :discard}]
                 ["discarded stderr" ["sh" "-c" "printf hi"] {:err :discard}]
                 ["inherited stderr by :err" ["sh" "-c" "printf hi"] {:err :inherit}]
                 ["with line callbacks" ["sh" "-c" "printf hi"] {:on-out-line identity :on-err-line identity}]
                 ["a whole environment" ["sh" "-c" "printf hi"] {:env {"PATH" "/usr/bin:/bin"}}]
                 ["tail kept" ["sh" "-c" "printf hi"] {:out-keep :tail :err-keep :tail}]
                 ["not launched" ["/nonexistent/briko-no-such-program"] {}]
                 ["not launched, stdout to a file" ["/nonexistent/briko-no-such-program"]
                  {:out {:file (str (fs/path dir "never"))}}]
                 ["not launched, with :on-start" ["/nonexistent/briko-no-such-program"] {:on-start (fn [_])}]
                 ["timed out" ["sleep" "5"] {:timeout-ms 200}]
                 ["timed out, with :on-start" ["sleep" "5"] {:timeout-ms 200 :on-start (fn [_])}]
                 ["stopped from :on-start" ["sleep" "5"] {:timeout-ms 200 :on-start (fn [h] ((:stop h)))}]]]
      (doseq [[what argv opts] cases]
        (let [real (process/run argv opts)
              scripted (process/run argv (assoc opts :runner script))]
          (testing what
            (is (= (set (keys real)) (set (keys scripted))))
            (is (= (select-keys real [:exit :timed-out? :launched? :out-truncated? :err-truncated? :stopped?])
                   (select-keys scripted [:exit :timed-out? :launched? :out-truncated? :err-truncated? :stopped?])))
            (is (= (:out real) (:out scripted)))))))))

(deftest a-fake-handle-and-output-have-the-keys-of-real-ones
  (with-temp-dir [dir]
    (let [script (fake/runner [[["sleep" "300"] {}]
                               [["/nonexistent/briko-no-such-program"] (fake/not-launched)]])]
      (doseq [[what argv opts] [["captured" ["sleep" "300"] {}]
                                ["stdout to a file" ["sleep" "300"] {:out {:file (str (fs/path dir "out"))}}]
                                ["inherited stderr" ["sleep" "300"] {:inherit-err? true}]
                                ["not launched" ["/nonexistent/briko-no-such-program"] {}]
                                ["not launched, stdout to a file" ["/nonexistent/briko-no-such-program"]
                                 {:out {:file (str (fs/path dir "never"))}}]]]
        (let [real (process/start argv opts)
              scripted (process/start argv (assoc opts :runner script))]
          (try
            (testing what
              (is (= (set (keys real)) (set (keys scripted))))
              (is (= (:launched? real) (:launched? scripted)))
              (is (= (process/alive? real) (process/alive? scripted)))
              (is (= (set (keys (process/output real))) (set (keys (process/output scripted)))))
              (is (= (process/close real) (process/close scripted))))
            (finally
              (process/close real))))))))

(deftest the-fake-refuses-what-the-real-runner-refuses
  (let [script (fake/runner [[(constantly true) {}]])]
    (doseq [[argv opts] [[[] nil]
                         [["true" "a\u0000b"] nil]
                         [["true"] {:deadline-ms 10}]
                         [["true"] {:timeout-ms 0}]
                         [["true"] {:out {:file "x"} :max-out-bytes 10}]
                         [["true"] {:inherit-err? true :err-keep :tail}]
                         [["true"] {:extra-env {"A" "1"} :unset-env ["A"]}]
                         [["true"] {:in 42}]]]
      (let [real (refusal #(process/run argv opts))]
        (is (contains? process/refusal-types real) (pr-str argv opts))
        (is (= real (refusal #(process/run argv (assoc opts :runner script)))) (pr-str argv opts))))
    (is (= ::process/invalid-options (refusal #(process/run ["true"] {:runner :local}))))
    (is (= ::process/invalid-options (refusal #(process/start ["true"] {:runner {}}))))
    (doseq [opts [{:timeout-ms 100} {:stop-on-exit? "yes"} {:out {:file "x"} :max-out-bytes 10}]]
      (is (= ::process/invalid-options (refusal #(process/start ["true"] (assoc opts :runner script))))
          (pr-str opts)))
    (is (= [] (fake/calls script)) "a refused call never reaches the runner")))

(deftest a-fake-result-is-bounded-and-decoded-as-a-real-one
  (holds? 40
          (prop/for-all [s (gen/fmap str/join (gen/vector (gen/elements ["a" "z" "é" "€" "😀" "\n" " "]) 0 12))
                         limit (gen/choose 0 12)
                         keep (gen/elements [:head :tail])]
            (let [opts {:max-out-bytes limit :out-keep keep}
                  real (process/run ["printf" "%s" s] opts)
                  scripted (process/run ["printf" "%s" s] (assoc opts :runner (fake/runner [[(constantly true) {:out s}]])))]
              (= (select-keys real [:out :out-truncated?]) (select-keys scripted [:out :out-truncated?]))))))

;; Rules

(deftest the-first-matching-rule-answers
  (let [script (fake/runner [[["git" "status"] {:out "clean"}]
                             [(fn [argv] (= "git" (first argv))) {:exit 2 :err "other git"}]
                             [(fn [argv] (some #{"--ignore-not-found"} argv)) {:out "ignored"}]
                             [(constantly true) {:exit 9}]])
        run (fn [argv] (process/run argv {:runner script}))]
    (is (= {:exit 0 :out "clean"} (select-keys (run ["git" "status"]) [:exit :out])))
    (is (= {:exit 2 :err "other git"} (select-keys (run ["git" "log"]) [:exit :err])))
    (is (= "ignored" (:out (run ["kubectl" "delete" "--ignore-not-found"]))))
    (is (= 9 (:exit (run ["anything"]))))
    (is (= 2 (:exit (run '("git" "status" "--short")))) "an exact matcher compares the whole argv")))

(deftest a-response-function-sees-the-argv-and-the-options
  (let [state (atom {:deleted? false})
        script (fake/runner [[["kubectl" "delete" "pod" "web"] (fn [_ _] (swap! state assoc :deleted? true) {})]
                             [["kubectl" "get" "pod" "web"]
                              (fn [_ opts]
                                (if (:deleted? @state)
                                  {:exit 1 :err "NotFound"}
                                  {:out (str "web " (:timeout-ms opts))}))]])
        run (fn [argv opts] (process/run argv (assoc opts :runner script)))]
    (is (= "web 5000" (:out (run ["kubectl" "get" "pod" "web"] {:timeout-ms 5000}))))
    (is (zero? (:exit (run ["kubectl" "delete" "pod" "web"] nil))))
    (is (= {:exit 1 :err "NotFound"} (select-keys (run ["kubectl" "get" "pod" "web"] nil) [:exit :err])))))

(deftest every-call-is-recorded-with-its-options
  (let [script (fake/runner [[(constantly true) {}]])]
    (process/run ["a" "1"] {:runner script :timeout-ms 5000 :extra-env {"K" "v"}})
    (process/start ["b"] {:runner script :stop-on-exit? false})
    (let [[run start :as calls] (fake/calls script)]
      (is (= 2 (count calls)))
      (is (= [:run ["a" "1"]] [(:op run) (:argv run)]))
      (is (= (merge (dissoc process/defaults :runner) {:timeout-ms 5000 :extra-env {"K" "v"}}) (:opts run))
          "the options as the runner received them: merged over the defaults, without :runner")
      (is (= [:start ["b"]] [(:op start) (:argv start)]))
      (is (false? (:stop-on-exit? (:opts start))))
      (is (not (contains? (:opts start) :runner))))))

(deftest an-unscripted-call-fails-loudly
  (let [script (fake/runner [[["git" "status"] {}]])]
    (let [e (try (process/run ["git" "push" "--force"] {:runner script}) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= ::fake/unscripted (:type (ex-data e))))
      (is (= ["git" "push" "--force"] (:argv (ex-data e))))
      (is (str/includes? (ex-message e) "git"))
      (is (not (process/refusal? e)) "a caller turning briko.process refusals into 127 still sees it")
      (is (fake/refusal? e)))
    (is (= ::fake/unscripted (refusal #(process/start ["ssh"] {:runner script}))))
    (is (= [["git" "push" "--force"] ["ssh"]] (map :argv (fake/calls script)))
        "an unscripted call is recorded before it is refused"))
  (testing "a runner built with :unmatched answers every other call"
    (let [script (fake/runner [] {:unmatched (fake/not-launched)})]
      (is (= {:exit 127 :launched? false} (select-keys (process/run ["x"] {:runner script}) [:exit :launched?])))
      (is (false? (:launched? (process/start ["x"] {:runner script})))))))

;; Simulated outcomes

(deftest timed-out-and-not-launched-answer-124-and-127
  (let [script (fake/runner [[["slow"] (fake/timed-out {:out "partial"})]
                             [["missing"] (fake/not-launched "could not run the program: missing: not found")]])]
    (is (= {:exit 124 :timed-out? true :launched? true :out "partial"}
           (select-keys (process/run ["slow"] {:runner script}) [:exit :timed-out? :launched? :out])))
    (is (= {:exit 127 :timed-out? false :launched? false :out "" :err "could not run the program: missing: not found"}
           (select-keys (process/run ["missing"] {:runner script}) [:exit :timed-out? :launched? :out :err])))
    (is (= (fake/timed-out) {:timed-out? true}))
    (is (= 127 (:exit (process/run ["missing"] {:runner script :on-start (fn [_] (throw (ex-info "never" {})))})))
        "a program that never started calls no :on-start")))

(deftest scripted-output-is-bounded-like-real-output
  (let [script (fake/runner [[["big"] {:out "0123456789" :err "abcdefghij"}]
                             [["flagged"] {:out "x" :out-truncated? true :err-truncated? true}]])]
    (is (= {:out "0123" :out-truncated? true :err "ghij" :err-truncated? true}
           (select-keys (process/run ["big"] {:runner script :max-out-bytes 4 :max-err-bytes 4 :err-keep :tail})
                        [:out :out-truncated? :err :err-truncated?])))
    (is (= {:out-truncated? true :err-truncated? true}
           (select-keys (process/run ["flagged"] {:runner script}) [:out-truncated? :err-truncated?])))
    (is (= {:err "" :err-truncated? false}
           (select-keys (process/run ["flagged"] {:runner script :inherit-err? true}) [:err :err-truncated?]))
        "inherited stderr is not captured")))

(deftest stdout-to-a-file-is-written-as-run-writes-it
  (with-temp-dir [dir]
    (let [script (fake/runner [[["dump"] {:out "data\n"}]])
          target (fs/path dir "out")
          r (process/run ["dump"] {:runner script :out {:file (str target)}})]
      (is (= {:exit 0 :out nil :out-bytes 5 :out-error nil} (select-keys r [:exit :out :out-bytes :out-error])))
      (is (= "data\n" (slurp (str target))))
      (is (= "rw-------" (PosixFilePermissions/toString (Files/getPosixFilePermissions target (make-array LinkOption 0))))
          "created owner-only, as by run")
      (testing "a symbolic link is refused as a launch failure, as by run"
        (let [link (fs/create-sym-link (fs/path dir "link") target)
              r (process/run ["dump"] {:runner script :out {:file (str link)}})]
          (is (= {:exit 127 :launched? false} (select-keys r [:exit :launched?])))
          (is (str/includes? (:err r) "not a regular file")))))))

(deftest on-start-is-called-as-run-calls-it
  (let [script (fake/runner [[(constantly true) {:out "o" :exit 3}]])
        handle (atom nil)]
    (testing "the handle carries a pid no process on the host has"
      (let [r (process/run ["a"] {:runner script :on-start (fn [h] (reset! handle h))})]
        (is (< 4194304 (:pid @handle)))
        (is (= {:exit 3 :stopped? false} (select-keys r [:exit :stopped?])))
        (is (false? ((:stop @handle))) ":stop does nothing once the run returned")))
    (testing "a stop while the program runs ends it with 137, also before a deadline it would overrun"
      (let [r (process/run ["a"] {:runner script :on-start (fn [h] ((:stop h)))})]
        (is (= {:exit 137 :stopped? true} (select-keys r [:exit :stopped?]))))
      (let [r (process/run ["a"] {:runner (fake/runner [[["a"] (fake/timed-out)]]) :on-start (fn [h] ((:stop h)))})]
        (is (= {:exit 137 :stopped? true :timed-out? false} (select-keys r [:exit :stopped? :timed-out?])))))
    (testing "a callback that throws makes run refuse as run does"
      (let [e (try (process/run ["a"] {:runner script :on-start (fn [_] (throw (IllegalStateException. "boom")))})
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (= ::process/on-start-failed (:type (ex-data e))))
        (is (= "boom" (ex-message (ex-cause e))))))
    (testing "an interrupted callback rethrows with the interrupt flag set"
      (is (true? (try
                   (process/run ["a"] {:runner script :on-start (fn [_] (throw (InterruptedException.)))})
                   :returned
                   ;; Reads and clears the flag.
                   (catch InterruptedException _ (Thread/interrupted))))))))

;; Started programs

(deftest a-scripted-program-runs-until-closed
  (let [script (fake/runner [[["tunnel"] {:out "listening\npartial" :ports #{8443}}]])
        h (process/start ["tunnel"] {:runner script})]
    (is (true? (:launched? h)))
    (is (< 4194304 (:pid h)))
    (is (true? (process/alive? h)))
    (is (= "listening\npartial" (:out (process/output h))))
    (is (identical? h (process/wait-ready h {:pattern #"^listening$" :timeout-ms 1000})))
    (is (identical? h (process/wait-ready h {:port 8443 :timeout-ms 1000})))
    (is (= ::process/ready-timeout
           (refusal #(process/wait-ready h {:pattern #"^partial$" :timeout-ms 100 :close-on-refusal? false})))
        "a last line without a newline is not a line while the program runs")
    (is (= ::process/ready-timeout
           (refusal #(process/wait-ready h {:port 9 :timeout-ms 100 :close-on-refusal? false}))))
    (is (= 137 (process/close h)))
    (is (= 137 (process/close h)) "close is idempotent")
    (is (false? (process/alive? h)))
    (is (= ::process/exited-before-ready (refusal #(process/wait-ready h {:port 8443 :timeout-ms 100}))))))

(deftest a-scripted-program-that-exited-is-never-alive
  (let [script (fake/runner [[["ssh"] {:exit 255 :err "bind: Address already in use\nlast"}]])
        h (process/start ["ssh"] {:runner script})]
    (is (false? (process/alive? h)))
    (is (= {:type ::process/exited-before-ready :exit 255}
           (try (process/wait-ready h {:port 8443 :timeout-ms 1000}) nil
                (catch clojure.lang.ExceptionInfo e (ex-data e)))))
    (is (= ::process/exited-before-ready (refusal #(process/wait-ready h {:pattern #"^last$" :stream :err :timeout-ms 1000})))
        "a program that is not running is not ready, whatever it wrote")
    (is (= "bind: Address already in use\nlast" (:err (process/output h))))
    (is (= 255 (process/close h)))))

(deftest a-scripted-program-is-refused-what-a-real-one-is
  (let [script (fake/runner [[(constantly true) {:err "e"}]])
        h (process/start ["x"] {:runner script :inherit-err? true})]
    (is (= ::process/invalid-options (refusal #(process/wait-ready h {:pattern #"e" :stream :err}))))
    (is (= "" (:err (process/output h))) "inherited stderr is not kept")
    (process/close h)))

(deftest a-scripted-program-that-was-not-launched
  (let [h (process/start ["x"] {:runner (fake/runner [[["x"] (fake/not-launched "no x")]])})]
    (is (= {:pid nil :launched? false} (select-keys h [:pid :launched?])))
    (is (false? (process/alive? h)))
    (is (= "no x" (:err (process/output h))))
    (is (= 127 (process/close h)))))

;; Refusals

(deftest malformed-scripts-are-refused
  (doseq [[rules opts] [[{["a"] {}} nil]
                        [[["a"]] nil]
                        [[[["a"] {} :extra]] nil]
                        [[[["a" 1] {}]] nil]
                        [[(list ["a"] {})] nil]
                        [[[:a {}]] nil]
                        [[[["a"] "out"]] nil]
                        [[[["a"] {:exti 1}]] nil]
                        [[[["a"] {:exit 256}]] nil]
                        [[[["a"] {:out 1}]] nil]
                        [[[["a"] {:launched? false :exit 0}]] nil]
                        [[[["a"] {:launched? false :timed-out? true}]] nil]
                        [[[["a"] {:timed-out? true :exit 1}]] nil]
                        [[[["a"] {:ports #{0}}]] nil]
                        [[] {:unmatched "x"}]
                        [[] {:otherwise {}}]
                        [[] []]]]
    (is (= ::fake/invalid-script (refusal #(fake/runner rules opts))) (pr-str rules opts))))

(deftest a-response-for-the-wrong-operation-is-refused
  (let [script (fake/runner [[["run-only"] {:ports #{80}}]
                             [["start-only"] {:timed-out? true}]
                             [["bad-fn"] (fn [_ _] {:exit -1})]
                             [["nil-fn"] (fn [_ _] nil)]])]
    (is (= ::fake/invalid-response (refusal #(process/run ["run-only"] {:runner script}))))
    (is (= ::fake/invalid-response (refusal #(process/start ["start-only"] {:runner script}))))
    (is (= ::fake/invalid-response (refusal #(process/run ["bad-fn"] {:runner script}))))
    (is (= ::fake/invalid-response (refusal #(process/run ["nil-fn"] {:runner script}))))
    (is (= ::fake/invalid-script (refusal #(fake/calls process/local-runner))))
    (is (every? fake/refusal? (map #(ex-info "" {:type %}) fake/refusal-types)))))

;; Streams that do not pass through, line callbacks

(deftest the-fake-hands-scripted-output-to-the-line-callbacks
  (let [script (fake/runner [[(constantly true) {:out "a\r\nb\nlast" :err "e1\n"}]])
        out (atom [])
        err (atom [])
        r (process/run ["x"] {:runner script :on-out-line #(swap! out conj %) :on-err-line #(swap! err conj %)})]
    (is (= ["a" "b" "last"] @out) "a last line without a newline included")
    (is (= ["e1"] @err))
    (is (= "a\r\nb\nlast" (:out r)) "the captured stream is unchanged")))

(deftest the-fake-cuts-long-lines-as-the-real-runner-does
  (let [script (fake/runner [[(constantly true) {:out (str (str/join (repeat 50 "é")) "\nnext\n")}]])
        seen (atom [])]
    (process/run ["x"] {:runner script :on-out-line #(swap! seen conj %) :max-line-bytes 7})
    (is (= ["ééé" "next"] @seen))))

(deftest a-throwing-callback-makes-the-fake-run-refuse
  (let [script (fake/runner [[(constantly true) {:out "a\nb\n" :exit 0}]])
        seen (atom [])
        e (try (process/run ["x"] {:runner script :on-out-line (fn [l] (swap! seen conj l) (throw (ex-info "no" {})))})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= ::process/on-line-failed (:type (ex-data e))))
    (is (= 137 (:exit (ex-data e))))
    (is (= ["a"] @seen) "no line after the throw")))

(deftest discarded-and-inherited-streams-carry-no-scripted-output
  (let [script (fake/runner [[(constantly true) {:out "o\n" :err "e\n" :out-truncated? true :err-truncated? true}]])]
    (is (= {:out nil :err "e\n" :out-truncated? false :err-truncated? true}
           (select-keys (process/run ["x"] {:runner script :out :discard}) [:out :err :out-truncated? :err-truncated?])))
    (is (= {:out "o\n" :err "" :out-truncated? true :err-truncated? false}
           (select-keys (process/run ["x"] {:runner script :err :inherit}) [:out :err :out-truncated? :err-truncated?])))))

(deftest the-fake-records-the-whole-environment-and-the-terminal
  (let [script (fake/runner [[(constantly true) {}]])]
    (process/run ["x"] {:runner script :env {"A" "1"} :in :inherit :out :inherit :err :inherit})
    (is (= {:env {"A" "1"} :in :inherit :out :inherit :err :inherit}
           (select-keys (:opts (first (fake/calls script))) [:env :in :out :err])))))

(deftest a-fake-started-program-hands-over-its-lines
  (let [script (fake/runner [[(constantly true) {:out "ready\npartial" :err "warn\n"}]])
        out (atom [])
        err (atom [])
        h (process/start ["x"] {:runner script :on-out-line #(swap! out conj %) :on-err-line #(swap! err conj %)})]
    (is (= ["ready"] @out) "a running program keeps its partial line")
    (is (= ["warn"] @err))
    (is (process/alive? h))
    (process/close h))
  (testing "an exited program's last line is handed over"
    (let [script (fake/runner [[(constantly true) {:out "done" :exit 0}]])
          out (atom [])]
      (process/start ["x"] {:runner script :on-out-line #(swap! out conj %)})
      (is (= ["done"] @out)))))

(deftest a-fake-started-program-whose-callback-throws-is-killed
  (let [script (fake/runner [[(constantly true) {:out "boom\n"}]])
        h (process/start ["x"] {:runner script :on-out-line (fn [_] (throw (ex-info "no" {})))})]
    (is (not (process/alive? h)))
    (is (true? (:on-line-failed? (process/output h))))
    (is (= 137 (process/close h)))))

(deftest the-fake-refuses-the-options-the-real-runner-refuses
  (let [script (fake/runner [[(constantly true) {}]])]
    (doseq [opts [{:env {"A" "1"} :extra-env {"B" "2"}}
                  {:out :discard :on-out-line identity}
                  {:err :inherit :on-err-line identity}
                  {:max-line-bytes 10}]]
      (is (= ::process/invalid-options (refusal #(process/run ["x"] (assoc opts :runner script)))) (pr-str opts)))))

(deftest every-scripted-line-reaches-the-callback-in-order
  (let [line (gen/fmap #(str/replace % #"[\r\n]" "") gen/string-alphanumeric)]
    (holds? 100
            (prop/for-all [ls (gen/vector line 0 20)
                           tail line]
              (let [script (fake/runner [[(constantly true) {:out (str (str/join (map #(str % "\n") ls)) tail)}]])
                    seen (atom [])]
                (process/run ["x"] {:runner script :on-out-line #(swap! seen conj %)})
                (= (cond-> ls (seq tail) (conj tail)) @seen))))))
