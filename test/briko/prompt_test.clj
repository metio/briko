;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.prompt-test
  (:require [briko.prompt :as prompt]
            [briko.prompt.fake :as fake]
            [briko.terminal.fake :as terminal-fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.io ByteArrayInputStream)))

(def ^:private present
  {:tty {:stdin true :stderr true}})

(defn- opts
  "Options with a fake console answering answers and a fake terminal
   scripted by script (attended by default)."
  ([answers] (opts answers present))
  ([answers script]
   {:console (fake/console answers) :terminal (terminal-fake/terminal script)}))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (prompt/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- bytes-of
  "The bytes of s in UTF-8."
  ^bytes [^String s]
  (.getBytes s "UTF-8"))

(deftest ask-returns-the-line-as-typed
  (let [o (opts ["  hello world  " "" "Größe 東京"])]
    (is (= "  hello world  " (prompt/ask "Name?" o)))
    (is (= "" (prompt/ask "Name?" o)) "an empty line is the empty string")
    (is (= "Größe 東京" (prompt/ask "Name?" o)))
    (is (= ["Name? " "Name? " "Name? "] (fake/shown (:console o))))
    (is (= [{:max-bytes 4096 :hidden? false}] (take 1 (fake/reads (:console o)))))))

(deftest the-question-is-shown-as-one-printable-line
  (let [o (opts ["x"])]
    (prompt/ask (str "Delete\n" (char 27) "[2Jall" (char 0x202e) "?") o)
    (is (= ["Delete all\\u202E? "] (fake/shown (:console o))))))

(deftest a-carriage-return-before-the-line-feed-is-dropped
  (is (= "abc" (prompt/ask "q" (opts [(bytes-of "abc\r\n")])))))

(deftest answers-that-cannot-be-trusted-are-refused
  (testing "the end of input"
    (is (= ::prompt/eof (refusal #(prompt/ask "q" (opts [:eof])))))
    (is (= ::prompt/eof (refusal #(prompt/ask "q" (opts [])))) "a script that ran out"))
  (testing "a line longer than :max-bytes"
    (is (= ::prompt/too-long (refusal #(prompt/ask "q" (assoc (opts ["abcdef"]) :max-bytes 5)))))
    (is (= "abcde" (prompt/ask "q" (assoc (opts ["abcde"]) :max-bytes 5))) "exactly the limit")
    (is (= ::prompt/too-long (refusal #(prompt/ask "q" (assoc (opts [(bytes-of "abcdef")]) :max-bytes 5))))
        "also when the input ends without a line feed"))
  (testing "bytes that are not UTF-8"
    (is (= ::prompt/invalid-answer
           (refusal #(prompt/ask "q" (opts [(byte-array [(unchecked-byte 0x61) (unchecked-byte 0xff) 10])]))))))
  (testing "control characters such as an arrow key's escape sequence"
    (doseq [s [(str "up" (char 27) "[A") (str "a" (char 0) "b") (str "tab" (char 9)) (str "del" (char 0x7f)) (str "c1" (char 0x9b))]]
      (is (= ::prompt/invalid-answer (refusal #(prompt/ask "q" (opts [s])))) (pr-str s)))))

(deftest no-refusal-carries-the-answer
  (doseq [[label o] [["a control character" (opts [(str "s3cret" (char 27))])]
                     ["too long" (assoc (opts ["s3cretlong"]) :max-bytes 3)]]]
    (let [e (try (prompt/ask-secret "Token?" o) nil (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e) label)
      (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) "s3cret"))))))

(deftest a-long-line-is-drained-so-its-tail-cannot-answer-the-next-question
  (let [in (ByteArrayInputStream. (bytes-of "yyyyyyyyyy\nno\n"))]
    (is (= {:too-long true} (prompt/read-line-bytes in 3)))
    (is (= "no" (String. ^bytes (:bytes (prompt/read-line-bytes in 3)) "UTF-8")))
    (is (= {:eof true} (prompt/read-line-bytes in 3)))))

(deftest read-line-bytes-keeps-a-last-line-without-a-line-feed
  (let [in (ByteArrayInputStream. (bytes-of "last"))]
    (is (= "last" (String. ^bytes (:bytes (prompt/read-line-bytes in 10)) "UTF-8")))
    (is (= {:eof true} (prompt/read-line-bytes in 10)))))

(deftest read-line-bytes-accepts-a-crlf-answer-of-exactly-the-limit
  (let [in (ByteArrayInputStream. (bytes-of "abc\r\nabcd\r\nabc\r"))]
    (is (= "abc" (String. ^bytes (:bytes (prompt/read-line-bytes in 3)) "UTF-8")))
    (is (= {:too-long true} (prompt/read-line-bytes in 3)))
    (is (= {:too-long true} (prompt/read-line-bytes in 3)))))

(deftest ask-secret-reads-hidden
  (let [o (opts ["hunter2"])]
    (is (= "hunter2" (prompt/ask-secret "Passphrase?" o)))
    (is (= [{:max-bytes 4096 :hidden? true}] (fake/reads (:console o))))
    (is (= ["Passphrase? "] (fake/shown (:console o))))))

(deftest confirm-is-yes-only-for-y-or-yes
  (doseq [answer ["y" "Y" "yes" "YES" " Yes " "yEs"]]
    (is (true? (prompt/confirm? "Go?" (opts [answer]))) answer))
  (doseq [answer ["" "n" "no" "yess" "ye" "j" "ja" "1" "true" "y es"]]
    (is (false? (prompt/confirm? "Go?" (opts [answer]))) answer))
  (testing "a refused answer is no"
    (is (false? (prompt/confirm? "Go?" (opts [:eof]))))
    (is (false? (prompt/confirm? "Go?" (assoc (opts ["yes"]) :max-bytes 2))))
    (is (false? (prompt/confirm? "Go?" (opts [(str "y" (char 27))]))))
    (is (false? (prompt/confirm? "Go?" (opts [(byte-array [(unchecked-byte 0xff) 10])])))))
  (testing "the question carries the default"
    (let [o (opts ["n"])]
      (prompt/confirm? "Sign all 3?" o)
      (is (= ["Sign all 3? [y/N] "] (fake/shown (:console o)))))))

(deftest the-yes-check-folds-case-independently-of-the-locale
  (let [default (java.util.Locale/getDefault)]
    (try
      (java.util.Locale/setDefault (java.util.Locale/forLanguageTag "tr-TR"))
      (is (true? (prompt/confirm? "Go?" (opts ["YES"]))))
      (is (true? (prompt/typed? "Type it:" "delete-it" (opts ["DELETE-IT"]))) "an I folds to i, not to a dotless i")
      (finally
        (java.util.Locale/setDefault default)))))

(deftest typed-needs-the-word
  (is (true? (prompt/typed? "Type 'yes' to proceed:" "yes" (opts ["yes"]))))
  (is (true? (prompt/typed? "Type 'yes' to proceed:" "yes" (opts ["  YES "]))))
  (doseq [answer ["y" "" "yes please" "no" "ye s"]]
    (is (false? (prompt/typed? "Type 'yes':" "yes" (opts [answer]))) answer))
  (is (false? (prompt/typed? "Type 'yes':" "yes" (opts [:eof]))))
  (is (true? (prompt/typed? "Type the cluster:" "prod-eu-1" (opts ["prod-eu-1"]))))
  (testing "the word must be printable text without whitespace"
    (doseq [word ["" " " "two words" (str "zero" (char 0x200b) "width") nil 5 (str "nl" (char 10))]]
      (is (= ::prompt/invalid-options (refusal #(prompt/typed? "q" word (opts ["x"])))) (pr-str word)))))

(deftest nobody-attended-is-refused-before-anything-is-shown
  (doseq [script [{:tty {:stdin false :stderr true}}
                  {:tty {:stdin true :stderr false}}
                  {:tty {:stdin nil :stderr nil}}
                  {:tty {:stdin nil :stderr nil} :console true}
                  {}]]
    (doseq [[label f] [["ask" #(prompt/ask "q" %)]
                       ["ask-secret" #(prompt/ask-secret "q" %)]
                       ["confirm?" #(prompt/confirm? "q" %)]
                       ["typed?" #(prompt/typed? "q" "yes" %)]]]
      (let [o (opts ["yes"] script)]
        (is (= ::prompt/unattended (refusal #(f o))) (str label " " (pr-str script)))
        (is (empty? (fake/shown (:console o))) "nothing was shown")
        (is (empty? (fake/reads (:console o))) "nothing was read")))))

(deftest options-are-checked
  (doseq [bad [{:max-bytes 0} {:max-bytes 65537} {:max-bytes "10"} {:console :tty} {:terminal {}} {:tim-out 3}]]
    (is (= ::prompt/invalid-options (refusal #(prompt/ask "q" (merge (opts ["x"]) bad)))) (pr-str bad)))
  (is (= ::prompt/invalid-options (refusal #(prompt/ask "q" [:not-a-map]))))
  (is (= ::prompt/invalid-options (refusal #(prompt/ask nil (opts ["x"])))) "the question is a string")
  (is (= ::prompt/invalid-options (refusal #(prompt/confirm? :go (opts ["x"])))))
  (is (= "x" (prompt/ask "q" (assoc (opts ["x"]) :max-bytes 65536)))))

(deftest every-refusal-type-is-listed
  (is (every? prompt/refusal-types [::prompt/invalid-options ::prompt/unattended ::prompt/eof
                                    ::prompt/too-long ::prompt/invalid-answer ::prompt/unavailable]))
  (is (not (prompt/refusal? (ex-info "x" {:type :other})))))

(deftest the-fake-records-and-runs-out
  (let [c (fake/console ["a" :eof "b"])
        o {:console c :terminal (terminal-fake/terminal present)}]
    (is (= "a" (prompt/ask "1" o)))
    (is (= ::prompt/eof (refusal #(prompt/ask "2" o))))
    (is (= "b" (prompt/ask "3" o)))
    (is (= ::prompt/eof (refusal #(prompt/ask "4" o))))
    (is (= ["1 " "2 " "3 " "4 "] (fake/shown c)))
    (is (= 4 (count (fake/reads c)))))
  (is (= "first" (prompt/ask "q" (opts ["first\nsecond"]))) "a line feed ends the scripted line"))

(def ^:private printable-char
  (gen/such-that #(not (or (< (int %) 0x20) (<= 0x7f (int %) 0x9f))) gen/char 100))

(deftest any-printable-line-within-the-limit-comes-back-unchanged
  (is (:pass? (tc/quick-check
               200
               (prop/for-all [s (gen/fmap str/join (gen/vector printable-char 0 40))]
                 (= s (prompt/ask "q" (opts [s]))))))))

(deftest any-line-over-the-limit-is-too-long
  (is (:pass? (tc/quick-check
               200
               (prop/for-all [n (gen/choose 1 30)
                              extra (gen/choose 1 30)]
                 (= ::prompt/too-long
                    (refusal #(prompt/ask "q" (assoc (opts [(str/join (repeat (+ n extra) "a"))]) :max-bytes n)))))))))

(deftest read-line-bytes-never-keeps-more-than-the-limit
  (is (:pass? (tc/quick-check
               200
               (prop/for-all [bs (gen/vector (gen/choose 0 255) 0 200)
                              limit (gen/choose 1 50)]
                 (let [reply (prompt/read-line-bytes (ByteArrayInputStream. (byte-array (map unchecked-byte bs))) limit)]
                   (or (:eof reply) (:too-long reply)
                       (<= (alength ^bytes (:bytes reply)) limit))))))))

(deftest the-console-may-decide-where-the-streams-cannot-be-told
  (let [unknown {:tty {:stdin nil :stderr nil} :console true}]
    (is (= ::prompt/unattended (refusal #(prompt/ask "q" (opts ["x"] unknown)))))
    (is (= "x" (prompt/ask "q" (assoc (opts ["x"] unknown) :when-unknown :console))))
    (is (= ::prompt/unattended (refusal #(prompt/ask "q" (assoc (opts ["x"] {:tty {:stdin false :stderr nil} :console true})
                                                                :when-unknown :console))))
        "a stream known to be redirected still refuses")
    (is (= ::prompt/invalid-options (refusal #(prompt/ask "q" (assoc (opts ["x"]) :when-unknown :yes)))))))
