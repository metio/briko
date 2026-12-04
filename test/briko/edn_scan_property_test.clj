;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-scan-property-test
  (:require [briko.edn :as edn]
            [briko.edn-scan-reference :as reference]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- outcome
  "What scan does to s: :passed, or the :type, message and data of its
   refusal. Anything else thrown escapes and fails the property."
  [scan s opts]
  (try
    (scan s opts)
    :passed
    (catch clojure.lang.ExceptionInfo e
      [(:type (ex-data e)) (ex-message e) (ex-data e)])))

(defn- agree?
  "Whether briko.edn's scan and the reference scan do the same to s."
  [s opts]
  (let [opts (merge edn/defaults opts)]
    (= (outcome reference/scan! s opts)
       (outcome #'edn/scan! s opts))))

;; Pieces the two scans treat specially, the corners where a regex that
;; reads code points and a loop that reads UTF-16 chars could part
;; included: digits inside and outside the Basic Multilingual Plane, lone
;; surrogates, and whitespace Character/isWhitespace does and does not
;; count.
(def ^:private piece
  (gen/elements ["[" "]" "{" "}" "(" ")" "#" "_" "^" ":" "\"" "\\" ";" "\n" "\r" "\t" " " ","
                 "a" "1" "-" "+" "." "e" "N" "M" "/" "'" "~" "@" "`" "%"
                 "#t " "#t" "#u " "#inst " "#_ " "^:m " "#:a" "##" "#{" "#^" "#?" "#<" "#="
                 "12345" "123456789012" "-9" "+1" "1e5" "0x1F" "\\\"" "\\\\"
                 "٣" "𝟎" "\uD835" "\uDFCE" "😀"
                 " " " " "\u001F" "\u000B" "　" " "]))

(def ^:private syntax-dense
  (gen/fmap str/join (gen/vector piece 0 300)))

(def ^:private scan-options
  (gen/hash-map :max-depth (gen/choose 1 8)
                :max-number-chars (gen/choose 1 16)
                :readers (gen/elements [{} {'t identity}])))

(deftest the-scan-agrees-with-the-reference-on-syntax-dense-text
  (holds? 3000
          (prop/for-all [s syntax-dense
                         opts scan-options]
            (agree? s opts))))

(def ^:private screen-options
  (gen/hash-map :max-depth (gen/choose 1 400)
                :max-number-chars (gen/choose 1 16)
                :readers (gen/elements [{} {'t identity}])))

;; Text made mostly of atoms, so that it often holds at most :max-depth
;; of the characters that push a frame and `screened?` decides it.
(def ^:private sparse
  (gen/fmap str/join
            (gen/vector (gen/frequency [[12 (gen/elements ["a" " " "1" "\"abc\"" ":k" "\n" ";c\n" "\\x" "-9" "12345678"
                                                           "\u0663" "\uD835\uDFCE" "\uD835" "\u2028" "\u00A0"])]
                                        [1 piece]])
                        0 300)))

(deftest the-scan-agrees-with-the-reference-where-the-screen-decides
  (holds? 2000
          (prop/for-all [s (gen/one-of [sparse syntax-dense])
                         opts screen-options]
            (agree? s opts))))

(deftest the-screen-passes-a-package-definition-without-the-per-character-scan
  (let [text (str ";; A package definition with a comment on top\n\n"
                  "{:description \"Command-line JSON processor\"\n"
                  " :source {:github \"jqlang/jq\"}\n"
                  " :bins {\"jq\" \"{asset}\"}\n"
                  " :platforms {\"linux-x86_64\" {:asset \"jq-linux-amd64\" :size 1234567}}}\n")
        screen (:screen (#'edn/patterns-for 100))]
    (is (#'edn/screened? text 64 screen))
    (testing "and leaves to the scan what it could refuse"
      (is (not (#'edn/screened? text 5 screen)))
      (is (#'edn/screened? text 6 screen))
      (is (not (#'edn/screened? (str text "#t 1") 64 screen)))
      (is (not (#'edn/screened? (str text (str/join (repeat 101 "1"))) 64 screen)))
      (is (not (#'edn/screened? (str text "\"never closed") 64 screen))))))

(deftest the-scan-agrees-with-the-reference-on-arbitrary-text
  (holds? 1000
          (prop/for-all [s (gen/one-of [gen/string gen/string-ascii gen/string-alphanumeric])
                         opts scan-options]
            (agree? s opts))))

(def ^:private data
  (gen/recursive-gen (fn [inner]
                       (gen/one-of [(gen/vector inner) (gen/list inner) (gen/set inner) (gen/map inner inner)]))
                     (gen/one-of [gen/large-integer (gen/double* {:NaN? false}) gen/string gen/keyword
                                  gen/keyword-ns gen/symbol-ns gen/char gen/boolean (gen/return nil)])))

(deftest the-scan-agrees-with-the-reference-on-printed-data
  (holds? 500
          (prop/for-all [x data
                         opts (gen/one-of [scan-options screen-options])]
            (agree? (pr-str x) opts))))

(deftest the-scan-agrees-with-the-reference-at-the-limits
  (testing "number literals around the limit, signed, with a surrogate or a digit outside the plane"
    (doseq [limit [1 2 3 100]
            text ["1" "12" "123" "+12" "-12" "+" "-" "-a" "1𝟎" "𝟎1" "1\uD83D" "٣٣"
                  (str/join (repeat 100 "1")) (str/join (repeat 101 "1"))]
            wrap [identity #(str "[" % "]") #(str "^:m " %) #(str "[#_ " % " 2]")]]
      (is (agree? (wrap text) {:max-number-chars limit}) (pr-str [limit (wrap text)]))))
  (testing "the largest limit the options accept"
    (is (agree? "[123 abc]" {:max-number-chars (dec Integer/MAX_VALUE)})))
  (testing "strings and character literals that end the text"
    (doseq [text ["\"" "[\"abc" "[\"a\\" "[\\" "\\" "[a \\" "[\"\\\"\"]" ";" "[;\r]"]]
      (is (agree? text {}) text)))
  (testing "nesting exactly at and beyond the limit"
    (doseq [k [63 64 65]
            open ["[" "#{" "#t " "## " "^:m " "#:a{" "#_ "]]
      (is (agree? (str/join (repeat k open)) {:readers {'t identity}}) (pr-str [k open])))))
