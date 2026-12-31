;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.text-test
  (:require [briko.json :as json]
            [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private esc "\u001b")

(defrecord Box [label])

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (text/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(deftest strip-escapes-removes-every-kind-of-sequence
  (testing "SGR colours and cursor motion"
    (is (= "red plain" (text/strip-escapes (str esc "[1;31mred" esc "[0m plain"))))
    (is (= "ab" (text/strip-escapes (str "a" esc "[2J" esc "[10;20H" esc "[?25lb")))))
  (testing "OSC 8 hyperlinks keep their text, ended by BEL or ST"
    (is (= "link" (text/strip-escapes (str esc "]8;;https://evil.example\u0007link" esc "]8;;\u0007"))))
    (is (= "link" (text/strip-escapes (str esc "]8;;https://evil.example" esc "\\link" esc "]8;;" esc "\\")))))
  (testing "OSC 52 clipboard writes and window titles"
    (is (= "x" (text/strip-escapes (str esc "]52;c;cm0gLXJmIH4=\u0007x"))))
    (is (= "x" (text/strip-escapes (str esc "]0;title" esc "\\x")))))
  (testing "control strings: DCS, SOS, PM, APC"
    (doseq [intro ["P" "X" "^" "_"]]
      (is (= "ab" (text/strip-escapes (str "a" esc intro "payload" esc "\\b"))) intro)))
  (testing "two-byte and nF escapes"
    (is (= "ab" (text/strip-escapes (str "a" esc "cb"))) "RIS, a full reset")
    (is (= "ab" (text/strip-escapes (str "a" esc "7" esc "8b"))) "save and restore cursor")
    (is (= "ab" (text/strip-escapes (str "a" esc "(0b"))) "designate a character set"))
  (testing "the 8-bit C1 forms"
    (is (= "ab" (text/strip-escapes "a\u009b31mb")))
    (is (= "ab" (text/strip-escapes "a\u009d0;title\u009cb")))
    (is (= "ab" (text/strip-escapes "a\u0090dcs\u009cb"))))
  (testing "an unterminated string ends at the next ESC or the end"
    (is (= "a" (text/strip-escapes (str "a" esc "]0;never ended"))))
    (is (= "ab" (text/strip-escapes (str "a" esc "]0;open" esc "[31mb")))))
  (testing "the unfinished start of a sequence before another goes with it"
    (is (= "0" (text/strip-escapes (str esc esc "[31m0"))))
    (is (= "0" (text/strip-escapes (str esc "(" esc "[0m0"))))
    (is (= "m" (text/strip-escapes (str "\u009b1" esc "[0mm"))))
    (is (= "x" (text/strip-escapes (str esc "[1" esc "]0;t\u0007x")))))
  (testing "a lone ESC, other text and non-strings"
    (is (= esc (text/strip-escapes esc)))
    (is (= "Größe 東京" (text/strip-escapes "Größe 東京")))
    (is (= "" (text/strip-escapes nil)))
    (is (= "42" (text/strip-escapes 42)))))

(deftest hidden-agrees-with-briko-json
  (doseq [cp (concat (range 0 0x3100) (range 0xFE00 0x10000) (range 0xE0000 0xE0200)
                     [0x1F600 0x1F3FB 0x10FFFF 0x20000])]
    (is (= (text/hidden? cp) (json/hidden? cp)) (format "U+%04X" cp)))
  (testing "samples"
    (is (every? text/hidden? [0 0x1B 0x7F 0x85 0x9B 0x200B 0x200D 0x202E 0x2028 0xFEFF 0xFE0F 0xD800 0xE0041]))
    (is (not-any? text/hidden? [0x20 0x41 0xE9 0x6771 0x1F600 0xA0]))))

(deftest printable-shows-what-would-control-the-terminal
  (testing "escape sequences are removed"
    (is (= "red link" (text/printable (str esc "[31mred" esc "[0m " esc "]8;;http://x\u0007link" esc "]8;;\u0007")))))
  (testing "hidden code points are written as visible escapes"
    (is (= "admin\\u200B" (text/printable "admin​")))
    (is (= "evil\\u202Etxt.exe" (text/printable "evil‮txt.exe")))
    (is (= "a\\u0007b" (text/printable "a\u0007b")) "BEL")
    (is (= "a\\u007Fb" (text/printable "a\u007fb")) "DEL")
    (is (= "a\\u001B" (text/printable (str "a" esc))) "a lone ESC")
    (is (= "\\u{E0041}x" (text/printable "󠁁x")) "a tag character above U+FFFF")
    (is (= "a\\uD800b" (text/printable "a\ud800b")) "a lone surrogate"))
  (testing "a C1 control that is no sequence introducer is shown"
    (is (= "a\\u0080b" (text/printable "a\u0080b")))
    (is (= "a\\u009Ab" (text/printable "a\u009ab"))))
  (testing "line breaks, tabs and runs of spaces become one space, the ends trimmed"
    (is (= "one two three four five" (text/printable "  one\ntwo\r\nthree\tfour five\u0085 "))))
  (testing "readable text stays"
    (is (= "Größe 東京 😀 é" (text/printable "Größe 東京 😀 é"))))
  (testing "non-strings"
    (is (= "" (text/printable nil)))
    (is (= ":k" (text/printable :k)))))

(deftest columns-counts-terminal-cells
  (is (zero? (text/columns "")))
  (is (= 5 (text/columns "hello")))
  (is (= 4 (text/columns "東京")) "wide CJK")
  (is (= 4 (text/columns "ＡＢ")) "fullwidth forms")
  (is (= 1 (text/columns "é")) "a combining mark takes none")
  (is (= 2 (text/columns "a​b")) "a zero-width space takes none")
  (is (= 2 (text/columns "😀")) "an emoji")
  (is (= 6 (text/columns "👍🏽👍")) "a skin tone modifier counts on its own, erring wide")
  (is (= 2 (text/columns "한")) "a precomposed Hangul syllable")
  (is (= 2 (text/columns "각")) "conjoining jamo take the width of one syllable")
  (is (= 3 (text/columns (str esc "[1;31mred" esc "[0m"))) "escapes excluded")
  (is (= 1 (text/columns "­")) "the soft hyphen takes one")
  (is (= 1 (text/columns "…")) "ambiguous width counts one")
  (testing "the edges of the wide ranges"
    (is (= [1 2 2 0 1 2 2 1] (mapv text/code-point-columns [0x10FF 0x1100 0x115F 0x1160 0x303F 0xFF01 0x3FFFD 0x40000])))))

(deftest cut-keeps-to-the-width
  (is (= "hello" (text/cut "hello" 5)))
  (is (= "abc…" (text/cut "abcdefgh" 4)))
  (is (= "…" (text/cut "hello" 1)))
  (is (= "" (text/cut "hello" 0)))
  (is (= "" (text/cut "" 0)))
  (testing "wide characters are never split across the budget"
    (is (= "東…" (text/cut "東京東京" 4)))
    (is (= "東京…" (text/cut "東京東京" 6))))
  (testing "a grapheme cluster stays whole"
    (is (= "é…" (text/cut "ééé" 2)))
    (is (= "👍🏽…" (text/cut "👍🏽👍🏽" 5)))
    (is (= "…" (text/cut "👍🏽👍🏽" 4)) "a cluster wider than the room is left out"))
  (testing "a text that fits keeps its escapes; one cut loses them"
    (let [red (str esc "[31mred" esc "[0m")]
      (is (= red (text/cut red 3)))
      (is (= "re…" (text/cut (str red "dish") 3)))))
  (testing "a surrogate pair is never split"
    (is (= "a…" (text/cut "a😀b" 2)))))

(deftest elide-keeps-start-and-end
  (is (= "short" (text/elide "short" 5)))
  (is (= "ab…ij" (text/elide "abcdefghij" 5)))
  (is (= "ab…hij" (text/elide "abcdefghij" 6)))
  (is (= "…" (text/elide "abcdefghij" 1)))
  (is (= "" (text/elide "abcdefghij" 0)))
  (is (= "東…京" (text/elide "東京東京東京" 6)))
  (is (= "é…é" (text/elide "éééé" 3)) "clusters stay whole at both cuts")
  (is (= "re…sh" (text/elide (str esc "[31mreddish" esc "[0m") 5))))

(deftest wrap-breaks-on-whitespace
  (is (= ["one two" "three" "four"] (text/wrap "one two three four" 9)))
  (is (= ["one two" "three" "" "four"] (text/wrap "one two three\n\nfour" 9)) "paragraphs and empty lines stay")
  (is (= ["a" "https://example.org/a/very/long/path" "b"] (text/wrap "a https://example.org/a/very/long/path b" 10))
      "a word wider than the line stays whole")
  (is (= ["東京 東京" "東京"] (text/wrap "東京 東京 東京" 9)) "measured in columns")
  (is (= ["a b"] (text/wrap "  a   b  " 10)) "runs of spaces collapse")
  (is (= [""] (text/wrap "" 10)))
  (is (= ["a" "b"] (text/wrap "a b" 0)))
  (testing "trailing empty lines stay, a final line break ends the last line"
    (is (= ["a" ""] (text/wrap "a\n\n" 10)))
    (is (= [""] (text/wrap "\n" 10)))
    (is (= ["" ""] (text/wrap "\n\n" 10)))
    (is (= [""] (text/wrap "\r\n" 10)))
    (is (= ["a"] (text/wrap "a\n" 10)))))

(deftest table-aligns-by-columns
  (is (= ["NAME  SIZE"
          "a     1"
          "東京  22"]
         (text/table [["NAME" :name] ["SIZE" :size]] [{:name "a" :size 1} {:name "東京" :size 22}])))
  (testing "an accessor may be a function, and a coloured cell lines up"
    (let [red (text/paint "x" "31")]
      (is (= ["A   B" (str red "   y") "zz  w"]
             (text/table [["A" first] ["B" second]] [[red "y"] ["zz" "w"]]))))
    (is (= ["A   B" "xx  1"] (text/table [["A" :a] ["B" :b]] [{:a "xx" :b 1}]))))
  (testing "trailing spaces are trimmed and no rows give no lines"
    (is (= ["A  B" "x"] (text/table [["A" :a] ["B" :b]] [{:a "x" :b ""}])))
    (is (= [] (text/table [["A" :a]] [])))))

(deftest printable-data-walks-every-string
  (let [width-of {nil 10 :name 5}
        data {:name "evil‮name"
              "key\nwith break" ["x\u001b[2Jy" #{"set\u0007"} '("in a list")]
              :n 3
              :nested {:name "abcdefghijk"}}
        out (text/printable-data data #(get width-of % 8) 4)]
    (is (= "evil…" (:name out)))
    (is (= 3 (:n out)))
    (is (= "abcd…" (get-in out [:nested :name])))
    (is (contains? out "key with …"))
    (is (= ["xy" #{"set\\u00…"} ["in a li…"]] (update (get out "key with …") 2 vec))))
  (testing "a record keeps its type"
    (let [r (map->Box {:label "a​"})]
      (is (instance? Box (text/printable-data r (constantly 20) 4)))
      (is (= "a\\u200B" (:label (text/printable-data r (constantly 20) 4))))))
  (testing "beyond max-depth the collection is printed, made printable and cut"
    (is (= {:a "[[\"deep\"]]"} (text/printable-data {:a [["deep"]]} (constantly 40) 0)))
    (is (= {:a ["(0 1 2 3…"]} (text/printable-data {:a [(range)]} (constantly 9) 1))
        "an endless sequence is bounded")))

(deftest printable-data-returns-for-endless-sequences-within-max-depth
  (doseq [[data max-depth] [[[(range)] 1] [(range) 0] [(range) 1] [(range) 3]
                            [{:a (repeat "x")} 4] [[(iterate inc 0)] 2]]]
    (let [out (deref (future (text/printable-data data (constantly 12) max-depth)) 5000 ::timeout)]
      (is (not= ::timeout out) (str "max-depth " max-depth))))
  (is (= ["(0 1 2 3 4…"] (text/printable-data [(range)] (constantly 11) 1)))
  (testing "negative control: a finite lazy sequence within the bound is walked"
    (is (= ["a" "b"] (text/printable-data (map identity ["a" "b"]) (constantly 5) 1)))
    (is (= text/max-sequence-items
           (count (text/printable-data (range text/max-sequence-items) (constantly 5) 1))))))

(deftest paint-wraps-in-sgr
  (is (= (str esc "[1;31mfailed" esc "[0m") (text/paint "failed" "1;31")))
  (is (= (str esc "[32m42" esc "[0m") (text/paint 42 "32"))))

(deftest refusals
  (doseq [bad [-1 1.5 "3" nil (inc (long Integer/MAX_VALUE))]]
    (is (= ::text/invalid-width (refusal #(text/cut "x" bad))) (pr-str bad))
    (is (= ::text/invalid-width (refusal #(text/elide "x" bad))) (pr-str bad))
    (is (= ::text/invalid-width (refusal #(text/wrap "x" bad))) (pr-str bad))
    (is (= ::text/invalid-width (refusal #(text/printable-data {} (constantly 1) bad))) (pr-str bad)))
  (doseq [bad [-1 (inc text/max-pad-width) Integer/MAX_VALUE]]
    (is (= ::text/invalid-width (refusal #(text/pad "a" bad))) (pr-str bad)))
  (is (= text/max-pad-width (count (text/pad "a" text/max-pad-width))) "the bound itself pads")
  (is (= ::text/invalid-width (refusal #(text/printable-data {:a "x"} (constantly nil) 3))))
  (doseq [bad [nil 1.5 "x" [] #{} :k]]
    (is (= ::text/invalid-width (refusal #(text/printable-data {:a "x"} bad 3))) (str "width-of " (pr-str bad))))
  (is (= {:a "x…"} (text/printable-data {:a "xyz"} {:a 2} 3)) "a map is a width-of")
  (doseq [bad [nil [] [["A"]] [["A" :a :b]] [["A" "not-a-fn"]] {:a :b}]]
    (is (= ::text/invalid-columns (refusal #(text/table bad [{:a 1}]))) (pr-str bad)))
  (doseq [bad [nil "" "31m" "1;" "31;\u001b]0;x" "1234" 31 (str/join ";" (repeat 17 "1"))]]
    (is (= ::text/invalid-sgr (refusal #(text/paint "x" bad))) (pr-str bad)))
  (is (= #{::text/invalid-width ::text/invalid-columns ::text/invalid-sgr ::text/invalid-options
           ::text/invalid-number ::text/too-long ::text/too-deep}
         text/refusal-types)))

(defn- deep-vec
  "A vector nested n deep around leaf."
  [n leaf]
  (reduce (fn [acc _] [acc]) leaf (range n)))

(defn- on-a-new-thread
  "What (f) returns on a fresh thread with the default stack, :string for
   a string, the :type of a refusal, or the class of anything else it
   throws, StackOverflowError included."
  [f]
  (deref (future (try (let [v (f)] (if (string? v) :string v))
                      (catch clojure.lang.ExceptionInfo e (refusal (fn [] (throw e))))
                      (catch StackOverflowError t (class t))
                      (catch Exception t (class t))))
         60000 ::timeout))

(deftest printable-data-refuses-a-max-depth-past-the-stack-bound
  (doseq [bad [(inc text/max-data-depth) 1000 Integer/MAX_VALUE]]
    (is (= ::text/invalid-width (refusal #(text/printable-data [] (constantly 1) bad))) (pr-str bad)))
  (doseq [n [1000 2000 100000]]
    (is (vector? (on-a-new-thread #(text/printable-data (deep-vec n "x") (constantly 10) text/max-data-depth)))
        (str n " levels at the largest max-depth")))
  (testing "negative control: data within max-data-depth is walked to its string"
    (is (= (deep-vec 200 "a") (text/printable-data (deep-vec 200 "a") (constantly 10) text/max-data-depth)))))

(deftest text-functions-print-deep-values-or-refuse-them-typed
  (doseq [[label f] [["paint" #(text/paint % "1")] ["printable" text/printable] ["strip-escapes" text/strip-escapes]]
          n [2000 10000 100000]]
    (is (contains? #{:string ::text/too-deep} (on-a-new-thread #(f (deep-vec n 1))))
        (str label " of " n " levels")))
  (let [java-nest (reduce (fn [x _] (java.util.ArrayList. ^java.util.Collection (vector x))) 1 (range 100000))]
    (is (= ::text/too-deep (on-a-new-thread #(text/paint java-nest "1")))
        "nested Java collections print themselves past any print level"))
  (testing "negative control: shallow values print as str prints them"
    (is (= (str "\u001b[1m" [1 [2 {:a "b"}]] "\u001b[0m") (text/paint [1 [2 {:a "b"}]] "1")))
    (is (= "[[1]]" (text/printable [[1]])))
    (is (= "" (text/strip-escapes nil)))))
