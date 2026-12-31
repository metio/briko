;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.text-excerpt-test
  (:require [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private esc "\u001b")

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (text/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

;; Excerpts

(deftest a-short-text-is-made-printable-and-kept-whole
  (is (= "fatal: no such ref" (text/excerpt "fatal: no such ref")))
  (is (= "ab c d\\u202E" (text/excerpt (str "  a" esc "[2Jb\nc\td\u202e\n") {:from :head :max-columns 200}))
      "the same as printable when nothing is cut")
  (is (= "" (text/excerpt nil)))
  (is (= "" (text/excerpt "")))
  (is (= "42" (text/excerpt 42))))

(deftest a-head-excerpt-keeps-the-start-and-marks-the-cut
  (is (= "abcd…" (text/excerpt "abcdefgh" {:max-columns 5})))
  (is (= "abcdefgh" (text/excerpt "abcdefgh" {:max-columns 8})))
  (is (= "ab…" (text/excerpt "ab cdefgh" {:max-columns 4})) "a space before the ellipsis is trimmed")
  (is (= "…" (text/excerpt "abcdefgh" {:max-columns 1})))
  (is (= "" (text/excerpt "abcdefgh" {:max-columns 0}))))

(deftest a-tail-excerpt-keeps-the-end-and-marks-the-cut
  (is (= "…efgh" (text/excerpt "abcdefgh" {:from :tail :max-columns 5})))
  (is (= "…fatal: the end" (text/excerpt (str (str/join (repeat 5000 "x")) " fatal: the end") {:from :tail :max-columns 15}))))

(deftest a-line-excerpt-picks-the-first-or-last-line-that-is-not-blank
  (let [s (str "\n  \nWarning: added host\r\n" esc "]0;t" (char 7) "\nPermission denied" esc "[0m\n\n")]
    (is (= "Warning: added host" (text/excerpt s {:from :first-line})))
    (is (= "Permission denied" (text/excerpt s {:from :last-line})))
    (is (= "Permi…" (text/excerpt s {:from :last-line :max-columns 6})) "a line is cut at its end"))
  (is (= "" (text/excerpt "\n \n" {:from :last-line})))
  (testing "every kind of line break separates lines"
    (doseq [brk ["\n" "\r\n" "\r" "\u0085" "\u2028" "\u2029"]]
      (is (= "b" (text/excerpt (str "a" brk "b") {:from :last-line})) (pr-str brk)))))

(deftest a-cut-never-splits-a-character
  (is (= "…😀😀" (text/excerpt (str/join (repeat 50 "😀")) {:from :tail :max-columns 6})))
  (is (= "😀😀…" (text/excerpt (str/join (repeat 50 "😀")) {:max-columns 6})))
  (is (= "é…" (text/excerpt (str/join (repeat 5 "é")) {:max-columns 2})) "a combining mark stays with its letter")
  (is (= "東京…" (text/excerpt "東京都庁" {:max-columns 6}))))

(deftest only-a-window-of-the-text-is-read
  (let [huge (str "start " (str/join (repeat 2000000 "x")) " end")]
    (is (= "start xxx…" (text/excerpt huge {:max-columns 10})))
    (is (= "…xxxxx end" (text/excerpt huge {:from :tail :max-columns 10}))))
  (testing "text left outside the window counts as cut, also when the window fits"
    (let [s (str (str/join (repeat 2000 esc)) "visible")]
      (is (str/starts-with? (text/excerpt s {:from :tail :max-columns 100}) "…"))))
  (testing "a window edge inside a surrogate pair moves by one"
    (let [emoji (str/join (repeat 1100 "😀"))]
      (is (= "…😀😀😀😀x" (text/excerpt (str emoji "x") {:from :tail :max-columns 10})))
      (is (= "a😀😀😀😀…" (text/excerpt (str "a" emoji) {:max-columns 10}))))))

(deftest excerpt-options-are-checked
  (doseq [opts [[] "x" {:from :middle} {:max-columns -1} {:max-columns 1.5} {:max-columns nil}
                {:max-chars 5} {:from nil}]]
    (is (= ::text/invalid-options (refusal #(text/excerpt "x" opts))) (pr-str opts))))

(def ^:private hostile
  "Text built from escape sequences, controls, hidden and wide code points."
  (gen/fmap str/join
            (gen/vector (gen/one-of
                         [gen/string-ascii
                          (gen/elements ["\u001b[31m" "\u001b]8;;x\u0007" "\u001b" "\u009b1m" "\u202e" "\u200b"
                                         "\n" "\r\n" "\t" "😀" "東京" "é" "\ud800" "\udc00" "…"])])
                        0 20)))

(deftest every-excerpt-is-one-printable-line-within-its-width
  (holds? 500
          (prop/for-all [s hostile
                         from (gen/elements [:head :tail :first-line :last-line])
                         width (gen/choose 0 40)]
            (let [e (text/excerpt s {:from from :max-columns width})]
              (and (<= (text/columns e) width)
                   (= e (text/printable e))
                   (not (re-find text/hidden-pattern (str/replace e "…" "")))
                   (not (str/includes? e esc)))))))

(deftest an-excerpt-that-fits-equals-printable
  (holds? 300
          (prop/for-all [s hostile]
            (let [p (text/printable s)]
              (or (> (text/columns p) 200)
                  (= p (text/excerpt s)))))))

;; Quantities

(deftest durations-read-largest-units-first
  (is (= "0ms" (text/duration-text 0)))
  (is (= "250ms" (text/duration-text 250)))
  (is (= "1s 500ms" (text/duration-text 1500)))
  (is (= "59s" (text/duration-text 59000)))
  (is (= "1m" (text/duration-text 60000)))
  (is (= "1m 30s" (text/duration-text 90000)))
  (is (= "59m 59s" (text/duration-text 3599999)))
  (is (= "1h" (text/duration-text 3605000)) "a zero unit ends what is shown")
  (is (= "1d 23h" (text/duration-text (dec (* 48 3600000)))) "never rounded up")
  (is (= "2d" (text/duration-text (* 48 3600000))))
  (is (= "1d 1h" (text/duration-text 90061000)))
  (is (= "1d 1h 1m 1s" (text/duration-text 90061000 {:units 4})))
  (is (= "1d" (text/duration-text 90061000 {:units 1})))
  (is (= "106751991167d 7h" (text/duration-text Long/MAX_VALUE))))

(deftest durations-refuse-what-is-not-a-duration
  (doseq [bad [-1 nil 1.5 "10" 1/2]]
    (is (= ::text/invalid-number (refusal #(text/duration-text bad))) (pr-str bad)))
  (doseq [opts [{:units 0} {:units 6} {:units 1.0} {:style :clock} []]]
    (is (= ::text/invalid-options (refusal #(text/duration-text 1 opts))) (pr-str opts))))

(deftest sizes-read-in-the-largest-unit-at-least-one
  (is (= "0 B" (text/bytes-text 0)))
  (is (= "1023 B" (text/bytes-text 1023)))
  (is (= "1.0 KiB" (text/bytes-text 1024)))
  (is (= "1.5 KiB" (text/bytes-text 1536)))
  (is (= "9.9 KiB" (text/bytes-text 10188)))
  (is (= "10 KiB" (text/bytes-text 10189)) "9.95 and above has no decimal")
  (is (= "512 KiB" (text/bytes-text (* 512 1024))))
  (is (= "1.0 MiB" (text/bytes-text 1048575)) "what rounds up to a whole unit moves up")
  (is (= "8.0 EiB" (text/bytes-text Long/MAX_VALUE)))
  (is (= "999 B" (text/bytes-text 999 {:base 1000})))
  (is (= "1.0 kB" (text/bytes-text 1000 {:base 1000})))
  (is (= "12 MB" (text/bytes-text 12000000 {:base 1000}))))

(deftest sizes-are-written-the-same-in-every-locale
  (let [before (java.util.Locale/getDefault)]
    (try
      (java.util.Locale/setDefault java.util.Locale/GERMANY)
      (is (= "1.5 KiB" (text/bytes-text 1536)))
      (finally (java.util.Locale/setDefault before)))))

(deftest sizes-refuse-what-is-not-a-size
  (doseq [bad [-1 nil 1.5 "10"]]
    (is (= ::text/invalid-number (refusal #(text/bytes-text bad))) (pr-str bad)))
  (doseq [opts [{:base 1023} {:base "1024"} {:units 2} []]]
    (is (= ::text/invalid-options (refusal #(text/bytes-text 1 opts))) (pr-str opts))))

(deftest size-text-grows-with-the-size
  (holds? 300
          (prop/for-all [n (gen/large-integer* {:min 0})]
            (let [[number unit] (str/split (text/bytes-text n) #" ")]
              (and (contains? #{"B" "KiB" "MiB" "GiB" "TiB" "PiB" "EiB"} unit)
                   (< (Double/parseDouble number) 1024.0)
                   (or (not= "B" unit) (= (str n) number)))))))

;; Similarity

(deftest edit-distance-counts-insertions-deletions-and-substitutions
  (is (zero? (text/edit-distance "" "")))
  (is (= 3 (text/edit-distance "" "abc")))
  (is (= 3 (text/edit-distance "kitten" "sitting")))
  (is (= 1 (text/edit-distance "status" "stats")))
  (is (= 1 (text/edit-distance "😀a" "😀b")) "code points, not UTF-16 units")
  (is (= 1 (text/edit-distance "a" "😀")) "a surrogate pair is one substitution"))

(deftest a-bounded-edit-distance-stops-past-its-bound
  (is (= 3 (text/edit-distance "kitten" "sitting" 3)))
  (is (nil? (text/edit-distance "kitten" "sitting" 2)))
  (is (nil? (text/edit-distance "a" "abcdef" 2)) "the lengths alone rule it out")
  (is (zero? (text/edit-distance "same" "same" 0)))
  (let [long-a (str/join (repeat 4000 "a"))
        long-b (str/join (repeat 4000 "b"))]
    (is (nil? (text/edit-distance long-a long-b 2)) "stops at the first row past the bound")))

(deftest edit-distance-refuses-what-it-cannot-compare
  (is (= ::text/too-long (refusal #(text/edit-distance (str/join (repeat 4097 "a")) "a"))))
  (is (= ::text/too-long (refusal #(text/edit-distance "a" (str/join (repeat 4097 "😀"))))))
  (doseq [[a b bound] [[nil "a" nil] ["a" :b nil] ["a" "b" -1] ["a" "b" 1.5]]]
    (is (= ::text/invalid-options (refusal #(text/edit-distance a b bound))) (pr-str [a b bound]))))

(defn- reference-distance
  "The textbook Levenshtein distance over code points, unbounded."
  [a b]
  (let [xs (vec (.toArray (.codePoints ^String a)))
        ys (vec (.toArray (.codePoints ^String b)))]
    (peek (reduce (fn [previous [i x]]
                    (reduce (fn [row [j y]]
                              (conj row (min (inc (peek row))
                                             (inc (nth previous (inc j)))
                                             (+ (nth previous j) (if (= x y) 0 1)))))
                            [(inc i)]
                            (map-indexed vector ys)))
                  (vec (range (inc (count ys))))
                  (map-indexed vector xs)))))

(def ^:private word (gen/fmap str/join (gen/vector (gen/elements ["a" "b" "c" "😀" "é"]) 0 8)))

(deftest edit-distance-agrees-with-the-textbook-and-its-bound
  (holds? 500
          (prop/for-all [a word b word bound (gen/choose 0 10)]
            (let [d (reference-distance a b)]
              (and (= d (text/edit-distance a b))
                   (= d (text/edit-distance b a))
                   (= (when (<= d bound) d) (text/edit-distance a b bound)))))))

(deftest closest-offers-the-nearest-names-nearest-first
  (is (= ["status"] (text/closest "statsu" ["status" "deploy" "start-all"])))
  (is (= ["fetch"] (text/closest "fetc" ["list" "fetchall" "fetch"])))
  (is (= ["fetch" "list"] (text/closest "fetc" ["list" "fetchall" "fetch"] {:max-distance 4 :limit 2}))
      "list and fetchall are both 4 away; list comes first among the candidates")
  (is (= ["a2" "a1"] (text/closest "a" ["a2" "a1" "zz"] {:max-distance 1})) "equals keep their given order")
  (is (= [] (text/closest "deploy" ["status" "list"])))
  (is (= ["ab"] (text/closest "abc" ["ab" "abcd" "xbc"] {:limit 1})))
  (is (= [] (text/closest "x" ["y"] {:limit 0})))
  (testing "a candidate too long to be near costs nothing, however long"
    (is (= [] (text/closest "abc" [(str/join (repeat 100000 "a"))])))))

(deftest closest-refuses-what-it-cannot-compare
  (is (= ::text/invalid-options (refusal #(text/closest nil ["a"]))))
  (is (= ::text/invalid-options (refusal #(text/closest "a" ["a" :b]))))
  (is (= ::text/too-long (refusal #(text/closest (str/join (repeat 4097 "a")) ["a"]))))
  (testing "a candidate within reach by length is bounded too, and the refusal names it"
    (let [e (try (text/closest (str/join (repeat 4096 "a")) ["b" (str/join (repeat 4097 "a"))]) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= ::text/too-long (:type (ex-data e))))
      (is (= 1 (:index (ex-data e))))))
  (doseq [opts [{:limit -1} {:max-distance 1.5} {:n 3} []]]
    (is (= ::text/invalid-options (refusal #(text/closest "a" ["a"] opts))) (pr-str opts))))

(deftest jaccard-measures-shared-tokens
  (is (= 0.0 (text/jaccard #{} #{})))
  (is (= 1.0 (text/jaccard #{"a" "b"} ["b" "a"])))
  (is (= 0.0 (text/jaccard #{"a"} #{"b"})))
  (is (= (/ 1.0 3) (text/jaccard #{"a" "b"} #{"b" "c"})))
  (is (= 0.5 (text/jaccard #{nil "a"} #{nil})) "nil is a token like any other"))

;; Padding

(deftest pad-fills-terminal-columns
  (is (= "ab   " (text/pad "ab" 5)))
  (is (= "東京 " (text/pad "東京" 5)))
  (is (= (str esc "[31mab" esc "[0m   ") (text/pad (str esc "[31mab" esc "[0m") 5)))
  (is (= "abcdef" (text/pad "abcdef" 3)))
  (is (= ::text/invalid-width (refusal #(text/pad "a" -1)))))
