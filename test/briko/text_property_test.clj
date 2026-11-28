;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.text-property-test
  (:require [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private piece
  "Pieces of hostile and of readable terminal text."
  (gen/one-of
   [gen/string-ascii
    (gen/elements ["\u001b[31m" "\u001b[0m" "\u001b[2J" "\u001b]8;;https://x\u0007" "\u001b]0;t\u001b\\"
                   "\u001bP" "\u001b" "\u009b1m" "\u009b" "\u009b1" "\u001b[1" "\u001b(" "\u001b[" "m" "0" "\\" "\u009d" "\u009c" "\u0007" "\u007f" "\u0085"
                   "​" "‍" "‮" " " "﻿" "️" "\ud800" "\udc00" "󠁁"
                   "\t" "\n" "\r\n" "  " "é" "́" "東京" "ＡＢ" "한" "가"
                   "😀" "👍🏽" "👨‍👩‍👧" "🇩🇪" "Größe" "…" "\\u200B"])
    (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
              (gen/vector (gen/choose 0 0x10FFFF) 0 4))]))

(def ^:private hostile
  (gen/fmap str/join (gen/vector piece 0 12)))

(defn- code-points
  [^String s]
  (vec (.toArray (.codePoints s))))

(defn- lone-surrogates
  "How many surrogates in s stand alone."
  [^String s]
  (count (filter #(<= 0xD800 % 0xDFFF) (code-points s))))

(deftest printable-leaves-nothing-that-controls-a-terminal
  (holds? 2000
          (prop/for-all [s hostile]
            (let [p (text/printable s)]
              (and (not-any? text/hidden? (code-points p))
                   (not (str/includes? p "\u001b"))
                   (not (re-find #"[\x{80}-\x{9F}]" p))
                   (= p (str/trim p))
                   (not (str/includes? p "  ")))))))

(deftest printable-is-idempotent
  (holds? 2000
          (prop/for-all [s hostile]
            (let [p (text/printable s)]
              (= p (text/printable p))))))

(deftest printable-keeps-plain-text
  (holds? 500
          (prop/for-all [words (gen/vector (gen/not-empty (gen/elements ["a" "Größe" "東京" "😀" "é" "x1"])) 1 8)]
            (let [s (str/join " " words)]
              (= s (text/printable s))))))

(deftest strip-escapes-is-idempotent
  (holds? 2000
          (prop/for-all [s hostile]
            (let [once (text/strip-escapes s)]
              (and (= once (text/strip-escapes once))
                   (= (text/columns s) (text/columns once)))))))

(deftest cut-and-elide-keep-to-the-width
  (holds? 2000
          (prop/for-all [s hostile
                         width (gen/choose 0 40)]
            (let [p (text/printable s)
                  c (text/cut p width)
                  e (text/elide p width)]
              (and (<= (text/columns c) width)
                   (<= (text/columns e) width)
                   (cond
                     (<= (text/columns p) width) (= p c e)
                     (zero? width) (= "" c e)
                     :else (and (str/starts-with? p (subs c 0 (dec (count c))))
                                (str/ends-with? c "…")))
                   (<= (lone-surrogates c) (lone-surrogates p))
                   (<= (lone-surrogates e) (lone-surrogates p)))))))

(deftest cut-of-hostile-text-never-splits-a-sequence
  (holds? 1000
          (prop/for-all [s hostile
                         width (gen/choose 0 40)]
            (let [c (text/cut s width)]
              (or (= c (str s))
                  (= c (text/strip-escapes c)))))))

(deftest wrap-keeps-every-word-and-the-width
  (holds? 1000
          (prop/for-all [words (gen/vector (gen/not-empty (gen/elements ["a" "bb" "東京" "😀" "long-word-here" "é"])) 0 20)
                         width (gen/choose 1 20)]
            (let [lines (text/wrap (str/join " " words) width)]
              (and (= words (remove str/blank? (mapcat #(str/split % #" ") lines)))
                   (every? (fn [line] (or (<= (text/columns line) width)
                                          (not (str/includes? line " "))))
                           lines))))))

(deftest table-puts-every-column-at-one-offset
  (holds? 500
          (prop/for-all [rows (gen/vector (gen/tuple (gen/elements ["a" "東京" "😀😀" "é" "xyz"])
                                                     (gen/elements ["1" "22" "東"]))
                                          1 6)]
            (let [lines (text/table [["A" first] ["B" second]] rows)
                  offsets (map (fn [line [_ b]]
                                 (text/columns (subs line 0 (- (count line) (count b)))))
                               lines
                               (cons ["A" "B"] rows))]
              (apply = offsets)))))
