;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.terminal-property-test
  (:require [briko.terminal :as terminal]
            [briko.terminal.fake :as fake]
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

(def ^:private env-value
  (gen/one-of [gen/string
               gen/string-ascii
               (gen/fmap str gen/large-integer)
               (gen/elements ["" " " "0" "80" " 120 " "10000" "10001" "1e3" "0x50" "٣" "１２０"])]))

(deftest width-of-any-environment-is-in-bounds
  (holds? 2000
          (prop/for-all [columns (gen/one-of [(gen/return nil) env-value])
                         size (gen/one-of [(gen/return nil)
                                           (gen/tuple gen/large-integer gen/large-integer)])]
            (let [w (terminal/width {:terminal (fake/terminal {:env {"COLUMNS" columns} :size size})
                                     :fallback nil})]
              (or (nil? w) (and (int? w) (<= 1 w terminal/max-columns)))))))

(deftest parse-size-of-any-text-is-two-positive-integers-or-nil
  (holds? 2000
          (prop/for-all [out (gen/one-of [env-value
                                          (gen/fmap (fn [[a b]] (str a " " b)) (gen/tuple gen/large-integer gen/large-integer))])]
            (let [size (terminal/parse-size out)]
              (or (nil? size)
                  (and (= 2 (count size)) (every? pos-int? size)))))))

(deftest color-is-forced-off-or-follows-the-terminal
  (holds? 1000
          (prop/for-all [force (gen/one-of [(gen/return nil) env-value])
                         no-color (gen/one-of [(gen/return nil) env-value])
                         term (gen/one-of [(gen/return nil) (gen/elements ["dumb" "xterm" ""])])
                         tty (gen/elements [true false nil])]
            (let [c (terminal/color? :stdout {:terminal (fake/terminal {:env {"FORCE_COLOR" force "NO_COLOR" no-color "TERM" term}
                                                                        :tty {:stdout tty}})})]
              (= c (cond
                     (seq force) true
                     (or (seq no-color) (= "dumb" term)) false
                     :else (true? tty)))))))
