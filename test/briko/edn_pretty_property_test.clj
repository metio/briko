;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-pretty-property-test
  (:require [briko.edn :as edn]
            [briko.json :as json]
            [clojure.instant :as instant]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.walk :as walk])
  (:import (java.util Date UUID)))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defrecord Pair [a b])

(def ^:private tags {:keyword 'prop/keyword :symbol 'prop/symbol})

(def ^:private readers
  (merge {'inst instant/read-instant-date
          'uuid #(UUID/fromString %)}
         (edn/name-readers tags)))

(defn- read-back
  [text]
  (edn/read-string text {:readers readers :max-bytes 16777216}))

(def ^:private code-point
  (gen/one-of [(gen/choose 0 0x2FFF)
               (gen/choose 0xE000 0x10FFFF)]))

(def ^:private any-string
  (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
            (gen/vector code-point 0 8)))

(defn- representable?
  "Whether an #inst carries d: the text Clojure prints for it reads back
   to the same moment. Before 1582 the text is in the Julian calendar, so
   a Julian leap day such as 0500-02-29 is no Gregorian date, and
   clojure.instant refuses it."
  [^Date d]
  (let [printed (pr-str d)]
    (try (= d (instant/read-instant-date (subs printed 7 (dec (count printed)))))
         (catch Exception _ false))))

(def ^:private scalar
  (gen/one-of [gen/large-integer
               (gen/double* {:NaN? false})
               gen/string-ascii
               any-string
               gen/char-ascii
               gen/keyword
               gen/keyword-ns
               gen/symbol
               gen/symbol-ns
               gen/boolean
               (gen/return nil)
               gen/uuid
               (gen/such-that representable?
                              (gen/fmap #(Date. (long %)) (gen/choose -62135596800000 253402300799999)))]))

(defn- data-of
  [scalar]
  (gen/recursive-gen (fn [inner]
                       (gen/one-of [(gen/vector inner)
                                    (gen/list inner)
                                    (gen/set inner)
                                    (gen/map inner inner)]))
                     scalar))

(def ^:private width (gen/choose 1 120))

(deftest pretty-text-reads-back-equal
  (holds? 300
          (prop/for-all [x (data-of scalar)
                         w width
                         sort? gen/boolean]
            (= x (read-back (edn/write-pretty x {:width w :sort-keys? sort?}))))))

(deftest pretty-text-holds-no-hidden-code-point
  (holds? 200
          (prop/for-all [x (data-of scalar)
                         w width]
            (let [text (edn/write-pretty x {:width w})]
              (= text (json/escape-hidden text))))))

(deftest a-wide-enough-line-holds-what-write-string-writes
  (holds? 200
          (prop/for-all [x (data-of scalar)]
            (= (str (edn/write-string x) "\n") (edn/write-pretty x {:width 100000000})))))

(deftest print-vars-do-not-change-the-pretty-text
  (holds? 200
          (prop/for-all [x (data-of scalar)
                         w width
                         length (gen/one-of [(gen/return nil) (gen/choose 0 3)])
                         level (gen/one-of [(gen/return nil) (gen/choose 0 3)])
                         flags (gen/vector gen/boolean 4)]
            (let [[meta? ns-maps? readably? dup?] flags]
              (= (edn/write-pretty x {:width w})
                 (binding [*print-length* length
                           *print-level* level
                           *print-meta* meta?
                           *print-namespace-maps* ns-maps?
                           *print-readably* readably?
                           *print-dup* dup?]
                   (edn/write-pretty x {:width w})))))))

(deftest sorted-keys-make-the-text-independent-of-insertion-order
  (holds? 200
          (prop/for-all [entries (gen/vector (gen/tuple scalar (data-of scalar)) 0 12)
                         w width
                         seed gen/large-integer]
            (let [m (into {} entries)
                  shuffled (let [r (java.util.Random. seed)
                                 l (java.util.ArrayList. ^java.util.Collection (vec m))]
                             (java.util.Collections/shuffle l r)
                             (reduce (fn [acc [k v]] (assoc acc k v)) (array-map) l))]
              (= (edn/write-pretty m {:width w :sort-keys? true})
                 (edn/write-pretty shuffled {:width w :sort-keys? true}))))))

(deftest a-line-passes-the-width-only-at-an-atom
  ;; With atoms of at most three characters and vectors only, a line that
  ;; passes the width before its closing brackets holds nothing but
  ;; opening brackets in front of at most one atom: its items cannot be put
  ;; on lines of their own any further, and an empty vector cannot be split.
  (holds? 200
          (prop/for-all [x (gen/recursive-gen gen/vector (gen/choose 0 999))
                         w (gen/choose 4 40)]
            (every? (fn [line]
                      (or (<= (count (str/replace line #"\]+$" "")) w)
                          (re-matches #" *\[*\d{0,3}\]*" line)))
                    (str/split-lines (edn/write-pretty x {:width w}))))))

(defn- maps-of-records
  [x]
  (walk/postwalk #(if (record? %) (into {} %) %) x))

(deftest records-read-back-as-their-maps-or-are-refused
  (holds? 200
          (prop/for-all [x (data-of (gen/one-of [scalar (gen/fmap (fn [[a b]] (->Pair a b)) (gen/tuple scalar scalar))]))
                         w width]
            (try
              (= (maps-of-records x) (read-back (edn/write-pretty x {:width w :records :as-maps})))
              (catch clojure.lang.ExceptionInfo e
                (= ::edn/not-edn (:type (ex-data e))))))))

(deftest any-keyword-or-symbol-with-tags-reads-back-or-is-refused
  (holds? 300
          (prop/for-all [s any-string
                         ns (gen/one-of [(gen/return nil) any-string])
                         kw? gen/boolean]
            (let [x (if kw? (keyword ns s) (symbol ns s))]
              (try
                (= [x] (read-back (edn/write-pretty [x] {:name-tags tags})))
                (catch clojure.lang.ExceptionInfo e
                  ;; refused only where the tag's text would rebuild another name
                  (and (= ::edn/unreadable-name (:type (ex-data e)))
                       (not= x (if kw? (keyword (subs (str x) 1)) (symbol (str x)))))))))))

(deftest nested-empty-vectors-stay-on-one-line
  (is (= "[[[[[]]]]]\n" (edn/write-pretty [[[[[]]]]] {:width 4})))
  (is (= "[[[[[]]]]\n 4]\n" (edn/write-pretty [[[[[]]]] 4] {:width 4}))))
