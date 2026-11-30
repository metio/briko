;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-write-property-test
  (:require [briko.edn :as edn]
            [briko.json :as json]
            [clojure.instant :as instant]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.util Date UUID)))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private readers
  {'inst instant/read-instant-date
   'uuid #(UUID/fromString %)})

(def ^:private code-point
  "Any code point, surrogates standing alone included, weighted towards
   the control, format and separator ranges where hidden ones gather."
  (gen/one-of [(gen/choose 0 0x2FFF)
               (gen/choose 0xD800 0xDFFF)
               (gen/choose 0xE000 0x10FFFF)]))

(def ^:private any-string
  (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
            (gen/vector code-point 0 12)))

(def ^:private any-char
  (gen/fmap char (gen/such-that #(not (<= 0xD800 % 0xDFFF)) (gen/choose 0 0xFFFF) 100)))

(defn- representable?
  "Whether an #inst carries d: the text Clojure prints for it reads back
   to the same moment. Before 1582 the text is in the Julian calendar, so
   a Julian leap day such as 0500-02-29 is no Gregorian date, and
   clojure.instant refuses it."
  [^Date d]
  (let [printed (pr-str d)]
    (try (= d (instant/read-instant-date (subs printed 7 (dec (count printed)))))
         (catch Exception _ false))))

(def ^:private date
  ;; years 1 to 9999
  (gen/such-that representable?
                 (gen/fmap #(Date. (long %)) (gen/choose -62135596800000 253402300799999))))

(defn- data-of
  "Data built from scalar: vectors, lists, sets and maps of it."
  [scalar]
  (gen/recursive-gen (fn [inner]
                       (gen/one-of [(gen/vector inner)
                                    (gen/list inner)
                                    (gen/set inner)
                                    (gen/map inner inner)]))
                     scalar))

;; NaN is left out because it equals nothing, itself included.
(def ^:private plain-scalar
  (gen/one-of [gen/large-integer
               (gen/double* {:NaN? false})
               ;; within the reader's default of 100 characters a literal
               (gen/fmap (fn [n] (let [s (str n)] (bigint (subs s 0 (min 60 (count s))))))
                         gen/size-bounded-bigint)
               (gen/fmap #(BigDecimal/valueOf (double %)) (gen/double* {:NaN? false :infinite? false}))
               gen/string-ascii
               gen/char-ascii
               gen/keyword
               gen/keyword-ns
               gen/symbol
               gen/symbol-ns
               gen/boolean
               (gen/return nil)
               gen/uuid
               date]))

(def ^:private any-scalar
  (gen/one-of [plain-scalar any-string any-char]))

(deftest written-data-reads-back-equal
  (holds? 300
          (prop/for-all [x (data-of any-scalar)]
            (= x (edn/read-string (edn/write-string x) {:readers readers :max-bytes 16777216})))))

(deftest written-data-holds-no-hidden-code-point
  (holds? 300
          (prop/for-all [x (data-of any-scalar)]
            (let [text (edn/write-string x)]
              (= text (json/escape-hidden text))))))

(deftest data-without-hidden-code-points-prints-as-pr-str
  (holds? 300
          (prop/for-all [x (data-of plain-scalar)]
            (= (binding [*print-namespace-maps* false] (pr-str x))
               (edn/write-string x)))))

(deftest print-vars-do-not-change-the-text
  (holds? 200
          (prop/for-all [x (data-of any-scalar)
                         length (gen/one-of [(gen/return nil) (gen/choose 0 3)])
                         level (gen/one-of [(gen/return nil) (gen/choose 0 3)])
                         flags (gen/vector gen/boolean 4)]
            (let [[meta? ns-maps? readably? dup?] flags]
              (= (edn/write-string x)
                 (binding [*print-length* length
                           *print-level* level
                           *print-meta* meta?
                           *print-namespace-maps* ns-maps?
                           *print-readably* readably?
                           *print-dup* dup?]
                   (edn/write-string x)))))))

(deftest any-keyword-or-symbol-is-written-readably-or-refused
  (holds? 300
          (prop/for-all [s any-string
                         ns (gen/one-of [(gen/return nil) gen/string-alphanumeric])
                         kw? gen/boolean]
            (let [x (if kw? (keyword ns s) (symbol ns s))]
              (try
                (= x (edn/read-string (edn/write-string x)))
                (catch clojure.lang.ExceptionInfo e
                  (= ::edn/unreadable-name (:type (ex-data e)))))))))

(deftest a-julian-leap-day-is-refused-and-left-out-of-the-generated-dates
  (let [d (instant/read-instant-date "0500-03-01T00:00:00.000-00:00")
        leap-day (Date. (dec (.getTime ^Date d)))]
    (is (= "#inst \"0500-02-29T23:59:59.999-00:00\"" (pr-str leap-day)))
    (is (not (representable? leap-day)))
    (is (= ::edn/not-edn (try (edn/write-string leap-day) nil
                              (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
    (is (representable? d))))
