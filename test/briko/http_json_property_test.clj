;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-json-property-test
  "Properties of what briko.http.json reads from a server's answer: error
   bodies, Link headers and rate limit headers, all untrusted."
  (:require [briko.http.json :as hjson]
            [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  "Runs property num-tests times and asserts it held."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private hostile-text
  "Text mixing readable characters, whitespace, controls, escape
   sequences, bidirectional overrides, zero-width characters and
   characters outside the basic plane."
  (gen/fmap str/join
            (gen/vector (gen/one-of [gen/string
                                     (gen/elements ["\u001b[2J" "\r\n" "\t" "\u0000" "\u007f" "\u0085" "\u202e"
                                                    "\u200b" "\u2028" "\ufeff" "😀" "Größe" "東京" "\\u0041"])])
                        0 40)))

(def ^:private excerpt #'hjson/excerpt)

(defn- code-points
  "The code points of s."
  [^String s]
  (vec (.toArray (.codePoints s))))

(deftest an-excerpt-holds-nothing-hidden-and-stays-on-one-line
  (holds? 400
          (prop/for-all [s hostile-text]
            (let [e (excerpt (.getBytes ^String s "UTF-8"))]
              (and (not-any? json/hidden? (code-points e))
                   (not (re-find #"[\r\n\t]" e))
                   (= e (str/trim e)))))))

(deftest an-excerpt-is-bounded
  (holds? 200
          (prop/for-all [s (gen/fmap #(str/join (repeat 30 %)) hostile-text)]
            ;; 200 code points and the ellipsis, each at most a surrogate
            ;; pair written as two \uXXXX escapes
            (<= (count (excerpt (.getBytes ^String s "UTF-8"))) (* 201 12)))))

(deftest an-excerpt-of-any-bytes-never-throws
  (holds? 300
          (prop/for-all [bs gen/bytes]
            (string? (excerpt bs)))))

(def ^:private next-link #'hjson/next-link)

(def ^:private link-text
  "Link header values built from the pieces of real ones, in any order."
  (gen/fmap str/join
            (gen/vector (gen/one-of [gen/string-ascii
                                     (gen/elements ["<" ">" ";" "," "rel=" "\"next\"" "next" "\"prev next\""
                                                    "https://a.example/p?page=2" " " "=" "\""])])
                        0 20)))

(deftest a-link-header-yields-a-target-or-nil
  (holds? 500
          (prop/for-all [vs (gen/vector link-text 0 3)]
            (let [r (next-link {"link" vs})]
              (or (nil? r) (and (string? r) (not (str/includes? r ">"))))))))

(deftest a-written-next-link-is-found-among-others
  (holds? 300
          (prop/for-all [path (gen/fmap #(str "/p/" %) gen/string-alphanumeric)
                         before (gen/elements ["" "</first>; rel=\"first\", " "</prev>; rel=prev; title=\"x,y\", "])
                         after (gen/elements ["" ", </last>; rel=\"last\""])
                         rel (gen/elements ["rel=\"next\"" "rel=next" "REL=\"Next\"" "rel=\"prev next\"" "title=\"t\"; rel=\"next\""])]
            (= path (next-link {"link" [(str before "<" path ">; " rel after)]})))))

(deftest a-rate-wait-is-never-negative-and-never-throws
  (holds? 500
          (prop/for-all [retry (gen/one-of [gen/string-ascii (gen/fmap str gen/large-integer)
                                            (gen/elements ["Mon, 01 Jan 0001 00:00:00 GMT" "Wed, 21 Oct 2015 07:28:00 GMT"
                                                           "Fri, 31 Dec 9999 23:59:59 GMT" "999999999999"])])
                         remaining (gen/elements ["0" "1" "" "x"])
                         reset (gen/one-of [gen/string-ascii (gen/fmap str gen/large-integer)
                                            (gen/elements ["0" "999999999999"])])
                         now (gen/one-of [(gen/choose 0 4102444800000)
                                          gen/large-integer
                                          (gen/elements [Long/MIN_VALUE (inc Long/MIN_VALUE) -1 (dec Long/MAX_VALUE) Long/MAX_VALUE])])]
            (let [w (hjson/rate-wait-ms {"retry-after" [retry]
                                         "x-ratelimit-remaining" [remaining]
                                         "x-ratelimit-reset" [reset]}
                                        now)]
              (and (int? w) (<= 0 w))))))
