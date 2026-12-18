;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.version
  "Version strings as tools, registries and forges write them: ordered,
   compared, read for their first dotted number and stepped to the next.

   A version is split into tokens, each a run of ASCII digits or a run
   of ASCII letters; everything else (`.`, `-`, `+`, `_`, spaces, other
   characters) only separates them. Two versions compare token by token, and a version that runs out
   of tokens compares as if it went on with an end mark. The tokens and
   the end mark are ordered like this, lowest first:

     1. a pre-release word (`alpha`, `beta`, `rc`, `dev`; see
        `pre-release-words`), among themselves by their lower-case text;
     2. the end mark;
     3. any other word, by its lower-case text;
     4. a number, by its value.

   So `1.10` follows `1.9`, `2026.9` follows `2025.12`, `1.0.0-rc1`
   precedes `1.0.0`, which precedes `1.0.0.1` and `1.0.0-patch1`.
   Because every token has its place in one order, `compare` is a total
   order: it never says a < b < c < a, so sorting and sorted collections
   behave. Versions that differ only in separators, letter case or leading
   zeros compare equal (`1.01` and `1.1`, `1.0-RC1` and `1.0.rc.1`).

   Digit runs are compared by their digits, without parsing, so a
   component of any length is ordered correctly and none overflows. A
   version is text from outside, so every function bounds it: a string
   longer than :max-chars (256 by default) is refused with
   ::invalid-version, as is anything but a string.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and does not repeat the version."
  (:refer-clojure :exclude [compare comparator])
  (:require [clojure.string :as str])
  (:import (java.util Locale)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-version ::invalid-options})

(def pre-release-words
  "The words that mark a pre-release when they follow the version they
   precede, in lower case."
  #{"alpha" "beta" "rc" "pre" "preview" "dev" "snapshot" "nightly" "canary" "milestone" "ea"})

(def defaults
  "The options `comparator` uses where the caller gives none.

   - :max-chars, the longest version accepted, in UTF-16 characters: 256.
   - :pre-release-words, the lower-case words that mark a pre-release:
     `pre-release-words`."
  {:max-chars 256
   :pre-release-words pre-release-words})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- options
  "opts merged over `defaults`, refusing what is not a map, an unknown
   key and a value out of range with ::invalid-options."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [max-chars] words :pre-release-words :as opts} (merge defaults opts)]
    (when-not (and (int? max-chars) (<= 1 (long max-chars) 65536))
      (refuse! ::invalid-options ":max-chars must be an int from 1 to 65536" {:option :max-chars}))
    (when-not (and (set? words)
                   (every? #(and (string? %) (re-matches #"[a-z]+" %)) words))
      (refuse! ::invalid-options ":pre-release-words must be a set of lower-case ASCII words" {:option :pre-release-words}))
    opts))

(defn- version!
  "v when it is a string of at most max-chars characters, else a
   ::invalid-version refusal naming the argument, never its text."
  ^String [v max-chars argument]
  (when-not (string? v)
    (refuse! ::invalid-version (str argument " must be a version string") {:argument argument}))
  (when (> (.length ^String v) (long max-chars))
    (refuse! ::invalid-version (str argument " is longer than " max-chars " characters") {:argument argument :limit max-chars}))
  v)

(def ^:private token-pattern
  "A token: a run of ASCII digits, or a run of ASCII letters."
  #"[0-9]+|[A-Za-z]+")

(defn- token
  "The token t as [rank text]: rank 0 for a pre-release word, 2 for
   another word, 3 for a number, whose text is its digits without leading
   zeros. The end mark is [1 \"\"]."
  [^String t words]
  (if (Character/isDigit (.charAt t 0))
    [3 (or (re-find #"[1-9][0-9]*" t) "0")]
    ;; str/lower-case folds by the default locale, which turns I into a
    ;; dotless i under a Turkish one.
    (let [lower #_{:splint/disable [style/prefer-clj-string]} (.toLowerCase t Locale/ROOT)]
      [(if (contains? words lower) 0 2) lower])))

(def ^:private end-mark [1 ""])

(defn- compare-tokens
  "The order of the tokens x and y as the namespace docstring lists it."
  [[rank-x ^String text-x] [rank-y ^String text-y]]
  (let [by-rank (Long/compare (long rank-x) (long rank-y))]
    (cond
      (not (zero? by-rank)) by-rank
      (= 3 rank-x) (let [by-length (Integer/compare (.length text-x) (.length text-y))]
                     (if (zero? by-length) (.compareTo text-x text-y) by-length))
      :else (.compareTo text-x text-y))))

(defn- tokens
  "The tokens of the version v."
  [v words]
  (mapv #(token % words) (re-seq token-pattern v)))

(defn comparator
  "A comparator over version strings, ordering them as the namespace
   docstring describes under opts (see `defaults`), for `sort`, `sort-by`
   and sorted collections. It refuses a version that is not a string or
   is longer than :max-chars with ::invalid-version. Refuses options
   that are not a map of those keys with ::invalid-options at once."
  ([] (comparator nil))
  ([opts]
   (let [{:keys [max-chars] words :pre-release-words} (options opts)]
     (fn [a b]
       (let [xs (tokens (version! a max-chars "the first version") words)
             ys (tokens (version! b max-chars "the second version") words)
             n (max (count xs) (count ys))]
         (loop [i 0]
           (if (= i n)
             0
             (let [c (long (compare-tokens (get xs i end-mark) (get ys i end-mark)))]
               (if (zero? c) (recur (inc i)) c)))))))))

(def ^:private default-comparator
  "The comparator under `defaults`."
  (comparator))

(defn compare
  "A negative number, zero or a positive number as the version a sorts
   before, with or after the version b, in the order the namespace
   docstring describes. Refuses a version that is not a string of at
   most 256 characters with ::invalid-version; `comparator` takes other
   bounds and pre-release words."
  [a b]
  (default-comparator a b))

(defn older?
  "Whether the version a sorts before the version b (see `compare`)."
  [a b]
  (neg? (long (compare a b))))

(defn at-least?
  "Whether the version actual sorts with or after the version required
   (see `compare`), as a check of a minimum version reads."
  [actual required]
  (not (neg? (long (compare actual required)))))

(def max-numeric-chars
  "The longest text `numeric` reads, in UTF-16 characters."
  4096)

(defn numeric
  "The first dotted number in s, two or more runs of ASCII digits joined
   by single dots, as a vector of longs: `Client Version: v1.29.3` gives
   [1 29 3], `OpenSSH_10.2p1` gives [10 2], `go1.23.4 linux/amd64` gives
   [1 23 4]. nil when s holds no such number, when one of its parts does
   not fit a long, and when s is longer than `max-numeric-chars`: such
   text holds no version that can be read safely, and a caller decides
   what an unreadable version means. Refuses anything but a string with
   ::invalid-version."
  [s]
  (when-not (string? s)
    (refuse! ::invalid-version "numeric reads a string" {}))
  (when (<= (.length ^String s) (long max-numeric-chars))
    (when-let [m (re-find #"[0-9]+(?:\.[0-9]+)+" s)]
      (let [ns (mapv parse-long (str/split m #"\."))]
        ;; parse-long answers nil for a run of digits beyond a long
        (when (every? some? ns) ns)))))

(defn next-version
  "version with its last digit run incremented, keeping its width
   (`1.09` gives `1.10`, `v2.3-rc` gives `v2.4-rc`), or with `.1`
   appended when it holds no digit: the smallest version above every
   release of the same line, for an exclusive upper bound. The result is
   a version `compare` accepts, at most 256 characters. Refuses a
   version that is not a string of at most 256 characters, one whose
   last digit run is longer than 18 digits, and one whose next version
   would be longer than 256 characters (`9` growing to `10`, or `.1`
   appended), with ::invalid-version."
  [version]
  (let [max-chars (long (:max-chars defaults))
        v (version! version max-chars "the version")
        stepped (if-let [[_ head n tail] (re-matches #"(?s)(.*?)([0-9]+)([^0-9]*)" v)]
                  (do (when (> (count n) 18)
                        (refuse! ::invalid-version "the last number of the version is longer than 18 digits" {}))
                      (str head (String/format Locale/ROOT (str "%0" (count n) "d") (object-array [(inc (parse-long n))])) tail))
                  (str v ".1"))]
    (when (> (count stepped) max-chars)
      (refuse! ::invalid-version (str "the next version would be longer than " max-chars " characters") {:limit max-chars}))
    stepped))
