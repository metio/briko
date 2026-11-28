;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.cli-property-test
  (:require [briko.cli :as cli]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  "Asserts that property holds over num-tests generated cases, reporting
   the seed and the shrunk counterexample when it does not."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(def ^:private spec
  {:commands [{:name "fetch"} {:name "list"} {:name "run" :pass-through? true}]
   :options [{:name :config :aliases [:c]}
             {:name :jobs :coerce :long :default 4}
             {:name :label :repeat? true}
             {:name :output :coerce #{"json" "text"}}
             {:name :dry-run :coerce :boolean}
             {:name :no-repo :coerce :boolean}
             {:name :help :aliases [:h] :coerce :boolean}]})

(def ^:private text
  "Arbitrary argument text, often starting with dashes or holding =."
  (gen/one-of [gen/string
               gen/string-ascii
               (gen/fmap #(str "-" %) gen/string-ascii)
               (gen/fmap #(str "--" %) gen/string-ascii)
               (gen/fmap #(str % "=" %) gen/string-ascii)
               (gen/elements ["-" "--" "" "=" "-x" "--config"])]))

(def ^:private opts-gen
  "A map of option values the spec can carry."
  (gen/let [config (gen/one-of [(gen/return nil) text])
            jobs (gen/one-of [(gen/return nil) gen/large-integer])
            labels (gen/vector text 0 3)
            output (gen/elements [nil "json" "text"])
            switches (gen/map (gen/elements [:dry-run :no-repo :help]) gen/boolean)]
    (cond-> switches
      config (assoc :config config)
      jobs (assoc :jobs jobs)
      (seq labels) (assoc :label labels)
      output (assoc :output output))))

(defn- groups
  "The option tokens rendering opts, one group per occurrence; style
   picks between the separate-token, = and alias spellings."
  [opts style]
  (vec (for [[k v] opts
             v (if (= :label k) v [v])
             :let [flag (str "--" (name k))]]
         (cond
           (true? v) (if (and (= :help k) style) ["-h"] [flag])
           (false? v) [(str "--no-" (name k))]
           :else (let [v (str v)
                       flag (if (and (= :config k) style) "-c" flag)]
                   (if (or style (and (str/starts-with? v "-") (not= "-" v)))
                     [(str flag "=" v)]
                     [flag v]))))))

(defn- interleave-by
  "The elements of as and bs merged in the order tags give (:a or :b),
   each keeping its own order."
  [tags as bs]
  (first (reduce (fn [[out as bs] tag]
                   (if (= :a tag)
                     [(conj out (first as)) (rest as) bs]
                     [(conj out (first bs)) as (rest bs)]))
                 [[] as bs]
                 tags)))

(def ^:private rendered
  "[argv expected]: a command, arguments and options rendered as argv in
   a random order and spelling, with the parse result they stand for.
   Arguments from the first one that looks like an option follow --."
  (gen/let [command (gen/elements ["fetch" "list"])
            args (gen/vector text 0 5)
            opts opts-gen
            style gen/boolean]
    (let [option-like? #(and (str/starts-with? % "-") (not= "-" %))
          [safe tail] (split-with (complement option-like?) args)
          positionals (into [[command]] (map vector safe))
          option-groups (groups opts style)]
      (gen/fmap (fn [tags]
                  [(cond-> (vec (apply concat (interleave-by tags positionals option-groups)))
                     (seq tail) (into (cons "--" tail)))
                   {:command command :args args :opts (merge {:jobs 4} opts)}])
                (gen/shuffle (concat (repeat (count positionals) :a) (repeat (count option-groups) :b)))))))

(deftest parsing-the-rendered-argv-gives-the-same-command-arguments-and-options-back
  (holds? 500
          (prop/for-all [[argv expected] rendered]
            (= expected (cli/parse argv spec)))))

(deftest a-pass-through-command-receives-everything-after-its-first-argument-unchanged
  (holds? 300
          (prop/for-all [program (gen/such-that #(not (str/starts-with? % "-")) gen/string-ascii)
                         rest-args (gen/vector text 0 6)]
            (= {:command "run" :args (into [program] rest-args) :opts {:jobs 4 :dry-run true}}
               (cli/parse (into ["--dry-run" "run" program] rest-args) spec)))))

(def ^:private token
  (gen/one-of [text
               (gen/elements ["--" "-" "--config" "--config=x" "-c" "-c=x" "--dry-run" "--no-dry-run"
                              "--dry-run=1" "--no-repo" "--no-no-repo" "--jobs" "--jobs=7" "12" "-12"
                              "x" "fetch" "run" "list" "-h" "-ch" "--label" "--output" "json" "--help=1"])]))

(defn- refusal-or-result?
  "Whether f returns a parse result or throws a refusal of briko.cli;
   anything else it throws counts against it."
  [f]
  (try (let [{:keys [args opts]} (f)]
         (and (vector? args) (every? string? args) (map? opts)))
       (catch clojure.lang.ExceptionInfo e
         (contains? cli/refusal-types (:type (ex-data e))))
       ;; an Error such as a StackOverflowError must count against the parser too
       #_{:splint/disable [lint/catch-throwable]}
       (catch Throwable _ false)))

(deftest random-argv-is-parsed-or-refused-and-nothing-else-is-thrown
  (holds? 1000
          (prop/for-all [argv (gen/vector token 0 8)]
            (and (refusal-or-result? #(cli/parse argv spec))
                 (refusal-or-result? #(cli/parse argv {:options (:options spec)}))))))

(deftest arbitrary-values-as-argv-are-parsed-or-refused
  (holds? 300
          (prop/for-all [argv (gen/one-of [(gen/vector gen/any-printable-equatable 0 4) gen/any-printable-equatable])]
            (refusal-or-result? #(cli/parse argv spec)))))

(def ^:private option-name
  (gen/fmap (fn [[c cs]] (keyword (apply str c cs)))
            (gen/tuple gen/char-alpha (gen/vector gen/char-alphanumeric 0 9))))

(def ^:private desc
  (gen/fmap #(str/join " " %)
            (gen/vector (gen/fmap str/join (gen/vector gen/char-alpha 1 10)) 0 20)))

(deftest help-lines-fit-the-width-and-name-every-option
  (holds? 300
          (prop/for-all [names (gen/vector-distinct option-name {:max-elements 8})
                         descs (gen/vector desc 8)
                         switches (gen/vector gen/boolean 8)
                         width (gen/choose 30 120)]
            (let [options (mapv (fn [n d s] (cond-> {:name n :desc d} s (assoc :coerce :boolean)))
                                names descs switches)
                  text (cli/help {:options options :notes (first descs)} {:width width})]
              (and (every? #(<= (count %) width) (str/split-lines text))
                   (every? #(str/includes? text (str "--" (name (:name %)))) options))))))
