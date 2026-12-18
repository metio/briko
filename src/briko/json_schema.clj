;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.json-schema
  "Validation of JSON values against JSON Schema 2020-12, for the
   keywords listed in `keywords` and nothing else.

   `compile` checks a schema once and refuses it, with ::invalid-schema,
   when it names a keyword outside `keywords`, another dialect than
   2020-12 in `$schema`, a `$ref` other than a local `#/$defs/<name>`
   (no reference is ever fetched), or a malformed keyword value. A
   schema this namespace accepts is therefore validated completely: no
   keyword it carries is skipped. Annotations (`title`, `description`,
   `default`, `examples`, `format`, `$comment`, `deprecated`,
   `readOnly`, `writeOnly`) and extension keys starting with `x-`
   assert nothing, as 2020-12 reads them.

   `errors` validates a value and returns the failures as
   `{:path […] :keyword \"…\" :message \"…\"}`, at most :max-errors of
   them; `valid?` says whether there are none. Values are parsed JSON:
   maps with string or keyword keys, sequential collections, strings,
   numbers, booleans and nil. A number may be any Clojure number, a
   ratio included, and the numeric keywords compare it exactly; a
   number that is not finite fails `type`. An integer is a number with
   no fraction, as JSON Schema reads numbers; string lengths count code
   points;
   `pattern` is a java.util.regex pattern searched anywhere in the
   string, which agrees with ECMA-262 for the common syntax but not for
   every construct.

   Validation is bounded: a schema nests at most :max-depth levels and
   holds at most :max-subschemas subschemas, and validation follows
   `$ref` at most :max-depth levels deep, so a schema cannot make
   validation run without end. Its data, keyword values such as `const`
   and `enum` included, nests at most 2 × :max-depth + 64 levels, so a
   deep schema is refused before any of it is walked. :max-depth is at
   most `max-depth-limit`, so every walk stays within a default thread
   stack: validation descends at most 2 × :max-depth + 64 subschemas,
   counting those it reaches through `$ref`, and fails `$ref` past
   that; a value compared with `enum`, `const` or `uniqueItems` that
   nests deeper than 2 × :max-depth + 64 levels fails that keyword
   instead of being compared. A count keyword (`minLength`, `maxItems`
   and the like) is an integer from 0 to Long/MAX_VALUE, and a numeric
   keyword is a finite number.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:refer-clojure :exclude [compile])
  (:require [clojure.math :as math]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-schema ::invalid-arguments})

(def dialect
  "The dialect URI `$schema` may name."
  "https://json-schema.org/draft/2020-12/schema")

(def keywords
  "The keywords a schema may carry: those that assert, those that
   apply subschemas, and the annotations, which assert nothing."
  #{"type" "enum" "const"
    "properties" "required" "additionalProperties" "minProperties" "maxProperties"
    "items" "prefixItems" "minItems" "maxItems" "uniqueItems"
    "minLength" "maxLength" "pattern"
    "minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum" "multipleOf"
    "allOf" "anyOf" "oneOf" "not"
    "$defs" "$ref" "$schema"
    "title" "description" "default" "examples" "format" "$comment" "deprecated" "readOnly" "writeOnly"})

(def defaults
  "The bounds `compile` applies where the caller gives none."
  {:max-depth 32 :max-subschemas 1000 :max-errors 16})

(def max-depth-limit
  "The largest :max-depth `compile` takes. Checking a schema, comparing
   values and validating all recurse, and at this bound each of them
   stays well within a default thread stack, on the JVM and under
   babashka."
  64)

(def ^:private type-names #{"null" "boolean" "object" "array" "number" "integer" "string"})

(defn- invalid!
  "Throws the ::invalid-schema refusal at `path` with `message`."
  [path message]
  (throw (ex-info (str "invalid schema at " (if (seq path) (str/join "/" path) "the root") ": " message)
                  {:type ::invalid-schema :path path})))

(defn- data-depth
  "How many levels of data a schema checked with `max-depth` may nest:
   each subschema level takes at most two (a keyword and a map or array
   under it), and keyword values such as `const` get 64 more."
  ^long [max-depth]
  (+ 64 (* 2 (min (long max-depth) Integer/MAX_VALUE))))

(defn- stringify
  "Schema `s` with every keyword map key written as its name, so a
   schema given with keyword keys reads like one parsed from JSON.
   Refuses data nested deeper than `limit` levels with ::invalid-schema
   before it recurses further, so the walk stays within the stack."
  [s limit]
  (when (neg? (long limit))
    (invalid! [] "the schema's data nests too deep"))
  (let [limit (dec (long limit))]
    (cond
      (map? s) (into {} (map (fn [[k v]] [(if (keyword? k) (name k) k) (stringify v limit)])) s)
      (sequential? s) (mapv #(stringify % limit) s)
      :else s)))

(defn- json-type
  "The JSON Schema type name of a value."
  [v]
  (cond
    (nil? v) "null"
    (boolean? v) "boolean"
    (string? v) "string"
    (integer? v) "integer"
    (number? v) "number"
    (map? v) "object"
    (sequential? v) "array"
    :else nil))

(defn- whole?
  "Whether number `v` has no fraction. A BigDecimal is read from its
   digits, so one beyond double range is judged exactly."
  [v]
  (cond
    (integer? v) true
    (decimal? v) (<= (.scale (.stripTrailingZeros ^BigDecimal v)) 0)
    (ratio? v) false
    (number? v) (and (Double/isFinite (double v)) (== (double v) (math/rint (double v))))
    :else false))

(defn- of-type?
  "Whether value `v` is of JSON Schema type `t`."
  [t v]
  (let [actual (json-type v)]
    (case t
      "number" (number? v)
      "integer" (and (number? v) (whole? v))
      (= t actual))))

(defn- exact
  "Finite number `n` as a list of ::number, a BigDecimal without
   trailing zeros and a BigInteger above 0 without the factors 2 and 5:
   every value has exactly one such form, so numbers compare and hash
   exactly by value. The factors 2 and 5 move into the decimal, which
   holds them exactly, and the value is never expanded into a BigInteger,
   so an exponent such as 1e100000000 costs nothing."
  [n]
  (let [[^BigDecimal a ^BigInteger b] (if (ratio? n)
                                        [(BigDecimal. ^BigInteger (numerator n)) (denominator n)]
                                        [(bigdec n) BigInteger/ONE])
        strip (fn [[^BigDecimal a ^BigInteger b] ^BigInteger p]
                (loop [a a b b]
                  (let [[q r] (.divideAndRemainder b p)]
                    (if (zero? (.signum ^BigInteger r))
                      (recur (.divide a (BigDecimal. p)) q)
                      [a b]))))
        [^BigDecimal a b] (-> [a b] (strip (BigInteger/valueOf 2)) (strip (BigInteger/valueOf 5)))]
    (list ::number (.stripTrailingZeros a) b)))

(defn- normal
  "Value `v` with keyword map keys written as their names, so equality
   between JSON values does not depend on how a map was keyed; finite
   numbers are compared exactly by value."
  [v]
  (cond
    (map? v) (into {} (map (fn [[k x]] [(if (keyword? k) (name k) k) (normal x)])) v)
    (sequential? v) (mapv normal v)
    (and (number? v) (or (decimal? v) (rational? v) (Double/isFinite (double v)))) (exact v)
    (number? v) (double v)
    :else v))

(defn- deeper-than?
  "Whether value `v` holds maps and sequential collections nested more
   than `limit` levels deep, found with a stack of its own instead of
   recursion, so no value is too deep to measure."
  [v limit]
  (let [limit (long limit)]
    (loop [todo (list [v 1])]
      (if (empty? todo)
        false
        (let [[x d] (first todo)
              d (long d)]
          (cond
            (not (or (map? x) (sequential? x))) (recur (rest todo))
            (< limit d) true
            :else (recur (into (rest todo) (map (fn [y] [y (inc d)])) (if (map? x) (vals x) x)))))))))

(defn- finite?
  "Whether `x` is a number that is neither infinite nor NaN."
  [x]
  (and (number? x) (or (not (float? x)) (Double/isFinite (double x)))))

(defn- nat?
  "Whether `x` is an integer from 0 to Long/MAX_VALUE, the counts the
   checks compare as longs."
  [x]
  (and (integer? x) (<= 0 x Long/MAX_VALUE)))

(defn- check-schema!
  "Refuses schema `s` at `path` (see the namespace doc), counting
   subschemas in the volatile `seen` and nesting levels in `depth`;
   `defs` is the set of names under the root's `$defs`."
  [s path depth seen defs {:keys [max-depth max-subschemas] :as opts}]
  (when (< (long max-depth) (long depth)) (invalid! path (str "the schema nests deeper than " max-depth " levels")))
  (when (< (long max-subschemas) (long (vswap! seen inc)))
    (invalid! path (str "the schema holds more than " max-subschemas " subschemas")))
  (cond
    (boolean? s) nil
    (not (map? s)) (invalid! path "a schema is an object or a boolean")
    :else
    (let [sub (fn [x p] (check-schema! x p (inc (long depth)) seen defs opts))
          number! (fn [k] (when (and (contains? s k) (not (finite? (get s k)))) (invalid! (conj path k) "must be a finite number")))
          count! (fn [k] (when (and (contains? s k) (not (nat? (get s k)))) (invalid! (conj path k) "must be an integer from 0 to Long/MAX_VALUE")))]
      (doseq [k (keys s)
              :when (not (or (contains? keywords k) (str/starts-with? k "x-")))]
        (invalid! (conj path k) "this keyword is not supported, so the schema cannot be validated completely"))
      (when (and (contains? s "$schema") (not= dialect (get s "$schema")))
        (invalid! (conj path "$schema") (str "the dialect is not supported; only " dialect " is")))
      (when-let [t (get s "type")]
        (when-not (or (contains? type-names t)
                      (and (sequential? t) (seq t) (every? type-names t) (apply distinct? t)))
          (invalid! (conj path "type") "must name JSON Schema types")))
      (when (and (contains? s "enum") (not (sequential? (get s "enum"))))
        (invalid! (conj path "enum") "must be an array"))
      (when-let [props (get s "properties")]
        (when-not (map? props) (invalid! (conj path "properties") "must be an object"))
        (doseq [[k v] props] (sub v (conj path "properties" k))))
      (when (contains? s "required")
        (let [r (get s "required")]
          (when-not (and (sequential? r) (every? string? r) (or (empty? r) (apply distinct? r)))
            (invalid! (conj path "required") "must be an array of distinct strings"))))
      (doseq [k ["additionalProperties" "items" "not"] :when (contains? s k)]
        (sub (get s k) (conj path k)))
      (when (contains? s "prefixItems")
        (let [p (get s "prefixItems")]
          (when-not (and (sequential? p) (seq p)) (invalid! (conj path "prefixItems") "must be a non-empty array"))
          (doseq [[i x] (map-indexed vector p)] (sub x (conj path "prefixItems" (str i))))))
      (doseq [k ["allOf" "anyOf" "oneOf"] :when (contains? s k)]
        (let [xs (get s k)]
          (when-not (and (sequential? xs) (seq xs)) (invalid! (conj path k) "must be a non-empty array"))
          (doseq [[i x] (map-indexed vector xs)] (sub x (conj path k (str i))))))
      (when (contains? s "$defs")
        (when (seq path) (invalid! (conj path "$defs") "$defs is only taken at the root"))
        (when-not (map? (get s "$defs")) (invalid! ["$defs"] "must be an object"))
        (doseq [[k v] (get s "$defs")] (sub v ["$defs" k])))
      (when (contains? s "$ref")
        (let [r (get s "$ref")
              [_ target] (when (string? r) (re-matches #"#/\$defs/([^/~]+)" r))]
          (when-not (and target (contains? defs target))
            (invalid! (conj path "$ref") "only a local #/$defs/<name> reference to a defined schema is taken; nothing is fetched"))))
      (run! number! ["minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum"])
      (when (contains? s "multipleOf")
        (let [m (get s "multipleOf")]
          (when-not (and (finite? m) (pos? (double m))) (invalid! (conj path "multipleOf") "must be a finite number above 0"))))
      (run! count! ["minLength" "maxLength" "minItems" "maxItems" "minProperties" "maxProperties"])
      (when (and (contains? s "uniqueItems") (not (boolean? (get s "uniqueItems"))))
        (invalid! (conj path "uniqueItems") "must be true or false"))
      (when (contains? s "pattern")
        (let [p (get s "pattern")]
          (when-not (string? p) (invalid! (conj path "pattern") "must be a string"))
          (try (re-pattern p)
               (catch Exception _ (invalid! (conj path "pattern") "is not a regular expression"))))))))

(defn compile
  "A validator of `schema`, a map (string or keyword keys) or a boolean,
   once it is checked (see the namespace doc). `opts` overrides
   `defaults`. Refused with ::invalid-schema for a schema it cannot
   validate completely, and with ::invalid-arguments for options that
   are not positive ints or a :max-depth above `max-depth-limit`."
  ([schema] (compile schema nil))
  ([schema opts]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:max-depth :max-subschemas :max-errors} (keys opts))))
     (throw (ex-info "the options are a map of :max-depth, :max-subschemas and :max-errors" {:type ::invalid-arguments})))
   (let [opts (merge defaults opts)]
     (when-not (every? #(and (int? %) (pos? (long %))) (vals opts))
       (throw (ex-info "every bound must be a positive int" {:type ::invalid-arguments})))
     (when (< (long max-depth-limit) (long (:max-depth opts)))
       (throw (ex-info (str ":max-depth must be at most " max-depth-limit) {:type ::invalid-arguments})))
     (let [s (stringify schema (data-depth (:max-depth opts)))
           defs (if (map? s) (set (keys (get s "$defs"))) #{})]
       (check-schema! s [] 0 (volatile! 0) defs opts)
       {::schema s ::defs (when (map? s) (get s "$defs")) ::opts opts}))))

(defn- code-points
  "The number of code points in `s`."
  ^long [^String s]
  (.codePointCount s 0 (.length s)))

(defn- prop-get
  "The value of property `k` (a string) of object `m`, whose keys may be
   strings or keywords, or ::absent."
  [m k]
  (let [v (get m k ::absent)]
    (if (= ::absent v) (get m (keyword k) ::absent) v)))

(defn- prop-names
  "The property names of object `m`, as strings."
  [m]
  (map #(if (keyword? %) (name %) %) (keys m)))

(declare check)

(defn- fail
  "One failure at `path` of `keyword`."
  [path keyword message]
  [{:path path :keyword keyword :message message}])

(defn- check-object
  "The failures of object `v` against the object keywords of `s`."
  [s v path depth level ctx]
  (let [props (get s "properties" {})
        names (prop-names v)
        pattern-free-extra (remove #(contains? props %) names)]
    (concat
     (for [k (get s "required" []) :when (= ::absent (prop-get v k))]
       {:path path :keyword "required" :message (str "the property " k " is required")})
     (mapcat (fn [[k sub]] (let [x (prop-get v k)]
                             (when-not (= ::absent x) (check sub x (conj path k) depth level ctx))))
             props)
     (when (contains? s "additionalProperties")
       (mapcat #(check (get s "additionalProperties") (prop-get v %) (conj path %) depth level ctx) pattern-free-extra))
     (when-let [n (get s "minProperties")]
       (when (< (count names) (long n)) (fail path "minProperties" (str "needs at least " n " properties"))))
     (when-let [n (get s "maxProperties")]
       (when (> (count names) (long n)) (fail path "maxProperties" (str "takes at most " n " properties")))))))

(defn- check-array
  "The failures of array `v` against the array keywords of `s`."
  [s v path depth level {:keys [max-level] :as ctx}]
  (let [prefix (get s "prefixItems" [])
        n (count v)]
    (concat
     (mapcat (fn [i sub] (check sub (nth v i) (conj path (str i)) depth level ctx)) (range (min n (count prefix))) prefix)
     (when (contains? s "items")
       (mapcat (fn [i] (check (get s "items") (nth v i) (conj path (str i)) depth level ctx)) (range (count prefix) n)))
     (when-let [m (get s "minItems")] (when (< n (long m)) (fail path "minItems" (str "needs at least " m " items"))))
     (when-let [m (get s "maxItems")] (when (> n (long m)) (fail path "maxItems" (str "takes at most " m " items"))))
     (when (true? (get s "uniqueItems"))
       (cond
         (deeper-than? v max-level) (fail path "uniqueItems" (str "the items nest deeper than " max-level " levels to compare"))
         (not= n (count (distinct (map normal v)))) (fail path "uniqueItems" "the items must be distinct"))))))

(defn- check-string
  "The failures of string `v` against the string keywords of `s`."
  [s ^String v path]
  (let [n (code-points v)]
    (concat
     (when-let [m (get s "minLength")] (when (< n (long m)) (fail path "minLength" (str "needs at least " m " characters"))))
     (when-let [m (get s "maxLength")] (when (> n (long m)) (fail path "maxLength" (str "takes at most " m " characters"))))
     (when-let [p (get s "pattern")]
       ;; java.util.regex recurses per repetition of a group, so a long
       ;; string can exhaust the stack; such a string fails `pattern`.
       (when-not (try (re-find (re-pattern p) v)
                      (catch StackOverflowError _ nil))
         (fail path "pattern" (str "must match the pattern " p)))))))

(defn- fraction
  "Finite number `n` as `[numerator denominator]`, a BigDecimal over a
   positive BigInteger, so a ratio such as 1/3 is held exactly where
   `bigdec` would need an endless expansion."
  [n]
  (if (ratio? n)
    [(BigDecimal. ^BigInteger (numerator n)) (denominator n)]
    [(bigdec n) BigInteger/ONE]))

(defn- compare-numbers
  "Compares finite numbers `x` and `y` exactly, as `compare` does."
  [x y]
  (let [[^BigDecimal a b] (fraction x)
        [^BigDecimal c d] (fraction y)]
    (.compareTo (.multiply a (BigDecimal. ^BigInteger d)) (.multiply c (BigDecimal. ^BigInteger b)))))

(defn- multiple?
  "Whether finite number `x` is a whole multiple of finite number `m`
   above 0: (a/b) / (c/d) is whole when a·d leaves no remainder over
   b·c."
  [x m]
  (let [[^BigDecimal a b] (fraction x)
        [^BigDecimal c d] (fraction m)]
    (zero? (.signum (.remainder (.multiply a (BigDecimal. ^BigInteger d))
                                (.multiply c (BigDecimal. ^BigInteger b)))))))

(defn- check-number
  "The failures of finite number `v` against the numeric keywords of `s`."
  [s v path]
  (let [cmp #(compare-numbers v %)]
    (concat
     (when-let [m (get s "minimum")] (when (neg? (cmp m)) (fail path "minimum" (str "must be at least " m))))
     (when-let [m (get s "maximum")] (when (pos? (cmp m)) (fail path "maximum" (str "must be at most " m))))
     (when-let [m (get s "exclusiveMinimum")] (when-not (pos? (cmp m)) (fail path "exclusiveMinimum" (str "must be above " m))))
     (when-let [m (get s "exclusiveMaximum")] (when-not (neg? (cmp m)) (fail path "exclusiveMaximum" (str "must be below " m))))
     (when-let [m (get s "multipleOf")]
       (when-not (multiple? v m) (fail path "multipleOf" (str "must be a multiple of " m)))))))

(defn- check
  "The failures of value `v` at `path` against schema `s`, following
   `$ref` at most the :max-depth of `ctx` deep and descending at most its
   :max-level subschemas in all; `depth` counts the references followed
   and `level` the subschemas descended to reach `s`."
  [s v path depth level {:keys [defs max-depth max-level] :as ctx}]
  (let [level (inc (long level))]
    (cond
      (true? s) nil
      (false? s) (fail path "false" "no value is allowed here")
      (< (long max-level) level)
      (fail path "$ref" (str "validation descends deeper than " max-level " subschemas"))
      :else
      (let [t (get s "type")
            types (if (string? t) [t] t)
            too-deep? (when (or (contains? s "enum") (contains? s "const")) (deeper-than? v max-level))]
        (concat
         (when (contains? s "$ref")
           (if (< (long max-depth) (long depth))
             (fail path "$ref" (str "references nest deeper than " max-depth " levels"))
             (check (get defs (subs (get s "$ref") (count "#/$defs/"))) v path (inc (long depth)) level ctx)))
         (when (and types (not-any? #(of-type? % v) types))
           (fail path "type" (str "must be " (str/join " or " types) ", not " (or (json-type v) "a JSON value"))))
         (when (contains? s "enum")
           (cond too-deep? (fail path "enum" (str "the value nests deeper than " max-level " levels to compare"))
                 (not-any? #(= (normal v) (normal %)) (get s "enum")) (fail path "enum" "must be one of the listed values")))
         (when (contains? s "const")
           (cond too-deep? (fail path "const" (str "the value nests deeper than " max-level " levels to compare"))
                 (not= (normal v) (normal (get s "const"))) (fail path "const" "must be the given value")))
         (when (map? v) (check-object s v path depth level ctx))
         (when (sequential? v) (check-array s v path depth level ctx))
         (when (string? v) (check-string s v path))
         (when (number? v)
           (if (finite? v)
             (check-number s v path)
             (fail path "type" "must be a finite number")))
         (when-let [xs (get s "allOf")] (mapcat #(check % v path depth level ctx) xs))
         (when-let [xs (get s "anyOf")]
           (when (every? #(seq (check % v path depth level ctx)) xs) (fail path "anyOf" "must fit at least one of the schemas")))
         (when-let [xs (get s "oneOf")]
           (let [fits (count (remove #(seq (check % v path depth level ctx)) xs))]
             (when-not (= 1 fits) (fail path "oneOf" (str "must fit exactly one of the schemas, fits " fits)))))
         (when (contains? s "not")
           (when (empty? (check (get s "not") v path depth level ctx)) (fail path "not" "must not fit the schema"))))))))

(defn errors
  "The failures of `value` against `validator` (from `compile`), at
   most its :max-errors, each `{:path :keyword :message}`; empty when
   the value fits. Refused with ::invalid-arguments for a validator that
   did not come from `compile`."
  [validator value]
  (when-not (and (map? validator) (contains? validator ::schema))
    (throw (ex-info "errors takes a validator from compile" {:type ::invalid-arguments})))
  (let [{::keys [schema defs opts]} validator]
    (vec (take (:max-errors opts) (check schema value [] 0 0 {:defs defs :max-depth (:max-depth opts)
                                                              :max-level (data-depth (:max-depth opts))})))))

(defn valid?
  "Whether `value` fits `validator`."
  [validator value]
  (empty? (errors validator value)))
