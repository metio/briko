;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.template
  "Fills `{key}` placeholders in a string or in each element of an argv,
   such as a hook command, a notification text or an asset name, from a
   map of values.

   Rendering is one pass over the template: every placeholder is found in
   the template as written and replaced by its value, and the text a value
   brings in is never read again. A value holding `{title}` therefore
   arrives as those characters, however the template continues, so a
   ticket title, a commit message or anything else a third party writes
   cannot pull another value into the result. An argv keeps one element
   per element: a value with spaces or quotes stays inside its argument,
   and no shell ever reads it.

   A placeholder is the open delimiter, a key, and the close delimiter.
   A key is a letter followed by letters, digits, `_` and `-`; any other
   text between braces, such as JSON, is not a placeholder and stays as it
   is. The delimiters are `{` and `}` by default and `{{` and `}}` with
   `:delimiters :double`.

   A placeholder whose key is not a key of the values, or not among
   `:keys` when the caller names them, is refused with ::unknown-key, so a
   typo is reported instead of sent as literal text; `:unknown :keep`
   leaves such placeholders as written for templates that mix in braces
   of their own. A key among `:keys` without a value, or with nil, is
   refused with ::missing-value. `check` refuses a template at the moment
   a configuration is read, before any value exists.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and names keys, never values."
  (:require [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-template ::invalid-values ::invalid-options ::unknown-key ::missing-value ::too-long})

(def defaults
  "The options a call uses where the caller gives none.

   - :delimiters, :single for `{key}` or :double for `{{key}}`.
   - :unknown, what a placeholder naming no known key does: :refuse or
     :keep.
   - :keys, the keys a template may name, as a set of keywords; nil means
     the keys of the values.
   - :max-chars, the longest a template or a rendered string may be, in
     UTF-16 characters: 131072, the longest single argument Linux passes
     to a program."
  {:delimiters :single
   :unknown :refuse
   :keys nil
   :max-chars 131072})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def ^:private patterns
  "The placeholder pattern per delimiter style; group 1 is the key."
  {:single #"\{([A-Za-z][A-Za-z0-9_-]*)\}"
   :double #"\{\{([A-Za-z][A-Za-z0-9_-]*)\}\}"})

(def ^:private key-name
  "What a key may look like."
  #"[A-Za-z][A-Za-z0-9_-]*")

(defn- options
  "opts merged over `defaults`, refusing what is not a map, an unknown
   key and a value out of range with ::invalid-options."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [delimiters unknown max-chars] ks :keys :as opts} (merge defaults opts)]
    (when-not (contains? patterns delimiters)
      (refuse! ::invalid-options ":delimiters must be :single or :double" {:option :delimiters}))
    (when-not (contains? #{:refuse :keep} unknown)
      (refuse! ::invalid-options ":unknown must be :refuse or :keep" {:option :unknown}))
    (when-not (or (nil? ks)
                  (and (set? ks) (every? #(and (keyword? %) (nil? (namespace %)) (re-matches key-name (name %))) ks)))
      (refuse! ::invalid-options ":keys must be nil or a set of keywords as keys look" {:option :keys}))
    (when-not (and (int? max-chars) (<= 0 (long max-chars) Integer/MAX_VALUE))
      (refuse! ::invalid-options ":max-chars must be an int from 0 to Integer/MAX_VALUE" {:option :max-chars}))
    opts))

(defn- template!
  "template when it is a string within :max-chars, else a refusal."
  ^String [template {:keys [max-chars]}]
  (when-not (string? template)
    (refuse! ::invalid-template "a template must be a string" {}))
  (when (> (.length ^String template) (long max-chars))
    (refuse! ::too-long (str "a template is longer than " max-chars " characters") {:limit max-chars}))
  template)

(defn placeholders
  "The keys template names in placeholders, as a set of keywords, in the
   delimiter style of opts (see `defaults`). Text between braces that is
   not a key is not a placeholder. Refuses a template that is not a
   string or is longer than :max-chars and options it does not know."
  ([template] (placeholders template nil))
  ([template opts]
   (let [opts (options opts)]
     (into #{} (map (comp keyword second)) (re-seq (patterns (:delimiters opts)) (template! template opts))))))

(defn check
  "template when every placeholder in it names one of ks, a collection of
   keywords: what a configuration may name, checked when it is read.
   Refuses a placeholder naming another key with ::unknown-key, unless
   :unknown is :keep, and a template or options `placeholders` refuses."
  ([template ks] (check template ks nil))
  ([template ks opts]
   (let [opts (options opts)
         allowed (set ks)]
     (when (= :refuse (:unknown opts))
       (when-let [unknown (seq (sort (remove allowed (placeholders template opts))))]
         (refuse! ::unknown-key (str "the template names unknown keys " (str/join ", " (map name unknown)))
                  {:keys (vec unknown)})))
     template)))

(defn- values!
  "values when it is a map whose keys are keywords, else a refusal."
  [values]
  (when-not (and (map? values) (every? keyword? (keys values)))
    (refuse! ::invalid-values "the values must be a map with keyword keys" {}))
  values)

(defn- value-text
  "The text the value v of key k renders as: a string as it is, any other
   scalar printed with str. Refuses nil with ::missing-value and a
   collection with ::invalid-values, naming the key."
  [k v]
  (cond
    (nil? v) (refuse! ::missing-value (str "no value for {" (name k) "}") {:key k})
    (or (coll? v) (fn? v)) (refuse! ::invalid-values (str "the value of {" (name k) "} must be a scalar") {:key k})
    (keyword? v) (if-let [ns (namespace v)] (str ns "/" (name v)) (name v))
    :else (str v)))

(defn- render*
  "template rendered from values under checked opts."
  [^String template values {:keys [delimiters unknown max-chars] ks :keys}]
  (let [m (re-matcher (patterns delimiters) template)
        sb (StringBuilder.)
        max-chars (long max-chars)]
    (loop [at 0]
      (if (.find m)
        (let [k (keyword (.group m 1))
              known? (if ks (contains? ks k) (contains? values k))
              piece (cond
                      known? (value-text k (get values k))
                      (= :keep unknown) (.group m 0)
                      :else (refuse! ::unknown-key (str "the template names an unknown key {" (name k) "}") {:key k}))]
          (.append sb template (int at) (.start m))
          (.append sb ^String piece)
          (when (> (.length sb) max-chars)
            (refuse! ::too-long (str "the rendered text is longer than " max-chars " characters") {:limit max-chars}))
          (recur (.end m)))
        (do (.append sb template (int at) (.length template))
            (when (> (.length sb) max-chars)
              (refuse! ::too-long (str "the rendered text is longer than " max-chars " characters") {:limit max-chars}))
            (str sb))))))

(defn render
  "template with every placeholder replaced by its value in values, a
   map from keyword keys to scalars (strings as they are, keywords by
   their name, anything else printed with str), in one pass that never
   reads a value's text as template. Refuses a placeholder naming an
   unknown key (::unknown-key, unless :unknown is :keep), a known key
   without a value or with nil (::missing-value), a collection as a value
   (::invalid-values), a template or result longer than :max-chars
   (::too-long) and options it does not know (::invalid-options). opts
   are described by `defaults`."
  ([template values] (render template values nil))
  ([template values opts]
   (let [opts (options opts)]
     (render* (template! template opts) (values! values) opts))))

(defn render-argv
  "argv, a sequential collection of templates, with each element rendered
   by `render`: one argument in, one argument out, whatever the values
   hold, so the result can run as a program's argv without a shell.
   Refuses an argv that is not a sequential collection with
   ::invalid-template and every element as `render` refuses it."
  ([argv values] (render-argv argv values nil))
  ([argv values opts]
   (when-not (sequential? argv)
     (refuse! ::invalid-template "an argv must be a sequential collection of templates" {}))
   (let [opts (options opts)
         values (values! values)]
     (mapv #(render* (template! % opts) values opts) argv))))
