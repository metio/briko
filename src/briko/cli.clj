;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.cli
  "Parses a command line from one spec and renders the help text from the
   same spec, so the options a program reads and the options its help
   lists cannot drift apart.

   A spec is a map:

     {:usage    \"tool [OPTIONS] COMMAND [ARGS]\"
      :commands [{:name \"fetch\" :usage \"fetch [SOURCE...]\" :desc \"…\"}
                 {:name \"run\" :usage \"run COMMAND [ARG...]\" :desc \"…\"
                  :pass-through? true}]
      :options  [{:name :config :ref \"FILE\" :desc \"The config file\"}
                 {:name :jobs :coerce :long :default 4 :desc \"…\"}
                 {:name :label :repeat? true :ref \"K=V\" :desc \"…\"}
                 {:name :dry-run :coerce :boolean :desc \"…\"}
                 {:name :help :aliases [:h] :coerce :boolean}]
      :notes    \"Paragraphs printed after the options.\"}

   Every key is optional. An option is valued unless its `:coerce` is
   `:boolean`, which makes it a switch. `:coerce` is `:string` (the
   default), `:long` (ASCII digits with an optional leading -, within a
   long), `:boolean`, or a function, set or map applied to the text,
   where nil or an exception means the value is refused.
   `:repeat?` collects every occurrence into a vector; any other option
   may occur once. `:default` applies when the option is absent.
   `:aliases` are single letters written `-x`.

   `parse` reads options anywhere among the positional arguments. A
   valued option takes its value from `--name=value` or from the next
   token, and that token must not itself look like an option, so a
   forgotten value never swallows the next flag; a value starting with
   `-` is written `--name=-value`. A switch is true when present,
   `--no-name` sets it false, and a switch given a value is refused. A
   lone `--` ends the options and a lone `-` is a positional (stdin, by
   convention). Short options do not cluster: `-abc` is an unknown
   option.

   With `:commands`, the first positional names the command. A command
   marked `:pass-through?` stops option reading at its own first
   argument, so a program it runs receives the rest as given.

   Nothing here prints or exits; the caller decides what a refusal does.
   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and `:option` or `:command` naming what it refuses;
   an unknown option or command also carries `:suggestions`, the spec's
   names nearest to it (`briko.text/closest`), when any is near, and the
   message offers them.
   No refusal message or data carries an option value, so a secret given
   on the command line never reaches a log through a refusal. The help
   text prints the `:default` values of the spec and nothing the user
   typed."
  (:require [briko.text :as text]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-spec ::invalid-argv ::invalid-width ::unknown-option ::missing-value
    ::unexpected-value ::repeated-option ::invalid-value ::unknown-command})

(defn- refuse!
  "Throws an ex-info with message whose data is data plus :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn- printable
  "s as `briko.text/excerpt` writes it, one printable line of at most 64
   columns, for naming user input in a refusal without letting it steer a
   terminal."
  [s]
  (text/excerpt s {:max-columns 64}))

(defn- suggestion
  "The message tail and data that offer the names nearest to token among
   names (`briko.text/closest`): [\"; did you mean a or b?\" {:suggestions
   [a b]}], or [nil {}] when none is near. The names come from the spec,
   so only they, never the typed token, are named in full. A token
   longer than 256 characters is not compared."
  [token names]
  (let [near (when (<= (count token) 256) (text/closest token (sort names) {:limit 3}))]
    (if (seq near)
      [(str "; did you mean " (str/join " or " near) "?") {:suggestions near}]
      [nil {}])))

;; --- the spec -----------------------------------------------------------------

(def ^:private word
  "What an option or command name may look like."
  #"[A-Za-z0-9][A-Za-z0-9_.-]*")

(defn- long-form
  "The `--name` token of option."
  [option]
  (str "--" (name (:name option))))

(defn- switch?
  "Whether option is a switch, which takes no value."
  [option]
  (= :boolean (:coerce option)))

(defn- check-option!
  "option when it is well formed, else a refusal ::invalid-spec naming
   what is wrong with it."
  [option]
  (let [{option-name :name :keys [aliases coerce repeat?]} option
        bad! #(refuse! ::invalid-spec (str "option " (pr-str option-name) " " %) {:option (pr-str option-name)})]
    (when-not (and (keyword? option-name) (re-matches word (name option-name)))
      (bad! "needs a :name keyword of letters, digits, _, . and -"))
    (when-not (and (or (nil? aliases) (sequential? aliases))
                   (every? #(and (keyword? %) (re-matches #"[A-Za-z]" (name %))) aliases))
      (bad! "takes :aliases as a vector of single-letter keywords"))
    (when-not (or (nil? coerce) (#{:string :long :boolean} coerce) (fn? coerce) (set? coerce) (map? coerce))
      (bad! "takes :coerce :string, :long, :boolean, a function, a set or a map"))
    (when (and repeat? (switch? option))
      (bad! "is a switch and cannot repeat"))
    option))

(defn- check-command!
  "command when it is well formed, else a refusal ::invalid-spec."
  [command]
  (when-not (and (string? (:name command)) (re-matches word (:name command)))
    (refuse! ::invalid-spec (str "command " (pr-str (:name command)) " needs a :name string of letters, digits, _, . and -")
             {:command (pr-str (:name command))}))
  command)

(defn- unique!
  "pairs ([token value] ...) as a map, refusing ::invalid-spec when two
   share a token."
  [what pairs]
  (reduce (fn [m [token v]]
            (when (contains? m token)
              (refuse! ::invalid-spec (str "the spec declares " what " " token " twice") {what token}))
            (assoc m token v))
          {}
          pairs))

(defn- index
  "The lookup tables `parse` and `help` read from spec, refusing a spec
   that is not well formed with ::invalid-spec: :options (the checked
   options in order), :tokens (each `--name` and `-x` to its option),
   :negations (each switch's `--no-name`, unless an option claims that
   token itself) and :commands (each command name to its command, nil
   when the spec declares none)."
  [spec]
  (when-not (map? spec)
    (refuse! ::invalid-spec "the spec must be a map" {}))
  (let [{:keys [options commands]} spec]
    (when-not (and (or (nil? options) (sequential? options)) (every? map? options)
                   (or (nil? commands) (sequential? commands)) (every? map? commands))
      (refuse! ::invalid-spec "the spec takes :options and :commands as vectors of maps" {}))
    (let [options (mapv check-option! options)
          tokens (unique! :option (for [o options
                                        token (cons (long-form o) (map #(str "-" (name %)) (:aliases o)))]
                                    [token o]))]
      {:options options
       :tokens tokens
       :negations (into {} (for [o options
                                 :when (switch? o)
                                 :let [token (str "--no-" (name (:name o)))]
                                 :when (not (contains? tokens token))]
                             [token o]))
       :commands (when commands
                   (unique! :command (map (fn [c] [(:name c) c]) (map check-command! commands))))})))

;; --- parsing ------------------------------------------------------------------

(defn- option-like?
  "Whether token reads as an option: it starts with - and is not a lone -."
  [^String token]
  (and (str/starts-with? token "-") (not= "-" token)))

(defn- coerce-value
  "The value of option read from text, or a refusal ::invalid-value
   naming the option and never the text."
  [option text]
  (let [coerce (:coerce option)
        value (try (cond (or (nil? coerce) (= :string coerce)) text
                         (= :long coerce) (when (re-matches #"-?[0-9]+" text) (Long/parseLong text))
                         :else (coerce text))
                   (catch Exception _ nil))]
    (if (nil? value)
      (refuse! ::invalid-value
               (str (long-form option) (if (= :long coerce)
                                         " takes a whole number"
                                         " does not accept the value it was given"))
               {:option (long-form option)})
      value)))

(defn- read-option
  "[state remaining-tokens] after reading the option token, whose value
   may be the first of more. Refuses an unknown option, a repeated one, a
   switch given a value and a valued option without one."
  [idx state ^String token more]
  (let [i (str/index-of token "=")
        head (if i (subs token 0 i) token)
        negated (when-not (contains? (:tokens idx) head) (get (:negations idx) head))
        option (or (get (:tokens idx) head) negated
                   (let [[tail data] (suggestion head (concat (keys (:tokens idx)) (keys (:negations idx))))]
                     (refuse! ::unknown-option (str "unknown option " (printable head) tail)
                              (assoc data :option (printable head)))))
        flag (long-form option)
        k (:name option)]
    (when (and (contains? (:opts state) k) (not (:repeat? option)))
      (refuse! ::repeated-option (str flag " may be given only once") {:option flag}))
    (if (switch? option)
      (do (when i
            (refuse! ::unexpected-value (str flag " is a switch and takes no value; --no-" (name k) " turns it off")
                     {:option flag}))
          [(assoc-in state [:opts k] (nil? negated)) more])
      (let [[text more] (cond i [(subs token (inc i)) more]
                              (and (seq more) (not (option-like? (first more)))) [(first more) (rest more)]
                              :else (refuse! ::missing-value
                                             (str flag " needs a value"
                                                  (when (seq more) (str "; write " flag "=VALUE for a value that starts with -")))
                                             {:option flag}))
            value (coerce-value option text)]
        [(if (:repeat? option)
           (update-in state [:opts k] (fnil conj []) value)
           (assoc-in state [:opts k] value))
         more]))))

(defn- add-positional
  "state after the positional token: the command when the spec declares
   commands and none is chosen yet (an unknown one refused with
   ::unknown-command), else the next argument, which ends option reading
   under a pass-through command."
  [idx state token]
  (if (and (:commands idx) (nil? (:command state)))
    (let [command (or (get (:commands idx) token)
                      (let [[tail data] (suggestion token (keys (:commands idx)))]
                        (refuse! ::unknown-command (str "unknown command " (printable token) tail)
                                 (assoc data :command (printable token)))))]
      (assoc state :command token :pass-through? (boolean (:pass-through? command))))
    (cond-> (update state :args conj token)
      (:pass-through? state) (assoc :options? false))))

(defn- check-argv!
  "argv when it is nil or a sequential collection of strings, else a
   refusal ::invalid-argv naming the position of the first non-string."
  [argv]
  (when-not (or (nil? argv) (sequential? argv))
    (refuse! ::invalid-argv "the arguments must be a sequential collection of strings" {}))
  (when-let [i (first (keep-indexed (fn [i a] (when-not (string? a) i)) argv))]
    (refuse! ::invalid-argv (str "argument " i " is not a string") {:index i}))
  argv)

(defn parse
  "The command line argv (a sequential collection of strings) read by
   spec, as {:args [positional ...] :opts {name value}}, plus :command
   (the command's name, or nil when argv names none) when the spec
   declares :commands. Positionals keep their order; :args excludes the
   command. Absent options with a :default take it.

   Refuses, with the :type in data: ::invalid-spec, ::invalid-argv,
   ::unknown-option, ::missing-value, ::unexpected-value (a value given
   to a switch), ::repeated-option, ::invalid-value (a value its
   coercion refused) and ::unknown-command."
  [argv spec]
  (let [idx (index spec)]
    (loop [tokens (seq (check-argv! argv))
           state {:opts {} :args [] :command nil :options? true}]
      (if-let [[token & more] (seq tokens)]
        (cond
          (not (:options? state)) (recur more (add-positional idx state token))
          (= "--" token) (recur more (assoc state :options? false))
          (option-like? token) (let [[state more] (read-option idx state token more)]
                                 (recur more state))
          :else (recur more (add-positional idx state token)))
        (let [opts (reduce (fn [opts o]
                             (if (and (contains? o :default) (not (contains? opts (:name o))))
                               (assoc opts (:name o) (:default o))
                               opts))
                           (:opts state)
                           (:options idx))]
          (cond-> {:args (:args state) :opts opts}
            (:commands idx) (assoc :command (:command state))))))))

;; --- help ---------------------------------------------------------------------

(defn- wrap
  "The words of text, line breaks included, as one paragraph wrapped by
   `briko.text/wrap` to lines of at most width terminal columns, a word
   wider than width alone on its line; no lines for blank text."
  [text width]
  (let [words (remove str/blank? (str/split (str/trim (str text)) #"\s+"))]
    (if (seq words)
      (text/wrap (str/join " " words) width)
      [])))

(defn- table
  "The lines of rows ([left description] ...) as a two-column table
   indented by two, the descriptions wrapped to fit width. A left column
   too wide for the description column puts its description on the
   lines below."
  [rows width]
  (let [widest (reduce max 0 (map (comp text/columns first) rows))
        column (min (+ 2 widest 2) (max 8 (quot width 2)))
        room (max 1 (- width column))
        indent (text/pad "" column)]
    (mapcat (fn [[left desc]]
              (let [head (str "  " left)
                    lines (wrap desc room)]
                (cond
                  (empty? lines) [head]
                  (<= (+ (text/columns head) 2) column) (cons (str (text/pad head column) (first lines))
                                                              (map #(str indent %) (rest lines)))
                  :else (cons head (map #(str indent %) lines)))))
            rows)))

(defn- option-row
  "[left description] of option for the help table, its aliases padded
   to alias-width so the long forms line up."
  [alias-width option]
  (let [aliases (str/join (map #(str "-" (name %) ", ") (:aliases option)))
        default (:default option)
        flag (if (and (switch? option) (true? default))
               (str "--no-" (name (:name option)))
               (long-form option))
        value (when-not (switch? option)
                (str " " (or (:ref option) (str/upper-case (name (:name option))))
                     (when (:repeat? option) "...")))]
    [(str (text/pad aliases alias-width) flag value)
     (str/join " " (remove str/blank? [(:desc option)
                                       (when (:repeat? option) "(repeatable)")
                                       (when (and (contains? option :default) (not (switch? option)))
                                         (str "(default: " (if (string? default) default (pr-str default)) ")"))]))]))

(defn help
  "The help text of spec as a string, wrapped to (:width opts) columns
   (80 by default; `briko.terminal/width` finds a terminal's): the usage line, the commands with their usage and
   description, the options with their aliases, value placeholder (:ref,
   else the option's name in capitals), description, whether they repeat
   and their default, then the notes. A switch whose default is true is
   listed as `--no-name`. Each section appears only when the spec has
   it. A word longer than the width keeps its line to itself.

   Refuses a spec `parse` would refuse (::invalid-spec) and a width that
   is not an int from 1 to Integer/MAX_VALUE (::invalid-width)."
  ([spec] (help spec {}))
  ([spec opts]
   (let [width (get opts :width 80)
         idx (index spec)
         _ (when-not (and (int? width) (<= 1 (long width) Integer/MAX_VALUE))
             (refuse! ::invalid-width "the help width must be an int from 1 to Integer/MAX_VALUE" {}))
         {:keys [usage notes]} spec
         options (:options idx)
         alias-width (reduce max 0 (map #(* 4 (count (:aliases %))) options))
         sections [(when usage
                     (let [[first-line & more] (wrap usage (max 1 (- width 7)))]
                       (cons (str "Usage: " first-line) (map #(str "       " %) more))))
                   (when (seq (:commands spec))
                     (cons "Commands:" (table (map (fn [c] [(or (:usage c) (:name c)) (:desc c)]) (:commands spec)) width)))
                   (when (seq options)
                     (cons "Options:" (table (map #(option-row alias-width %) options) width)))
                   (when notes
                     (->> (str/split (str/trim notes) #"\n\s*\n")
                          (map #(str/join "\n" (wrap % width)))
                          (interpose "")))]]
     (str (str/join "\n\n" (map #(str/join "\n" %) (remove empty? sections))) "\n"))))
