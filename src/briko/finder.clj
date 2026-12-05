;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.finder
  "Lets the operator at the terminal pick one or several of a list of
   candidates, in a fuzzy finder (fzf or sk) or, where neither is
   installed, from a numbered list.

   Candidates are values of any kind. Each is shown as one row: its
   label (`str` of it by default, or the :label function's string, or
   its vector of column strings) made printable (briko.text/printable)
   and cut to `max-row-columns`, so a name holding a line break, a tab or
   an escape sequence can neither split into two rows nor draw on the
   terminal. A finder answers with row positions, and `pick-one` and
   `pick-many` map them back to the candidates by position, never by the
   text a finder printed, so two candidates with the same label stay two.

   A `Finder` does the picking. `program` builds one that runs fzf or sk
   through briko.process with the rows on its stdin, its stderr and the
   terminal left to it, and no deadline: an interrupted caller kills it.
   `numbered` lists the rows through a briko.prompt Console and reads
   numbers. `default-finder` takes fzf, else sk, else the numbered list.
   briko.finder.fake scripts one for tests.

   Every function takes an optional map of options:

     :finder        the Finder; (default-finder) when not given
     :label         a function from a candidate to its row: a string, or
                    a vector of column strings
     :prompt        the prompt text
     :query         text the finder starts filtering with
     :auto-select?  whether a lone match is taken without asking: false
                    by default
     :preview       a command fzf or sk runs for the highlighted row, in
                    which {} stands for the row's first column
     :terminal      the briko.terminal/Terminal deciding whether an
                    operator is attended
     :when-unknown  :unattended (the default) or :console, passed to
                    briko.terminal/attended?

   Nothing is shown and ::unattended is thrown unless
   briko.terminal/attended? holds. Every refusal is an ex-info whose data
   carries a stable :type, one of `refusal-types`."
  (:require [briko.protocol :as protocol]
            [babashka.fs :as fs]
            [briko.process :as process]
            [briko.prompt :as prompt]
            [briko.terminal :as terminal]
            [briko.text :as text]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(defprotocol Finder
  "Lets the operator choose among rows."
  (choose [finder rows opts]
    "Shows rows, a vector of printable one-line strings without tabs or
     with tabs only between columns, and returns the positions of the
     rows the operator chose as a vector of ints (Long, Integer, Short or
     Byte; anything else is refused as ::invalid-reply), in the order the
     finder reports them; [] when nothing was chosen. opts holds :multi?,
     whether several may be chosen, and :prompt, :query, :auto-select? and
     :preview as the namespace describes."))

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::unattended ::too-many ::failed ::invalid-reply})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def max-candidates
  "The most candidates a pick takes."
  100000)

(def max-row-columns
  "The widest a row's column is shown, in terminal columns."
  500)

;; Programs

(def ^:private flavors
  #{:fzf :sk})

(defn- preview-arg
  "preview with each {} turned into {2}, the row's first column after the
   hidden position column."
  [preview]
  (str/replace preview "{}" "{2}"))

(defn program-argv
  "The argv that runs the finder program at path (whose flavor is :fzf or
   :sk) over rows of the form <position>TAB<columns>: the position column
   hidden and kept out of the search, the output being whole rows."
  [path flavor {:keys [multi? prompt query auto-select? preview extra-args]}]
  (when-not (flavors flavor)
    (refuse! ::invalid-options "the flavor must be :fzf or :sk" {:option :flavor}))
  (cond-> [(str path) "--delimiter=\t" "--with-nth=2.." (if multi? "--multi" "--no-multi")]
    prompt (conj (str "--prompt=" (text/printable prompt) " "))
    (not-empty query) (conj (str "--query=" (text/printable query)))
    auto-select? (into ["--select-1" "--exit-0"])
    (not-empty preview) (conj (str "--preview=" (preview-arg preview)))
    (seq extra-args) (into extra-args)))

(defn parse-positions
  "The positions in the rows a finder printed as out, each row starting
   with its position and a tab, refused with ::invalid-reply when a line
   names no position below n or names one twice."
  [out n]
  (let [lines (remove str/blank? (str/split-lines (str out)))
        positions (mapv (fn [line]
                          (let [[_ digits] (re-matches #"(\d{1,9})\t.*" line)
                                p (some-> digits parse-long)]
                            (when-not (and p (< (long p) (long n)))
                              (refuse! ::invalid-reply "the finder printed a row it was not given" {}))
                            p))
                        lines)]
    (when-not (= (count positions) (count (distinct positions)))
      (refuse! ::invalid-reply "the finder printed a row twice" {}))
    positions))

(defrecord ProgramFinder [path flavor runner extra-args]
  Finder
  (choose [_ rows opts]
    (let [input (str (str/join "\n" (map-indexed (fn [i row] (str i "\t" row)) rows)) "\n")
          {:keys [exit out out-truncated?]}
          (process/run (program-argv path flavor (assoc opts :extra-args extra-args))
                       {:in input
                        :inherit-err? true
                        :timeout-ms :none
                        :max-out-bytes (* 64 1024 1024)
                        :runner runner})]
      (case (long exit)
        0 (if out-truncated?
            (refuse! ::invalid-reply "the finder printed more than was given" {})
            (parse-positions out (count rows)))
        ;; no match, or the operator left with Esc or Ctrl-C
        (1 130) []
        (refuse! ::failed (str (name flavor) " failed with exit " exit) {:exit exit})))))

(defn program
  "A Finder running the finder program at path, of flavor :fzf or :sk,
   through briko.process. Options: :runner, a briko.process Runner (the
   local one by default), and :extra-args, arguments appended to every
   run, such as fzf's --height=40%."
  ([path flavor] (program path flavor nil))
  ([path flavor {:keys [runner extra-args] :as opts}]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:runner :extra-args} (keys opts)))]
     (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (when-not (and (string? (str path)) (not (str/blank? (str path))))
     (refuse! ::invalid-options "the path must name a program" {:option :path}))
   (when-not (flavors flavor)
     (refuse! ::invalid-options "the flavor must be :fzf or :sk" {:option :flavor}))
   (when-not (and (or (nil? extra-args) (vector? extra-args)) (every? string? extra-args))
     (refuse! ::invalid-options ":extra-args must be a vector of strings" {:option :extra-args}))
   (->ProgramFinder (str path) flavor runner (vec extra-args))))

;; The numbered list

(def max-numbered
  "The most rows the numbered list shows; a longer list is refused, since
   nobody picks from it without a filter."
  500)

(defn- filtered
  "The positions of rows holding every word of query, ignoring case."
  [rows query]
  (let [words (remove str/blank? (str/split (str/lower-case (str query)) #"\s+"))]
    (into [] (keep-indexed (fn [i row]
                             (let [row (str/lower-case row)]
                               (when (every? #(str/includes? row %) words) i))))
          rows)))

(defn parse-numbers
  "The numbers 1 to n in answer, separated by spaces or commas, as
   zero-based positions in the order given, or nil when answer holds
   anything else or a number twice; [] for a blank answer."
  [answer n]
  (let [words (remove str/blank? (str/split (str/trim (str answer)) #"[\s,]+"))]
    (when (every? #(re-matches #"\d{1,6}" %) words)
      (let [ps (mapv #(dec (long (parse-long %))) words)]
        (when (and (every? #(< -1 (long %) (long n)) ps)
                   (= (count ps) (count (distinct ps))))
          ps)))))

(defrecord NumberedFinder [prompt-opts]
  Finder
  (choose [_ rows {:keys [multi? prompt query auto-select?]}]
    (let [shown (filtered rows query)]
      (cond
        (empty? shown) []
        (and auto-select? (= 1 (count shown))) shown
        (< max-numbered (count shown))
        (refuse! ::too-many (str (count shown) " candidates are too many to number; install fzf or narrow the query")
                 {:count (count shown) :limit max-numbered})
        :else
        (let [width (count (str (count shown)))
              listing (str/join (map-indexed (fn [i p]
                                               (format (str "%" width "d) %s\n") (inc i)
                                                       (str/replace (nth rows p) "\t" "  ")))
                                             shown))
              console (:console prompt-opts prompt/tty)]
          (prompt/show! console listing)
          (let [answer (try
                         (prompt/ask (str (or (some-> prompt text/printable) "Choose")
                                          (if multi? " (numbers, blank for none):" " (a number, blank for none):"))
                                     prompt-opts)
                         (catch clojure.lang.ExceptionInfo e
                           ;; an answer that ended, ran long or held control
                           ;; characters chooses nothing
                           (when-not (#{::prompt/eof ::prompt/too-long ::prompt/invalid-answer} (:type (ex-data e)))
                             (throw e))))
                chosen (parse-numbers answer (count shown))]
            (if (or (nil? chosen) (and (not multi?) (< 1 (count chosen))))
              []
              (mapv shown chosen))))))))

(defn numbered
  "A Finder that lists the rows numbered, filtered by the query's words,
   through a briko.prompt Console and reads the numbers chosen (several
   separated by spaces or commas when several may be chosen). An answer
   that is blank, or holds anything but numbers of listed rows, chooses
   nothing. More than `max-numbered` rows are refused with ::too-many.
   Options are those of briko.prompt (:console, :terminal, :max-bytes)."
  ([] (numbered nil))
  ([prompt-opts]
   (when-not (or (nil? prompt-opts) (map? prompt-opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (->NumberedFinder prompt-opts)))

(defn default-finder
  "fzf where it is on the PATH, else sk, else the numbered list. Options:
   :which, a function from a program name to its path or nil
   (babashka.fs/which by default), and :runner and :extra-args for the
   program (see `program`)."
  ([] (default-finder nil))
  ([{:keys [which] :as opts}]
   (let [which (or which fs/which)
         program-opts (select-keys opts [:runner :extra-args])]
     (if-let [path (which "fzf")]
       (program (str path) :fzf program-opts)
       (if-let [path (which "sk")]
         (program (str path) :sk program-opts)
         (numbered))))))

;; Picking

(def ^:private allowed
  #{:finder :label :prompt :query :auto-select? :preview :terminal :when-unknown})

(defn- options
  "opts checked, refused with ::invalid-options when a key is unknown or a
   value invalid."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (doseq [k [:prompt :query :preview]]
    (when-not (or (nil? (get opts k)) (string? (get opts k)))
      (refuse! ::invalid-options (str k " must be a string") {:option k})))
  (when-not (or (nil? (:label opts)) (ifn? (:label opts)))
    (refuse! ::invalid-options ":label must be a function" {:option :label}))
  (when-not (contains? #{nil :unattended :console} (:when-unknown opts))
    (refuse! ::invalid-options ":when-unknown must be :unattended or :console" {:option :when-unknown}))
  (when-not (or (nil? (:finder opts)) (protocol/implements? Finder (:finder opts)))
    (refuse! ::invalid-options ":finder must satisfy briko.finder/Finder" {:option :finder}))
  opts)

(defn- column
  "One column of a row: printable, without tabs, within max-row-columns.
   A code point takes at most two columns, so a text of at most half as
   many characters fits without being measured, which keeps a list of
   short names fast."
  [s]
  (let [^String s (text/printable s)]
    (if (<= (* 2 (.length s)) (long max-row-columns))
      s
      (text/cut s max-row-columns))))

(defn row
  "The row label-fn makes of candidate: a string, or a vector of column
   strings joined by tabs, each printable and cut to max-row-columns."
  [label-fn candidate]
  (let [label (label-fn candidate)]
    (if (vector? label)
      (str/join "\t" (map column label))
      (column label))))

(defn- pick
  "The positions chosen among candidates."
  [candidates multi? opts]
  (let [{:keys [finder label] :as opts} (options opts)
        candidates (vec candidates)]
    (when (< max-candidates (count candidates))
      (refuse! ::too-many (str "at most " max-candidates " candidates") {:count (count candidates) :limit max-candidates}))
    (if (empty? candidates)
      []
      (let [_ (when-not (terminal/attended? (select-keys opts [:terminal :when-unknown]))
                (refuse! ::unattended "nobody is at a terminal to choose" {}))
            rows (mapv #(row (or label str) %) candidates)
            positions (choose (or finder (default-finder)) rows
                              (assoc (select-keys opts [:prompt :query :auto-select? :preview]) :multi? multi?))]
        (when-not (and (vector? positions)
                       (every? #(and (int? %) (< -1 (long %) (count candidates))) positions)
                       (= (count positions) (count (distinct positions)))
                       (or multi? (<= (count positions) 1)))
          (refuse! ::invalid-reply "the finder answered positions it was not given" {}))
        ;; A vector invoked as a function refuses a Short or Byte key, which
        ;; int? admits, so each position is read through nth as a long.
        (mapv #(nth candidates (long %)) positions)))))

(defn pick-one
  "The candidate the operator chose, or nil when nothing was chosen or
   candidates is empty, which asks nothing. Refuses with ::unattended before showing anything
   when nobody is attended, with ::too-many for more than
   `max-candidates`, with ::failed when the finder program fails and with
   ::invalid-reply when it answers a row it was not given."
  ([candidates] (pick-one candidates nil))
  ([candidates opts]
   (first (pick candidates false opts))))

(defn pick-many
  "The candidates the operator chose, as a vector in the order the finder
   reports them; [] when nothing was chosen. Refuses as `pick-one` does."
  ([candidates] (pick-many candidates nil))
  ([candidates opts]
   (pick candidates true opts)))
