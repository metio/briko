;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.harness
  "The harness's data and how it runs: the registry naming the source
   roots, suites and recorded rows of layer C, the mutants as edits of
   briko's own source, slim recorded rows, and runs of a suite over a root
   in this process or of a form in a child process whose classpath puts a
   mutant first.

   Every path is relative to the repository root, the directory both test
   runners start in."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [pruvo.registry :as reg]
            [pruvo.solver :as solver]
            [pruvo.verdict :as vd]))

(def registry-path
  "The registry of layer C."
  "dev/verify/registry.edn")

(def mutants-path
  "The mutants: edits of briko's source each check must catch."
  "dev/verify/mutants.edn")

(def rows-dir
  "The directory of the recorded rows."
  "dev/verify/rows")

(def mutants-dir
  "Where the mutant source roots are written, one directory per mutant."
  "target/verify/mutants")

(defn src
  "The source root the checks of the main root read: BRIKO_VERIFY_SRC when
   set, else src. Pointing it at a mutant root shows the main checks fail."
  []
  (or (not-empty (System/getenv "BRIKO_VERIFY_SRC")) "src"))

(defn registry
  "The registry with its paths resolved."
  []
  (reg/read-registry registry-path))

(defn mutants
  "The mutants, in the order the file lists them."
  []
  (:mutants (edn/read-string (slurp mutants-path))))

(defn mutant
  "The mutant named mutant-name, or nil."
  [mutant-name]
  (first (filter #(= mutant-name (:name %)) (mutants))))

(defn root-label
  "The registry root label of a mutant."
  [m]
  (str "mut-" (:name m)))

(defn- occurrences
  "The number of times s occurs in text."
  [^String text ^String s]
  (loop [from 0 n 0]
    (let [i (.indexOf text s (int from))]
      (if (neg? i) n (recur (+ i (count s)) (inc n))))))

(defn apply-edit
  "text with the mutant's :find replaced by its :replace. The :find must
   occur exactly once, so an edit that no longer applies, or applies in
   more than one place, is refused instead of producing another mutant."
  [text {:keys [name find replace]}]
  (let [n (occurrences text find)]
    (when-not (= 1 n)
      (throw (ex-info (str "mutant " name ": the text to replace occurs " n " times, not once")
                      {:type ::edit-not-unique :mutant name :occurrences n})))
    (let [i (str/index-of text find)]
      (str (subs text 0 i) replace (subs text (+ (long i) (count find)))))))

(defn materialize!
  "Writes the source root of mutant m under dir: a copy of base (src) with
   its edit applied to :file. Returns the root's path."
  ([m] (materialize! m mutants-dir (src)))
  ([{:keys [name file] :as m} dir base]
   (let [root (fs/path dir name)
         target (fs/path root file)]
     (when (fs/exists? root) (fs/delete-tree root))
     (fs/create-dirs (fs/parent root))
     (fs/copy-tree base root)
     (when-not (fs/exists? target)
       (throw (ex-info (str "mutant " name ": no file " file " under " base)
                       {:type ::no-such-file :mutant name :file file})))
     (spit (str target) (apply-edit (slurp (str target)) m))
     (str root))))

(defn slim
  "The parts of a pruvo.target result that its verdict and summary read:
   the target, its box assignment, an error, and each goal's name, class
   and status. Models and timings stay out, so a recorded file changes
   only when a verdict can."
  [r]
  (cond-> {:target (:target r)}
    (:box r) (assoc :box (:box r))
    (:boxes r) (assoc :boxes (:boxes r))
    (:error r) (assoc :error (:error r))
    (not (:error r)) (assoc :rows (mapv #(select-keys % [:goal :class :status]) (:rows r)))))

(defn summaries
  "The verdict rows of results of suite over root, without timings."
  [suite root results]
  (mapv #(dissoc (vd/summarize suite root %) :solver-ms) results))

(defn read-rows
  "The EDN vector in file f."
  [f]
  (edn/read-string (slurp (str f))))

(defn write-rows!
  "Writes rows to file f, one per line, sorted, so a change of one row
   reads as a change of one line."
  [f rows]
  (fs/create-dirs (fs/parent (fs/absolutize f)))
  (spit (str f)
        (str "[" (str/join "\n " (sort (map pr-str rows))) "]\n")))

(defn entry-spec
  "The run spec of a registry entry over source root src, as pruvo.recall
   builds it for a child."
  [registry entry src]
  (let [suite (get-in registry [:suites (:suite entry)])]
    (-> (select-keys entry (concat reg/entry-keys [:root]))
        (assoc :label (:root entry) :src src :solver (or (:solver registry) :cvc5))
        (merge (:options suite)))))

(defn run-entry
  "The results of a registry entry, run in this process over source root
   src with solver. The executor reads every function from src, so a
   mutant root needs no process of its own."
  [registry entry src solver]
  (let [f (requiring-resolve (get-in registry [:suites (:suite entry) :run]))]
    (vec (f (assoc (entry-spec registry entry src) :solver solver)))))

(defn recorded-summaries
  "The verdict rows of an entry's recorded file."
  [entry]
  (summaries (:suite entry) (:root entry) (read-rows (:recorded entry))))

(defn- runtime-argv
  "The argv that evaluates expr with classpath cp ahead of this process's
   own in a child of this process's runtime. babashka, too, reports its
   classpath as java.class.path."
  [cp expr]
  (let [cp (str cp ":" (System/getProperty "java.class.path"))]
    (if (System/getProperty "babashka.version")
      ["bb" "-cp" cp "-e" expr]
      [(str (fs/path (System/getProperty "java.home") "bin" "java")) "-cp" cp "clojure.main" "-e" expr])))

(defn eval-in-child
  "The value of the form a child process of this runtime prints for
   expr, a string of Clojure code, with root first on its classpath, so
   the namespaces root holds shadow briko's own. Throws with the end of
   the child's stderr when it fails."
  [root expr]
  (let [{:keys [exit out err]} @(apply p/process {:out :string :err :string}
                                       (runtime-argv root (str "(prn " expr ")")))]
    (when-not (zero? exit)
      (let [err (str err)]
        (throw (ex-info (str "child exited " exit ": " (subs err (max 0 (- (count err) 2000))))
                        {:type ::child-failed :exit exit}))))
    (edn/read-string (last (str/split-lines (str/trim out))))))

(defn solver
  "The solver the checks use: PRUVO_TEST_SOLVER when set (z3 or cvc5),
   else the registry's, cvc5. The rows were recorded with cvc5, and
   another solver may answer a goal unknown where cvc5 answered it."
  []
  (keyword (or (not-empty (System/getenv "PRUVO_TEST_SOLVER")) "cvc5")))

(defn solver-found?
  "Whether the solver's executable can be found."
  []
  (some? (solver/executable (solver))))

(defn state-rows-in-child
  "The state rows of model over the mutant m, computed in a child process
   whose classpath puts the mutant's root first."
  [m root]
  (eval-in-child (str (fs/absolutize root))
                 (str "((requiring-resolve 'briko.verify.layers/state-rows) "
                      (pr-str (root-label m)) " [" (:model m) "])")))
