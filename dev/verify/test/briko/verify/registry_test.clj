;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.registry-test
  "The harness's data hangs together without a solver: the registry is
   well formed, every mutant has its root, its entry and its recorded
   rows, every edit still applies to src exactly once, and every mutant's
   rows hold the violated verdict that makes it a positive control."
  (:require [babashka.fs :as fs]
            [briko.verify.harness :as h]
            [briko.verify.layers :as layers]
            [briko.verify.test-support :as ts]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [pruvo.registry :as reg]
            [pruvo.verdict :as vd]))

(deftest the-registry-has-no-problems
  (let [r (h/registry)]
    (is (empty? (reg/problems r)))
    (is (= "main" (:main-root r)))
    (is (= :cvc5 (:solver r)))
    (is (= (str (fs/canonicalize "src")) (str (fs/canonicalize (get-in r [:roots "main"])))))))

(deftest every-recorded-file-holds-slim-rows
  (doseq [e (:recall (h/registry))]
    (testing (:recorded e)
      (is (fs/exists? (:recorded e)))
      (let [rows (h/read-rows (:recorded e))]
        (is (vector? rows))
        (is (seq rows))
        (is (every? #(and (string? (:target %)) (or (:error %) (vector? (:rows %)))) rows))
        (is (every? #(= % (h/slim %)) rows) "a recorded row carries nothing slim drops")))))

(deftest mutant-roots-entries-and-mutants-agree
  (let [r (h/registry)
        cs (filter #(= :C (:layer %)) (h/mutants))
        labels (set (map h/root-label cs))]
    (is (= labels (set (filter #(str/starts-with? % "mut-") (keys (:roots r))))))
    (doseq [m cs
            :let [entries (filter #(= (h/root-label m) (:root %)) (:recall r))]]
      (testing (:name m)
        (is (= 1 (count entries)) "one recall entry per mutant")
        (is (= (str (fs/absolutize (fs/path h/mutants-dir (:name m))))
               (get-in r [:roots (h/root-label m)])))
        (is (= (select-keys m [:suite :only :boxes])
               (select-keys (first entries) [:suite :only :boxes])))))))

(deftest every-mutant-names-what-checks-it
  (doseq [m (h/mutants)]
    (testing (:name m)
      (is (re-matches #"[A-Z][0-9]+-[a-z0-9-]+" (:name m)))
      (is (fs/exists? (fs/path (h/src) (:file m))))
      (case (:layer m)
        :C (is (#{:numeric :finder} (:suite m)))
        :B (do (is (contains? layers/models (:model m)))
               (is (fs/exists? (fs/path h/rows-dir (str "state-mut-" (:name m) ".edn")))))))))

(deftest mutant-names-are-unique
  (let [names (map :name (h/mutants))]
    (is (= (count names) (count (distinct names))))))

(deftest every-edit-applies-to-src-exactly-once
  (doseq [m (h/mutants)]
    (testing (:name m)
      (let [text (slurp (str (fs/path (h/src) (:file m))))
            edited (h/apply-edit text m)]
        (is (not= text edited))
        (is (str/includes? edited (:replace m)))))))

(deftest every-mutant-is-recorded-violated
  (let [r (h/registry)]
    (doseq [m (h/mutants)]
      (testing (:name m)
        (let [verdicts (case (:layer m)
                         :C (->> (:recall r)
                                 (filter #(= (h/root-label m) (:root %)))
                                 (mapcat h/recorded-summaries)
                                 (map :verdict))
                         :B (map :verdict (h/read-rows (fs/path h/rows-dir (str "state-mut-" (:name m) ".edn")))))]
          (is (some #{:violated} verdicts)))))))

(deftest the-main-root-is-recorded-without-violations
  (doseq [e (:recall (h/registry)) :when (= "main" (:root e))]
    (testing (:recorded e)
      (is (not-any? #{:violated :error} (map :verdict (h/recorded-summaries e))))))
  (testing "state-main.edn"
    (let [rows (h/read-rows (fs/path h/rows-dir "state-main.edn"))]
      (is (seq rows))
      (is (every? #{:clean} (map :verdict rows))))))

(deftest apply-edit-refuses-text-that-is-missing-or-ambiguous
  (let [m {:name "X1-test" :find "(inc x)" :replace "(dec x)"}]
    (is (= "(defn f [x] (dec x))" (h/apply-edit "(defn f [x] (inc x))" m)))
    (doseq [[text n] [["(defn f [x] x)" 0] ["(inc x) (inc x)" 2]]]
      (let [e (try (h/apply-edit text m) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (= ::h/edit-not-unique (:type (ex-data e))))
        (is (= n (:occurrences (ex-data e))))
        (is (= "X1-test" (:mutant (ex-data e))))))))

(deftest apply-edit-inserts-the-replacement-literally
  (is (= "a $1 \\d b" (h/apply-edit "a X b" {:name "X1" :find "X" :replace "$1 \\d"}))))

(deftest materialize-copies-the-base-and-edits-one-file
  (ts/with-temp-dir
    (fn [dir]
      (let [base (fs/path dir "base")
            _ (fs/create-dirs (fs/path base "briko"))
            _ (spit (str (fs/path base "briko" "a.clj")) "(ns briko.a) (defn f [x] (inc x))")
            _ (spit (str (fs/path base "briko" "b.clj")) "(ns briko.b)")
            m {:name "X1-dec" :file "briko/a.clj" :find "(inc x)" :replace "(dec x)"}
            root (h/materialize! m (str (fs/path dir "mutants")) (str base))]
        (is (= (str (fs/path dir "mutants" "X1-dec")) root))
        (is (= "(ns briko.a) (defn f [x] (dec x))" (slurp (str (fs/path root "briko" "a.clj")))))
        (is (= "(ns briko.b)" (slurp (str (fs/path root "briko" "b.clj")))))
        (is (= "(ns briko.a) (defn f [x] (inc x))" (slurp (str (fs/path base "briko" "a.clj"))))
            "the base stays as it was")
        (testing "a second run starts from the base again"
          (h/materialize! m (str (fs/path dir "mutants")) (str base))
          (is (= "(ns briko.a) (defn f [x] (dec x))" (slurp (str (fs/path root "briko" "a.clj"))))))
        (testing "a file the base lacks is refused"
          (let [e (try (h/materialize! (assoc m :file "briko/c.clj") (str (fs/path dir "mutants")) (str base))
                       nil
                       (catch clojure.lang.ExceptionInfo e e))]
            (is (= ::h/no-such-file (:type (ex-data e))))))))))

(deftest slim-keeps-what-a-verdict-reads
  (let [r {:target "t" :box :short :solver-ms 12 :paths 3
           :rows [{:goal :gap-0 :class :overflow :status "sat" :model {"A" 1} :real {:value "1"} :ms 4}
                  {:goal :unx-1 :class :unexplored :status "unsat" :ms 2}
                  {:goal :reach-2 :class :reach :status "sat" :val "1"}]}
        s (h/slim r)]
    (is (= {:target "t" :box :short
            :rows [{:goal :gap-0 :class :overflow :status "sat"}
                   {:goal :unx-1 :class :unexplored :status "unsat"}
                   {:goal :reach-2 :class :reach :status "sat"}]}
           s))
    (is (= :violated (vd/verdict r) (vd/verdict s)))
    (is (= (h/summaries :s "root" [r]) (h/summaries :s "root" [s])))
    (is (= {:target "t" :error "boom"} (h/slim {:target "t" :error "boom" :label "x"})))))

(deftest rows-written-read-back-sorted
  (ts/with-temp-dir
    (fn [dir]
      (let [f (str (fs/path dir "sub" "rows.edn"))
            rows [{:target "b" :rows []} {:target "a" :rows [{:goal :g :class :gap :status "unsat"}]}]]
        (h/write-rows! f rows)
        (is (= (sort-by pr-str rows) (h/read-rows f)))
        (is (= 2 (count (str/split-lines (slurp f)))) "one row per line")))))

(deftest the-entry-spec-is-pruvo-recall-s
  (let [r (h/registry)
        e {:suite :finder :root "mut-V1-contains" :boxes [:long] :recorded "x"}]
    (is (= {:suite :finder :root "mut-V1-contains" :boxes [:long] :label "mut-V1-contains"
            :src "/s" :solver :cvc5}
           (h/entry-spec r e "/s")))))

(deftest the-solver-defaults-to-cvc5
  (is (= (keyword (or (not-empty (System/getenv "PRUVO_TEST_SOLVER")) "cvc5")) (h/solver))))
