;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.finder-test
  (:require [babashka.fs :as fs]
            [briko.finder :as finder]
            [briko.finder.fake :as fake]
            [briko.process.fake :as process-fake]
            [briko.prompt.fake :as prompt-fake]
            [briko.terminal.fake :as terminal-fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private attended
  (terminal-fake/terminal {:tty {:stdin true :stderr true}}))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (finder/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- with
  "Pick options using the scripted finder f, attended."
  [f & {:as more}]
  (merge {:finder f :terminal attended} more))

;; Mapping back

(deftest a-pick-maps-positions-back-to-the-candidates
  (let [f (fake/finder [[1] [2 0] :none [] :first :last])
        candidates [{:name "a"} {:name "b"} {:name "c"}]]
    (is (= {:name "b"} (finder/pick-one candidates (with f :label :name))))
    (is (= [{:name "c"} {:name "a"}] (finder/pick-many candidates (with f :label :name))) "in the order answered")
    (is (nil? (finder/pick-one candidates (with f :label :name))))
    (is (= [] (finder/pick-many candidates (with f :label :name))))
    (is (= {:name "a"} (finder/pick-one candidates (with f :label :name))))
    (is (= {:name "c"} (finder/pick-one candidates (with f :label :name))))
    (is (= ["a" "b" "c"] (:rows (first (fake/calls f)))))
    (is (false? (get-in (fake/calls f) [0 :opts :multi?])))
    (is (true? (get-in (fake/calls f) [1 :opts :multi?])))))

(deftest equal-labels-stay-distinct-candidates
  (let [f (fake/finder [[1]])
        candidates [{:id 1 :name "web"} {:id 2 :name "web"}]]
    (is (= {:id 2 :name "web"} (finder/pick-one candidates (with f :label :name))))))

(deftest a-label-cannot-split-a-row-or-draw
  (let [f (fake/finder [:none])]
    (finder/pick-one ["evil\nrow" "tab\there" (str "esc" (char 27) "[2Jx") (str "rtl" (char 0x202e))] (with f))
    (is (= ["evil row" "tab here" "escx" "rtl\\u202E"] (:rows (first (fake/calls f)))))))

(deftest columns-are-joined-by-tabs
  (let [f (fake/finder [:none])]
    (finder/pick-one [{:n "jq" :d "a JSON\tprocessor"}] (with f :label (fn [c] [(:n c) (:d c)])))
    (is (= ["jq\ta JSON processor"] (:rows (first (fake/calls f)))))))

(deftest long-labels-are-cut
  (let [f (fake/finder [:none])]
    (finder/pick-one [(str/join (repeat 2000 "a")) (str/join (repeat 250 "a")) (str/join (repeat 400 "東"))] (with f))
    (let [[long-row fits wide] (:rows (first (fake/calls f)))]
      (is (= finder/max-row-columns (count long-row)))
      (is (= 250 (count fits)) "a short row is kept whole")
      (is (= 250 (count wide)) "a wide character takes two columns"))))

(deftest the-options-reach-the-finder
  (let [f (fake/finder [:none])]
    (finder/pick-one ["a"] (with f :prompt "node" :query "kube" :auto-select? true :preview "kubectl describe node {}"))
    (is (= {:multi? false :prompt "node" :query "kube" :auto-select? true :preview "kubectl describe node {}"}
           (:opts (first (fake/calls f)))))))

(deftest an-empty-list-asks-nothing
  (let [f (fake/finder [[0]])]
    (is (nil? (finder/pick-one [] (with f))))
    (is (= [] (finder/pick-many nil (with f))))
    (is (nil? (finder/pick-one [] {:finder f :terminal (terminal-fake/terminal {})})) "not even whether anybody is there")
    (is (empty? (fake/calls f)))))

(deftest nobody-attended-is-refused-before-the-finder-runs
  (doseq [script [{} {:tty {:stdin true :stderr false}} {:tty {:stdin nil :stderr nil} :console true}]]
    (let [f (fake/finder [[0]])]
      (is (= ::finder/unattended (refusal #(finder/pick-one ["a"] {:finder f :terminal (terminal-fake/terminal script)}))))
      (is (empty? (fake/calls f))))))

(deftest the-console-may-decide-where-the-streams-cannot-be-told
  (let [t (terminal-fake/terminal {:tty {:stdin nil :stderr nil} :console true})]
    (is (= ::finder/unattended (refusal #(finder/pick-one ["a"] {:finder (fake/finder [[0]]) :terminal t}))))
    (is (= "a" (finder/pick-one ["a"] {:finder (fake/finder [[0]]) :terminal t :when-unknown :console})))
    (is (= ::finder/invalid-options
           (refusal #(finder/pick-one ["a"] {:finder (fake/finder [[0]]) :terminal t :when-unknown :yes}))))))

(deftest a-reply-naming-rows-it-was-not-given-is-refused
  (doseq [bad [[3] [-1] [0 0] ["0"] [0.5] '(0) nil [0 1]]]
    (let [f (fake/finder [bad])]
      (is (= ::finder/invalid-reply (refusal #(finder/pick-one ["a" "b" "c"] (with f)))) (pr-str bad))))
  (is (= ["a" "b"] (finder/pick-many ["a" "b" "c"] (with (fake/finder [[0 1]]))))))

(deftest a-boxed-position-maps-back-or-is-refused
  (doseq [[answer one many] [[[(short 1)] "b" ["b"]]
                             [[(byte 2)] "c" ["c"]]
                             [[(int 0)] "a" ["a"]]
                             [[1] "b" ["b"]]]]
    (is (= one (finder/pick-one ["a" "b" "c"] (with (fake/finder [answer])))) (pr-str (map class answer)))
    (is (= many (finder/pick-many ["a" "b" "c"] (with (fake/finder [answer])))) (pr-str (map class answer))))
  (is (= ["c" "a"] (finder/pick-many ["a" "b" "c"] (with (fake/finder [[(short 2) (byte 0)]]))))
      "a mixed answer keeps the finder's order")
  (is (= "a" (finder/pick-one ["a" "b" "c"] (with (fake/finder [(fn [_] [(short 0)])]))))
      "an answer function may return boxed positions")
  (doseq [bad [[1N] [(bigint 0)] [(biginteger 1)] [(short 3)] [(byte -1)] [(short 1) 1] [(int 4)]]]
    (is (= ::finder/invalid-reply (refusal #(finder/pick-one ["a" "b" "c"] (with (fake/finder [bad])))))
        (pr-str (map class bad)))
    (is (= ::finder/invalid-reply (refusal #(finder/pick-many ["a" "b" "c"] (with (fake/finder [bad])))))
        (pr-str (map class bad)))))

(deftest options-are-checked
  (doseq [bad [{:prompt 5} {:query :q} {:preview ["x"]} {:label "name"} {:finder :fzf} {:multi? true} {:colour "red"}]]
    (is (= ::finder/invalid-options (refusal #(finder/pick-one ["a"] (merge (with (fake/finder [])) bad)))) (pr-str bad)))
  (is (= ::finder/invalid-options (refusal #(finder/pick-one ["a"] [:x])))))

(deftest too-many-candidates-are-refused
  (is (= ::finder/too-many (refusal #(finder/pick-one (range (inc finder/max-candidates)) (with (fake/finder [])))))))

;; The program finder

(defn- runner-answering
  "A briko.process.fake runner answering every finder run with result."
  [result]
  (process-fake/runner [[(constantly true) result]]))

(deftest the-program-gets-indexed-rows-and-its-answer-maps-back
  (let [r (runner-answering {:exit 0 :out "2\tc\n0\ta\n"})
        f (finder/program "/usr/bin/fzf" :fzf {:runner r :extra-args ["--height=40%"]})]
    (is (= ["c" "a"] (finder/pick-many ["a" "b" "c"] (with f :prompt "pick" :query "x"))))
    (let [[{:keys [argv opts]}] (process-fake/calls r)]
      (is (= ["/usr/bin/fzf" "--delimiter=\t" "--with-nth=2.." "--multi" "--prompt=pick " "--query=x" "--height=40%"] argv))
      (is (= "0\ta\n1\tb\n2\tc\n" (:in opts)))
      (is (true? (:inherit-err? opts)))
      (is (= :none (:timeout-ms opts))))))

(deftest the-program-argv-follows-the-options
  (is (= ["fzf" "--delimiter=\t" "--with-nth=2.." "--no-multi" "--select-1" "--exit-0"
          "--preview=kubectl describe node {2}"]
         (finder/program-argv "fzf" :fzf {:auto-select? true :preview "kubectl describe node {}"})))
  (is (= ["sk" "--delimiter=\t" "--with-nth=2.." "--no-multi" "--prompt=a b "]
         (finder/program-argv "sk" :sk {:prompt (str "a\n" (char 27) "[1mb")})))
  (is (= ::finder/invalid-options (refusal #(finder/program-argv "x" :peco {})))))

(deftest no-match-and-escape-choose-nothing
  (doseq [exit [1 130]]
    (let [f (finder/program "fzf" :fzf {:runner (runner-answering {:exit exit :out ""})})]
      (is (nil? (finder/pick-one ["a"] (with f))) (str exit)))))

(deftest a-failing-program-is-refused
  (doseq [exit [2 127 124]]
    (let [f (finder/program "fzf" :fzf {:runner (runner-answering {:exit exit :out ""})})]
      (is (= ::finder/failed (refusal #(finder/pick-one ["a"] (with f)))) (str exit)))))

(deftest a-program-printing-rows-it-was-not-given-is-refused
  (doseq [out ["5\tx\n" "a\n" "1\tb\n1\tb\n" "-1\tx\n" "99999999999\tx\n"]]
    (let [f (finder/program "fzf" :fzf {:runner (runner-answering {:exit 0 :out out})})]
      (is (= ::finder/invalid-reply (refusal #(finder/pick-many ["a" "b"] (with f)))) (pr-str out)))))

(deftest program-checks-its-arguments
  (doseq [[path flavor opts] [["" :fzf nil] ["fzf" :peco nil] ["fzf" :fzf {:extra-args "--x"}]
                              ["fzf" :fzf {:extra-args [:x]}] ["fzf" :fzf {:timeout-ms 5}]]]
    (is (= ::finder/invalid-options (refusal #(finder/program path flavor opts))) (pr-str [path flavor opts]))))

(deftest parse-positions-is-strict
  (is (= [1 0] (finder/parse-positions "1\tb\n0\ta\n" 2)))
  (is (= [] (finder/parse-positions "" 2)))
  (is (= ::finder/invalid-reply (refusal #(finder/parse-positions "2\tc" 2)))))

(deftest any-label-yields-one-row-that-maps-back
  (is (:pass? (tc/quick-check
               100
               (prop/for-all [labels (gen/vector gen/string 1 20)
                              pick (gen/choose 0 19)]
                 (let [i (mod pick (count labels))
                       f (fake/finder [[i]])
                       candidates (vec (map-indexed vector labels))]
                   (and (= (nth candidates i) (finder/pick-one candidates (with f :label second)))
                        (every? #(not (re-find #"[\n\r\t]" %)) (:rows (first (fake/calls f)))))))))))

;; The numbered list

(defn- numbered-with
  "Pick options using a numbered finder answering answers."
  [answers]
  (let [console (prompt-fake/console answers)]
    {:console console
     :opts (with (finder/numbered {:console console :terminal attended}))}))

(deftest the-numbered-list-reads-numbers
  (let [{:keys [console opts]} (numbered-with ["2"])]
    (is (= "b" (finder/pick-one ["a" "b" "c"] (assoc opts :prompt "Letter"))))
    (is (= ["1) a\n2) b\n3) c\n" "Letter (a number, blank for none): "] (prompt-fake/shown console)))))

(deftest the-numbered-list-takes-several-numbers
  (let [{:keys [opts]} (numbered-with ["3, 1"])]
    (is (= ["c" "a"] (finder/pick-many ["a" "b" "c"] opts)))))

(deftest a-numbered-answer-that-is-not-numbers-of-listed-rows-chooses-nothing
  (doseq [answer ["" "0" "4" "b" "1 1" "1-2" :eof]]
    (let [{:keys [opts]} (numbered-with [answer])]
      (is (= [] (finder/pick-many ["a" "b" "c"] opts)) (pr-str answer))))
  (let [{:keys [opts]} (numbered-with ["1 2"])]
    (is (nil? (finder/pick-one ["a" "b" "c"] opts)) "one pick takes one number")))

(deftest the-numbered-list-filters-by-the-query
  (let [{:keys [console opts]} (numbered-with ["1"])]
    (is (= "kube-b" (finder/pick-one ["kube-a" "x" "kube-b"] (assoc opts :query "-B KUBE"))))
    (is (str/includes? (first (prompt-fake/shown console)) "kube-b"))
    (is (not (str/includes? (first (prompt-fake/shown console)) "kube-a")))))

(deftest the-numbered-list-takes-a-lone-match-when-asked
  (let [{:keys [console opts]} (numbered-with [])]
    (is (= "kube-b" (finder/pick-one ["a" "kube-b"] (assoc opts :query "kube" :auto-select? true))))
    (is (empty? (prompt-fake/shown console)))))

(deftest the-numbered-list-refuses-what-nobody-can-read
  (let [{:keys [opts]} (numbered-with ["1"])]
    (is (= ::finder/too-many (refusal #(finder/pick-one (range (inc finder/max-numbered)) opts))))))

(deftest default-finder-prefers-fzf-then-sk
  (is (instance? briko.finder.ProgramFinder (finder/default-finder {:which {"fzf" "/bin/fzf" "sk" "/bin/sk"}})))
  (is (= :fzf (:flavor (finder/default-finder {:which {"fzf" "/bin/fzf" "sk" "/bin/sk"}}))))
  (is (= :sk (:flavor (finder/default-finder {:which {"sk" "/bin/sk"}}))))
  (is (instance? briko.finder.NumberedFinder (finder/default-finder {:which {}}))))

;; A real fzf

(deftest a-real-fzf-filters-on-the-label-and-never-on-the-position
  (if-let [fzf (fs/which "fzf")]
    (let [f (finder/program (str fzf) :fzf {:extra-args ["--filter=two"]})]
      (is (= "beta two" (finder/pick-one ["alpha" "beta" "beta two"] (with f))))
      (let [f (finder/program (str fzf) :fzf {:extra-args ["--filter=0"]})]
        (is (nil? (finder/pick-one ["alpha" "beta"] (with f))) "the hidden position column is not searched")))
    (do (println "SKIPPED a-real-fzf-filters-on-the-label-and-never-on-the-position - needs fzf on the PATH")
        ;; kaocha fails a test without assertions
        (is (nil? (fs/which "fzf"))))))
