;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.edn-bench
  "Times briko.edn's scan against the per-character reference scan
   (test/briko/edn_scan_reference.clj), clojure.edn's read and
   briko.edn/read-string over a corpus of package definitions, and the
   two scans over texts made of nothing but the characters the scan
   steps through one at a time. Prints one EDN map per case. The corpus
   is generated, shaped like a breto registry, unless a directory of
   .edn files is given. Run it on both runtimes:

     bb -cp src:test:dev -m briko.edn-bench 5 [directory]
     clojure -M:dev -m briko.edn-bench 5 [directory]"
  (:require [briko.edn :as edn]
            [briko.edn-scan-reference :as reference]
            [clojure.edn :as clojure-edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File)
           (java.util Random)))

(set! *warn-on-reflection* true)

(defn- ms
  "The milliseconds f takes."
  [f]
  (let [start (System/nanoTime)]
    (f)
    (/ (- (System/nanoTime) start) 1e6)))

(defn- timings
  "Runs f once to warm up, then n times, and returns {:min-ms :median-ms}."
  [n f]
  (f)
  (let [times (vec (sort (repeatedly n #(ms f))))]
    {:min-ms (Math/round (double (first times)))
     :median-ms (Math/round (double (nth times (quot n 2))))}))

(defn- hex
  "k random hex digits."
  [^Random r k]
  (apply str (repeatedly k #(Character/forDigit (.nextInt r 16) 16))))

(defn- definition
  "A package definition shaped like the ones in metio/packages: a
   description, a source, assets per platform and a checksum."
  [^Random r i]
  (let [tool (str "tool-" i)
        platforms ["linux-x86_64" "linux-aarch64" "darwin-x86_64" "darwin-aarch64"]]
    (str ";; A package of the generated registry.\n"
         ";; Its license header would be two comment lines like these.\n\n"
         "{:description \"A command-line tool number " i " for " (hex r 8) "\"\n"
         " :source {:github \"org-" (.nextInt r 500) "/" tool "\"}\n"
         " :tag-prefix \"v\"\n"
         " :checksum \"" tool "_checksums.txt\"\n"
         " :bins {\"" tool "\" \"{asset}/" tool "\"}\n"
         " :platforms {"
         (str/join "\n             "
                   (for [p platforms]
                     (str "\"" p "\" {:asset \"" tool "-" p ".tar.gz\" :sha256 \"" (hex r 64) "\"}")))
         "}}\n")))

(defn- corpus
  "The texts of every .edn file under dir, or 2293 generated definitions."
  [dir]
  (if dir
    (->> (file-seq (io/file dir))
         (filter (fn [^File f] (and (.isFile f) (str/ends-with? (.getName f) ".edn"))))
         (sort-by str)
         (mapv slurp))
    (let [r (Random. 42)]
      (mapv (partial definition r) (range 2293)))))

(defn -main
  [& [n dir]]
  (let [n (or (some-> n parse-long) 5)
        opts edn/defaults
        texts (corpus dir)
        scan (fn [f] (fn [] (run! #(f % opts) texts)))
        base {:runtime (if (System/getProperty "babashka.version") :bb :jvm)
              :babashka (System/getProperty "babashka.version")
              :java (System/getProperty "java.version")
              :runs n}]
    (prn (merge base {:case :corpus :source (or dir :generated)
                      :files (count texts) :chars (reduce + (map count texts))
                      :scan (timings n (scan #'edn/scan!))
                      :reference-scan (timings n (scan reference/scan!))
                      :clojure-edn-read (timings n #(run! clojure-edn/read-string texts))
                      :read-string (timings n #(run! edn/read-string texts))}))
    (doseq [[label text] [[:brackets (str/join (repeat 250000 "[]"))]
                          [:prefixes (str (str/join (repeat 30 "^:m ")) (str/join (repeat 250000 "#_ 1 ")) "1")]
                          [:metadata (str "[" (str/join (repeat 150000 "^:m a ")) "]")]
                          [:numbers (str "[" (str/join (repeat 250000 "1 ")) "]")]]]
      (prn (merge base {:case label :chars (count text)
                        :scan (timings n #(#'edn/scan! text opts))
                        :reference-scan (timings n #(reference/scan! text opts))})))))
