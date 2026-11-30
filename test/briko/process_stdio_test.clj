;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process-stdio-test
  "Inherited and discarded streams, output line callbacks and the exact
   environment of briko.process, against real programs."
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util.concurrent TimeUnit)))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- in-temp-dir
  "Calls (f dir) with a new temporary directory, deleted afterwards."
  [f]
  (let [dir (str (fs/create-temp-dir {:prefix "briko-process-stdio-"}))]
    (try (f dir) (finally (fs/delete-tree dir)))))

(defn- ended-within?
  "Whether the process pid is gone, or ends within ms milliseconds."
  [pid ms]
  (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
    (or (not (.isPresent h))
        (let [^java.lang.ProcessHandle p (.get h)]
          (try (.get (.onExit p) (long ms) TimeUnit/MILLISECONDS) true
               (catch java.util.concurrent.TimeoutException _ false))))))

(defn- kill!
  "Kills the process pid, if it still runs."
  [pid]
  (let [^java.util.Optional h (java.lang.ProcessHandle/of (long pid))]
    (when (.isPresent h) (.destroyForcibly ^java.lang.ProcessHandle (.get h)))))

(defn- read-pid
  "The pid written to file, waiting up to 5 s for it to appear."
  [file]
  (loop [n 0]
    (let [s (when (fs/exists? file) (str/trim (slurp file)))]
      (cond
        (seq s) (parse-long s)
        (< n 100) (do (Thread/sleep 50) (recur (inc n)))
        :else (throw (ex-info "no pid written" {}))))))

(def ^:private this-runtime
  "The argv prefix that runs a Clojure expression on the runtime running
   these tests, with the same class path."
  (let [cp (System/getProperty "java.class.path")]
    (if (System/getProperty "babashka.version")
      [(.get (.command (.info (java.lang.ProcessHandle/current)))) "-cp" cp "-e"]
      [(str (fs/path (System/getProperty "java.home") "bin" "java")) "-cp" cp "clojure.main" "-e"])))

;; Inherited streams

(deftest inherited-stdout-reaches-the-parents-stdout
  (let [r (process/run (conj this-runtime
                             (str "(require 'briko.process)"
                                  "(let [r (briko.process/run [\"echo\" \"from the child\"] {:out :inherit})]"
                                  "  (println (pr-str (select-keys r [:exit :out :out-truncated?]))))"))
                       {:timeout-ms 180000})]
    (is (zero? (:exit r)) (:err r))
    (is (= ["from the child" "{:exit 0, :out nil, :out-truncated? false}"] (str/split-lines (:out r))))))

(deftest inherited-stdin-is-the-parents-stdin
  (let [r (process/run (conj this-runtime
                             (str "(require 'briko.process)"
                                  "(print (:out (briko.process/run [\"cat\"] {:in :inherit})))"))
                       {:in "typed by the operator" :timeout-ms 180000})]
    (is (zero? (:exit r)) (:err r))
    (is (= "typed by the operator" (:out r)))))

(deftest inherited-and-discarded-stderr-are-not-captured
  (doseq [mode [:inherit :discard]]
    (let [r (process/run ["sh" "-c" "echo out; echo err >&2"] {:err mode})]
      (is (= "out\n" (:out r)) (str mode))
      (is (= "" (:err r)) (str mode)))))

(deftest discarded-stdout-is-nil-in-the-result
  (let [r (process/run ["sh" "-c" "echo out; echo err >&2"] {:out :discard})]
    (is (zero? (:exit r)))
    (is (nil? (:out r)))
    (is (= "err\n" (:err r)))))

(deftest a-daemon-holding-discarded-output-does-not-hold-the-run
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           start (System/nanoTime)
           r (process/run ["sh" "-c" (str "sleep 30 & echo $! > " pid-file "; echo detached")]
                          {:out :discard :err :discard :timeout-ms 10000})
           pid (read-pid pid-file)]
       (try
         (is (zero? (:exit r)))
         (is (false? (:timed-out? r)))
         (is (< (- (System/nanoTime) start) 8000000000) "the run ended with the program")
         (is (not (ended-within? pid 100)) "the daemon was left running: it was not the run's to kill")
         (finally (kill! pid)))))))

(deftest an-inherited-run-is-still-killed-at-its-deadline
  (let [r (process/run ["sleep" "30"] {:in :inherit :out :inherit :err :inherit :timeout-ms 200})]
    (is (= 124 (:exit r)))
    (is (:timed-out? r))))

;; Line callbacks

(deftest lines-arrive-while-the-program-runs
  (let [seen (atom [])
        r (process/run ["sh" "-c" "echo first; sleep 0.4; echo second"]
                       {:on-out-line (fn [line] (swap! seen conj [line (System/nanoTime)]))})
        [[a at] [b bt]] @seen]
    (is (= ["first" "second"] [a b]))
    (is (<= 300000000 (- (long bt) (long at))) "the first line came before the program slept")
    (is (= "first\nsecond\n" (:out r)) "stdout is still captured")))

(deftest a-last-line-without-a-newline-is-delivered
  (let [seen (atom [])]
    (process/run ["printf" "a\\r\\nb\\n\\nc"] {:on-out-line #(swap! seen conj %)})
    (is (= ["a" "b" "" "c"] @seen))))

(deftest stderr-lines-reach-their-own-callback
  (let [out (atom [])
        err (atom [])
        r (process/run ["sh" "-c" "echo o1; echo e1 >&2; echo e2 >&2"]
                       {:on-out-line #(swap! out conj %) :on-err-line #(swap! err conj %)})]
    (is (= ["o1"] @out))
    (is (= ["e1" "e2"] @err))
    (is (= "e1\ne2\n" (:err r)))))

(deftest lines-of-stdout-to-a-file-are-delivered-too
  (in-temp-dir
   (fn [dir]
     (let [seen (atom [])
           file (str (fs/path dir "out"))
           r (process/run ["printf" "x\\ny\\n"] {:out {:file file} :on-out-line #(swap! seen conj %)})]
       (is (= 4 (:out-bytes r)))
       (is (= "x\ny\n" (slurp file)))
       (is (= ["x" "y"] @seen))))))

(deftest a-long-line-is-cut-at-the-limit-and-memory-stays-bounded
  (let [seen (atom [])
        r (process/run ["sh" "-c" "head -c 10485760 /dev/zero | tr '\\0' x; echo; echo next"]
                       {:on-out-line #(swap! seen conj %) :max-line-bytes 1000 :max-out-bytes 16})]
    (is (zero? (:exit r)))
    (is (= [1000 4] (mapv count @seen)))
    (is (= "next" (second @seen)))))

(deftest a-cut-line-ends-on-a-whole-character
  (let [seen (atom [])]
    ;; each é is two bytes, so five bytes hold two whole characters
    (process/run ["printf" "ééééé\\n"] {:on-out-line #(swap! seen conj %) :max-line-bytes 5})
    (is (= ["éé"] @seen))))

(deftest a-throwing-callback-stops-the-program-and-the-run-refuses
  (let [start (System/nanoTime)
        e (try (process/run ["sh" "-c" "echo boom; sleep 30"]
                            {:on-out-line (fn [_] (throw (ex-info "the callback broke" {})))})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= ::process/on-line-failed (:type (ex-data e))))
    (is (= "the callback broke" (ex-message (ex-cause e))))
    (is (= 137 (:exit (ex-data e))))
    (is (< (- (System/nanoTime) start) 10000000000) "the program was stopped, not waited for")))

(deftest a-timeout-kills-the-tree-while-lines-are-read
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           seen (atom [])
           r (process/run ["sh" "-c" (str "sleep 30 & echo $! > " pid-file "; echo running; wait")]
                          {:on-out-line #(swap! seen conj %) :timeout-ms 500})
           pid (read-pid pid-file)]
       (try
         (is (= 124 (:exit r)))
         (is (= ["running"] @seen))
         (is (ended-within? pid 2000) "the grandchild was killed")
         (finally (kill! pid)))))))

(deftest a-started-program-hands-over-its-lines
  (let [seen (promise)
        h (process/start ["sh" "-c" "echo ready; sleep 30"] {:on-out-line #(deliver seen %)})]
    (try
      (is (= "ready" (deref seen 5000 nil)))
      (is (= "ready\n" (:out (process/output h))))
      (finally (process/close h)))))

(deftest a-started-program-whose-callback-throws-is-stopped
  (let [h (process/start ["sh" "-c" "echo boom; sleep 30"] {:on-out-line (fn [_] (throw (ex-info "broke" {})))})]
    (try
      (is (ended-within? (:pid h) 5000))
      (is (true? (:on-line-failed? (process/output h))))
      (finally (process/close h)))))

;; The environment

(deftest env-is-the-whole-environment
  (let [r (process/run ["/usr/bin/env"] {:env {"ONLY" "this"}})]
    (is (zero? (:exit r)) (:err r))
    (is (= "ONLY=this\n" (:out r))))
  (testing "an empty map leaves nothing"
    (is (= "" (:out (process/run ["/usr/bin/env"] {:env {}}))))))

;; Refusals

(deftest contradicting-stream-options-are-refused
  (doseq [opts [{:env {"A" "1"} :extra-env {"B" "2"}}
                {:env {"A" "1"} :unset-env ["HOME"]}
                {:out :inherit :on-out-line identity}
                {:out :discard :on-out-line identity}
                {:out :inherit :max-out-bytes 10}
                {:err :discard :max-err-bytes 10}
                {:err :inherit :on-err-line identity}
                {:err :inherit :inherit-err? true}
                {:inherit-err? true :on-err-line identity}
                {:max-line-bytes 100}
                {:out :tty}
                {:in :discard}
                {:err {:file "x"}}
                {:env {"A=B" "1"}}
                {:env {"A" 1}}
                {:on-out-line "x"}
                {:max-line-bytes 0}
                {:max-line-bytes (inc 67108864)}]]
    (is (= ::process/invalid-options (refusal #(process/run ["true"] opts))) (pr-str opts))
    (when-not (some #{:max-out-bytes} (keys opts))
      (is (= ::process/invalid-options (refusal #(process/start ["true"] opts))) (pr-str opts)))))

(deftest watching-a-stream-that-is-not-read-is-refused
  (let [h (process/start ["sleep" "30"] {:out :discard :err :discard})]
    (try
      (is (= ::process/invalid-options (refusal #(process/wait-ready h {:pattern #"x"}))))
      (is (= ::process/invalid-options (refusal #(process/wait-ready h {:pattern #"x" :stream :err}))))
      (finally (process/close h)))))
