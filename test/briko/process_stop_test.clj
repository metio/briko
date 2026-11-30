;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process-stop-test
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util Optional)))

;; Helpers

(defn- in-temp-dir
  "Calls (f dir) with a fresh temporary directory, removed afterwards."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "briko-stop-test-"})]
    (try (f dir) (finally (fs/delete-tree dir)))))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- elapsed-ms
  "[result ms] of calling f."
  [f]
  (let [start (System/nanoTime)
        result (f)]
    [result (quot (- (System/nanoTime) start) 1000000)]))

(defn- alive?
  "Whether a process with pid runs."
  [pid]
  (let [^Optional handle (java.lang.ProcessHandle/of (long pid))]
    (and (.isPresent handle) (.isAlive ^java.lang.ProcessHandle (.get handle)))))

(defn- gone-within?
  "Whether the process pid has gone within ms, polling."
  [pid ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond
        (not (alive? pid)) true
        (> (System/currentTimeMillis) deadline) false
        :else (do (Thread/sleep 20) (recur))))))

(defn- kill!
  "Kills the process pid with SIGKILL, when it runs."
  [pid]
  (let [^Optional handle (java.lang.ProcessHandle/of (long pid))]
    (when (.isPresent handle)
      (.destroyForcibly ^java.lang.ProcessHandle (.get handle)))))

(defn- read-pid
  "The pid written to file, waiting for it to appear."
  [file]
  (loop [n 0]
    (let [s (when (fs/exists? file) (str/trim (slurp (str file))))]
      (cond
        (not (str/blank? s)) (parse-long s)
        (< n 250) (do (Thread/sleep 20) (recur (inc n)))
        :else (throw (ex-info "no pid written" {:file (str file)}))))))

(defn- cleaner
  "A shell script that writes its pid to pid-file, says ready, and on
   SIGTERM writes \"cleaned\" to marker and exits with code."
  [pid-file marker code]
  (str "trap 'echo cleaned > " marker "; exit " code "' TERM; "
       "echo $$ > " pid-file "; echo ready; "
       "sleep 30 & wait"))

(defn- ignorer
  "A shell script that writes its pid to pid-file, says ready, and ignores
   SIGTERM, as does every child it starts."
  [pid-file]
  (str "trap '' TERM; echo $$ > " pid-file "; echo ready; "
       "while :; do sleep 0.05; done"))

(defn- stop-when-ready
  "Run options that stop the run from another thread once it said ready."
  []
  (let [handle (promise)]
    {:on-start (fn [h] (deliver handle h))
     :on-out-line (fn [line]
                    (when (= "ready" line)
                      (future ((:stop @handle)))))}))

;; Options

(deftest the-grace-must-be-a-bounded-int
  (doseq [bad [-1 1.5 "1000" :forever (inc process/max-stop-grace-ms)]]
    (is (= ::process/invalid-options (refusal #(process/run ["true"] {:stop-grace-ms bad}))) (pr-str bad))
    (is (= ::process/invalid-options (refusal #(process/start ["true"] {:stop-grace-ms bad}))) (pr-str bad)))
  (is (zero? (:exit (process/run ["true"] {:stop-grace-ms 0}))))
  (is (zero? (:exit (process/run ["true"] {:stop-grace-ms process/max-stop-grace-ms}))))
  (is (zero? (:stop-grace-ms process/defaults)) "SIGKILL at once unless the caller asks")
  (is (zero? (:stop-grace-ms process/start-defaults))))

;; Timeouts

(deftest a-timed-out-program-cleans-up-within-its-grace
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           marker (fs/path dir "marker")
           [r ms] (elapsed-ms #(process/run ["sh" "-c" (cleaner pid-file marker 0)]
                                            {:timeout-ms 500 :stop-grace-ms 10000}))
           pid (read-pid pid-file)]
       (try
         (is (= 124 (:exit r)))
         (is (true? (:timed-out? r)))
         (is (= "ready\n" (:out r)))
         (is (= "cleaned\n" (slurp (str marker))) "the trap ran")
         (is (< ms 5000) (str "the run waited for the cleanup, not the grace: " ms " ms"))
         (is (not (alive? pid)))
         (finally (kill! pid)))))))

(deftest a-timed-out-program-without-a-grace-gets-no-chance-to-clean-up
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           marker (fs/path dir "marker")
           r (process/run ["sh" "-c" (cleaner pid-file marker 0)] {:timeout-ms 500})
           pid (read-pid pid-file)]
       (try
         (is (= 124 (:exit r)))
         (is (not (fs/exists? marker)) "SIGKILL runs no trap")
         (finally (kill! pid)))))))

(deftest a-program-ignoring-sigterm-is-killed-after-the-grace
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           [r ms] (elapsed-ms #(process/run ["sh" "-c" (ignorer pid-file)]
                                            {:timeout-ms 300 :stop-grace-ms 700}))
           pid (read-pid pid-file)]
       (try
         (is (= 124 (:exit r)))
         (is (<= 1000 ms) (str "the grace was waited out: " ms " ms"))
         (is (< ms 6000) (str ms " ms"))
         (is (gone-within? pid 2000) "SIGKILL ended it")
         (finally (kill! pid)))))))

(deftest every-process-of-the-tree-is-asked-to-exit
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           marker (fs/path dir "marker")
           ;; The child cleans up; its parent shell has no trap and dies
           ;; of SIGTERM at once, so only the tree-wide signal reaches the
           ;; child before the SIGKILL that would skip its trap.
           child (fs/path dir "child.sh")
           _ (spit (str child) (cleaner pid-file marker 0))
           r (process/run ["sh" "-c" (str "sh " child " & wait")] {:timeout-ms 600 :stop-grace-ms 10000})
           pid (read-pid pid-file)]
       (try
         (is (= 124 (:exit r)))
         (is (= "cleaned\n" (slurp (str marker))) "the grandchild's trap ran")
         (is (gone-within? pid 2000))
         (finally (kill! pid)))))))

;; Stops

(deftest a-stopped-program-answers-the-exit-its-handler-chose
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           marker (fs/path dir "marker")
           r (process/run ["sh" "-c" (cleaner pid-file marker 7)]
                          (assoc (stop-when-ready) :stop-grace-ms 10000 :timeout-ms 20000))
           pid (read-pid pid-file)]
       (try
         (is (= {:exit 7 :stopped? true :timed-out? false} (select-keys r [:exit :stopped? :timed-out?])))
         (is (= "cleaned\n" (slurp (str marker))))
         (finally (kill! pid)))))))

(deftest a-stopped-program-without-a-handler-answers-143
  (let [r (process/run ["sh" "-c" "echo ready; exec sleep 30"]
                       (assoc (stop-when-ready) :stop-grace-ms 10000 :timeout-ms 20000))]
    (is (= {:exit 143 :stopped? true} (select-keys r [:exit :stopped?])))))

(deftest a-stopped-program-ignoring-sigterm-answers-137
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           r (process/run ["sh" "-c" (ignorer pid-file)]
                          (assoc (stop-when-ready) :stop-grace-ms 300 :timeout-ms 20000))
           pid (read-pid pid-file)]
       (try
         (is (= {:exit 137 :stopped? true} (select-keys r [:exit :stopped?])))
         (finally (kill! pid)))))))

(deftest a-throwing-line-callback-stops-the-program-gracefully
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           marker (fs/path dir "marker")
           e (try (process/run ["sh" "-c" (cleaner pid-file marker 3)]
                               {:on-out-line (fn [_] (throw (ex-info "the callback broke" {})))
                                :stop-grace-ms 10000 :timeout-ms 20000})
                  nil
                  (catch clojure.lang.ExceptionInfo e e))
           pid (read-pid pid-file)]
       (try
         (is (= ::process/on-line-failed (:type (ex-data e))))
         (is (= 3 (:exit (ex-data e))))
         (is (= "cleaned\n" (slurp (str marker))))
         (finally (kill! pid)))))))

;; Started programs

(deftest closing-a-started-program-lets-it-clean-up
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           marker (fs/path dir "marker")
           h (process/start ["sh" "-c" (cleaner pid-file marker 5)] {:stop-grace-ms 10000})]
       (try
         (process/wait-ready h {:pattern #"ready" :timeout-ms 10000})
         (is (= 5 (process/close h)))
         (is (= 5 (process/close h)) "close is idempotent")
         (is (= "cleaned\n" (slurp (str marker))))
         (finally (kill! (read-pid pid-file))))))))

(deftest closing-a-started-program-that-ignores-sigterm-kills-it-after-the-grace
  (in-temp-dir
   (fn [dir]
     (let [pid-file (str (fs/path dir "pid"))
           h (process/start ["sh" "-c" (ignorer pid-file)] {:stop-grace-ms 400})]
       (try
         (process/wait-ready h {:pattern #"ready" :timeout-ms 10000})
         (let [[exit ms] (elapsed-ms #(process/close h))]
           (is (= 137 exit))
           (is (<= 400 ms) (str ms " ms")))
         (is (gone-within? (read-pid pid-file) 2000))
         (finally (kill! (read-pid pid-file))))))))

;; The JVM's exit

(deftest the-shutdown-hook-sends-sigterm-to-every-program-before-it-waits
  (in-temp-dir
   (fn [dir]
     (let [pids [(fs/path dir "a.pid") (fs/path dir "b.pid")]
           markers [(fs/path dir "a") (fs/path dir "b")]
           hs (mapv (fn [p m] (process/start ["sh" "-c" (cleaner (str p) m 0)] {:stop-grace-ms 10000}))
                    pids markers)]
       (try
         (doseq [h hs] (process/wait-ready h {:pattern #"ready" :timeout-ms 10000}))
         ;; The JVM starts the hook thread on exit; this runs the same
         ;; function by hand.
         (let [[_ ms] (elapsed-ms #(#'briko.process/stop-all!))]
           (is (< ms 5000) (str "the hook waited for the cleanups, not the graces: " ms " ms")))
         (doseq [m markers]
           (is (= "cleaned\n" (slurp (str m)))))
         (doseq [p pids]
           (is (gone-within? (read-pid p) 2000)))
         (finally
           (run! process/close hs)
           (run! (comp kill! read-pid) pids)))))))

(deftest a-process-ending-on-sigterm-stops-its-run-gracefully
  ;; A real exit: a babashka process runs a child with a grace and is sent
  ;; SIGTERM, so its shutdown hook stops the child.
  (if-let [bb (fs/which "bb")]
    (in-temp-dir
     (fn [dir]
       (let [pid-file (str (fs/path dir "pid"))
             marker (fs/path dir "marker")
             code (pr-str
                   (list 'do
                         (list 'require ''[briko.process :as process])
                         (list 'process/run ["sh" "-c" (cleaner pid-file marker 0)]
                               {:timeout-ms :none :stop-grace-ms 10000})))
             outer (process/start [(str bb) "-cp" (str (fs/absolutize "src")) "-e" code])]
         (try
           (let [child (read-pid pid-file)]
             (Thread/sleep 200)
             (.destroy ^java.lang.ProcessHandle (.get ^Optional (java.lang.ProcessHandle/of (long (:pid outer)))))
             (is (gone-within? (:pid outer) 10000))
             (is (= "cleaned\n" (slurp (str marker))) "the child's trap ran before the exit")
             (is (gone-within? child 2000))
             (kill! child))
           (finally (process/close outer))))))
    (do (println "SKIPPED a-process-ending-on-sigterm-stops-its-run-gracefully: no bb on the PATH")
        (is (nil? (fs/which "bb"))))))

;; The fake

(deftest the-fake-answers-a-stop-as-the-script-says
  (let [stop-at-start {:on-start (fn [{:keys [stop]}] (stop))}
        run (fn [response opts]
              (process/run ["prog"] (merge stop-at-start opts {:runner (fake/runner [[["prog"] response]])})))]
    (testing "without a grace every stop is a SIGKILL"
      (is (= 137 (:exit (run {:on-term 7} {})))))
    (testing "with a grace the program ends as its handler says"
      (is (= 143 (:exit (run {} {:stop-grace-ms 1000}))))
      (is (= 143 (:exit (run {:on-term :exit} {:stop-grace-ms 1000}))))
      (is (= 7 (:exit (run {:on-term 7} {:stop-grace-ms 1000}))))
      (is (= 137 (:exit (run {:on-term :ignore} {:stop-grace-ms 1000})))))
    (testing "a deadline still answers 124"
      (is (= 124 (:exit (process/run ["prog"] {:stop-grace-ms 1000
                                               :runner (fake/runner [[["prog"] (fake/timed-out {:on-term 7})]])})))))
    (testing "the runner receives the grace"
      (let [r (fake/runner [[["prog"] {}]])]
        (process/run ["prog"] {:stop-grace-ms 250 :runner r})
        (is (= 250 (get-in (fake/calls r) [0 :opts :stop-grace-ms])))))))

(deftest the-fake-answers-a-throwing-callback-as-the-script-says
  (let [e (try (process/run ["prog"] {:on-out-line (fn [_] (throw (ex-info "broke" {})))
                                      :stop-grace-ms 1000
                                      :runner (fake/runner [[["prog"] {:out "x\n" :on-term 4}]])})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= 4 (:exit (ex-data e))))))

(deftest the-fake-closes-a-started-program-as-the-script-says
  (doseq [[response opts exit] [[{:on-term 9} {:stop-grace-ms 1000} 9]
                                [{} {:stop-grace-ms 1000} 143]
                                [{:on-term :ignore} {:stop-grace-ms 1000} 137]
                                [{:on-term 9} {} 137]]]
    (let [h (process/start ["prog"] (assoc opts :runner (fake/runner [[["prog"] response]])))]
      (is (= exit (process/close h)) (pr-str response opts))
      (is (= exit (process/close h))))))

(deftest the-fake-refuses-a-malformed-on-term
  (doseq [bad [:sometimes -1 256 "7" 1.5]]
    (is (= ::fake/invalid-script (refusal #(fake/runner [[["prog"] {:on-term bad}]]))) (pr-str bad))
    (is (= ::fake/invalid-response
           (refusal #(process/run ["prog"] {:runner (fake/runner [[["prog"] (constantly {:on-term bad})]])})))
        (pr-str bad))))
