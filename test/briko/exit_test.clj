;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.exit-test
  (:require [babashka.fs :as fs]
            [briko.exit :as exit]
            [briko.exit.fake :as fake]
            [briko.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal-type
  "The :type of the ex-info f throws, or :none."
  [f]
  (try (f) :none
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- fresh
  "A registry over fake hooks, and the hooks."
  []
  (let [hooks (fake/hooks)]
    [(exit/registry {:hooks hooks}) hooks]))

(deftest the-hook-is-installed-on-the-first-registration-only
  (let [[r hooks] (fresh)]
    (is (zero? (fake/installed hooks)) "a registry alone installs nothing")
    (exit/register! (fn []) {:registry r})
    (exit/register! (fn []) {:registry r})
    (is (= 1 (fake/installed hooks)))))

(deftest cleanups-run-latest-first-each-once
  (let [[r hooks] (fresh)
        ran (atom [])]
    (doseq [n [1 2 3]]
      (exit/register! #(swap! ran conj n) {:registry r :name (str "c" n)}))
    (is (= ["c1" "c2" "c3"] (exit/registered r)))
    (is (= 1 (fake/exit! hooks)))
    (is (= [3 2 1] @ran))
    (is (empty? (exit/registered r)))
    (fake/exit! hooks)
    (is (= [3 2 1] @ran) "a second run finds nothing left")))

(deftest a-failing-cleanup-keeps-the-others
  (let [[r _] (fresh)
        ran (atom [])]
    (exit/register! #(swap! ran conj :a) {:registry r})
    (exit/register! #(throw (ex-info "boom" {})) {:registry r})
    (exit/register! #(throw (Error. "worse")) {:registry r})
    (exit/register! #(swap! ran conj :d) {:registry r})
    (is (= 2 (exit/run! r)))
    (is (= [:d :a] @ran))))

(deftest unregistered-cleanups-do-not-run
  (let [[r hooks] (fresh)
        ran (atom [])
        a (exit/register! #(swap! ran conj :a) {:registry r})
        _ (exit/register! #(swap! ran conj :b) {:registry r})]
    (is (true? (exit/unregister! a)))
    (is (false? (exit/unregister! a)) "a second time finds nothing")
    (fake/exit! hooks)
    (is (= [:b] @ran))))

(deftest call-with-cleanup-cleans-up-once
  (let [[r hooks] (fresh)
        n (atom 0)]
    (testing "after f returns"
      (is (= :v (exit/call-with-cleanup #(swap! n inc) {:registry r} (constantly :v))))
      (is (= 1 @n))
      (is (empty? (exit/registered r))))
    (testing "after f throws, f's exception wins and the cleanup's is suppressed"
      (let [e (try (exit/call-with-cleanup #(do (swap! n inc) (throw (ex-info "cleanup" {})))
                                           {:registry r}
                                           #(throw (ex-info "body" {})))
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (= "body" (ex-message e)))
        (is (= ["cleanup"] (map ex-message (.getSuppressed ^Throwable e))))
        (is (= 2 @n))
        (is (empty? (exit/registered r)))))
    (testing "a failing cleanup after f returned is thrown"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"cleanup"
                            (exit/call-with-cleanup #(throw (ex-info "cleanup" {})) {:registry r} (constantly 1)))))
    (testing "an exit inside f runs it, and the end of f does not run it again"
      (reset! n 0)
      (is (= :v (exit/call-with-cleanup #(swap! n inc) {:registry r}
                                        (fn [] (fake/exit! hooks) :v))))
      (is (= 1 @n)))))

(deftest refusals
  (let [[r _] (fresh)]
    (is (= ::exit/invalid-input (refusal-type #(exit/register! :not-a-fn {:registry r}))))
    (is (= ::exit/invalid-options (refusal-type #(exit/register! (fn []) {:registry {}}))))
    (is (= ::exit/invalid-options (refusal-type #(exit/register! (fn []) {:registry r :name 1}))))
    (is (= ::exit/invalid-options (refusal-type #(exit/register! (fn []) {:registry r :when :now}))))
    (is (= ::exit/invalid-options (refusal-type #(exit/register! (fn []) [:registry r]))))
    (is (= ::exit/invalid-options (refusal-type #(exit/registry {:hooks {}}))))
    (is (= ::exit/invalid-options (refusal-type #(exit/registry {:other 1}))))
    (is (= ::exit/invalid-input (refusal-type #(exit/unregister! {:id 1}))))
    (is (= ::exit/invalid-input (refusal-type #(exit/call-with-cleanup nil {:registry r} (fn [])))))
    (is (= ::exit/invalid-input (refusal-type #(exit/call-with-cleanup (fn []) {:registry r} nil))))))

(deftest registrations-from-many-threads-each-run-once
  (let [[r hooks] (fresh)
        ran (atom [])
        threads 8
        per 200]
    (->> (range threads)
         (mapv (fn [t] (future (dotimes [i per]
                                 (let [h (exit/register! #(swap! ran conj [t i]) {:registry r})]
                                   (when (odd? i) (exit/unregister! h)))))))
         (run! deref))
    (fake/exit! hooks)
    (is (= (* threads (/ per 2)) (count @ran)))
    (is (= (count @ran) (count (set @ran))))))

(deftest run-order-is-the-reverse-of-registration
  (is (:pass?
       (tc/quick-check
        50
        (prop/for-all [ops (gen/vector (gen/one-of [(gen/return :add) (gen/fmap (fn [i] [:drop i]) gen/nat)]) 0 30)]
          (let [[r hooks] (fresh)
                ran (atom [])
                handles (atom [])
                live (atom [])]
            (doseq [op ops]
              (if (= :add op)
                (let [n (count @handles)]
                  (swap! handles conj (exit/register! #(swap! ran conj n) {:registry r}))
                  (swap! live conj n))
                (when (seq @handles)
                  (let [i (mod (second op) (count @handles))]
                    (exit/unregister! (nth @handles i))
                    (swap! live #(vec (remove #{i} %)))))))
            (fake/exit! hooks)
            (= (reverse @live) @ran)))))))

(deftest the-jvm-registry-has-one-real-hook
  (let [r (exit/default-registry)]
    (is (identical? r (exit/default-registry)))
    (exit/call-with-cleanup (fn []) (fn []))
    (let [^Thread hook @(:hook r)]
      (is (= "NEW" (str (.getState hook))))
      (is (false? (.removeShutdownHook (Runtime/getRuntime) (Thread. ^Runnable (fn []))))
          "negative control: a thread never added is not a hook")
      (is (true? (.removeShutdownHook (Runtime/getRuntime) hook)) "the hook is registered")
      (.addShutdownHook (Runtime/getRuntime) hook))))

(def ^:private this-runtime
  "The argv prefix that runs a Clojure expression on the runtime running
   these tests, with the same class path."
  (let [cp (System/getProperty "java.class.path")]
    (if (System/getProperty "babashka.version")
      [(.get (.command (.info (java.lang.ProcessHandle/current)))) "-cp" cp "-e"]
      [(str (fs/path (System/getProperty "java.home") "bin" "java")) "-cp" cp "clojure.main" "-e"])))

(deftest a-real-exit-runs-the-cleanups-latest-first
  (let [dir (str (fs/create-temp-dir {:prefix "briko-exit-"}))
        log (str dir "/log")]
    (try
      (let [expr (str "(require 'briko.exit)"
                      "(doseq [n [1 2]] (briko.exit/register! #(spit " (pr-str log) " (str n \"\\n\") :append true)))"
                      "(briko.exit/call-with-cleanup #(spit " (pr-str log) " \"body\\n\" :append true)"
                      "  (fn [] (System/exit 3)))")
            r (process/run (conj this-runtime expr) {:timeout-ms 180000})]
        (is (= 3 (:exit r)) (:err r))
        (is (= ["body" "2" "1"] (str/split-lines (slurp log)))))
      (finally (fs/delete-tree dir)))))
