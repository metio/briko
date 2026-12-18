;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.backoff-test
  (:require [briko.backoff :as backoff]
            [briko.clock :as clock]
            [briko.clock.fake :as fake]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- holds?
  "Runs property through quick-check num-tests times and asserts it held."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

;; The policy

(deftest the-default-waits-double-from-one-second-to-a-minute
  (is (= [1000 2000 4000 8000 16000 32000 60000 60000 60000]
         (take 9 (backoff/delays nil)))))

(deftest a-factor-of-one-keeps-the-wait
  (is (= [250 250 250] (take 3 (backoff/delays {:first-ms 250 :factor 1})))))

(deftest a-stable-run-starts-the-waits-over
  (let [p (backoff/policy {:stable-ms 30000})
        step (fn [[state waits] ran-ms]
               (let [{:keys [wait-ms state]} (backoff/next-delay p state ran-ms)]
                 [state (conj waits wait-ms)]))
        [_ waits] (reduce step [nil []] [0 0 0 0 30000 0 29999 0])]
    (is (= [1000 2000 4000 8000 1000 2000 4000 8000] waits))))

(deftest without-stable-ms-a-long-run-changes-nothing
  (let [p (backoff/policy nil)
        a (backoff/next-delay p nil 0)
        b (backoff/next-delay p (:state a) 86400000)]
    (is (= 2000 (:wait-ms b)))))

(deftest waits-stay-within-the-bounds
  (holds? 300
          (prop/for-all [first-ms (gen/large-integer* {:min 0 :max 100000})
                         extra (gen/large-integer* {:min 0 :max 1000000})
                         factor (gen/large-integer* {:min 1 :max 1000})
                         runs (gen/vector (gen/large-integer* {:min 0 :max 100000}) 1 40)]
            (let [p (backoff/policy {:first-ms first-ms :max-ms (+ first-ms extra) :factor factor :stable-ms 50000})
                  waits (map :wait-ms (rest (reductions (fn [{:keys [state]} ran] (backoff/next-delay p state ran))
                                                        {:state nil}
                                                        runs)))]
              (and (every? #(<= first-ms % (+ first-ms extra)) waits)
                   (= first-ms (first waits))
                   ;; never shorter than the one before unless a stable run reset it
                   (every? true? (map (fn [[a b] ran] (or (<= a b) (<= 50000 ran) (= b first-ms)))
                                      (partition 2 1 waits)
                                      (rest runs))))))))

(deftest a-state-above-the-longest-wait-is-refused
  (let [p (backoff/policy {:first-ms 10 :max-ms 100})]
    (is (= ::backoff/invalid-options (refusal #(backoff/next-delay p 5000 0))))
    (is (= ::backoff/invalid-options (refusal #(backoff/next-delay p 101 0))))
    (is (= {:wait-ms 100 :state 100} (backoff/next-delay p 100 0)) "control: the longest wait itself")))

(deftest any-state-gives-a-wait-within-max-ms-or-is-refused
  (holds? 300
          (prop/for-all [first-ms (gen/large-integer* {:min 0 :max 1000})
                         extra (gen/large-integer* {:min 0 :max 100000})
                         factor (gen/large-integer* {:min 1 :max 1000})
                         state (gen/large-integer* {:min -10 :max Integer/MAX_VALUE})
                         ran (gen/large-integer* {:min 0 :max 100000})]
            (let [max-ms (+ first-ms extra)
                  p (backoff/policy {:first-ms first-ms :max-ms max-ms :factor factor})
                  result (try (backoff/next-delay p state ran) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
              (if (<= 0 state max-ms)
                (and (<= (:wait-ms result) max-ms) (<= (:state result) max-ms))
                (= ::backoff/invalid-options result))))))

(deftest the-policy-refuses-what-it-cannot-use
  (doseq [opts [[:a] {:other 1} {:first-ms -1} {:first-ms 1.5} {:first-ms 10 :max-ms 9}
                {:max-ms (inc Integer/MAX_VALUE)} {:factor 0} {:factor 1001} {:factor 1.5}
                {:stable-ms 0} {:stable-ms "1"}]]
    (is (= ::backoff/invalid-options (refusal #(backoff/policy opts))) (pr-str opts)))
  (is (= ::backoff/invalid-options (refusal #(backoff/next-delay nil -1 0))))
  (is (= ::backoff/invalid-options (refusal #(backoff/next-delay nil nil -1))))
  (is (= ::backoff/invalid-options (refusal #(backoff/next-delay {:factor 0} nil 0))))
  (is (backoff/refusal? (ex-info "x" {:type ::backoff/invalid-options}))))

(deftest a-checked-policy-changed-afterwards-is-checked-again
  (let [p (backoff/policy nil)]
    (doseq [bad [{:max-ms 5} {:factor 0} {:first-ms -1} {:jitter 300} {:stable-ms 0}]]
      (let [changed (merge p bad)]
        (is (= ::backoff/invalid-options (refusal #(backoff/next-delay changed nil 0))) (pr-str bad))
        (is (= ::backoff/invalid-options (refusal #(doall (take 3 (backoff/delays changed))))) (pr-str bad))
        (is (= ::backoff/invalid-options (refusal #(backoff/jittered changed 1000))) (pr-str bad))))
    (is (= {:wait-ms 1000 :state 2000} (backoff/next-delay p nil 0)))))

;; Supervising

(deftest supervise-restarts-with-the-waits-and-records-each-run
  (let [c (fake/clock)
        exits (atom [])
        runs (atom 0)
        last-exit (backoff/supervise! (fn []
                                        (let [n (swap! runs inc)]
                                          (when (= 2 n) (throw (ex-info "boom" {})))
                                          (fake/advance! c (* 10 n))
                                          n))
                                      {:clock c
                                       :on-exit #(swap! exits conj (dissoc % :error))
                                       :stop? #(= 4 (:runs %))})]
    (is (= [1000 2000 4000] (fake/sleeps c)) "no wait after the run :stop? accepted")
    (is (= [{:runs 1 :ran-ms 10 :wait-ms 1000 :value 1}
            {:runs 2 :ran-ms 0 :wait-ms 2000 :value nil}
            {:runs 3 :ran-ms 30 :wait-ms 4000 :value 3}
            {:runs 4 :ran-ms 40 :wait-ms 8000 :value 4}]
           @exits))
    (is (= 4 (:value last-exit)))
    (is (nil? (:error last-exit)))))

(deftest supervise-reports-the-exception-a-run-threw
  (let [c (fake/clock)
        e (ex-info "boom" {::here true})
        exit (backoff/supervise! (fn [] (throw e)) {:clock c :stop? :error})]
    (is (identical? e (:error exit)))
    (is (= [] (fake/sleeps c)))))

(deftest supervise-resets-after-a-stable-run
  (let [c (fake/clock)
        durations [0 0 120000 0]
        runs (atom -1)]
    (backoff/supervise! (fn [] (fake/advance! c (nth durations (swap! runs inc))))
                        {:clock c :stable-ms 60000 :stop? #(= 4 (:runs %))})
    (is (= [1000 2000 1000] (fake/sleeps c)))))

(deftest an-interrupted-wait-ends-supervise
  (let [c (fake/clock {:on-sleep (fn [_] (.interrupt (Thread/currentThread)))})
        calls (atom 0)
        [thrown? flag] (try (backoff/supervise! #(swap! calls inc) {:clock c})
                            [false false]
                            (catch InterruptedException _ [true (Thread/interrupted)]))]
    (is thrown?)
    (is flag "the flag is set for the thread's owner")
    (is (= 2 @calls) "the second sleep saw the interrupt")))

(deftest an-interrupted-run-ends-supervise
  (let [c (fake/clock)]
    (is (thrown? InterruptedException
                 (backoff/supervise! #(throw (InterruptedException.)) {:clock c})))
    (is (= [] (fake/sleeps c)))))

(deftest an-error-is-not-caught
  (let [c (fake/clock)]
    (is (thrown? AssertionError (backoff/supervise! #(throw (AssertionError. "bug")) {:clock c})))))

(deftest supervise-waits-in-real-time-on-the-system-clock
  (let [start (clock/mono-ns clock/system)
        exit (backoff/supervise! (constantly :ok) {:first-ms 30 :stop? #(= 2 (:runs %))})]
    (is (<= 30 (clock/elapsed-ms clock/system start)))
    (is (= :ok (:value exit)))))

(deftest supervise-refuses-what-it-cannot-use
  (testing "before running anything"
    (let [ran (atom false)
          f #(reset! ran true)]
      (doseq [opts [[:a] {:clock :system} {:on-exit 5} {:stop? "x"} {:factor 0} {:unknown 1}]]
        (is (contains? #{::backoff/invalid-options ::clock/invalid-arguments}
                       (refusal #(backoff/supervise! f opts)))
            (pr-str opts)))
      (is (= ::backoff/invalid-options (refusal #(backoff/supervise! nil nil))))
      (is (= ::backoff/invalid-options (refusal #(backoff/supervise! 5 nil))))
      (is (false? @ran)))))
