;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-cancel-test
  (:require [briko.clock.fake :as cfake]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.session :as session]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- refusal
  "The :type of the refusal `f` throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(deftest a-token-keeps-the-first-reason
  (let [t (cancel/token)]
    (is (not (cancel/cancelled? t)))
    (is (nil? (cancel/reason t)))
    (is (true? (cancel/cancel! t "user")))
    (is (false? (cancel/cancel! t "again")) "a second cancel changes nothing")
    (is (= "user" (cancel/reason t)))
    (is (nil? (cancel/remaining-ms t)) "no deadline")))

(deftest a-token-shares-its-parents-cancellation
  (let [parent (cancel/token)
        child (cancel/token {:parent parent})]
    (cancel/cancel! parent :closed)
    (is (= :closed (cancel/reason child)))
    (is (false? (cancel/cancel! child :late)) "the parent's reason stands")))

(deftest a-token-reads-as-cancelled-once-its-deadline-passes
  (let [c (cfake/clock)
        t (cancel/token {:deadline-ms 10 :clock c})]
    (is (= 10 (cancel/remaining-ms t)))
    (cfake/advance-ns! c 9999999)
    (is (not (cancel/cancelled? t)) "negative control: just before the deadline")
    (is (= 1 (cancel/remaining-ms t)) "a partial millisecond counts as time left")
    (cfake/advance-ns! c 1)
    (is (= :deadline (cancel/reason t)))
    (is (zero? (cancel/remaining-ms t)))))

(deftest a-deadline-reason-stays-when-the-parent-is-cancelled-later
  (let [c (cfake/clock)
        parent (cancel/token {:clock c})
        child (cancel/token {:parent parent :deadline-ms 10 :clock c})]
    (cfake/advance! c 11)
    (is (= :deadline (cancel/reason child)))
    (is (false? (cancel/cancel! child :late)))
    (is (true? (cancel/cancel! parent :closed)))
    (is (= :closed (cancel/reason parent)))
    (is (= :deadline (cancel/reason child)) "the first reason stays")
    (is (cancel/cancelled? child))))

(deftest the-first-cause-wins-even-when-nobody-asked-in-between
  (testing "the deadline passed first"
    (let [c (cfake/clock)
          parent (cancel/token {:clock c})
          child (cancel/token {:parent parent :deadline-ms 10 :clock c})]
      (cfake/advance! c 12)
      (cancel/cancel! parent :closed)
      (cfake/advance! c 1)
      (is (= :deadline (cancel/reason child)))))
  (testing "the parent was cancelled first"
    (let [c (cfake/clock)
          parent (cancel/token {:clock c})
          child (cancel/token {:parent parent :deadline-ms 10 :clock c})]
      (cfake/advance! c 5)
      (cancel/cancel! parent :closed)
      (cfake/advance! c 6)
      (is (= :closed (cancel/reason child)))))
  (testing "the parent was cancelled at the very moment of the deadline"
    (let [c (cfake/clock)
          parent (cancel/token {:clock c})
          child (cancel/token {:parent parent :deadline-ms 10 :clock c})]
      (cfake/advance! c 10)
      (cancel/cancel! parent :closed)
      (is (= :deadline (cancel/reason child)) "the deadline had passed by then")))
  (testing "on different clocks the order cannot be told and the parent's reason wins, for good"
    (let [parent (cancel/token {:clock (cfake/clock)})
          c (cfake/clock)
          child (cancel/token {:parent parent :deadline-ms 10 :clock c})]
      (cfake/advance! c 11)
      (cancel/cancel! parent :closed)
      (is (= :closed (cancel/reason child)))
      (is (= :closed (cancel/reason child))))))

(defn- first-reasons
  "The reasons a child token with a 10 ms deadline reads after each of
   `events`, run against tokens on a fake clock and against a model
   that keeps the reason of the first event in force. Returns
   [actual expected]."
  [events]
  (let [c (cfake/clock)
        parent (cancel/token {:clock c})
        child (cancel/token {:parent parent :deadline-ms 10 :clock c})
        step (fn [[now first-reason] [kind x]]
               (let [first-reason (or first-reason (when (<= 10 (long now)) :deadline))]
                 (case kind
                   :advance [(+ (long now) (long x)) first-reason]
                   :cancel-parent [now (or first-reason x)]
                   :cancel-child [now (or first-reason x)]
                   :read [now first-reason])))
        expected (mapv (fn [[now first-reason]] (or first-reason (when (<= 10 (long now)) :deadline)))
                       (rest (reductions step [0 nil] events)))
        actual (mapv (fn [[kind x]]
                       (case kind
                         :advance (cfake/advance! c x)
                         :cancel-parent (cancel/cancel! parent x)
                         :cancel-child (cancel/cancel! child x)
                         :read nil)
                       (cancel/reason child))
                     events)]
    [actual expected]))

(deftest a-child-keeps-the-reason-of-whatever-came-first
  (let [event (gen/one-of [(gen/tuple (gen/return :advance) (gen/choose 0 6))
                           (gen/tuple (gen/return :cancel-parent) (gen/elements [:closed :shutdown]))
                           (gen/tuple (gen/return :cancel-child) (gen/elements [:user :other]))
                           (gen/tuple (gen/return :read) (gen/return nil))])
        result (tc/quick-check 300
                               (prop/for-all [events (gen/vector event 1 12)]
                                 (let [[actual expected] (first-reasons events)]
                                   (= expected actual))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

(deftest tokens-refuse-what-they-cannot-use
  (doseq [opts [{:deadline-ms 0} {:deadline-ms 1.5} {:parent :x} {:clock 1} {:clock (fn [] 0)} {:other 1} [:a]]]
    (is (= ::cancel/invalid-arguments (refusal #(cancel/token opts))) (pr-str opts)))
  (is (= ::cancel/invalid-arguments (refusal #(cancel/cancel! (cancel/token) nil)))))

(deftest any-sequence-of-cancels-keeps-the-first
  (let [result (tc/quick-check 200
                               (prop/for-all [reasons (gen/vector (gen/one-of [gen/keyword gen/string-alphanumeric]) 1 10)]
                                 (let [t (cancel/token)
                                       won (mapv #(cancel/cancel! t %) reasons)]
                                   (and (= (first reasons) (cancel/reason t))
                                        (= [true] (filterv true? won))))))]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

(defn- release-on
  "A function of a token that waits until promise `p` is delivered or
   the token is cancelled, and returns p's value or ::stopped."
  [p]
  (fn [t]
    (loop []
      (cond
        (realized? p) @p
        (cancel/cancelled? t) ::stopped
        :else (do (Thread/sleep 2) (recur))))))

(deftest a-registry-bounds-and-tracks-its-requests
  (let [reg (inflight/registry {:max-requests 2})
        gate (promise)
        a (inflight/start! reg [nil 1] (release-on gate) nil)
        b (inflight/start! reg [nil 2] (release-on gate) nil)]
    (is (= #{[nil 1] [nil 2]} (inflight/running reg)))
    (is (= :busy (inflight/start! reg [nil 3] (release-on gate) nil)))
    (is (= :duplicate (inflight/start! reg [nil 1] (release-on gate) nil)) "checked before the bound")
    (deliver gate :ok)
    (is (= {:outcome :done :value :ok} (deref a 2000 ::timeout)))
    (is (= {:outcome :done :value :ok} (deref b 2000 ::timeout)))
    (is (empty? (inflight/running reg)) "the keys are free once the outcomes are delivered")
    (is (= {:outcome :done :value 1} (deref (inflight/start! reg [nil 3] (constantly 1) nil) 2000 ::timeout)) "negative control: room again")))

(deftest a-cancelled-request-reports-why-and-hands-the-outcome-over
  (let [reg (inflight/registry)
        seen (promise)
        o (inflight/start! reg ["s" 7] (release-on (promise)) {:on-outcome #(deliver seen %)})]
    (is (false? (inflight/cancel! reg ["t" 7] "other session")) "the key includes the session")
    (is (true? (inflight/cancel! reg ["s" 7] "user")))
    (is (= {:outcome :cancelled :reason "user"} (deref o 2000 ::timeout)))
    (is (= {:outcome :cancelled :reason "user"} (deref seen 2000 ::timeout)))))

(deftest a-request-past-its-deadline-is-abandoned
  (let [c (cfake/clock)
        reg (inflight/registry {:deadline-ms 5 :clock c})
        stuck (promise)
        o (inflight/start! reg [nil 1] (fn [_] @stuck) nil)]
    (is (= ::timeout (deref o 100 ::timeout)) "negative control: the clock has not moved")
    (cfake/advance! c 5)
    (is (= {:outcome :deadline} (deref o 2000 ::timeout)))
    (is (empty? (inflight/running reg)))
    (deliver stuck :late)))

(deftest a-cancelled-request-is-still-abandoned-at-its-deadline
  ;; The token keeps its first reason, so a handler that ignores its
  ;; cancellation never sees :deadline; the registry abandons it all the
  ;; same and frees its slot.
  (doseq [[why cancel!] [["user" (fn [reg _] (inflight/cancel! reg [nil 1] "user"))]
                         [:closed (fn [_ parent] (cancel/cancel! parent :closed))]]]
    (testing (pr-str why)
      (let [c (cfake/clock)
            parent (cancel/token {:clock c})
            reg (inflight/registry {:deadline-ms 5 :clock c :max-requests 1})
            stuck (promise)
            o (inflight/start! reg [nil 1] (fn [_] @stuck) {:parent parent})]
        (is (true? (cancel! reg parent)))
        (is (= ::timeout (deref o 100 ::timeout)) "negative control: before the deadline it waits for the handler")
        (is (= #{[nil 1]} (inflight/running reg)))
        (cfake/advance! c 5)
        (is (= {:outcome :cancelled :reason why} (deref o 2000 ::timeout)))
        (is (empty? (inflight/running reg)))
        (let [next-start (inflight/start! reg [nil 2] (constantly 2) nil)]
          (is (not= :busy next-start) "the slot is free")
          (when-not (keyword? next-start)
            (is (= {:outcome :done :value 2} (deref next-start 2000 ::timeout)))))
        (deliver stuck :late)))))

(deftest a-value-returned-after-the-deadline-is-a-deadline-outcome
  ;; The handler sees its deadline pass and returns before the watcher
  ;; wakes; the value it returns is late all the same.
  (let [c (cfake/clock)
        reg (inflight/registry {:deadline-ms 50 :clock c})
        o (inflight/start! reg [nil 1] (fn [t] (cfake/advance! c 50) (if (cancel/cancelled? t) :noticed :early)) nil)]
    (is (= {:outcome :deadline} (deref o 2000 ::timeout))))
  (testing "control: a value returned in time is done"
    (let [c (cfake/clock)
          reg (inflight/registry {:deadline-ms 50 :clock c})
          o (inflight/start! reg [nil 1] (fn [_] (cfake/advance! c 49) :in-time) nil)]
      (is (= {:outcome :done :value :in-time} (deref o 2000 ::timeout))))))

(deftest a-deadline-the-handler-saw-stays-a-deadline-outcome-when-the-parent-is-cancelled-later
  ;; The handler sees its deadline pass, the connection the request came
  ;; on closes, and the handler returns, all before the watcher wakes.
  (let [c (cfake/clock)
        parent (cancel/token {:clock c})
        reg (inflight/registry {:deadline-ms 50 :clock c})
        seen (promise)
        o (inflight/start! reg [nil 1] (fn [t]
                                         (cfake/advance! c 50)
                                         (deliver seen (cancel/reason t))
                                         (cancel/cancel! parent :closed)
                                         :noticed)
                           {:parent parent})]
    (is (= {:outcome :deadline} (deref o 2000 ::timeout)))
    (is (= :deadline (deref seen 2000 ::timeout))))
  (testing "control: a parent cancelled before the deadline is a cancelled outcome"
    (let [c (cfake/clock)
          parent (cancel/token {:clock c})
          reg (inflight/registry {:deadline-ms 50 :clock c})
          o (inflight/start! reg [nil 1] (fn [t]
                                           (cancel/cancel! parent :closed)
                                           (cfake/advance! c 50)
                                           (cancel/reason t))
                             {:parent parent})]
      (is (= {:outcome :cancelled :reason :closed} (deref o 2000 ::timeout))))))

(deftest a-failing-request-reports-its-error
  (let [reg (inflight/registry)
        o (inflight/start! reg [nil 1] (fn [_] (throw (ex-info "boom" {}))) nil)
        {:keys [outcome error]} (deref o 2000 ::timeout)]
    (is (= :failed outcome))
    (is (= "boom" (ex-message error)))))

(deftest the-cancel-feature-cancels-the-request-it-names
  (let [reg (inflight/registry)
        server (mcp/server {:server-info {:name "s" :version "1"} :features [(inflight/feature reg)]})
        o (inflight/start! reg ["s1" 3] (release-on (promise)) nil)
        note (fn [params sid] (mcp/handle-message server {"jsonrpc" "2.0" "method" "notifications/cancelled" "params" params}
                                                  {:session sid}))]
    (is (= 202 (:status (note {"requestId" 3} "s2"))) "another session's request 3 does not exist")
    (is (= 202 (:status (note {"requestId" "nope"} "s1"))) "an unknown id is ignored")
    (is (= 202 (:status (note {"requestId" {"x" 1}} "s1"))) "a malformed id is ignored")
    (is (= #{["s1" 3]} (inflight/running reg)))
    (note {"requestId" 3 "reason" "changed my mind"} "s1")
    (is (= {:outcome :cancelled :reason "changed my mind"} (deref o 2000 ::timeout)))))

(deftest registries-refuse-what-they-cannot-use
  (doseq [opts [{:max-requests 0} {:deadline-ms -1} {:other 1} :x]]
    (is (= ::inflight/invalid-arguments (refusal #(inflight/registry opts))) (pr-str opts)))
  (is (= ::inflight/invalid-arguments (refusal #(inflight/start! (inflight/registry) [nil 1] :not-a-fn nil))))
  (is (= ::inflight/invalid-arguments (refusal #(inflight/start! (inflight/registry) [nil 1] identity {:x 1}))))
  (is (= ::inflight/invalid-arguments (refusal #(inflight/running {})))))

(deftest sessions-keep-data-and-end-the-least-recently-used
  (let [n (atom 0)
        reg (session/registry {:max-sessions 2 :new-id #(str "s" (swap! n inc))})
        a (session/open! reg)
        b (session/open! reg)]
    (is (= {} (session/state reg a)) "reading a counts as a use")
    (is (= {:level "info"} (session/update! reg b assoc :level "info")))
    (session/state reg a)
    (let [c (session/open! reg)]
      (is (= #{a c} (session/ids reg)) "b was used least recently")
      (is (nil? (session/state reg b)))
      (is (nil? (session/update! reg b assoc :x 1)))
      (is (true? (session/close! reg c)))
      (is (false? (session/close! reg c))))))

(deftest sessions-stay-bounded-when-opened-from-many-threads
  (let [reg (session/registry {:max-sessions 8})
        opened (doall (pmap (fn [_] (session/open! reg)) (range 200)))]
    (is (= 200 (count (set opened))) "every open got an id of its own")
    (is (= 8 (count (session/ids reg))))
    (is (every? #(= {} (session/state reg %)) (session/ids reg)))))

(deftest sessions-refuse-ids-they-cannot-carry
  (doseq [bad ["" "a b" "ä" 42 nil]]
    (is (= ::session/invalid-arguments (refusal #(session/open! (session/registry {:new-id (constantly bad)}))))
        (pr-str bad)))
  (let [reg (session/registry {:new-id (constantly "same")})]
    (session/open! reg)
    (is (= ::session/invalid-arguments (refusal #(session/open! reg))) "a taken id"))
  (is (re-matches #"[\x21-\x7E]+" (session/open! (session/registry))) "negative control: random ids")
  (doseq [opts [{:max-sessions 0} {:new-id "x"} {:other 1}]]
    (is (= ::session/invalid-arguments (refusal #(session/registry opts))) (pr-str opts))))
