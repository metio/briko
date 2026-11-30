;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-clock-test
  "briko.http measures its deadline and idle timeout on the :clock it is
   given, and refuses a request only once no time is left."
  (:require [briko.clock :as clock]
            [briko.clock.fake :as cfake]
            [briko.http :as http]
            [briko.http.fake :as fake]
            [clojure.test :refer [deftest is]]))

(def ^:private url "https://api.example.org/v1/items")

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- opening-late
  "A transport that moves clock c forward by ns nanoseconds when a
   request opens it, then hands the request on to inner."
  [inner c ns]
  (reify http/Transport
    (-open [_ opts]
      (cfake/advance-ns! c ns)
      (http/-open inner opts))))

(deftest a-hop-with-half-a-millisecond-left-is-still-sent
  (let [c (cfake/clock)
        inner (fake/transport [[[:get url] (fake/connect-failed)]])]
    (is (= ::http/connect-failed
           (refusal #(http/request :get url {:transport (opening-late inner c 999500000) :clock c :timeout-ms 1000})))
        "the hop reached the transport, which refused it")
    (is (= 1 (count (fake/calls inner))))))

(deftest a-hop-with-no-time-left-is-refused-before-sending
  (let [c (cfake/clock)
        inner (fake/transport [[[:get url] {:status 200}]])]
    (is (= ::http/timeout
           (refusal #(http/request :get url {:transport (opening-late inner c 1000000000) :clock c :timeout-ms 1000}))))
    (is (empty? (fake/calls inner)) "nothing was sent")))

(deftest the-body-deadline-is-measured-on-the-clock
  (let [c (cfake/clock)
        t (fake/transport [[[:get url] (fn [_]
                                         (cfake/advance! c 60000)
                                         {:status 200 :body (fake/stalled-body "partial")})]])
        start (clock/mono-ns clock/system)]
    (is (= ::http/timeout (refusal #(http/request :get url {:transport t :clock c}))))
    (is (< (clock/elapsed-ms clock/system start) 5000) "no real minute was waited")))

(deftest the-idle-timeout-is-measured-on-the-clock
  ;; Every reading of the clock moves it a second, so the second's
  ;; silence after the last read that delivered bytes has passed by the
  ;; time the request looks.
  (let [c (cfake/clock {:tick-ns 1000000000})
        t (fake/transport [[[:get url] {:status 200 :body (fake/stalled-body "partial")}]])]
    (is (= ::http/idle-timeout
           (refusal #(http/request :get url {:transport t :clock c :idle-timeout-ms 1000}))))))

(deftest a-stalled-lines-body-answers-at-the-deadline-of-the-clock
  (let [c (cfake/clock)
        t (fake/transport [[[:get url] (fn [_]
                                         (cfake/advance! c 60000)
                                         {:status 200 :body (fake/stalled-body "a\nb\npart")})]])
        answer (http/request :get url {:transport t :clock c :as :lines})]
    (is (= :deadline (:truncated answer)))))

(deftest the-clock-option-must-be-a-clock
  (doseq [x [:system (fn [] 0) 5]]
    (is (= ::http/invalid-options (refusal #(http/request :get url {:transport (fake/transport []) :clock x})))
        (pr-str x))))
