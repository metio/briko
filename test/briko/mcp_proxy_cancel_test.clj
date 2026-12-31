;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-proxy-cancel-test
  (:require [briko.clock.fake :as fake-clock]
            [briko.http.fake-server :as fake-server]
            [briko.json :as json]
            [briko.mcp :as mcp]
            [briko.mcp.cancel :as cancel]
            [briko.mcp.proxy :as proxy]
            [briko.mcp.stdio.fake :as fake]
            [briko.mcp-upstream-fixture :as up :refer [await! message]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private eras
  {:legacy {}
   :modern {"_meta" {mcp/meta-protocol-version up/modern mcp/meta-client-capabilities {}}}})

(defn- request
  [id method params]
  (json/write-string {:jsonrpc "2.0" :id id :method method :params params}))

(defn- cancelled
  [id]
  (json/write-string {:jsonrpc "2.0" :method "notifications/cancelled" :params {:requestId id :reason "enough"}}))

(defn- with-pipe
  "Runs the proxy before `script` over a pipe and calls (f pipe server)."
  [script opts f]
  (fake-server/with-server script
    (fn [server]
      (let [pipe (fake/pipe)
            serving (future (proxy/serve (merge {:url (:url server) :port pipe} opts)))]
        (try (f pipe server)
             (finally (fake/end! pipe)
                      (is (nil? (deref serving 9000 ::hangs)))))))))

(defn- flushed
  "The lines written to `pipe` once a request sent now is answered, so an
   answer still to come for an earlier one would be among them."
  [pipe]
  (fake/feed! pipe (request "flush" "flush" {}))
  (mapv json/parse-string (fake/await-written pipe (fn [ls] (some #(= "flush" (get (json/parse-string %) "id")) ls)) 5000)))

(defn- held
  "A script that answers `flush` and notifications, and holds any other
   request at `stage` until `gone` is delivered. `reached` is delivered
   once the request is held."
  [stage reached gone]
  (fn [r]
    (let [{:strs [method id]} (message r)]
      (cond
        (= "flush" method) (up/result r {})
        (nil? id) {:status 202}
        (= :before-headers stage) (do (deliver reached true) (deref gone 6000 nil) (up/result r {:late true}))
        :else (up/stream (fn [out]
                           (up/write! out ": open\n\n")
                           (deliver reached true)
                           (deref gone 6000 nil)
                           (up/write! out (up/event {:jsonrpc "2.0" :method "notifications/late"}))
                           (up/write! out (up/event {:jsonrpc "2.0" :id id :result {:late true}}))))))))

(deftest a-cancelled-request-is-answered-nothing
  (doseq [[era params] eras
          stage [:before-headers :inside-the-stream]]
    (testing (str era " " stage)
      (let [reached (promise)
            gone (promise)
            token (promise)]
        (with-pipe (held stage reached gone)
          {:handler (fn [{:keys [signal]} m] (deliver token signal) {:forward m})}
          (fn [pipe server]
            (fake/feed! pipe (request 1 "slow" params))
            (is (deref reached 5000 false))
            (fake/feed! pipe (cancelled 1))
            ;; from here on nothing may be written for the request, so the
            ;; upstream answers only after it
            (is (await! #(cancel/cancelled? @token)))
            (when (= :legacy era)
              (is (await! #(some #{"notifications/cancelled"} (up/sent server))))
              (is (= [1] (keep #(get-in (message %) ["params" "requestId"]) (fake-server/requests server)))))
            (deliver gone true)
            (is (= ["flush"] (map #(get % "id") (flushed pipe))))
            (when (= :modern era)
              (is (= ["slow" "flush"] (up/sent server)) "a closed stream is the only signal"))))))))

(deftest a-handler-goes-on-after-its-call-was-cancelled
  (doseq [[era params] eras]
    (testing (str era)
      (let [reached (promise)
            gone (promise)
            after (promise)
            handler (fn [{:keys [call signal]} m]
                      (if (= "flush" (get m "method"))
                        {:forward m}
                        (let [first-call (call {"method" "submit"})
                              flag (.isInterrupted (Thread/currentThread))
                              ;; what a handler does to keep its own record
                              _ (Thread/sleep 1)
                              second-call (call {"method" "submit-again"})]
                          (deliver after [(:failed first-call) (:ran first-call) flag (some? signal)
                                          (:failed second-call) (:ran second-call)])
                          {:result {:late true}})))]
        (with-pipe (held :inside-the-stream reached gone) {:handler handler}
          (fn [pipe server]
            (fake/feed! pipe (request 1 "tools/call" params))
            (is (deref reached 5000 false))
            (fake/feed! pipe (cancelled 1))
            (is (= [:cancelled :unknown false true :cancelled :no] (deref after 5000 nil)))
            (when (= :legacy era)
              (is (await! #(some #{"notifications/cancelled"} (up/sent server))))
              (let [by-method (into {} (map (juxt #(get % "method") identity)) (map message (fake-server/requests server)))]
                (is (= (get-in by-method ["submit" "id"]) (get-in by-method ["notifications/cancelled" "params" "requestId"])))))
            (deliver gone true)
            (is (= ["flush"] (map #(get % "id") (flushed pipe))))
            (is (not-any? #{"submit-again"} (up/sent server)))))))))

(deftest a-cancel-that-names-nothing-is-ignored
  (let [reached (promise)
        gone (promise)]
    (with-pipe (held :before-headers reached gone) {}
      (fn [pipe _]
        (fake/feed! pipe (request 1 "slow" {}))
        (is (deref reached 5000 false))
        (doseq [line [(cancelled 2) (cancelled "1") (cancelled nil)
                      (json/write-string {:jsonrpc "2.0" :method "notifications/cancelled"})
                      (json/write-string {:jsonrpc "2.0" :method "notifications/cancelled" :params [1]})]]
          (fake/feed! pipe line))
        (is (= ["flush"] (map #(get % "id") (flushed pipe))))
        (deliver gone true)
        (is (= 1 (get (json/parse-string (peek (fake/await-written pipe #(= 2 (count %)) 5000))) "id")))))))

(deftest initialize-cannot-be-cancelled
  (let [reached (promise)
        gone (promise)]
    (with-pipe (fn [r] (when (= "initialize" (get (message r) "method")) (deliver reached true) (deref gone 5000 nil))
                 (or (up/handshake r "s1") (up/result r {})))
      {}
      (fn [pipe _]
        (fake/feed! pipe (request 1 "initialize" {:protocolVersion "2025-11-25"}))
        (is (deref reached 5000 false))
        (fake/feed! pipe (cancelled 1))
        (deliver gone true)
        (is (= [1 "flush"] (map #(get % "id") (flushed pipe))))))))

(deftest a-cancel-racing-the-answer-leaves-at-most-one-answer
  (with-pipe (fn [r] (if (get (message r) "id") (up/result r {}) {:status 202})) {}
    (fn [pipe _]
      (doseq [i (range 40)]
        (fake/feed! pipe (request i "x" {}))
        (when (odd? i) (Thread/sleep (long (rand-int 6))))
        (fake/feed! pipe (cancelled i)))
      (let [ids (map #(get % "id") (flushed pipe))]
        (is (apply distinct? ids))
        (is (every? (conj (set (range 40)) "flush") ids))))))

(deftest a-stalled-notification-does-not-hold-up-a-cancel
  (let [reached (promise)
        gone (promise)
        script (held :before-headers reached gone)]
    (with-pipe (fn [r] (when (= "notifications/slow" (get (message r) "method")) (deref gone 5000 nil)) (script r)) {}
      (fn [pipe server]
        (fake/feed! pipe (json/write-string {:jsonrpc "2.0" :method "notifications/slow"}))
        (fake/feed! pipe (request 1 "slow" {}))
        (is (deref reached 5000 false))
        (fake/feed! pipe (cancelled 1))
        (is (await! #(some #{"notifications/cancelled"} (up/sent server))) "the cancel overtakes the stalled notification")
        (is (not (realized? gone)))
        (deliver gone true)))))

(deftest a-deadline-passes-while-the-header-function-runs
  (let [go (promise)
        returned (promise)
        clock (fake-clock/clock)]
    (with-pipe {} {:deadline-ms 250
                   :clock clock
                   :headers (fn [_] (fake-clock/advance! clock 250) (deref go 5000 nil) (deliver returned true) {})}
      (fn [pipe server]
        (fake/feed! pipe (request 1 "x" {}))
        (let [a (json/parse-string (first (fake/await-written pipe seq 5000)))]
          (is (= [1 "timeout"] [(get a "id") (get-in a ["error" "data" "reason"])]))
          (is (not (realized? returned)) "the client is answered while the function still runs"))
        (deliver go true)
        (is (deref returned 5000 false))
        (fake/end! pipe)
        (Thread/sleep 100)
        (is (= [] (fake-server/requests server)) "nothing is sent once it returns")))))

(deftest a-deadline-tells-a-legacy-server
  (let [reached (promise)
        gone (promise)
        clock (fake-clock/clock)]
    (with-pipe (held :inside-the-stream reached gone) {:deadline-ms 300 :clock clock}
      (fn [pipe server]
        (fake/feed! pipe (request 1 "slow" {}))
        (is (deref reached 5000 false))
        (fake-clock/advance! clock 300)
        (is (= "timeout" (get-in (json/parse-string (first (fake/await-written pipe seq 5000))) ["error" "data" "reason"])))
        (is (await! #(some #{"notifications/cancelled"} (up/sent server))))
        (deliver gone true)))))

(deftest what-still-runs-at-the-end-of-the-input-is-cancelled
  (let [reached (promise)
        gone (promise)
        port (atom nil)]
    (with-pipe (held :inside-the-stream reached gone) {:shutdown-ms 100}
      (fn [pipe _]
        (reset! port pipe)
        (fake/feed! pipe (request 1 "slow" {}))
        (is (deref reached 5000 false))))
    (deliver gone true)
    (is (= [] (fake/written @port)))))

(deftest the-end-of-the-input-waits-for-the-cancellations-it-causes
  (let [reached (promise)
        gone (promise)
        script (held :inside-the-stream reached gone)]
    (fake-server/with-server (fn [r] (or (up/handshake r "s1") (script r)))
      (fn [server]
        (let [pipe (fake/pipe)
              deleting (promise)
              overtaken? (promise)
              ;; holds the cancellation back and sees whether the DELETE
              ;; is made in the meantime
              headers (fn [{:keys [method ^bytes body]}]
                        (cond
                          (= :delete method) (deliver deleting true)
                          (str/includes? (String. body "UTF-8") "notifications/cancelled")
                          (deliver overtaken? (deref deleting 200 false)))
                        nil)
              serving (future (proxy/serve {:url (:url server) :port pipe :shutdown-ms 50 :headers headers}))]
          (fake/feed! pipe (request 0 "initialize" {:protocolVersion "2025-11-25"}))
          (fake/feed! pipe (request 1 "slow" {}))
          (is (deref reached 5000 false))
          (fake/end! pipe)
          (is (nil? (deref serving 9000 ::hangs)))
          (is (false? (deref overtaken? 0 nil)))
          (is (= ["initialize" "slow" "notifications/cancelled" :delete] (up/sent server)))
          (deliver gone true))))))
