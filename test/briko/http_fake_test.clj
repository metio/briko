;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-fake-test
  (:require [babashka.fs :as fs]
            [briko.http :as http]
            [briko.http.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.io InputStream)))

;; A value that stands for a credential: it travels in a header and a
;; query string and must never reach a refusal.
(def ^:private marker "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08")

(def ^:private base "https://api.example.org")

(defmacro ^:private with-temp-dir
  "Runs body with sym bound to a new temporary directory, deleted afterwards."
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-http-fake-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- refusal
  "The :type of the exception (f) throws when it carries one, or
   :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (or (:type (ex-data e)) [:untyped (ex-message e)]))))

(defn- caught
  "The exception (f) throws, or nil."
  [f]
  (try (f) nil (catch Exception e e)))

(defn- answering
  "A fake answering every hop with response."
  [response]
  (fake/transport [] {:unmatched response}))

(defn- get-with
  "The answer of a GET of url through transport with opts."
  ([transport url] (get-with transport url nil))
  ([transport url opts] (http/request :get url (assoc opts :transport transport))))

(defn- watched-body
  "A :body function whose stream records in the atom read? whether it
   was read."
  [read? ^String s]
  (fn []
    (let [in (java.io.ByteArrayInputStream. (.getBytes s "UTF-8"))]
      (proxy [InputStream] []
        (read
          ([] (reset! read? true) (.read in))
          ([bs] (reset! read? true) (.read in ^bytes bs))
          ([bs off len] (reset! read? true) (.read in ^bytes bs (int off) (int len))))))))

;; Answers

(deftest a-scripted-response-answers-status-headers-and-body
  (let [t (fake/transport [[[:get (str base "/items")] {:status 201
                                                        :headers {"Content-Type" "application/json"
                                                                  "Link" ["<a>" "<b>"]}
                                                        :body "[1]"}]])
        r (get-with t (str base "/items") {:as :text})]
    (is (= 201 (:status r)))
    (is (= "[1]" (:body r)))
    (is (= {"content-type" ["application/json"] "link" ["<a>" "<b>"]} (:headers r)))
    (is (= "application/json" (http/header r "Content-Type")))
    (is (= (str base "/items") (:url r)))))

(deftest a-response-defaults-to-200-with-no-headers-and-an-empty-body
  (let [r (get-with (answering {}) (str base "/x"))]
    (is (= 200 (:status r)))
    (is (= {} (:headers r)))
    (is (zero? (alength ^bytes (:body r))))))

(deftest a-byte-body-arrives-as-given
  (let [r (get-with (answering {:body (byte-array [1 2 3])}) (str base "/x"))]
    (is (= [1 2 3] (vec (:body r))))))

(deftest a-body-function-is-called-once-per-answer
  (let [t (answering {:body (fn [] (java.io.ByteArrayInputStream. (.getBytes "fresh" "UTF-8")))})]
    (is (= "fresh" (:body (get-with t (str base "/x") {:as :text}))))
    (is (= "fresh" (:body (get-with t (str base "/x") {:as :text}))) "a second answer reads a fresh stream")))

(deftest lines-are-read-from-a-scripted-body
  (let [r (get-with (answering {:body "a\nb\r\nc"}) (str base "/x") {:as :lines})]
    (is (= ["a" "b" "c"] (:body r)))
    (is (= 3 (:lines-read r)))))

(deftest a-scripted-body-streams-to-a-file
  (with-temp-dir [dir]
    (let [target (str dir "/out")
          r (get-with (answering {:body "content"}) (str base "/x") {:as {:file target}})]
      (is (= target (str (:body r))))
      (is (= "content" (slurp target))))))

(deftest a-head-answer-has-no-body-whatever-the-script-says
  (let [r (http/request :head (str base "/x")
                        {:transport (answering {:headers {"content-length" "999999999"} :body "ignored"})
                         :max-bytes 10})]
    (is (= 200 (:status r)))
    (is (zero? (alength ^bytes (:body r))))
    (is (= ["999999999"] (get-in r [:headers "content-length"]))
        "a HEAD answer states the resource's length without being held to :max-bytes")))

;; Matching

(deftest the-first-matching-rule-answers
  (let [t (fake/transport [[[:get (str base "/a")] {:status 201}]
                           [[:get #(str/starts-with? % (str base "/a"))] {:status 202}]
                           [(fn [hop] (= :delete (:method hop))) {:status 204}]
                           [[:get (str base "/a")] {:status 500}]])]
    (is (= 201 (:status (get-with t (str base "/a")))))
    (is (= 202 (:status (get-with t (str base "/a/b")))) "a predicate of the URL")
    (is (= 204 (:status (http/request :delete (str base "/z") {:transport t}))) "a predicate of the hop")))

(deftest a-url-matches-with-its-query-and-the-method-must-agree
  (let [t (fake/transport [[[:get (str base "/s?q=a+b&n=1")] {:status 200}]] {:unmatched {:status 404}})]
    (is (= 200 (:status (get-with t (str base "/s") {:query (array-map "q" "a b" "n" 1)}))))
    (is (= 404 (:status (get-with t (str base "/s")))) "without the query the URL differs")
    (is (= 404 (:status (http/request :post (str base "/s?q=a+b&n=1") {:transport t}))) "another method")))

(deftest an-unscripted-hop-is-recorded-and-refused-loudly
  (let [t (fake/transport [[[:get (str base "/a")] {}]])
        e (caught #(get-with t (str base "/b")))]
    (is (= ::fake/unscripted (:type (ex-data e))))
    (is (fake/refusal? e))
    (is (not (http/refusal? e)) "a caller handling briko.http refusals still sees it")
    (is (str/includes? (ex-message e) (str base "/b")))
    (is (= [(str base "/b")] (mapv :url (fake/calls t))))))

(deftest an-unmatched-response-answers-what-no-rule-matches
  (let [t (fake/transport [] {:unmatched (fn [hop] {:status 404 :body (:url hop)})})]
    (is (= {:status 404 :body (str base "/b")}
           (select-keys (get-with t (str base "/b") {:as :text}) [:status :body])))))

(deftest in-turn-answers-each-response-and-then-the-last
  (let [t (fake/transport [[[:get (str base "/x")] (fake/in-turn {:status 503} (fake/timed-out) {:status 200})]])]
    (is (= 503 (:status (get-with t (str base "/x")))))
    (is (= ::http/timeout (refusal #(get-with t (str base "/x")))))
    (is (= 200 (:status (get-with t (str base "/x")))))
    (is (= 200 (:status (get-with t (str base "/x")))) "the last response repeats")))

;; The log

(deftest the-log-records-every-hop-as-sent
  (let [t (answering {})]
    (http/request :post (str base "/items")
                  {:transport t :headers {"Authorization" "Bearer x" :accept "application/json"}
                   :query {"page" 2} :body "payload"})
    (let [[c :as cs] (fake/calls t)]
      (is (= 1 (count cs)))
      (is (= :post (:method c)))
      (is (= (str base "/items?page=2") (:url c)))
      (is (= {"Authorization" "Bearer x" "accept" "application/json"} (:headers c)))
      (is (= "payload" (String. ^bytes (:body c) "UTF-8"))))))

(deftest the-log-records-connect-to
  (let [t (answering {})]
    (get-with t (str base "/x") {:connect-to {:host "127.0.0.1" :port 8443}})
    (is (= {:host "127.0.0.1" :port 8443} (:connect-to (first (fake/calls t)))))))

(deftest two-fakes-share-nothing
  (let [a (answering {})
        b (answering {})]
    (get-with a (str base "/x"))
    (is (= 1 (count (fake/calls a))))
    (is (empty? (fake/calls b)))))

(deftest calls-refuses-what-the-fake-did-not-build
  (is (= ::fake/invalid-script (refusal #(fake/calls http/jdk-transport)))))

;; Checks before the transport

(deftest requests-the-real-transport-refuses-never-reach-the-fake
  (doseq [[label url opts expected]
          [["plain http to a remote host" "http://api.example.org/x" {} ::http/insecure-url]
           ["user info" "https://user:pw@api.example.org/x" {} ::http/invalid-url]
           ["no host" "https:///x" {} ::http/invalid-url]
           ["a header with a line break" (str base "/x") {:headers {"X-A" "a\r\nX-B: b"}} ::http/invalid-header]
           ["a header the client manages" (str base "/x") {:headers {"Host" "evil.example"}} ::http/invalid-header]
           ["a header name that is no token" (str base "/x") {:headers {"X A" "v"}} ::http/invalid-header]
           ["a header given twice" (str base "/x") {:headers {"X-A" "1" "x-a" "2"}} ::http/invalid-header]
           ["an unknown option" (str base "/x") {:retries 5} ::http/invalid-options]
           ["an invalid limit" (str base "/x") {:max-bytes 0} ::http/invalid-options]
           ["a line option without :as :lines" (str base "/x") {:max-lines 3} ::http/invalid-options]
           ["connect-to over http" "http://127.0.0.1/x" {:connect-to {:host "127.0.0.1" :port 1}} ::http/invalid-options]]]
    (testing label
      (let [t (answering {})]
        (is (= expected (refusal #(get-with t url opts))))
        (is (empty? (fake/calls t)) "the transport saw nothing")))))

(deftest a-get-with-a-body-never-reaches-the-fake
  (let [t (answering {})]
    (is (= ::http/invalid-options (refusal #(get-with t (str base "/x") {:body "b"}))))
    (is (empty? (fake/calls t)))))

(deftest an-invalid-transport-is-refused
  (is (= ::http/invalid-options (refusal #(http/request :get (str base "/x") {:transport {}})))))

(defn- holds?
  "Runs property num-tests times and asserts it held."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(deftest a-header-value-reaches-the-transport-only-when-it-is-safe
  (holds? 300
          (prop/for-all [v (gen/one-of [gen/string gen/string-ascii
                                        (gen/fmap #(str "a" % "b") (gen/elements ["\r\n" "\n" "\u0000" "\u007f" "\t"]))])]
            (let [t (answering {})
                  result (refusal #(get-with t (str base "/x") {:headers {"X-Value" v}}))
                  safe? (every? (fn [c] (let [c (int c)] (or (= 9 c) (and (<= 32 c) (not= 127 c))))) v)]
              (if safe?
                (and (= :no-refusal result) (= v (get-in (first (fake/calls t)) [:headers "X-Value"])))
                (and (= ::http/invalid-header result) (empty? (fake/calls t))))))))

;; Limits on scripted bodies

(deftest a-scripted-body-over-the-limit-is-refused-in-every-body-mode
  (with-temp-dir [dir]
    (let [target (str dir "/out")]
      (spit target "earlier")
      (doseq [[label opts] [["bytes" {}]
                            ["text" {:as :text}]
                            ["lines" {:as :lines}]
                            ["file" {:as {:file target}}]]]
        (testing label
          (let [t (answering {:body (fake/sized-body 4097)})]
            (is (= ::http/too-large (refusal #(get-with t (str base "/x") (assoc opts :max-bytes 4096)))))))
        (testing (str label " at the limit")
          (let [t (answering {:body (fake/sized-body 4096)})]
            (is (= :no-refusal (refusal #(get-with t (str base "/x") (assoc opts :max-bytes 4096))))))))
      (spit target "earlier")
      (is (= ::http/too-large
             (refusal #(get-with (answering {:body (fake/sized-body 10)}) (str base "/x")
                                 {:as {:file target} :max-bytes 5}))))
      (is (= "earlier" (slurp target)) "a refused body leaves the file as it was"))))

(deftest a-declared-length-over-the-limit-is-refused-before-the-body-is-read
  (let [read? (atom false)
        t (answering {:headers {"Content-Length" "5000"} :body (watched-body read? "small")})]
    (is (= ::http/too-large (refusal #(get-with t (str base "/x") {:max-bytes 4096}))))
    (is (false? @read?))))

(deftest the-line-limits-apply-to-a-scripted-body
  (let [t (answering {:body "short\nthis line is too long\n"})]
    (is (= ::http/line-too-long (refusal #(get-with t (str base "/x") {:as :lines :max-line-bytes 10})))))
  (let [r (get-with (answering {:body "a\nb\nc\n"}) (str base "/x") {:as :lines :max-lines 2})]
    (is (= ["a" "b"] (:body r)))
    (is (= :max-lines (:truncated r)))))

(deftest a-stalled-body-is-cut-off-at-the-deadline
  (let [t (answering {:body (fake/stalled-body "ab")})
        started (System/nanoTime)]
    (is (= ::http/timeout (refusal #(get-with t (str base "/x") {:timeout-ms 300}))))
    (is (< (quot (- (System/nanoTime) started) 1000000) 5000))))

(deftest a-stalled-body-is-cut-off-by-the-idle-timeout
  (let [t (answering {:body (fake/stalled-body "ab")})]
    (is (= ::http/idle-timeout (refusal #(get-with t (str base "/x") {:timeout-ms 10000 :idle-timeout-ms 200}))))))

(deftest a-stalled-line-stream-answers-the-lines-read-at-the-deadline
  (let [r (get-with (answering {:body (fake/stalled-body "one\ntwo\npart")}) (str base "/x")
                    {:as :lines :timeout-ms 300})]
    (is (= ["one" "two"] (:body r)))
    (is (= :deadline (:truncated r)))))

;; Failures

(deftest scripted-failures-are-refused-as-the-real-transport-reports-them
  (doseq [[response opts expected limit]
          [[(fake/timed-out) {:timeout-ms 5000} ::http/timeout 5000]
           [(fake/timed-out) {:timeout-ms 5000 :idle-timeout-ms 1000} ::http/idle-timeout 1000]
           [(fake/connect-timeout) {:connect-timeout-ms 700} ::http/connect-timeout 700]
           [(fake/connect-failed) {} ::http/connect-failed nil]
           [(fake/tls-failed) {} ::http/tls-failed nil]
           [{:failure ::http/interrupted} {} ::http/interrupted nil]
           [{:failure ::http/failed} {} ::http/failed nil]]]
    (testing (pr-str response opts)
      (let [e (caught #(get-with (answering response) (str base "/x") opts))]
        (is (= expected (:type (ex-data e))))
        (is (http/refusal? e))
        (is (= limit (:limit (ex-data e))))
        (is (= (str base "/x") (:url (ex-data e))))))))

(deftest a-partial-body-fails-after-what-it-delivered
  (with-temp-dir [dir]
    (let [target (str dir "/out")
          seen (atom [])]
      (spit target "earlier")
      (is (= ::http/failed (refusal #(get-with (answering {:body (fake/partial-body "abc")}) (str base "/x")))))
      (is (= ::http/failed
             (refusal #(get-with (answering {:body (fake/partial-body "abc")}) (str base "/x")
                                 {:as {:file target :on-progress (fn [n _] (swap! seen conj n))}}))))
      (is (= [3] @seen) "the delivered bytes arrived before the failure")
      (is (= "earlier" (slurp target)))
      (is (= ::http/timeout
             (refusal #(get-with (answering {:body (fake/partial-body "abc" ::http/timeout)}) (str base "/x")))))
      (is (= ::http/idle-timeout
             (refusal #(get-with (answering {:body (fake/partial-body "abc" ::http/idle-timeout)}) (str base "/x")
                                 {:idle-timeout-ms 500}))))
      (is (= ::http/timeout
             (refusal #(get-with (answering {:body (fake/partial-body "abc" ::http/idle-timeout)}) (str base "/x"))))
          "without :idle-timeout-ms a silent transfer is the deadline")
      (is (= ::http/failed (refusal #(get-with (answering {:body (fake/partial-body "a\nb")}) (str base "/x")
                                               {:as :lines})))))))

(deftest a-refusal-from-a-scripted-hop-carries-no-secret
  (doseq [response [(fake/timed-out) (fake/tls-failed) {:body (fake/partial-body "x")} {:body (fake/sized-body 100)}]]
    (let [e (caught #(get-with (answering response) (str base "/x?token=" marker)
                               {:headers {"Authorization" (str "Bearer " marker)} :max-bytes 10}))]
      (is (http/refusal? e))
      (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) marker))))))

;; Redirects

(deftest a-redirect-is-answered-unless-max-redirects-allows-it
  (let [t (fake/transport [[[:get (str base "/a")] {:status 302 :headers {"Location" "/b"}}]
                           [[:get (str base "/b")] {:status 200 :body "final"}]])]
    (is (= 302 (:status (get-with t (str base "/a")))))
    (is (= "final" (:body (get-with t (str base "/a") {:max-redirects 1 :as :text}))))
    (is (= [(str base "/a") (str base "/a") (str base "/b")] (mapv :url (fake/calls t))))))

(deftest the-redirect-rules-apply-to-scripted-redirects
  (testing "https to http"
    (let [t (answering {:status 302 :headers {"Location" "http://127.0.0.1/b"}})]
      (is (= ::http/redirect-refused (refusal #(get-with t (str base "/a") {:max-redirects 3}))))
      (is (= 1 (count (fake/calls t))))))
  (testing "too many"
    (let [t (answering {:status 302 :headers {"Location" "/again"}})]
      (is (= ::http/too-many-redirects (refusal #(get-with t (str base "/a") {:max-redirects 2}))))
      (is (= 3 (count (fake/calls t))))))
  (testing "refused by :allow-redirect?"
    (let [t (answering {:status 302 :headers {"Location" "https://elsewhere.example/b"}})]
      (is (= ::http/redirect-refused
             (refusal #(get-with t (str base "/a") {:max-redirects 3 :allow-redirect? (constantly false)}))))))
  (testing "leaving the origin with :connect-to"
    (let [t (answering {:status 302 :headers {"Location" "https://elsewhere.example/b"}})]
      (is (= ::http/redirect-refused
             (refusal #(get-with t (str base "/a") {:max-redirects 3 :connect-to {:host "127.0.0.1" :port 1}})))))))

(deftest credentials-are-dropped-when-a-scripted-redirect-leaves-the-origin
  (let [t (fake/transport [[[:post (str base "/a")] {:status 303 :headers {"Location" "https://other.example/b"}}]
                           [[:get "https://other.example/b"] {:status 200}]])]
    (http/request :post (str base "/a") {:transport t :max-redirects 1 :body "x"
                                         :headers {"Authorization" "Bearer x" "Cookie" "c=1"
                                                   "Content-Type" "text/plain" "X-Keep" "1"}})
    (let [[first-hop second-hop] (fake/calls t)]
      (is (contains? (:headers first-hop) "Authorization"))
      (is (= {"X-Keep" "1"} (:headers second-hop)))
      (is (= :get (:method second-hop)) "a 303 turns the POST into a GET")
      (is (nil? (:body second-hop))))))

;; Script checks

(deftest malformed-scripts-are-refused-when-the-fake-is-built
  (doseq [[label build] [["rules not a sequence" #(fake/transport {})]
                         ["a rule not a pair" #(fake/transport [[[:get "u"]]])]
                         ["a matcher without a method" #(fake/transport [[["u"] {}]])]
                         ["a matcher with a number as URL" #(fake/transport [[[:get 1] {}]])]
                         ["a response that is no map" #(fake/transport [[[:get "u"] "body"]])]
                         ["an unknown response key" #(fake/transport [[[:get "u"] {:reason "ok"}]])]
                         ["a status out of range" #(fake/transport [[[:get "u"] {:status 600}]])]
                         ["headers with a number" #(fake/transport [[[:get "u"] {:headers {"a" 1}}]])]
                         ["an unknown failure" #(fake/transport [[[:get "u"] {:failure ::http/too-large}]])]
                         ["an invalid unmatched response" #(fake/transport [] {:unmatched {:status 0}})]
                         ["unknown options" #(fake/transport [] {:unmatch {}})]
                         ["options not a map" #(fake/transport [] [])]
                         ["partial-body with an unknown failure" #(fake/partial-body "x" ::nope)]
                         ["sized-body with a negative size" #(fake/sized-body -1)]
                         ["in-turn without responses" #(fake/in-turn)]]]
    (testing label
      (is (= ::fake/invalid-script (refusal build))))))

(deftest a-malformed-answer-of-a-response-function-is-refused-when-called
  (let [t (fake/transport [[[:get (str base "/x")] (fn [_] {:status "200"})]
                           [[:get (str base "/y")] {:body (fn [] "not a stream")}]])]
    (is (= ::fake/invalid-response (refusal #(get-with t (str base "/x")))))
    (is (= ::fake/invalid-response (refusal #(get-with t (str base "/y")))))))
