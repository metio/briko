;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-json-post-test
  (:require [briko.http.fake :as fake]
            [briko.http.json :as hjson]
            [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.nio.charset StandardCharsets)))

(def ^:private url "https://erp.example.org/jsonrpc")

(defn- caught [f] (try (f) nil (catch Exception e e)))
(defn- refusal [f] (if-let [e (caught f)] (:type (ex-data e)) :no-refusal))

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- sent-json [hop] (json/parse-string (String. ^bytes (:body hop) StandardCharsets/UTF_8)))

(deftest a-json-body-is-posted-and-the-answer-parsed
  (let [t (fake/transport [[[:post url] {:body "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":[7]}"}]])
        answer (hjson/post-json url {:jsonrpc "2.0" :id 1 :method "call" :params {:args ["x"]}} {:transport t :clock (fake/clock)})]
    (is (= {:jsonrpc "2.0" :id 1 :result [7]} answer))
    (let [[hop] (fake/calls t)]
      (is (= :post (:method hop)))
      (is (= "application/json" (get-in hop [:headers "Content-Type"])))
      (is (= "application/json" (get-in hop [:headers "Accept"])))
      (is (= {"jsonrpc" "2.0" "id" 1 "method" "call" "params" {"args" ["x"]}} (sent-json hop))))))

(deftest the-callers-content-type-and-accept-win
  (let [t (fake/transport [] {:unmatched {:body "{}"}})]
    (hjson/post-json url {} {:transport t :headers {"content-type" "application/json-rpc" "ACCEPT" "*/*"}})
    (let [hs (:headers (first (fake/calls t)))]
      (is (= {"content-type" "application/json-rpc" "ACCEPT" "*/*"} (dissoc hs "Accept-Encoding"))))))

(deftest hidden-code-points-are-escaped-in-the-body
  (let [t (fake/transport [] {:unmatched {:body "null"}})]
    (is (nil? (hjson/post-json url {:name "evil‮"} {:transport t})))
    (is (str/includes? (String. ^bytes (:body (first (fake/calls t))) StandardCharsets/UTF_8) "\\u202E"))))

(deftest a-post-is-sent-once-unless-declared-idempotent
  (doseq [status [500 502 503 504 429]]
    (let [t (fake/transport [] {:unmatched {:status status :body "busy"}})
          clock (fake/clock)]
      (is (contains? #{::hjson/server ::hjson/rate-limited}
                     (refusal #(hjson/post-json url {:id 1} {:transport t :clock clock}))))
      (is (= 1 (count (fake/calls t))) (str status " is not repeated"))
      (is (empty? (fake/sleeps clock))))))

(deftest an-idempotent-post-is-repeated-after-its-pauses
  (let [t (fake/transport [[[:post url] (fake/in-turn {:status 502} {:status 503} {:body "{\"ok\":true}"})]])
        clock (fake/clock)]
    (is (= {:ok true} (hjson/post-json url {:method "read"} {:transport t :clock clock :idempotent? true})))
    (is (= 3 (count (fake/calls t))))
    (is (= [2000 10000] (fake/sleeps clock)))
    (testing "every repeat sends the same body"
      (is (apply = (map (comp seq :body) (fake/calls t)))))))

(deftest a-wait-beyond-the-bound-is-refused-at-once-even-when-idempotent
  (let [t (fake/transport [] {:unmatched {:status 429 :headers {"Retry-After" "3600"}}})
        clock (fake/clock)
        e (caught #(hjson/post-json url {} {:transport t :clock clock :idempotent? true}))]
    (is (= ::hjson/rate-limited (:type (ex-data e))))
    (is (= 3600000 (:wait-ms (ex-data e))))
    (is (empty? (fake/sleeps clock)))
    (is (str/starts-with? (ex-message e) "POST https://erp.example.org/jsonrpc answered 429"))))

(deftest refusals-are-classified-and-name-the-method
  (doseq [[status type] [[401 ::hjson/auth] [403 ::hjson/auth] [404 ::hjson/not-found] [409 ::hjson/client]
                         [500 ::hjson/server]]]
    (let [t (fake/transport [] {:unmatched {:status status :body "no\u001b[2J"}})
          e (caught #(hjson/post-json (str url "?token=abc") {} {:transport t}))]
      (is (= type (:type (ex-data e))) (str status))
      (is (= url (:url (ex-data e))))
      (is (not (str/includes? (ex-message e) "abc")))
      (is (not (str/includes? (ex-message e) "\u001b")))
      (is (str/starts-with? (ex-message e) "POST ")))))

(deftest a-body-that-is-not-json-is-a-decode-refusal
  (let [t (fake/transport [] {:unmatched {:body "<html/>"}})]
    (is (= ::hjson/decode (refusal #(hjson/post-json url {} {:transport t}))))))

(deftest options-that-do-not-fit-are-refused
  (let [t (fake/transport [] {:unmatched {:body "{}"}})]
    (doseq [opts [{:as :text} {:body "x"} {:retry-pauses-ms [1]} {:idempotent? "yes"} {:page-param "page"}
                  {:items identity} {:idempotent? false :retry-pauses-ms [1]}]]
      (is (= ::hjson/invalid-options (refusal #(hjson/post-json url {} (assoc opts :transport t)))) (pr-str opts)))
    (is (= ::hjson/invalid-options (refusal #(hjson/get-json url {:transport t :idempotent? true}))))
    (is (= ::hjson/invalid-options (refusal #(hjson/get-pages url {:transport t :idempotent? true}))))
    (is (map? (hjson/post-json url {} {:transport t :idempotent? true :retry-pauses-ms [5]})))
    (is (= 1 (count (fake/calls t))))))

(deftest a-value-json-cannot-hold-is-refused-before-sending
  (let [t (fake/transport [] {:unmatched {:body "{}"}})]
    (is (not= :no-refusal (refusal #(hjson/post-json url {:a (Object.)} {:transport t}))))
    (is (empty? (fake/calls t)))))

(deftest any-transient-sequence-is-sent-once-without-idempotent
  (holds? 100
          (prop/for-all [statuses (gen/vector (gen/elements [200 500 502 503 504 429]) 1 4)]
            (let [t (fake/transport [[[:post url] (apply fake/in-turn (mapv (fn [s] {:status s :body "{}"}) statuses))]])
                  r (refusal #(hjson/post-json url {} {:transport t :clock (fake/clock)}))]
              (and (= 1 (count (fake/calls t)))
                   (= (= 200 (first statuses)) (= :no-refusal r)))))))

(deftest bad-headers-are-refused-as-get-json-refuses-them
  (doseq [headers [{nil "v"} {42 "v"} "x" [["a" "b"]] nil {'Accept "x"}]]
    (let [post-t (fake/transport [] {:unmatched {:body "{}"}})
          get-t (fake/transport [] {:unmatched {:body "{}"}})
          posted (refusal #(hjson/post-json url {} {:transport post-t :headers headers}))]
      (is (= (refusal #(hjson/get-json url {:transport get-t :headers headers})) posted) (pr-str headers))
      (is (str/starts-with? (str posted) ":briko.http/") (pr-str headers))
      (is (empty? (fake/calls post-t)) (pr-str headers))))
  (is (= :briko.http/invalid-header (refusal #(hjson/post-json url {} {:transport (fake/transport []) :headers {nil "v"}}))))
  (is (= :briko.http/invalid-options (refusal #(hjson/post-json url {} {:transport (fake/transport []) :headers "x"})))))

(deftest keyword-content-type-and-accept-win
  (let [t (fake/transport [] {:unmatched {:body "{}"}})]
    (hjson/post-json url {} {:transport t :headers {:content-type "application/json-rpc" :accept "*/*"}})
    (let [hs (dissoc (:headers (first (fake/calls t))) "Accept-Encoding")]
      (is (not (contains? hs "Content-Type")))
      (is (not (contains? hs "Accept")))
      (is (= #{"application/json-rpc" "*/*"} (set (vals hs)))))))

(deftest json-options-are-checked-before-the-post-is-sent
  (doseq [json-opts [{:keys :bogus} {:max-depth -1} {:bogus 1} {:pretty? true} {:max-bytes 0}]
          extra [{} {:idempotent? true}]]
    (let [t (fake/transport [] {:unmatched {:body "{}"}})
          e (caught #(hjson/post-json url {} (merge {:transport t :clock (fake/clock) :json json-opts} extra)))]
      (is (= ::hjson/invalid-options (:type (ex-data e))) (pr-str json-opts))
      (is (= :json (:option (ex-data e))) (pr-str json-opts))
      (is (= ::json/invalid-options (:type (ex-data (ex-cause e)))) (pr-str json-opts))
      (is (empty? (fake/calls t)) (pr-str json-opts)))))
