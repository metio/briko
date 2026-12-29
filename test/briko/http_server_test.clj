;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-server-test
  (:require [briko.http.server :as server]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.net URLEncoder)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- thrown [f] (try (f) nil (catch clojure.lang.ExceptionInfo e e)))
(defn- refusal [f] (:type (ex-data (thrown f)) :none))

;; Security headers

(deftest the-default-headers-deny-everything
  (is (= {"X-Content-Type-Options" "nosniff"
          "Content-Security-Policy" "default-src 'none'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'"
          "Referrer-Policy" "no-referrer"}
         (server/security-headers))))

(deftest a-page-names-its-own-policy
  (let [csp "default-src 'none'; style-src 'unsafe-inline'; img-src 'self' https: data:; form-action 'self'; frame-ancestors 'none'"]
    (is (= csp (get (server/security-headers {:csp csp}) "Content-Security-Policy")))))

(deftest a-policy-that-could-be-framed-or-smuggle-a-header-is-refused
  (doseq [csp ["default-src 'none'" "" "  " "default-src 'none'; frame-ancestors 'none'\r\nSet-Cookie: a=b"
               "default-src 'none'; frame-ancestors 'none'\u0000" "default-src 'none'; frame-ancestors-x 'none'"
               :none 1]]
    (is (= ::server/invalid-arguments (refusal #(server/security-headers {:csp csp}))) (pr-str csp)))
  (is (= ::server/invalid-arguments (refusal #(server/security-headers {:policy "x"}))))
  (is (= ::server/invalid-arguments (refusal #(server/security-headers [:csp])))))

(deftest the-headers-are-added-without-replacing-the-responses-own
  (let [r (server/with-security-headers {:status 200
                                         :headers {"Content-Type" "image/svg+xml"
                                                   "content-security-policy" "default-src 'none'; style-src 'unsafe-inline'; frame-ancestors 'none'"}
                                         :body "<svg/>"})]
    (is (= "image/svg+xml" (get-in r [:headers "Content-Type"])))
    (is (= "nosniff" (get-in r [:headers "X-Content-Type-Options"])))
    (is (= "no-referrer" (get-in r [:headers "Referrer-Policy"])))
    (testing "a header the response names in another case is its own"
      (is (nil? (get-in r [:headers "Content-Security-Policy"])))
      (is (str/includes? (get-in r [:headers "content-security-policy"]) "style-src")))
    (is (= "<svg/>" (:body r)))))

(deftest every-status-gets-them-and-a-missing-response-stays-missing
  (doseq [status [200 301 400 404 500]]
    (is (= "nosniff" (get-in (server/with-security-headers {:status status}) [:headers "X-Content-Type-Options"]))))
  (is (nil? (server/with-security-headers nil)))
  (is (= ::server/invalid-arguments (refusal #(server/with-security-headers "200 OK")))))

(deftest the-middleware-wraps-every-response-and-checks-its-options-once
  (let [h (server/wrap-security-headers (fn [req] {:status (if (= "/" (:uri req)) 200 404) :headers {}}))]
    (is (= "nosniff" (get-in (h {:uri "/"}) [:headers "X-Content-Type-Options"])))
    (is (= 404 (:status (h {:uri "/x"}))))
    (is (= "nosniff" (get-in (h {:uri "/x"}) [:headers "X-Content-Type-Options"]))))
  (is (= ::server/invalid-arguments (refusal #(server/wrap-security-headers identity {:csp "x"})))))

;; Query strings

(deftest pairs-are-decoded-and-repeated-names-kept
  (is (= {"bundle" ["https://example.org/a b?c=d"] "a" ["1" "2"] "flag" [""] "x y" ["z"]}
         (server/parse-query "bundle=https%3A%2F%2Fexample.org%2Fa+b%3Fc%3Dd&a=1&a=2&flag&x%20y=z")))
  (is (= {"q" ["été 😀"]} (server/parse-query "q=%C3%A9t%C3%A9+%F0%9F%98%80")))
  (is (= {"q" ["été"]} (server/parse-query "q=été")))
  (is (= {"q" ["é"]} (server/parse-query "q=%c3%a9")))
  (is (= {"a" [".."]} (server/parse-query "a=%2e%2E")))
  (is (= {"a" ["b=c"]} (server/parse-query "a=b=c")))
  (is (= {} (server/parse-query nil)))
  (is (= {} (server/parse-query "")))
  (is (= {"a" ["1"]} (server/parse-query "&&a=1&&=skipped&")))
  (is (= {"a" [""]} (server/parse-query "a="))))

(deftest a-malformed-escape-is-refused
  (doseq [text ["a=%zz" "a=%" "a=%4" "%=1" "a=%e9" "a=%C3" "a=%C3%28" "a=%ED%A0%80" "a=\uD800"
                "a=%٤١" "a=%٤1" "a=%4١" "b=%２Ｅ%２Ｅ%２Ｆ"]]
    (let [e (thrown #(server/parse-query text))]
      (is (= ::server/malformed (:type (ex-data e))) (pr-str text))
      (is (= {:type ::server/malformed} (ex-data e)) "a refusal never carries the text"))))

(deftest only-ascii-hex-digits-form-an-escape
  (doseq [c (map char (range 0x80 0x10000))
          :when (not= -1 (Character/digit (char c) 16))
          text [(str "a=%" c "0") (str "a=%0" c)]]
    (is (= ::server/malformed (refusal #(server/parse-query text))) (pr-str text))))

(deftest the-bounds-hold
  (is (= ::server/too-large (refusal #(server/parse-query (str/join "&" (repeat 1001 "a=1"))))))
  (is (= 1000 (count (get (server/parse-query (str/join "&" (repeat 1000 "a=1"))) "a"))))
  (is (= ::server/too-large (refusal #(server/parse-query (str "a=" (str/join (repeat 65535 "x")))))))
  (is (= ::server/too-large (refusal #(server/parse-query "a=1&b=2&c=3" {:max-pairs 2}))))
  (is (= ::server/too-large (refusal #(server/parse-query "abcdef" {:max-chars 5}))))
  (doseq [opts [[] {:max-pairs 0} {:max-chars -1} {:max-pairs "1"} {:limit 1}]]
    (is (= ::server/invalid-arguments (refusal #(server/parse-query "a=1" opts))) (pr-str opts)))
  (is (= ::server/invalid-arguments (refusal #(server/parse-query 42)))))

(defn- encode [^String s] (URLEncoder/encode s StandardCharsets/UTF_8))

(deftest whatever-a-browser-encodes-reads-back
  (holds? 300
          (prop/for-all [pairs (gen/vector (gen/tuple (gen/such-that seq gen/string) gen/string) 0 20)]
            (let [text (str/join "&" (map (fn [[k v]] (str (encode k) "=" (encode v))) pairs))
                  wanted (reduce (fn [m [k v]] (update m k (fnil conj []) v)) {} pairs)]
              (= wanted (server/parse-query text))))))

(deftest any-text-is-parsed-or-refused-with-a-stable-type
  (holds? 1000
          (prop/for-all [text (gen/one-of [gen/string gen/string-ascii
                                           (gen/fmap #(str/replace % #"[^%a-f0-9=&+]" "%")
                                                     gen/string-ascii)])]
            (let [t (refusal #(server/parse-query text))]
              (contains? #{:none ::server/malformed ::server/too-large} t)))))
