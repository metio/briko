;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-public-test
  "Requests with :public-only?, through briko.http.fake and
   briko.net.fake, and one through the real transport refused before it
   connects."
  (:require [briko.http :as http]
            [briko.http.fake :as fake]
            [briko.net.fake :as net-fake]
            [clojure.test :refer [deftest is testing]])
  (:import (java.net InetAddress ServerSocket)))

(set! *warn-on-reflection* true)

(defn- thrown [f] (try (f) nil (catch clojure.lang.ExceptionInfo e e)))
(defn- refusal [f] (:type (ex-data (thrown f)) :none))

(def ^:private resolver
  (net-fake/resolver {"api.example.org" ["93.184.216.34" "2606:2800:220:1::1"]
                      "cdn.example.net" ["2606:4700:4700::1111"]
                      "internal.example.org" ["10.0.0.7"]
                      "metadata.example.org" ["169.254.169.254"]}))

(defn- opts [transport & {:as more}]
  (merge {:transport transport :public-only? true :resolver resolver} more))

(deftest a-public-host-is-reached-at-its-checked-address
  (let [t (fake/transport [[[:get "https://api.example.org/x"] {:status 200 :body "ok"}]])
        r (net-fake/resolver {"api.example.org" ["93.184.216.34"]})]
    (is (= "ok" (:body (http/request :get "https://api.example.org/x" {:transport t :public-only? true :resolver r :as :text}))))
    (is (= [{:host "93.184.216.34" :port 443}] (mapv :connect-to (fake/calls t))))
    (is (= ["api.example.org"] (net-fake/lookups r)))))

(deftest the-port-of-the-url-is-kept
  (let [t (fake/transport [[(constantly true) {:status 204}]])]
    (http/request :get "https://cdn.example.net:8443/x" (opts t))
    (is (= {:host "[2606:4700:4700:0:0:0:0:1111]" :port 8443} (:connect-to (first (fake/calls t)))))))

(deftest a-private-host-is-refused-before-any-hop
  (doseq [host ["internal.example.org" "metadata.example.org"]]
    (let [t (fake/transport [[(constantly true) {:status 200}]])
          e (thrown #(http/request :get (str "https://" host "/latest?token=secret") (opts t)))]
      (is (= ::http/address-refused (:type (ex-data e))) host)
      (is (= (str "https://" host "/latest") (:url (ex-data e))))
      (is (not (re-find #"10\.0\.0|169\.254|secret" (pr-str [(ex-message e) (ex-data e)]))))
      (is (empty? (fake/calls t))))))

(deftest ip-literals-are-judged-too
  (let [t (fake/transport [[(constantly true) {:status 200}]])]
    (doseq [url ["https://127.0.0.1/" "https://10.1.2.3/" "https://[::1]/" "https://[fd00::1]/"
                 "https://[::ffff:10.0.0.1]/" "https://169.254.169.254/"]]
      (is (= ::http/address-refused (refusal #(http/request :get url {:transport t :public-only? true}))) url))
    (is (empty? (fake/calls t)))))

(deftest a-rebinding-resolver-cannot-move-the-connection
  (let [n (atom 0)
        r (net-fake/resolver {"rebind.example" #(if (= 1 (swap! n inc)) ["93.184.216.34"] ["127.0.0.1"])})
        t (fake/transport [[[:get "https://rebind.example/a"] {:status 302 :headers {"location" "/b"}}]
                           [[:get "https://rebind.example/b"] {:status 200}]])]
    (is (= 200 (:status (http/request :get "https://rebind.example/a"
                                      {:transport t :public-only? true :resolver r :max-redirects 3}))))
    (testing "the name is resolved once for its origin, and every hop goes to that address"
      (is (= 1 (count (net-fake/lookups r))))
      (is (= [{:host "93.184.216.34" :port 443} {:host "93.184.216.34" :port 443}]
             (mapv :connect-to (fake/calls t)))))))

(deftest a-redirect-to-another-origin-is-checked-and-pinned-anew
  (let [t (fake/transport [[[:get "https://api.example.org/a"] {:status 302 :headers {"location" "https://cdn.example.net/b"}}]
                           [[:get "https://cdn.example.net/b"] {:status 200}]])]
    (is (= 200 (:status (http/request :get "https://api.example.org/a"
                                      (opts t :max-redirects 2 :headers {"Authorization" "Bearer x"})))))
    (is (= [{:host "93.184.216.34" :port 443} {:host "[2606:4700:4700:0:0:0:0:1111]" :port 443}]
           (mapv :connect-to (fake/calls t))))
    (is (nil? (get-in (fake/calls t) [1 :headers "Authorization"])))))

(deftest a-redirect-into-the-network-is-refused
  (let [t (fake/transport [[[:get "https://api.example.org/a"] {:status 307 :headers {"location" "https://internal.example.org/admin"}}]])]
    (is (= ::http/address-refused (refusal #(http/request :get "https://api.example.org/a" (opts t :max-redirects 2)))))
    (is (= 1 (count (fake/calls t))))))

(deftest a-redirect-to-plain-http-is-refused
  (let [t (fake/transport [[[:get "https://api.example.org/a"] {:status 302 :headers {"location" "http://api.example.org/b"}}]])]
    (is (= ::http/redirect-refused (refusal #(http/request :get "https://api.example.org/a" (opts t :max-redirects 2)))))))

(deftest unresolvable-and-slow-hosts-fail-as-connections-do
  (let [t (fake/transport [[(constantly true) {:status 200}]])
        slow (net-fake/resolver {"slow.example" (fn [] (Thread/sleep 5000) ["93.184.216.34"])})]
    (is (= ::http/connect-failed (refusal #(http/request :get "https://nowhere.example/" (opts t)))))
    (is (= ::http/connect-timeout (refusal #(http/request :get "https://slow.example/"
                                                          {:transport t :public-only? true :resolver slow
                                                           :connect-timeout-ms 100}))))
    (is (= ::http/timeout (refusal #(http/request :get "https://slow.example/"
                                                  {:transport t :public-only? true :resolver slow
                                                   :timeout-ms 100}))))
    (is (empty? (fake/calls t)))))

(deftest contradicting-options-are-refused
  (let [t (fake/transport [[(constantly true) {:status 200}]])]
    (is (= ::http/insecure-url (refusal #(http/request :get "http://api.example.org/" (opts t)))))
    (is (= ::http/insecure-url (refusal #(http/request :get "http://127.0.0.1/" (opts t)))))
    (is (= ::http/invalid-options (refusal #(http/request :get "https://api.example.org/" (opts t :connect-to {:host "127.0.0.1" :port 1})))))
    (is (= ::http/invalid-options (refusal #(http/request :get "https://api.example.org/" (opts t :allow-insecure-http? true)))))
    (is (= ::http/invalid-options (refusal #(http/request :get "https://api.example.org/" {:transport t :resolver resolver}))))
    (is (= ::http/invalid-options (refusal #(http/request :get "https://api.example.org/" (opts t :resolver :dns)))))
    (is (= ::http/invalid-options (refusal #(http/request :get "https://api.example.org/" (opts t :public-only? "yes")))))
    (is (empty? (fake/calls t)))))

(deftest the-real-transport-refuses-loopback-before-connecting
  (with-open [server (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
    (.setSoTimeout server 300)
    (let [port (.getLocalPort server)]
      (is (= ::http/address-refused
             (refusal #(http/request :get (str "https://127.0.0.1:" port "/") {:public-only? true}))))
      (is (= ::http/address-refused
             (refusal #(http/request :get (str "https://localhost:" port "/") {:public-only? true}))))
      (testing "nothing connected to the listener"
        (is (nil? (try (.accept server) (catch java.net.SocketTimeoutException _ nil)))))
      (testing "positive control: without :public-only? the same request connects"
        (let [f (future (refusal #(http/request :get (str "https://127.0.0.1:" port "/") {:timeout-ms 1000})))]
          (.setSoTimeout server 3000)
          (with-open [s (.accept server)] (is (some? s)))
          @f)))))
