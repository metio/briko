;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.net-public-test
  (:require [briko.net :as net]
            [briko.net.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.net InetAddress)))

(set! *warn-on-reflection* true)

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- thrown
  "The ex-info f throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- refusal
  [f]
  (:type (ex-data (thrown f)) :none))

(defn- addr ^InetAddress [^String literal] (InetAddress/getByName literal))

(def ^:private public
  ["1.1.1.1" "8.8.8.8" "93.184.216.34" "9.255.255.255" "11.0.0.0" "100.63.255.255" "100.128.0.0"
   "126.255.255.255" "128.0.0.0" "169.253.255.255" "169.255.0.0" "172.15.255.255" "172.32.0.0"
   "191.255.255.255" "192.0.1.0" "192.0.3.0" "192.88.98.255" "192.167.255.255" "192.169.0.0"
   "198.17.255.255" "198.20.0.0" "203.0.112.255" "223.255.255.255"
   "2606:4700:4700::1111" "2a00:1450:4001:81b::200e" "2001:200::1" "::ffff:8.8.8.8" "64:ff9b::808:808"])

(def ^:private not-public
  ["0.0.0.0" "0.1.2.3" "10.0.0.1" "10.255.255.255" "100.64.0.1" "100.127.255.255" "127.0.0.1"
   "127.255.255.254" "169.254.169.254" "172.16.0.1" "172.31.255.255" "192.0.0.1" "192.0.2.1"
   "192.88.99.1" "192.168.1.1" "198.18.0.1" "198.19.255.255" "198.51.100.1" "203.0.113.1"
   "224.0.0.1" "239.255.255.250" "240.0.0.1" "255.255.255.255"
   "::" "::1" "::ffff:127.0.0.1" "::ffff:10.0.0.1" "::ffff:169.254.169.254" "64:ff9b::a00:1"
   "64:ff9b::7f00:1" "64:ff9b:1::1" "::127.0.0.1" "::8.8.8.8" "100::1" "2001::1" "2001:0:4136:e378::1"
   "2001:db8::1" "2002:c000:204::1" "2002:808:808::1" "3fff::1" "fc00::1" "fd12:3456::1"
   "fe80::1" "febf::1" "fec0::1" "ff02::1" "ff0e::1"])

(deftest public-addresses-are-told-from-reserved-ones
  (doseq [a public] (is (true? (net/public-address? (addr a))) a))
  (doseq [a not-public] (is (false? (net/public-address? (addr a))) a))
  (is (false? (net/public-address? nil)))
  (is (false? (net/public-address? "8.8.8.8"))))

(defn- ipv4-long [[a b c d]] (+ (* a 16777216) (* b 65536) (* c 256) d))

(def ^:private reserved-ranges
  "The reserved IPv4 ranges as inclusive [first last] numbers, written
   independently of the prefix table under test."
  (for [[start bits] [["0.0.0.0" 8] ["10.0.0.0" 8] ["100.64.0.0" 10] ["127.0.0.0" 8] ["169.254.0.0" 16]
                      ["172.16.0.0" 12] ["192.0.0.0" 24] ["192.0.2.0" 24] ["192.88.99.0" 24]
                      ["192.168.0.0" 16] ["198.18.0.0" 15] ["198.51.100.0" 24] ["203.0.113.0" 24]
                      ["224.0.0.0" 4] ["240.0.0.0" 4]]
        :let [first-n (ipv4-long (map parse-long (str/split start #"\.")))]]
    [first-n (+ first-n (dec (bit-shift-left 1 (- 32 bits))))]))

(def ^:private ipv4-bytes (gen/vector (gen/choose 0 255) 4))

(deftest every-ipv4-address-is-judged-by-the-ranges
  (holds? 2000
          (prop/for-all [bs (gen/one-of [ipv4-bytes
                                         (gen/fmap (fn [[b c d]] [100 (+ 60 (mod b 72)) c d]) ipv4-bytes)
                                         (gen/fmap (fn [[b c d]] [172 (+ 12 (mod b 24)) c d]) ipv4-bytes)
                                         (gen/fmap (fn [[b c d]] [198 (+ 16 (mod b 6)) c d]) ipv4-bytes)])]
            (let [n (ipv4-long bs)
                  reserved? (some (fn [[lo hi]] (<= lo n hi)) reserved-ranges)
                  a (InetAddress/getByAddress (byte-array (map unchecked-byte bs)))]
              (= (not reserved?) (net/public-address? a))))))

(deftest an-ipv6-address-embedding-ipv4-is-judged-by-the-embedded-one
  (holds? 1000
          (prop/for-all [bs ipv4-bytes]
            (let [v4 (#'net/public-bytes? bs)
                  mapped (#'net/public-bytes? (vec (concat (repeat 10 0) [0xff 0xff] bs)))
                  nat64 (#'net/public-bytes? (vec (concat [0 0x64 0xff 0x9b] (repeat 8 0) bs)))
                  compatible (#'net/public-bytes? (vec (concat (repeat 12 0) bs)))]
              (and (= v4 mapped nat64) (false? compatible))))))

;; Resolving

(deftest resolve-public-answers-every-address-when-all-are-public
  (let [r (fake/resolver {"api.example.org" ["93.184.216.34" "2606:2800:220:1::1"]})]
    (is (= ["93.184.216.34" "[2606:2800:220:1:0:0:0:1]"]
           (mapv net/address-text (net/resolve-public "api.example.org" {:resolver r}))))
    (is (= ["api.example.org"] (fake/lookups r)))))

(deftest one-private-address-refuses-the-host-without-naming-it
  (let [r (fake/resolver {"mixed.example" ["93.184.216.34" "10.0.0.7"]
                          "metadata.example" ["169.254.169.254"]
                          "mapped.example" ["::ffff:127.0.0.1"]
                          "cgnat.example" ["100.64.0.9"]
                          "ula.example" ["fd00::7"]})]
    (doseq [host ["mixed.example" "metadata.example" "mapped.example" "cgnat.example" "ula.example"]]
      (let [e (thrown #(net/resolve-public host {:resolver r}))]
        (is (= ::net/not-public (:type (ex-data e))) host)
        (is (= {:type ::net/not-public :host host} (ex-data e)))
        (is (not (re-find #"[0-9]+\.[0-9]+\.[0-9]+|::" (ex-message e))) (ex-message e))))))

(deftest a-host-without-addresses-is-unresolved
  (let [r (fake/resolver {"empty.example" []
                          "failing.example" (fn [] (throw (java.net.UnknownHostException. "no")))})]
    (is (= ::net/unresolved (refusal #(net/resolve-public "unknown.example" {:resolver r}))))
    (is (= ::net/unresolved (refusal #(net/resolve-public "empty.example" {:resolver r}))))
    (is (= ::net/unresolved (refusal #(net/resolve-public "failing.example" {:resolver r}))))))

(deftest a-resolver-that-does-not-answer-is-cut-off-at-the-timeout
  (let [r (fake/resolver {"slow.example" (fn [] (Thread/sleep 5000) ["93.184.216.34"])})
        start (System/nanoTime)]
    (is (= ::net/resolve-timeout (refusal #(net/resolve-public "slow.example" {:resolver r :timeout-ms 100}))))
    (is (< (/ (- (System/nanoTime) start) 1e6) 2000))))

(deftest each-call-resolves-once-and-a-later-answer-changes-nothing-returned
  (let [n (atom 0)
        r (fake/resolver {"rebind.example" #(if (= 1 (swap! n inc)) ["93.184.216.34"] ["10.0.0.1"])})
        first-answer (net/resolve-public "rebind.example" {:resolver r})]
    (is (= ["93.184.216.34"] (mapv net/address-text first-answer)))
    (is (= ::net/not-public (refusal #(net/resolve-public "rebind.example" {:resolver r}))))
    (is (= 2 (count (fake/lookups r))))))

(deftest brackets-of-an-ipv6-host-are-dropped-before-resolving
  (let [r (fake/resolver {"2606:2800:220:1::1" ["2606:2800:220:1::1"]})]
    (is (= 1 (count (net/resolve-public "[2606:2800:220:1::1]" {:resolver r}))))
    (is (= ["2606:2800:220:1::1"] (fake/lookups r)))))

(deftest the-system-resolver-judges-ip-literals-without-asking-dns
  (is (= ["8.8.8.8"] (mapv net/address-text (net/resolve-public "8.8.8.8"))))
  (is (= ::net/not-public (refusal #(net/resolve-public "127.0.0.1"))))
  (is (= ::net/not-public (refusal #(net/resolve-public "[::1]"))))
  (is (= ::net/not-public (refusal #(net/resolve-public "169.254.169.254")))))

(deftest invalid-arguments-are-refused-before-resolving
  (let [r (fake/resolver {})]
    (doseq [host [nil "" "a b" (str/join (repeat 256 "a")) 8 "ünicode.example"]]
      (is (= ::net/invalid-arguments (refusal #(net/resolve-public host {:resolver r}))) (pr-str host)))
    (doseq [opts [[] {:resolver :system} {:timeout-ms 0} {:timeout-ms 600001} {:host "x"}]]
      (is (= ::net/invalid-arguments (refusal #(net/resolve-public "a.example" opts))) (pr-str opts)))
    (is (empty? (fake/lookups r)))))

(deftest address-text-is-what-a-url-or-connect-to-takes
  (is (= "93.184.216.34" (net/address-text (addr "93.184.216.34"))))
  (is (= "[2606:2800:220:1:0:0:0:1]" (net/address-text (addr "2606:2800:220:1::1"))))
  (is (= "8.8.8.8" (net/address-text (InetAddress/getByAddress
                                      (byte-array (map unchecked-byte (concat (repeat 10 0) [0xff 0xff 8 8 8 8]))))))))

(deftest the-fake-resolver-refuses-a-script-of-the-wrong-shape
  (doseq [script [nil [] {:a ["1.1.1.1"]} {"a" "1.1.1.1"} {"a" ["example.org"]} {"a" ["1.1.1.256"]}
                  {"a" ["fe80::1%eth0"]}
                  {"a" ["cafe"]} {"a" ["abc"]} {"a" ["1..2"]} {"a" ["1:2"]} {"a" ["1.2.3.4."]}]]
    (is (= ::net/invalid-arguments (refusal #(fake/resolver script))) (pr-str script)))
  (testing "a function's answer is checked when it is called"
    (let [r (fake/resolver {"a" (constantly ["not-an-address"])})]
      (is (= ::net/unresolved (refusal #(net/resolve-public "a" {:resolver r})))))))
