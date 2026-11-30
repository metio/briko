;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.net-test
  (:require [babashka.fs :as fs]
            [briko.http :as http]
            [briko.http.fake :as http-fake]
            [briko.loopback :as loopback]
            [briko.net :as net]
            [briko.net.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.net InetAddress ServerSocket)))

(set! *warn-on-reflection* true)

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- refusal
  "The :type of the ex-info f throws, or :none."
  [f]
  (try (f) :none
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

;; Loopback hosts

(def ^:private loopback-hosts
  ["localhost" "LOCALHOST" "LocalHost" "127.0.0.1" "127.1.2.3" "127.255.255.255" "127.0.0.0"
   "::1" "[::1]" "[0:0:0:0:0:0:0:1]" "0:0::1" "[0::0:1]" "[0000:0000:0000:0000:0000:0000:0000:0001]"
   "[::0001]"])

(def ^:private other-hosts
  ["localhost." "localhost.evil" "evil.localhost" "lоcalhost" " localhost" "localhost " ""
   "127.1" "127.0.0.01" "127.000.0.1" "0127.0.0.1" "0177.0.0.1" "127.0.0.256" "1270.0.0.1"
   "0x7f.1" "0x7f000001" "2130706433" "017700000001" "128.0.0.1" "0.0.0.0" "10.0.0.1"
   "127.0.0.1.example.org" "localhost.example.org" "example.org"
   "::ffff:127.0.0.1" "[::ffff:127.0.0.1]" "[::ffff:10.0.0.1]" "::127.0.0.1" "[::1%lo]" "::1%lo"
   "[1::1]" "[::2]" "[::1::]" "[0:0:0:0:0:0:0:0:1]" "[::00001]" "[::]" "::" "[::1" "::1]" "[" "[]"
   nil 127 :localhost])

(deftest loopback-host-judges-the-text-alone
  (doseq [h loopback-hosts]
    (is (true? (net/loopback-host? h)) h))
  (doseq [h other-hosts]
    (is (false? (net/loopback-host? h)) (pr-str h))))

(deftest briko-loopback-and-briko-http-agree-with-the-one-predicate
  (testing "briko.loopback/loopback-literal? is the same rule"
    (doseq [h (concat loopback-hosts other-hosts)]
      (is (= (net/loopback-host? h) (loopback/loopback-literal? h)) (pr-str h))))
  (testing "briko.http lets plain http through exactly to the hosts the predicate accepts"
    (let [transport (http-fake/transport [[(constantly true) {:status 200}]])]
      (doseq [h (concat loopback-hosts other-hosts)
              :when (and (string? h) (seq h) (not (str/includes? h " ")))
              :let [authority (if (and (str/includes? h ":") (not (str/starts-with? h "["))) (str "[" h "]") h)
                    url (str "http://" authority "/x")
                    t (refusal #(http/request :get url {:transport transport}))]
              :when (not= ::http/invalid-url t)]
        (is (= (net/loopback-host? authority) (= :none t)) url)))))

(def ^:private plain-octet (gen/fmap str (gen/choose 0 255)))

(deftest every-dotted-decimal-address-in-127-8-is-loopback
  (holds? 300
          (prop/for-all [a plain-octet b plain-octet c plain-octet]
            (net/loopback-host? (str "127." a "." b "." c)))))

(deftest an-octet-with-a-leading-zero-is-refused
  (holds? 300
          (prop/for-all [a plain-octet b plain-octet c plain-octet i (gen/choose 0 2)]
            (let [parts (update [a b c] i #(str "0" %))]
              (not (net/loopback-host? (str "127." (str/join "." parts))))))))

(deftest no-other-first-octet-is-loopback
  (holds? 300
          (prop/for-all [first-octet (gen/such-that #(not= 127 %) (gen/choose 0 255))
                         a plain-octet b plain-octet c plain-octet]
            (not (net/loopback-host? (str first-octet "." a "." b "." c))))))

(defn- spelling
  "groups, eight ints, as IPv6 text with the zero groups from index i to
   j (exclusive) compressed to ::, each group in lower or upper case and
   padded to pad digits."
  [groups i j upper? pad]
  (let [hex (fn [g] (let [s (Long/toHexString g)
                          s (str (str/join (repeat (max 0 (- pad (count s))) "0")) s)]
                      (if upper? (str/upper-case s) s)))]
    (if (< i j)
      (str (str/join ":" (map hex (subvec groups 0 i))) "::" (str/join ":" (map hex (subvec groups j))))
      (str/join ":" (map hex groups)))))

(def ^:private compression
  (gen/bind (gen/choose 0 7)
            (fn [i] (gen/fmap (fn [j] [i j]) (gen/choose i 8)))))

(deftest every-spelling-of-1-is-loopback-and-no-other-address
  (holds? 300
          (prop/for-all [[i j] compression upper? gen/boolean pad (gen/choose 1 4) brackets? gen/boolean]
            (let [text (spelling [0 0 0 0 0 0 0 1] i (min j 7) upper? pad)]
              (net/loopback-host? (if brackets? (str "[" text "]") text)))))
  (holds? 300
          (prop/for-all [groups (gen/such-that #(not= [0 0 0 0 0 0 0 1] %) (gen/vector (gen/elements [0 1 2 0xffff]) 8))
                         upper? gen/boolean]
            (not (net/loopback-host? (spelling groups 0 0 upper? 1))))))

(deftest random-text-is-loopback-only-in-one-of-the-three-forms
  (holds? 1000
          (prop/for-all [s (gen/one-of [gen/string-ascii gen/string
                                        (gen/fmap #(str "127." %) gen/string-ascii)
                                        (gen/fmap #(str "[::" % "]") gen/string-ascii)])]
            (or (not (net/loopback-host? s))
                (= "localhost" (str/lower-case s))
                (str/starts-with? s "127.")
                (str/includes? s ":")))))

;; Ports through the fake

(deftest the-fake-hands-out-its-free-ports-in-order-then-refuses
  (let [ports (fake/ports {:free [40001 40002]})]
    (is (= 40001 (net/free-port {:ports ports})))
    (is (= 40002 (net/free-port {:ports ports :host "::1"})))
    (is (= ::net/no-free-port (refusal #(net/free-port {:ports ports}))))
    (is (= [{:op :free-port :address "127.0.0.1"} {:op :free-port :address "0:0:0:0:0:0:0:1"}
            {:op :free-port :address "127.0.0.1"}]
           (fake/calls ports)))))

(deftest the-fake-answers-bindable-and-accepts-from-its-script
  (let [ports (fake/ports {:listening #{8443} :held #{9000} :denied #{80} :failing #{7000}})]
    (is (= :in-use (net/bindable 8443 {:ports ports})))
    (is (= :in-use (net/bindable 9000 {:ports ports})))
    (is (= :permission-denied (net/bindable 80 {:ports ports})))
    (is (= :free (net/bindable 8080 {:ports ports})))
    (is (= ::net/bind-failed (refusal #(net/bindable 7000 {:ports ports}))))
    (is (true? (net/accepts? 8443 {:ports ports})))
    (is (false? (net/accepts? 9000 {:ports ports})))
    (is (false? (net/accepts? 8080 {:ports ports :timeout-ms 5})))
    (is (= {:op :accepts? :address "127.0.0.1" :port 8080 :timeout-ms 5} (last (fake/calls ports))))))

(deftest the-fake-refuses-a-script-of-the-wrong-shape
  (doseq [script [[] {:free 1} {:free [0]} {:free [70000]} {:listening [1]} {:held #{"80"}} {:ports #{1}}]]
    (is (= ::net/invalid-arguments (refusal #(fake/ports script))) (pr-str script))))

(defn- unanswered
  "A Ports whose answers are not one of the contract's."
  []
  (reify net/Ports
    (-free-port [_ _] 0)
    (-bind [_ _ _] :maybe)
    (-accepts? [_ _ _ _] nil)))

(deftest an-answer-outside-the-contract-is-refused
  (let [ports (unanswered)]
    (is (= ::net/no-free-port (refusal #(net/free-port {:ports ports}))))
    (is (= ::net/bind-failed (refusal #(net/bindable 8080 {:ports ports}))))
    (is (false? (net/accepts? 8080 {:ports ports})))))

(deftest invalid-arguments-are-refused-before-a-port-is-touched
  (let [ports (fake/ports)]
    (doseq [port [0 65536 -1 "80" 80.0 nil]]
      (is (= ::net/invalid-arguments (refusal #(net/bindable port {:ports ports}))) (pr-str port))
      (is (= ::net/invalid-arguments (refusal #(net/accepts? port {:ports ports}))) (pr-str port)))
    (doseq [host ["0.0.0.0" "::" "localhost" "10.0.0.1" "example.org" "127.000.0.1" "::ffff:127.0.0.1" "" nil]]
      (is (= ::net/invalid-arguments (refusal #(net/free-port {:ports ports :host host}))) (pr-str host))
      (is (= ::net/invalid-arguments (refusal #(net/bindable 8080 {:ports ports :host host}))) (pr-str host)))
    (doseq [opts [[] {:port 1} {:timeout-ms 0} {:timeout-ms 60001} {:timeout-ms "1"} {:ports :real}]]
      (is (= ::net/invalid-arguments (refusal #(net/accepts? 8080 opts))) (pr-str opts)))
    (is (= ::net/invalid-arguments (refusal #(net/free-port {:ports ports :timeout-ms 5}))))
    (is (empty? (fake/calls ports)))))

(deftest bind-failures-are-told-apart-by-their-message
  (is (= :in-use (net/bind-failure 8080 "Address already in use")))
  (is (= :in-use (net/bind-failure 8080 "Address in use")))
  (is (= :permission-denied (net/bind-failure 8080 "Permission denied")))
  (is (= :permission-denied (net/bind-failure 8080 "Operation not permitted")))
  (is (= :permission-denied (net/bind-failure 80 "Cannot assign requested address")))
  (is (= :other (net/bind-failure 8080 "Cannot assign requested address")))
  (is (= :other (net/bind-failure 8080 nil))))

;; Ports through real sockets

(defn- ipv4 ^InetAddress [] (InetAddress/getByName "127.0.0.1"))

(deftest a-free-port-is-free-to-bind-right-after
  (dotimes [_ 5]
    (let [port (net/free-port)]
      (is (<= 1 port 65535))
      (is (= :free (net/bindable port)))
      (is (false? (net/accepts? port {:timeout-ms 200}))))))

(deftest a-held-port-is-in-use-and-a-listening-one-accepts
  (with-open [held (ServerSocket. 0 1 (ipv4))]
    (let [port (.getLocalPort held)]
      (is (= :in-use (net/bindable port)))
      (is (true? (net/accepts? port))))))

(deftest a-closed-port-is-refused-within-the-timeout
  (let [port (net/free-port)
        start (System/nanoTime)]
    (is (false? (net/accepts? port {:timeout-ms 500})))
    (is (< (/ (- (System/nanoTime) start) 1e6) 2000))))

(deftest a-port-bound-on-one-loopback-address-is-free-on-another
  (with-open [held (ServerSocket. 0 1 (ipv4))]
    (let [port (.getLocalPort held)
          other (try (net/bindable port {:host "127.0.0.2"})
                     (catch clojure.lang.ExceptionInfo _ ::unbindable))]
      (if (= ::unbindable other)
        (do (println "SKIPPED a-port-bound-on-one-loopback-address-is-free-on-another: 127.0.0.2 cannot be bound")
            (is (= ::unbindable other)))
        (is (= :free other))))))

(deftest the-ipv6-loopback-address-is-probed-when-the-host-has-one
  (let [v6 (try (with-open [s (ServerSocket. 0 1 (InetAddress/getByName "::1"))] (.getLocalPort s))
                (catch Exception _ nil))]
    (if-not v6
      (do (println "SKIPPED the-ipv6-loopback-address-is-probed-when-the-host-has-one: ::1 cannot be bound")
          (is (nil? v6)))
      (with-open [held (ServerSocket. 0 1 (InetAddress/getByName "::1"))]
        (let [port (.getLocalPort held)]
          (is (= :in-use (net/bindable port {:host "::1"})))
          (is (true? (net/accepts? port {:host "[::1]"})))
          (is (<= 1 (net/free-port {:host "0:0:0:0:0:0:0:1"}) 65535)))))))

(defn- unprivileged-port-start
  "The lowest port an unprivileged process may bind on Linux, or nil
   where /proc does not say."
  []
  (let [f "/proc/sys/net/ipv4/ip_unprivileged_port_start"]
    (when (fs/exists? f) (parse-long (str/trim (slurp f))))))

(deftest a-privileged-port-is-denied-not-in-use
  (let [start (unprivileged-port-start)
        root? (= "root" (System/getProperty "user.name"))]
    (if (and start (< 80 (long start)) (not root?))
      (is (= :permission-denied (net/bindable 80)))
      (do (println "SKIPPED a-privileged-port-is-denied-not-in-use: this process may bind port 80")
          (is (or (nil? start) (<= (long start) 80) root?))))))
