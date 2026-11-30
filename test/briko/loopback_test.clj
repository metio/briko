;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.loopback-test
  "Every token in these tests is a dummy value."
  (:require [babashka.fs :as fs]
            [briko.loopback :as loopback]
            [briko.secret :as secret]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io ByteArrayInputStream)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(defn- refusal-text
  "The message and data of the refusal (f) throws, as one string."
  [f]
  (try
    (f)
    "no refusal"
    (catch clojure.lang.ExceptionInfo e
      (str (ex-message e) " " (pr-str (ex-data e))))))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (fs/create-temp-dir {:prefix "briko-loopback-"})]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(def ^:private dummy-token "dummy-token-0123456789abcdefghijklmnop")

(def ^:private cfg (loopback/config {:host "127.0.0.1" :port 7270}))

(defn- request
  [headers]
  {:headers headers})

(defn- status
  [response]
  (:status response))

;; Configuration

(deftest config-accepts-loopback-binds
  (is (= #{"127.0.0.1:7270" "localhost:7270"} (:hosts cfg)))
  (is (= #{"http://127.0.0.1:7270" "http://localhost:7270"} (:origins cfg)))
  (is (= #{"[::1]:7270" "localhost:7270"} (:hosts (loopback/config {:host "::1" :port 7270}))))
  (is (= #{"[::1]:7270" "localhost:7270"} (:hosts (loopback/config {:host "[::1]" :port 7270}))))
  (is (= #{"[::1]:7270" "localhost:7270"} (:hosts (loopback/config {:host "0:0:0:0:0:0:0:1" :port 7270}))))
  (is (= #{"127.0.0.1:7270" "[::1]:7270" "localhost:7270"} (:hosts (loopback/config {:host "localhost" :port 7270}))))
  (is (= #{"127.0.0.2:7270" "localhost:7270"} (:hosts (loopback/config {:host "127.0.0.2" :port 7270}))))
  (is (= 1024 (:max-body-bytes (loopback/config {:host "127.0.0.1" :port 7270 :max-body-bytes 1024})))))

(deftest config-on-port-80-accepts-hosts-without-a-port
  (let [c (loopback/config {:host "127.0.0.1" :port 80})]
    (is (= #{"127.0.0.1:80" "localhost:80" "127.0.0.1" "localhost"} (:hosts c)))
    (is (contains? (:origins c) "http://localhost"))))

(deftest config-refuses-a-bind-that-is-not-loopback
  (doseq [host ["0.0.0.0" "::" "192.168.1.10" "example.com" "127.1" "127.0.0.01" "2130706433"
                "localhost." "127.0.0.1.evil.com" "" nil 7270]]
    (is (= ::loopback/not-loopback (refusal #(loopback/config {:host host :port 7270}))) (pr-str host))))

(deftest config-refuses-invalid-options
  (doseq [opts [{:host "127.0.0.1"}
                {:host "127.0.0.1" :port 0}
                {:host "127.0.0.1" :port 65536}
                {:host "127.0.0.1" :port "7270"}
                {:host "127.0.0.1" :port 7270 :max-body-bytes 0}
                {:host "127.0.0.1" :port 7270 :max-body-bytes Integer/MAX_VALUE}
                {:host "127.0.0.1" :port 7270 :token dummy-token}
                nil
                "127.0.0.1:7270"]]
    (is (= ::loopback/invalid-config (refusal #(loopback/config opts))) (pr-str opts))))

(deftest every-refusal-type-is-listed
  (is (loopback/refusal? (ex-info "x" {:type ::loopback/not-loopback})))
  (is (not (loopback/refusal? (ex-info "x" {:type ::secret/missing}))))
  (is (not (loopback/refusal? (ex-info "x" {})))))

;; Loopback literals

(deftest loopback-literal-judges-the-text-alone
  (doseq [h ["localhost" "LOCALHOST" "127.0.0.1" "127.255.255.255" "127.0.0.0" "::1" "[::1]"
             "[0:0:0:0:0:0:0:1]" "0::1"]]
    (is (loopback/loopback-literal? h) h))
  (doseq [h ["localhost." "localhost.evil" "127.1" "127.0.0.01" "127.0.0.256" "0x7f.1" "0x7f000001"
             "2130706433" "017700000001" "128.0.0.1" "::ffff:127.0.0.1"
             "127.0.0.1.evil.com" "evil.localhost" "lоcalhost" " localhost" "" nil 127]]
    (is (not (loopback/loopback-literal? h)) (pr-str h))))

;; Host

(deftest host-names-the-server
  (doseq [h ["127.0.0.1:7270" "localhost:7270" "LOCALHOST:7270" "LocalHost:7270"]]
    (is (nil? (loopback/host-refusal cfg (request {"host" h}))) h)))

(deftest host-lookalikes-are-refused
  (doseq [h [nil "" "127.0.0.1" "localhost" "127.0.0.1:7271" "127.0.0.1:" "[::1]:7270" "127.0.0.2:7270"
             "127.0.0.1.evil.com:7270" "localhost.evil:7270" "evil.localhost:7270" "localhost.:7270"
             "0x7f.1:7270" "0x7f000001:7270" "2130706433:7270" "017700000001:7270" "127.1:7270"
             "127.0.0.01:7270" "[0:0:0:0:0:0:0:1]:7270" "[::ffff:127.0.0.1]:7270"
             "user@127.0.0.1:7270" "127.0.0.1:07270" "127.0.0.1:+7270" "127.0.0.1:7270.0"
             " 127.0.0.1:7270" "127.0.0.1:7270 " "127.0.0.1:7270\r\n" "127.0.0.1:7270,127.0.0.1:7270"
             "evil.com:7270" "lоcalhost:7270" "localhost:7270/"]]
    (is (= 421 (status (loopback/host-refusal cfg (request {"host" h})))) (pr-str h))))

(deftest host-on-an-ipv6-bind
  (let [c (loopback/config {:host "::1" :port 7270})]
    (is (nil? (loopback/host-refusal c (request {"host" "[::1]:7270"}))))
    (is (nil? (loopback/host-refusal c (request {"host" "localhost:7270"}))))
    (doseq [h ["127.0.0.1:7270" "[::1]" "::1:7270" "[::1]:7271" "[::1]7270"]]
      (is (= 421 (status (loopback/host-refusal c (request {"host" h})))) h))))

(deftest host-on-a-localhost-bind-accepts-both-literals
  (let [c (loopback/config {:host "localhost" :port 7270})]
    (doseq [h ["127.0.0.1:7270" "[::1]:7270" "localhost:7270"]]
      (is (nil? (loopback/host-refusal c (request {"host" h}))) h))
    (is (= 421 (status (loopback/host-refusal c (request {"host" "127.0.0.2:7270"})))))))

(deftest host-on-port-80-may-leave-the-port-out
  (let [c (loopback/config {:host "127.0.0.1" :port 80})]
    (doseq [h ["127.0.0.1" "localhost" "127.0.0.1:80" "localhost:80"]]
      (is (nil? (loopback/host-refusal c (request {"host" h}))) h))
    (is (= 421 (status (loopback/host-refusal c (request {"host" "127.0.0.1:8080"})))))))

;; Origin

(deftest origin-when-present-must-be-the-servers-own
  (is (nil? (loopback/origin-refusal cfg (request {}))))
  (doseq [o ["http://127.0.0.1:7270" "http://localhost:7270" "HTTP://LOCALHOST:7270"]]
    (is (nil? (loopback/origin-refusal cfg (request {"origin" o}))) o))
  (doseq [o ["null" "" "https://127.0.0.1:7270" "http://127.0.0.1:7271" "http://127.0.0.1"
             "http://127.0.0.1:7270/" "http://[::1]:7270" "http://evil.example"
             "http://127.0.0.1.evil.com:7270" "http://localhost.:7270" "file://"]]
    (is (= 403 (status (loopback/origin-refusal cfg (request {"origin" o})))) o)))

(deftest origin-may-be-required
  (is (= 403 (status (loopback/origin-refusal cfg (request {}) {:required? true}))))
  (is (nil? (loopback/origin-refusal cfg (request {"origin" "http://127.0.0.1:7270"}) {:required? true}))))

;; Content-Length

(deftest length-is-checked-before-the-body
  (is (nil? (loopback/length-refusal 10 (request {}))))
  (doseq [l ["0" "10" "0010"]]
    (is (nil? (loopback/length-refusal 10 (request {"content-length" l}))) l))
  (doseq [l ["11" "1000000" "9223372036854775808" "99999999999999999999999999"]]
    (is (= 413 (status (loopback/length-refusal 10 (request {"content-length" l})))) l))
  (doseq [l ["" "-1" "+1" "1.0" "abc" "1, 1" " 1" "0x10"]]
    (is (= 400 (status (loopback/length-refusal 10 (request {"content-length" l})))) l)))

;; guard

(deftest guard-applies-host-origin-and-length-in-that-order
  (let [c (loopback/config {:host "127.0.0.1" :port 7270 :max-body-bytes 10})
        ok {"host" "127.0.0.1:7270"}]
    (is (nil? (loopback/guard c (request ok))))
    (is (nil? (loopback/guard c (request (assoc ok "origin" "http://127.0.0.1:7270" "content-length" "10")))))
    (is (= 421 (status (loopback/guard c (request {"host" "evil.example:7270" "origin" "http://evil.example"
                                                   "content-length" "99"})))))
    (is (= 403 (status (loopback/guard c (request (assoc ok "origin" "http://evil.example" "content-length" "99"))))))
    (is (= 413 (status (loopback/guard c (request (assoc ok "content-length" "11"))))))
    (is (= 400 (status (loopback/guard c (request (assoc ok "content-length" "x"))))))))

(deftest guard-without-a-body-limit-ignores-the-length
  (is (nil? (loopback/guard cfg (request {"host" "localhost:7270" "content-length" "99999999"})))))

;; Tokens

(deftest token-trims-and-checks-the-text
  (is (= dummy-token (loopback/token dummy-token)))
  (is (= dummy-token (loopback/token (str "  " dummy-token "\n"))))
  (is (= (str dummy-token "==") (loopback/token (str dummy-token "=="))))
  (is (= (str/join (repeat 32 "a")) (loopback/token (str/join (repeat 32 "a")))))
  (doseq [t [nil "" (str/join (repeat 31 "a")) (str dummy-token " x") (str dummy-token "\nsecond")
             (str dummy-token "=x") (str "=" dummy-token) (str dummy-token "é") 42]]
    (is (= ::loopback/invalid-token (refusal #(loopback/token t))) (pr-str t))))

(deftest a-token-refusal-never-carries-the-text
  (let [text (str dummy-token " with a space")]
    (is (not (str/includes? (refusal-text #(loopback/token text)) "dummy-token")))))

(defn- write-token!
  [dir n content perms]
  (let [p (fs/path dir n)]
    (spit (str p) content)
    (fs/set-posix-file-permissions p perms)
    (str p)))

(deftest read-token-file-reads-an-owner-only-file
  (with-temp-dir [dir]
    (is (= dummy-token (loopback/read-token-file (write-token! dir "t" (str dummy-token "\n") "rw-------"))))
    (is (= dummy-token (loopback/read-token-file (write-token! dir "r" (str dummy-token "\nlogin: x\n") "r--------"))))
    (is (= dummy-token (loopback/read-token-file (fs/path dir "t"))) "a Path works as well as a string")))

(deftest read-token-file-refuses-a-file-others-can-reach
  (with-temp-dir [dir]
    (doseq [perms ["rw-r-----" "rw----r--" "rw-rw-rw-" "rw------x" "rw---x---"]]
      (let [p (write-token! dir (str "t" perms) dummy-token perms)]
        (is (= ::loopback/insecure-token-file (refusal #(loopback/read-token-file p))) perms)
        (is (not (str/includes? (refusal-text #(loopback/read-token-file p)) "dummy-token")))))))

(deftest read-token-file-judges-the-target-of-a-link
  (with-temp-dir [dir]
    (let [target (write-token! dir "target" dummy-token "rw-r--r--")
          link (fs/create-sym-link (fs/path dir "link") target)]
      (is (= ::loopback/insecure-token-file (refusal #(loopback/read-token-file link)))))))

(deftest read-token-file-passes-on-the-refusals-of-secret
  (with-temp-dir [dir]
    (is (= ::secret/missing (refusal #(loopback/read-token-file (fs/path dir "absent")))))
    (is (= ::secret/empty (refusal #(loopback/read-token-file (write-token! dir "e" "\n" "rw-------")))))
    (is (= ::secret/not-a-file (refusal #(loopback/read-token-file dir))) "a directory")
    (let [short-file (write-token! dir "s" "short-dummy\n" "rw-------")]
      (is (= ::loopback/invalid-token (refusal #(loopback/read-token-file short-file))))
      (is (not (str/includes? (refusal-text #(loopback/read-token-file short-file)) "short-dummy"))))))

(deftest token-matches-only-the-bearer-credential
  (is (true? (loopback/token-matches? dummy-token (str "Bearer " dummy-token))))
  (is (true? (loopback/token-matches? dummy-token (str "bearer " dummy-token))) "the scheme ignores case")
  (is (true? (loopback/token-matches? dummy-token (str "BEARER  " dummy-token))))
  (doseq [a [nil "" "Bearer" "Bearer " dummy-token (str "Basic " dummy-token) (str "Bearer" dummy-token)
             (str "Bearer " dummy-token "x") (str "Bearer " (subs dummy-token 1)) (str "Bearer " dummy-token " ")
             (str "Bearer " (str/upper-case dummy-token)) (str " Bearer " dummy-token)
             (str "Bearer " dummy-token ", Bearer " dummy-token)]]
    (is (false? (loopback/token-matches? dummy-token a)) (pr-str a))))

(deftest token-matches-refuses-an-invalid-expected-token
  (doseq [t [nil "" "short" (str dummy-token " x")]]
    (is (= ::loopback/invalid-token (refusal #(loopback/token-matches? t "Bearer "))) (pr-str t))))

(deftest bearer-refusal-answers-401-with-a-challenge
  (is (nil? (loopback/bearer-refusal dummy-token (request {"authorization" (str "Bearer " dummy-token)}))))
  (let [r (loopback/bearer-refusal dummy-token (request {"authorization" "Bearer wrong"}))]
    (is (= 401 (status r)))
    (is (= "Bearer" (get-in r [:headers "WWW-Authenticate"]))))
  (is (= 401 (status (loopback/bearer-refusal dummy-token (request {}))))))

;; Bodies

(defn- stream
  ^ByteArrayInputStream [n]
  (ByteArrayInputStream. (byte-array n (byte 65))))

(deftest read-body-reads-within-the-limit
  (is (zero? (alength (loopback/read-body nil 10))))
  (is (zero? (alength (loopback/read-body (stream 0) 0))))
  (is (= 9 (alength (loopback/read-body (stream 9) 10))))
  (is (= 10 (alength (loopback/read-body (stream 10) 10)))))

(deftest read-body-refuses-a-longer-body-reading-one-byte-past-the-limit
  (let [in (stream 100)]
    (is (nil? (loopback/read-body in 10)))
    (is (= 89 (.available in)) "only max-bytes + 1 bytes were read"))
  (is (nil? (loopback/read-body (stream 1) 0))))

(deftest read-body-refuses-an-invalid-limit
  (doseq [m [-1 Integer/MAX_VALUE 1.5 nil "10"]]
    (is (= ::loopback/invalid-config (refusal #(loopback/read-body (stream 1) m))) (pr-str m))))

;; Refusal responses

(deftest refusals-are-plain-text-with-nosniff
  (doseq [[k r] loopback/refusals]
    (is (= "text/plain; charset=utf-8" (get-in r [:headers "Content-Type"])) k)
    (is (= "nosniff" (get-in r [:headers "X-Content-Type-Options"])) k)
    (is (str/ends-with? (:body r) "\n") k))
  (is (= {:host 421 :origin 403 :bearer 401 :too-large 413 :bad-length 400}
         (update-vals loopback/refusals :status))))

(deftest no-refusal-echoes-the-request
  (let [marker "zq-marker-7f3a"
        c (loopback/config {:host "127.0.0.1" :port 7270 :max-body-bytes 10})
        hostile {"host" (str marker ".example:7270")
                 "origin" (str "http://" marker)
                 "authorization" (str "Bearer " marker)
                 "content-length" (str "1" marker)}
        responses [(loopback/guard c (request hostile))
                   (loopback/origin-refusal c (request hostile))
                   (loopback/length-refusal 10 (request hostile))
                   (loopback/length-refusal 10 (request {"content-length" "99999"}))
                   (loopback/bearer-refusal dummy-token (request hostile))]]
    (testing "every check refused"
      (is (every? some? responses)))
    (doseq [r responses]
      (is (not (str/includes? (pr-str r) marker)) (pr-str r))
      (is (not (str/includes? (pr-str r) dummy-token))))))
