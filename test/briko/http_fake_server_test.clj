;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-fake-server-test
  "briko.http.fake-server, driven by briko.http over real loopback
   sockets and by raw sockets where a client would hide what the server
   sent."
  (:require [briko.http :as http]
            [briko.http-fixture :as fixture]
            [briko.http.fake-server :as fs]
            [briko.net :as net]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]])
  (:import (java.io InputStream OutputStream)
           (java.net InetSocketAddress Socket)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(defn- refusal [f]
  (try (f) :none (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- raw-exchange
  "Sends the bytes of text to port and returns everything the server
   sends until it closes, as text, within timeout-ms."
  [port ^String text timeout-ms]
  (with-open [s (Socket.)]
    (.connect s (InetSocketAddress. "127.0.0.1" (int port)) 1000)
    (.setSoTimeout s (int timeout-ms))
    (let [^OutputStream out (.getOutputStream s)]
      (.write out (.getBytes text StandardCharsets/ISO_8859_1))
      (.flush out))
    (let [^InputStream in (.getInputStream s)]
      (String. (.readAllBytes in) StandardCharsets/ISO_8859_1))))

(deftest a-request-is-answered-and-recorded
  (fs/with-server
    (fn [req] {:status 201 :headers {"X-Seen" (:path req)} :body (str "hello " (:body req))})
    (fn [{:keys [url host] :as server}]
      (is (= "127.0.0.1" host))
      (is (str/starts-with? url "http://127.0.0.1:"))
      (let [resp (http/request :post (str url "/items?a=1&b=2") {:body "café" :headers {"X-A" "one"} :as :text})]
        (is (= 201 (:status resp)))
        (is (= "hello café" (:body resp)))
        (is (= ["/items"] (get-in resp [:headers "x-seen"]))))
      (let [[req] (fs/requests server)]
        (is (= "POST" (:method req)))
        (is (= "/items" (:path req)))
        (is (= "a=1&b=2" (:query req)))
        (is (= "one" (get-in req [:headers "x-a"])))
        (is (= "café" (:body req)))
        (is (= [99 97 102 -61 -87] (vec (:body-bytes req))))))))

(deftest a-constant-response-answers-every-request
  (fs/with-server {:status 404 :body "gone"}
    (fn [{:keys [url] :as server}]
      (is (= 404 (:status (http/request :get (str url "/a")))))
      (is (= 404 (:status (http/request :get (str url "/b")))))
      (is (= ["/a" "/b"] (mapv :path (fs/requests server)))))))

(deftest repeated-headers-and-a-chunked-request-body-are-read
  (fs/with-server {:status 204}
    (fn [{:keys [port] :as server}]
      (raw-exchange port (str "POST /c HTTP/1.1\r\nHost: x\r\nX-R: 1\r\nx-r: 2\r\nTransfer-Encoding: chunked\r\n\r\n"
                              "3\r\nabc\r\n2;ext=1\r\nde\r\n0\r\n\r\n")
                    2000)
      (let [[req] (fs/requests server)]
        (is (= "1, 2" (get-in req [:headers "x-r"])))
        (is (= "abcde" (:body req)))))))

(deftest a-request-beyond-the-bounds-is-refused-and-not-recorded
  (fs/with-server {:status 200} {:max-body-bytes 10}
    (fn [{:keys [port] :as server}]
      (is (str/starts-with? (raw-exchange port "POST / HTTP/1.1\r\nContent-Length: 11\r\n\r\n01234567890" 2000)
                            "HTTP/1.1 413"))
      (is (str/starts-with? (raw-exchange port (str "GET / HTTP/1.1\r\nX: " (str/join (repeat 70000 "a")) "\r\n\r\n") 2000)
                            "HTTP/1.1 431"))
      (is (str/starts-with? (raw-exchange port (str "GET / HTTP/1.1\r\n" (str/join (repeat 101 "X: 1\r\n")) "\r\n") 2000)
                            "HTTP/1.1 431"))
      (is (str/starts-with? (raw-exchange port "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n" 2000)
                            "HTTP/1.1 400"))
      (is (empty? (fs/requests server))))))

(deftest chunks-drip-at-their-pace-and-the-deadline-cuts-them-off
  (fs/with-server {:status 200 :headers {"Content-Length" "3"} :chunks ["a" "b" "c"] :pause-ms 400}
    (fn [{:keys [url]}]
      (is (= ::http/timeout (refusal #(http/request :get url {:timeout-ms 500}))))
      (is (= "abc" (:body (http/request :get url {:timeout-ms 5000 :as :text})))))))

(deftest a-chunked-response-is-framed
  (fs/with-server {:status 200 :chunks ["one " "two"] :chunked? true}
    (fn [{:keys [url port]}]
      (is (= "one two" (:body (http/request :get url {:as :text}))))
      (let [raw (raw-exchange port "GET / HTTP/1.1\r\n\r\n" 2000)]
        (is (str/includes? raw "Transfer-Encoding: chunked"))
        (is (str/ends-with? raw "4\r\none \r\n3\r\ntwo\r\n0\r\n\r\n"))))))

(deftest a-body-without-length-ends-with-the-connection
  (fs/with-server {:status 200 :chunks ["x" "y"]}
    (fn [{:keys [url]}]
      (is (= "xy" (:body (http/request :get url {:as :text})))))))

(deftest a-silent-response-reads-the-request-and-never-answers
  (fs/with-server {:silent? true}
    (fn [{:keys [url] :as server}]
      (let [start (System/nanoTime)]
        (is (= ::http/timeout (refusal #(http/request :get url {:timeout-ms 300}))))
        (is (< (/ (- (System/nanoTime) start) 1e6) 3000)))
      (is (= 1 (count (fs/requests server)))))))

(deftest a-silent-server-never-reads
  (fs/with-server {:status 200} {:silent? true}
    (fn [{:keys [url] :as server}]
      (is (= ::http/idle-timeout (refusal #(http/request :get url {:idle-timeout-ms 200 :timeout-ms 3000}))))
      (is (empty? (fs/requests server))))))

(deftest a-reset-response-fails-the-request
  (fs/with-server {:reset? true}
    (fn [{:keys [url]}]
      (is (contains? #{::http/failed ::http/connect-failed} (refusal #(http/request :get url {:timeout-ms 3000})))))))

(deftest a-write-response-sends-exactly-its-bytes
  (fs/with-server {:write (fn [^OutputStream out]
                            (.write out (.getBytes "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" StandardCharsets/ISO_8859_1)))}
    (fn [{:keys [port]}]
      (is (= "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" (raw-exchange port "GET / HTTP/1.1\r\n\r\n" 2000))))))

(deftest a-hold-keeps-the-connection-open-after-the-response
  (fs/with-server {:status 200 :chunks ["partial"] :hold-ms 5000}
    (fn [{:keys [url]}]
      (let [start (System/nanoTime)]
        (is (= ::http/timeout (refusal #(http/request :get url {:timeout-ms 400}))))
        (is (< (/ (- (System/nanoTime) start) 1e6) 3000))))))

(deftest stopping-releases-the-port-and-ends-held-connections
  (let [server (fs/start! {:silent? true})
        port (:port server)
        f (future (refusal #(http/request :get (:url server) {:timeout-ms 10000})))]
    (Thread/sleep 200)
    (fs/stop! server)
    (fs/stop! server)
    (is (not= :none (deref f 5000 ::still-waiting)))
    (is (= :free (net/bindable port)))))

(deftest with-server-stops-when-f-throws
  (let [seen (atom nil)]
    (is (thrown? clojure.lang.ExceptionInfo
                 (fs/with-server {:status 200}
                   (fn [server] (reset! seen server) (throw (ex-info "boom" {}))))))
    (is (= :free (net/bindable (:port @seen))))))

(deftest connections-beyond-the-bound-are-closed-at-once
  (fs/with-server {:silent? true} {:max-connections 1}
    (fn [{:keys [port url]}]
      (let [held (future (refusal #(http/request :get url {:timeout-ms 3000})))]
        (Thread/sleep 200)
        (is (str/blank? (raw-exchange port "GET / HTTP/1.1\r\n\r\n" 2000)))
        @held))))

(deftest tls-answers-with-the-callers-certificate-and-records-sni
  (let [ctx (#'fixture/server-context :forge)]
    (fs/with-server {:status 200 :body "secure"} {:ssl-context ctx}
      (fn [{:keys [url port] :as server}]
        (is (str/starts-with? url "https://127.0.0.1:"))
        (is (= "secure" (:body (http/request :get "https://forge.briko.test/x"
                                             {:connect-to {:host "127.0.0.1" :port port}
                                              :ssl-context (http/trust-context (fixture/certificate-pem :forge))
                                              :as :text}))))
        (is (= "forge.briko.test" (:sni (first (fs/requests server)))))))))

(deftest a-stalled-handshake-times-the-client-out
  (fs/with-server {:status 200} {:ssl-context (#'fixture/server-context :localhost) :stall-handshake? true}
    (fn [{:keys [url]}]
      (is (contains? #{::http/timeout ::http/connect-timeout ::http/tls-failed}
                     (refusal #(http/request :get url {:timeout-ms 500 :connect-timeout-ms 400})))))))

(deftest tls-connections-count-once-and-are-released
  (let [ctx (#'fixture/server-context :localhost)
        trust (http/trust-context (fixture/certificate-pem :localhost))]
    (fs/with-server {:status 200} {:ssl-context ctx :max-connections 2}
      (fn [{:keys [url]}]
        (is (= (repeat 6 200)
               (for [_ (range 6)]
                 (try (:status (http/request :get url {:ssl-context trust :timeout-ms 3000}))
                      (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))))

(deftest a-tls-connection-is-reset-and-ended-through-its-plain-socket
  (let [ctx (#'fixture/server-context :localhost)
        trust (http/trust-context (fixture/certificate-pem :localhost))]
    (fs/with-server {:reset? true} {:ssl-context ctx}
      (fn [{:keys [url]}]
        (is (contains? #{::http/failed ::http/connect-failed ::http/tls-failed}
                       (refusal #(http/request :get url {:ssl-context trust :timeout-ms 3000}))))))
    (let [server (fs/start! {:silent? true} {:ssl-context ctx})
          held (future (refusal #(http/request :get (:url server) {:ssl-context trust :timeout-ms 10000})))]
      (try (is (= 1 (loop [tries 100]
                      (let [n (count (fs/requests server))]
                        (if (or (pos? n) (zero? tries)) n (do (Thread/sleep 20) (recur (dec tries))))))))
           (finally (fs/stop! server)))
      (is (not (contains? #{:none ::still-waiting} (deref held 5000 ::still-waiting))))
      (is (= :free (net/bindable (:port server)))))))

(deftest only-loopback-addresses-are-bound
  (doseq [bind ["0.0.0.0" "::" "localhost" "10.0.0.1" "example.org" ""]]
    (is (= ::fs/invalid-arguments (refusal #(fs/start! {:status 200} {:bind bind}))) bind))
  (if-let [server (try (fs/start! {:status 200} {:bind "::1"}) (catch Exception _ nil))]
    (try (is (= "[0:0:0:0:0:0:0:1]" (:host server)))
         (is (= 200 (:status (http/request :get (:url server)))))
         (finally (fs/stop! server)))
    (do (println "SKIPPED only-loopback-addresses-are-bound: ::1 cannot be bound")
        (is (thrown? Exception (fs/start! {:status 200} {:bind "::1"}))))))

(deftest invalid-options-are-refused
  (doseq [[respond opts] [["200" nil] [{:status 200} {:port 80}] [{:status 200} {:ssl-context "tls"}]
                          [{:status 200} {:stall-handshake? true}] [{:status 200} {:max-body-bytes 0}]
                          [{:status 200} {:max-connections -1}] [{:status 200} []]]]
    (is (= ::fs/invalid-arguments (refusal #(fs/start! respond opts))) (pr-str [respond opts]))))
