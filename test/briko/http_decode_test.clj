;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-decode-test
  (:require [babashka.fs :as fs]
            [briko.http :as http]
            [briko.http-fixture :as f :refer [with-server]]
            [briko.http.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io ByteArrayOutputStream)
           (java.util Arrays)
           (java.util.zip DeflaterOutputStream GZIPOutputStream)))

(defn- gzip
  "bs compressed as one gzip member."
  ^bytes [^bytes bs]
  (let [out (ByteArrayOutputStream.)]
    (with-open [g (GZIPOutputStream. out)] (.write g bs))
    (.toByteArray out)))

(defn- deflate
  "bs compressed in the zlib format."
  ^bytes [^bytes bs]
  (let [out (ByteArrayOutputStream.)]
    (with-open [d (DeflaterOutputStream. out)] (.write d bs))
    (.toByteArray out)))

(defn- utf-8
  "The UTF-8 bytes of s."
  ^bytes [^String s]
  (.getBytes s "UTF-8"))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- fetch
  "The answer to a GET whose response is the fake response, decoding,
   with opts."
  [response opts]
  (http/request :get "https://api.example.org/x"
                (merge {:transport (fake/transport [] {:unmatched response}) :decompress? true} opts)))

(defmacro ^:private with-temp-dir
  "Runs body with sym bound to a new temporary directory, deleted afterwards."
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-http-decode-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(deftest gzip-and-deflate-bodies-are-decoded
  (doseq [[encoding encode] [["gzip" gzip] ["x-gzip" gzip] ["deflate" deflate] ["GZIP " gzip]]]
    (testing encoding
      (let [r (fetch {:headers {"Content-Encoding" encoding "Content-Length" "99"} :body (encode (utf-8 "grüße"))}
                     {:as :text})]
        (is (= "grüße" (:body r)))
        (is (= {} (:headers r)) "the headers describing the encoded bytes are dropped")))))

(deftest decoding-applies-in-every-body-mode
  (with-temp-dir [dir]
    (let [body (gzip (utf-8 "one\ntwo\n"))
          response {:headers {"content-encoding" "gzip"} :body body}
          target (str dir "/out")]
      (is (= "one\ntwo\n" (String. ^bytes (:body (fetch response {})) "UTF-8")))
      (is (= ["one" "two"] (:body (fetch response {:as :lines}))))
      (fetch response {:as {:file target}})
      (is (= "one\ntwo\n" (slurp target))))))

(deftest an-identity-or-missing-encoding-is-left-alone
  (doseq [headers [{} {"content-encoding" "identity"} {"content-encoding" ""}]]
    (is (= "plain" (:body (fetch {:headers headers :body "plain"} {:as :text}))))))

(deftest without-decompress-the-body-arrives-encoded
  (let [body (gzip (utf-8 "raw"))
        r (fetch {:headers {"content-encoding" "gzip"} :body body} {:decompress? false})]
    (is (Arrays/equals body ^bytes (:body r)))
    (is (= ["gzip"] (get-in r [:headers "content-encoding"])))))

(deftest the-limit-bounds-the-decoded-bytes
  (let [bomb (gzip (byte-array 100000))]
    (is (< (alength bomb) 1000) "control: the compressed body is under the limit")
    (is (= ::http/too-large (refusal #(fetch {:headers {"content-encoding" "gzip"} :body bomb} {:max-bytes 1000}))))
    (is (= 1000 (count (:body (fetch {:headers {"content-encoding" "gzip"} :body (gzip (byte-array 1000))}
                                     {:max-bytes 1000}))))
        "a decoded body at the limit is read whole")))

(deftest the-limit-bounds-the-received-bytes
  (let [empty-member (gzip (byte-array 0))
        stream (byte-array (mapcat seq (repeat 200 empty-member)))]
    (is (= ::http/too-large (refusal #(fetch {:headers {"content-encoding" "gzip"} :body stream} {:max-bytes 1000})))
        "empty gzip members decode to nothing but still count")))

(deftest a-stated-length-over-the-limit-is-refused-before-decoding
  (is (= ::http/too-large
         (refusal #(fetch {:headers {"content-encoding" "gzip" "content-length" "5000"} :body (gzip (byte-array 10))}
                          {:max-bytes 4096})))))

(deftest bodies-that-do-not-decode-are-refused
  (doseq [[label response] [["not gzip" {:headers {"content-encoding" "gzip"} :body "plain text"}]
                            ["not zlib" {:headers {"content-encoding" "deflate"} :body "plain text"}]
                            ["a zlib preset dictionary" {:headers {"content-encoding" "deflate"}
                                                         :body (byte-array (map unchecked-byte [0x78 0xBB 0 0 0 1 0x4b 0x04 0 0 0 0]))}]
                            ["cut short" {:headers {"content-encoding" "gzip"}
                                          :body (let [g (gzip (utf-8 (str/join (repeat 500 "abc"))))]
                                                  (Arrays/copyOf g (quot (alength g) 2)))}]
                            ["an encoding never asked for" {:headers {"content-encoding" "br"} :body "x"}]
                            ["two encodings" {:headers {"content-encoding" "gzip, gzip"} :body "x"}]]]
    (testing label
      (is (= ::http/bad-encoding (refusal #(fetch response {})))))))

(deftest a-broken-connection-under-the-decoder-is-not-a-bad-encoding
  (let [g (gzip (utf-8 (str/join (repeat 500 "abc"))))]
    (is (= ::http/failed
           (refusal #(fetch {:headers {"content-encoding" "gzip"}
                             :body (fake/partial-body (Arrays/copyOf g (quot (alength g) 2)))}
                            {}))))
    (is (= ::http/timeout
           (refusal #(fetch {:headers {"content-encoding" "gzip"}
                             :body (fake/partial-body (Arrays/copyOf g (quot (alength g) 2)) ::http/timeout)}
                            {}))))))

(deftest a-non-2xx-file-answer-is-not-decoded
  (with-temp-dir [dir]
    (let [r (fetch {:status 404 :headers {"content-encoding" "br"} :body "x"} {:as {:file (str dir "/out")}})]
      (is (= 404 (:status r)))
      (is (nil? (:body r))))))

(deftest a-head-answer-is-not-decoded
  (is (= 200 (:status (http/request :head "https://api.example.org/x"
                                    {:transport (fake/transport [] {:unmatched {:headers {"content-encoding" "br"}}})
                                     :decompress? true})))))

(deftest decompress-asks-for-gzip-and-deflate-unless-the-caller-names-an-encoding
  (let [t (fake/transport [] {:unmatched {}})]
    (http/request :get "https://api.example.org/x" {:transport t :decompress? true})
    (http/request :get "https://api.example.org/x" {:transport t :decompress? true :headers {"accept-encoding" "identity"}})
    (http/request :get "https://api.example.org/x" {:transport t})
    (is (= [{"Accept-Encoding" "gzip, deflate"} {"accept-encoding" "identity"} {}]
           (mapv :headers (fake/calls t))))))

(deftest decompress-must-be-a-boolean
  (is (= ::http/invalid-options (refusal #(http/request :get "https://api.example.org/x" {:decompress? "yes"})))))

(deftest the-real-transport-asks-for-and-decodes-gzip
  (with-server [s (f/start! (fn [req out]
                              (let [body (gzip (utf-8 "over the wire"))]
                                (f/write! out (str "HTTP/1.1 200 OK\r\nContent-Encoding: gzip\r\nContent-Length: "
                                                   (alength body) "\r\nConnection: close\r\n\r\n"))
                                (f/write! out body)
                                (is (= "gzip, deflate" (get-in req [:headers "accept-encoding"])))))
                            {})]
    (let [r (http/request :get (:base s) {:decompress? true :as :text})]
      (is (= "over the wire" (:body r)))
      (is (nil? (get-in r [:headers "content-encoding"]))))))

(deftest redacted-url-keeps-only-what-a-refusal-may-name
  (is (= "https://api.example.org:8443/a/b" (http/redacted-url "https://user:pw@api.example.org:8443/a/b?token=x#f")))
  (is (= "https://api.example.org/a" (http/redacted-url "https://api.example.org/a?q=1")))
  (is (nil? (http/redacted-url "not a url")))
  (is (nil? (http/redacted-url "https://exa mple.org/"))))
