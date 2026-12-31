;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-response-hook-test
  "The :on-response option of briko.http: what it sees, when it runs and
   how far it can lower the body limit."
  (:require [babashka.fs :as fs]
            [briko.http :as http]
            [briko.http.fake-server :as fake-server]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io ByteArrayOutputStream OutputStream)
           (java.nio.charset StandardCharsets)
           (java.util.zip GZIPOutputStream)))

(defn- refusal
  "The refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal
       (catch clojure.lang.ExceptionInfo e e)))

(defn- write!
  [^OutputStream out ^String s]
  (.write out (.getBytes s StandardCharsets/UTF_8))
  (.flush out))

(defn- gzip
  ^bytes [^String s]
  (let [out (ByteArrayOutputStream.)]
    (with-open [z (GZIPOutputStream. out)]
      (.write z (.getBytes s StandardCharsets/UTF_8)))
    (.toByteArray out)))

(defn- body-after-hook
  "A script that sends the headers and holds the body back until the
   promise seen is delivered, so a request whose hook ran later would
   never see the body."
  [seen]
  {:write (fn [out]
            (write! out "HTTP/1.1 200 OK\r\nX-Mark: a\r\nConnection: close\r\n\r\n")
            (when (deref seen 5000 nil)
              (write! out "body\n")))})

(deftest the-hook-runs-before-the-body-in-every-mode
  (let [dir (fs/create-temp-dir)
        file (str (fs/path dir "body"))]
    (try
      (doseq [[as wanted] {:text "body\n" :lines ["body"] :bytes "body\n" {:file file} "body\n"}]
        (testing (str as)
          (let [seen (promise)
                calling (Thread/currentThread)]
            (fake-server/with-server
              (fn [_] (body-after-hook seen))
              (fn [{:keys [url]}]
                (let [r (http/request :get (str url "/x")
                                      {:as as :timeout-ms 8000
                                       :on-response (fn [answer]
                                                      (deliver seen [answer (identical? calling (Thread/currentThread))])
                                                      nil)})
                      [answer same-thread?] @seen
                      body (:body r)]
                  (is (= #{:status :headers :url} (set (keys answer))))
                  (is (= 200 (:status answer)))
                  (is (= ["a"] (get-in answer [:headers "x-mark"])))
                  (is (= (str url "/x") (:url answer)))
                  (is same-thread?)
                  (is (= wanted (cond (bytes? body) (String. ^bytes body)
                                      (map? as) (slurp file)
                                      :else body)))))))))
      (finally (fs/delete-tree dir)))))

(deftest the-hook-sees-only-the-answer-after-the-redirects
  (fake-server/with-server
    (fn [{:keys [path]}]
      (if (= "/a" path)
        {:status 302 :headers {"Location" "/b"}}
        {:body "end"}))
    (fn [{:keys [url]}]
      (let [seen (atom [])]
        (is (= "end" (:body (http/request :get (str url "/a")
                                          {:as :text :max-redirects 1
                                           :on-response #(do (swap! seen conj (select-keys % [:status :url])) nil)}))))
        (is (= [{:status 200 :url (str url "/b")}] @seen))))))

(deftest the-hook-sees-the-headers-as-sent-when-the-body-is-decoded
  (fake-server/with-server
    {:headers {"Content-Encoding" "gzip"} :body (gzip (str/join (repeat 2000 "a")))}
    (fn [{:keys [url]}]
      (let [seen (atom nil)
            ask (fn [answer] (http/request :get url {:as :text :decompress? true
                                                     :on-response #(do (reset! seen (:headers %)) answer)}))
            r (ask nil)]
        (is (= 2000 (count (:body r))))
        (is (= ["gzip"] (get @seen "content-encoding")))
        (is (not (contains? (:headers r) "content-encoding")))
        (is (= ::http/too-large (:type (ex-data (refusal #(ask {:max-bytes 500})))))
            "the lowered limit bounds the decoded bytes")))))

(deftest the-hook-lowers-the-limit-and-never-raises-it
  (doseq [[what script] {"a stated length" {:body "0123456789"}
                         "an error body" {:status 500 :body "0123456789"}
                         "chunks" {:chunks ["01234" "56789"] :chunked? true}}
          as [:text :lines]]
    (testing (str what " " as)
      (fake-server/with-server script
        (fn [{:keys [url]}]
          (let [ask (fn [answer opts] (http/request :get url (merge {:as as :on-response (constantly answer)} opts)))
                e (refusal #(ask {:max-bytes 9} {}))]
            (is (= ::http/too-large (:type (ex-data e))))
            (is (= 9 (:limit (ex-data e))))
            (is (map? (ask {:max-bytes 10} {})))
            (is (= ::http/too-large (:type (ex-data (refusal #(ask {:max-bytes 100} {:max-bytes 9}))))))))))))

(deftest a-failing-hook-refuses-the-request
  (fake-server/with-server {:headers {"X-Secret" "s3cret"} :body "body"}
    (fn [{:keys [url]}]
      (doseq [hook [(fn [r] (throw (ex-info (str r) {})))
                    (fn [_] (throw (StackOverflowError.)))
                    (constantly true)
                    (constantly {})
                    (constantly {:max-bytes 0})
                    (constantly {:max-bytes "9"})
                    (constantly {:max-bytes 9 :other 1})]]
        (let [e (refusal #(http/request :get url {:on-response hook}))]
          (is (http/refusal? e))
          (is (= ::http/on-response-failed (:type (ex-data e))))
          (is (nil? (ex-cause e)))
          (is (not (str/includes? (str (ex-message e) (ex-data e)) "s3cret"))))))))

(deftest the-options-are-checked
  (is (= ::http/invalid-options (:type (ex-data (refusal #(http/request :get "http://127.0.0.1:1" {:on-response 1}))))))
  (is (= ::http/invalid-options
         (:type (ex-data (refusal #(http/request :get "http://127.0.0.1:1" {:as :lines :on-malformed :drop}))))))
  (is (= ::http/invalid-options
         (:type (ex-data (refusal #(http/request :get "http://127.0.0.1:1" {:on-malformed :refuse})))))
      "it applies only to :as :lines"))
