;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-transport-test
  "The real transport and the fake answer the same request with results
   of the same shape and refuse it with the same :type."
  (:require [babashka.fs :as fs]
            [briko.http :as http]
            [briko.http-fixture :as f :refer [with-server]]
            [briko.http.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defmacro ^:private with-temp-dir
  "Runs body with sym bound to a new temporary directory, deleted afterwards."
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-http-transport-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- outcome
  "The result of (f) as the keys of its answer and the keys of each
   header value, or [:refused type] when it throws a refusal."
  [f]
  (try
    (let [r (f)]
      {:keys (set (keys r)) :status (:status r) :body-type (type (:body r))})
    (catch clojure.lang.ExceptionInfo e
      [:refused (:type (ex-data e))])))

(defn- served
  "A fixture handler answering status with headers and body on every path."
  [status headers body]
  (fn [_ out] (f/respond! out status headers body)))

(defn- chunked
  "A fixture handler answering 200 with body in chunked encoding, without
   a Content-Length."
  [^String body]
  (fn [_ out]
    (let [bs (.getBytes body "UTF-8")]
      (f/write! out (str "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n"
                         (Integer/toHexString (alength bs)) "\r\n"))
      (f/write! out bs)
      (f/write! out "\r\n0\r\n\r\n"))))

(defn- same-outcome
  "Asserts that a request with method and opts answers alike from the
   fixture server running handler and from a fake scripted with
   response, and returns the real outcome."
  [method handler response opts]
  (with-server [s (f/start! handler {})]
    (let [url (str (:base s) "/x")
          real (outcome #(http/request method url opts))
          scripted (outcome #(http/request method url (assoc opts :transport (fake/transport [] {:unmatched response}))))]
      (is (= real scripted) (pr-str method opts))
      real)))

(deftest the-real-and-the-fake-transport-answer-with-the-same-keys
  (with-temp-dir [dir]
    (doseq [[label method opts] [["bytes" :get {}]
                                 ["text" :get {:as :text}]
                                 ["lines" :get {:as :lines}]
                                 ["lines handed to :on-line" :get {:as :lines :on-line (fn [_])}]
                                 ["lines truncated" :get {:as :lines :on-long-line :truncate :max-line-bytes 2}]
                                 ["lines up to :max-lines" :get {:as :lines :max-lines 1}]
                                 ["file" :get {:as {:file (str dir "/out")}}]
                                 ["head" :head {}]
                                 ["post" :post {:body "x"}]]]
      (testing label
        (let [real (same-outcome method (served 200 {"Content-Type" "text/plain"} "one\ntwo\n")
                                 {:status 200 :headers {"Content-Type" "text/plain" "Content-Length" "8"}
                                  :body "one\ntwo\n"}
                                 opts)]
          (is (map? real) "control: the real request answered"))))))

(deftest a-status-other-than-2xx-has-the-same-shape-from-both
  (with-temp-dir [dir]
    (doseq [opts [{} {:as :text} {:as :lines} {:as {:file (str dir "/out")}}]]
      (same-outcome :get (served 404 {} "missing") {:status 404 :headers {"Content-Length" "7"} :body "missing"} opts))))

(deftest a-body-over-the-limit-is-refused-alike
  (with-temp-dir [dir]
    (let [body (str/join (repeat 100 "a"))]
      (doseq [opts [{} {:as :lines} {:as {:file (str dir "/out")}}]]
        (testing "with a stated length"
          (is (= [:refused ::http/too-large]
                 (same-outcome :get (served 200 {} body)
                               {:headers {"Content-Length" "100"} :body body}
                               (assoc opts :max-bytes 50)))))
        (testing "without a stated length"
          (is (= [:refused ::http/too-large]
                 (same-outcome :get (chunked body) {:body body} (assoc opts :max-bytes 50)))))))))

(deftest a-line-over-the-limit-is-refused-alike
  (is (= [:refused ::http/line-too-long]
         (same-outcome :get (chunked "a long line\n") {:body "a long line\n"} {:as :lines :max-line-bytes 4}))))

(deftest a-redirect-is-followed-alike
  (with-server [s (f/start! (fn [req out]
                              (if (= "/final" (:path req))
                                (f/respond! out 200 "final")
                                (f/respond! out 302 {"Location" "/final"} "")))
                            {})]
    (let [t (fake/transport [[[:get (str (:base s) "/x")] {:status 302 :headers {"Location" "/final"}}]
                             [[:get (str (:base s) "/final")] {:status 200 :body "final"}]])
          real (http/request :get (str (:base s) "/x") {:max-redirects 1 :as :text})
          scripted (http/request :get (str (:base s) "/x") {:max-redirects 1 :as :text :transport t})]
      (is (= (select-keys real [:status :body :url]) (select-keys scripted [:status :body :url]))))))

(deftest nil-and-the-jdk-transport-are-the-same
  (with-server [s (f/start! (served 200 {} "same") {})]
    (is (= "same"
           (:body (http/request :get (:base s) {:as :text}))
           (:body (http/request :get (:base s) {:as :text :transport http/jdk-transport}))))))

(deftest a-transport-can-wrap-the-jdk-transport
  (with-server [s (f/start! (served 200 {} "wrapped") {})]
    (let [seen (atom [])
          logging (reify http/Transport
                    (-open [_ opts]
                      (let [c (http/-open http/jdk-transport opts)]
                        (reify http/Connection
                          (-send [_ hop] (swap! seen conj (:url hop)) (http/-send c hop))
                          (-close [_] (http/-close c))))))]
      (is (= "wrapped" (:body (http/request :get (:base s) {:as :text :transport logging}))))
      (is (= [(:base s)] @seen)))))
