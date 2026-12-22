;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-json-test
  (:require [briko.clock :as clock]
            [briko.clock.fake :as cfake]
            [briko.http :as http]
            [briko.http-fixture :as f :refer [with-server]]
            [briko.http.fake :as fake]
            [briko.http.json :as hjson]
            [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

;; A value that stands for a credential: it travels in a header and a
;; query string and must never reach a refusal.
(def ^:private marker "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08")

(def ^:private base "https://api.example.org")

(defn- caught
  "The exception (f) throws, or nil."
  [f]
  (try (f) nil (catch Exception e e)))

(defn- refusal
  "The :type of the exception (f) throws, or :no-refusal when it returns."
  [f]
  (if-let [e (caught f)] (:type (ex-data e)) :no-refusal))

(defn- answering
  "A fake answering every hop with response."
  [response]
  (fake/transport [] {:unmatched response}))

(defn- get-json
  "get-json of base + path through transport with a fake clock and opts."
  ([transport path] (get-json transport path nil))
  ([transport path opts]
   (hjson/get-json (str base path) (merge {:transport transport :clock (fake/clock)} opts))))

;; Getting

(deftest a-2xx-body-is-parsed-with-keyword-keys
  (is (= {:name "briko" :topics ["clojure"]}
         (get-json (answering {:body "{\"name\":\"briko\",\"topics\":[\"clojure\"]}"}) "/repo"))))

(deftest json-options-reach-the-parser
  (is (= {"name" "briko"} (get-json (answering {:body "{\"name\":\"briko\"}"}) "/repo" {:json {:keys :string}})))
  (is (= ::hjson/decode (refusal #(get-json (answering {:body "{\"a\":1,\"a\":2}"}) "/repo")))
      "a duplicate key is refused as briko.json refuses it"))

(deftest an-empty-body-is-nil
  (is (nil? (get-json (answering {:status 204}) "/x")))
  (is (nil? (get-json (answering {:body " \n"}) "/x"))))

(deftest a-body-that-is-not-json-is-a-decode-refusal
  (doseq [body ["<html>oops</html>" "{\"a\":" (byte-array [0x7b 0x22 (unchecked-byte 0xff) 0x22 0x7d])]]
    (let [e (caught #(get-json (answering {:body body}) "/x"))]
      (is (= ::hjson/decode (:type (ex-data e))))
      (is (hjson/refusal? e))
      (is (json/refusal? (ex-cause e)) "the briko.json refusal is the cause"))))

(deftest the-body-limit-and-the-request-checks-pass-through
  (is (= ::http/too-large (refusal #(get-json (answering {:body (fake/sized-body 100)}) "/x" {:max-bytes 50}))))
  (is (= ::http/insecure-url (refusal #(hjson/get-json "http://api.example.org/x" {:transport (answering {})}))))
  (is (= ::http/timeout (refusal #(get-json (answering (fake/timed-out)) "/x")))))

(deftest gzip-is-asked-for-and-decoded-by-default
  (let [t (answering {})]
    (get-json t "/x")
    (get-json t "/x" {:decompress? false})
    (is (= [{"Accept-Encoding" "gzip, deflate"} {}] (mapv :headers (fake/calls t))))))

(deftest the-request-options-reach-briko-http
  (let [t (answering {:body "[]"})]
    (get-json t "/x" {:headers {"Authorization" "Bearer x"} :query {"state" "open"}})
    (let [[c] (fake/calls t)]
      (is (= (str base "/x?state=open") (:url c)))
      (is (= "Bearer x" (get-in c [:headers "Authorization"]))))))

(deftest invalid-options-are-refused
  (doseq [opts [{:as :text}
                {:items :values}
                {:page-param "page"}
                {:max-pages 3}
                {:links :ignore}
                {:retry-pauses-ms [-1]}
                {:retry-pauses-ms (vec (repeat 11 0))}
                {:retry-pauses-ms '(1)}
                {:retry-pauses-ms [9223372036855]}
                {:retry-pauses-ms [1 Long/MAX_VALUE]}
                {:max-wait-ms -1}
                {:max-wait-ms 9223372036855}
                {:max-wait-ms Long/MAX_VALUE}
                {:clock :now}
                {:json []}
                {:json {:keys :bogus}}
                {:json {:bogus 1}}]]
    (is (= ::hjson/invalid-options (refusal #(get-json (answering {}) "/x" opts))) (pr-str opts)))
  (is (= ::hjson/invalid-options (refusal #(hjson/get-json (str base "/x") [])))))

(deftest the-longest-pause-and-wait-a-clock-can-sleep-are-accepted
  (let [most 9223372036854
        t (fake/transport [[[:get (str base "/x")] (fake/in-turn {:status 503} {:body "1"})]])
        clock (fake/clock)]
    (is (= 1 (hjson/get-json (str base "/x") {:transport t :clock clock :retry-pauses-ms [most] :max-wait-ms most})))
    (is (= [most] (fake/sleeps clock)))))

(deftest unknown-request-options-are-refused-by-briko-http
  (is (= ::http/invalid-options (refusal #(get-json (answering {}) "/x" {:retries 3})))))

;; Status refusals

(deftest every-status-is-classified
  (doseq [[status headers expected] [[401 {} ::hjson/auth]
                                     [403 {} ::hjson/auth]
                                     [403 {"Retry-After" "30"} ::hjson/rate-limited]
                                     [403 {"X-RateLimit-Remaining" "0"} ::hjson/rate-limited]
                                     [403 {"X-RateLimit-Remaining" "12"} ::hjson/auth]
                                     [404 {} ::hjson/not-found]
                                     [410 {} ::hjson/not-found]
                                     [429 {} ::hjson/rate-limited]
                                     [500 {} ::hjson/server]
                                     [501 {} ::hjson/server]
                                     [503 {} ::hjson/server]
                                     [301 {"Location" "/elsewhere"} ::hjson/client]
                                     [400 {} ::hjson/client]
                                     [422 {} ::hjson/client]]]
    (testing (str status " " headers)
      (let [e (caught #(get-json (answering {:status status :headers headers :body "{}"}) "/x"
                                 {:retry-pauses-ms [] :max-wait-ms 0}))]
        (is (= expected (:type (ex-data e))))
        (is (= status (:status (ex-data e))))))))

(deftest a-status-refusal-carries-a-printable-excerpt
  (let [body "{\"message\":\"Bad credentials\",\n\t\"documentation_url\":\"x\u001b[31m\u202e\"}"
        e (caught #(get-json (answering {:status 401 :body body}) "/user"))
        {:keys [excerpt url status]} (ex-data e)]
    (is (= 401 status))
    (is (= (str base "/user") url))
    (is (= "{\"message\":\"Bad credentials\", \"documentation_url\":\"x\\u202E\"}" excerpt))
    (is (str/includes? (ex-message e) excerpt))
    (is (not (re-find #"[\u0000-\u001f\u202e]" (ex-message e))) "nothing raw reaches the message")))

(deftest an-excerpt-is-cut-at-200-columns
  (let [body (str/join (repeat 300 "😀"))
        excerpt (:excerpt (ex-data (caught #(get-json (answering {:status 400 :body body}) "/x"))))]
    (is (= (str (str/join (repeat 99 "😀")) "…") excerpt) "each emoji takes two columns, the ellipsis one")))

(deftest an-empty-error-body-has-no-excerpt
  (let [e (caught #(get-json (answering {:status 404}) "/x"))]
    (is (not (contains? (ex-data e) :excerpt)))
    (is (= "GET https://api.example.org/x answered 404" (ex-message e)))))

(deftest a-refusal-names-the-url-without-its-query-or-headers
  (doseq [response [{:status 401 :body "no"} {:body "not json"}]]
    (let [e (caught #(hjson/get-json (str base "/x?token=" marker)
                                     {:transport (answering response) :headers {"Authorization" marker}}))]
      (is (hjson/refusal? e))
      (is (= (str base "/x") (:url (ex-data e))))
      (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) marker))))))

;; Retries

(deftest a-transient-answer-is-repeated-after-each-pause
  (let [t (fake/transport [[[:get (str base "/x")] (fake/in-turn {:status 503} {:status 502} {:body "[1]"})]])
        clock (fake/clock)]
    (is (= [1] (hjson/get-json (str base "/x") {:transport t :clock clock :retry-pauses-ms [5 7]})))
    (is (= [5 7] (fake/sleeps clock)))
    (is (= 3 (count (fake/calls t))))))

(deftest a-server-still-failing-after-the-last-pause-is-refused
  (let [t (answering {:status 500 :body "down"})
        clock (fake/clock)]
    (is (= ::hjson/server (refusal #(hjson/get-json (str base "/x") {:transport t :clock clock :retry-pauses-ms [1 2]}))))
    (is (= [1 2] (fake/sleeps clock)))
    (is (= 3 (count (fake/calls t))))))

(deftest the-default-pauses-are-two-and-ten-seconds
  (let [clock (fake/clock)]
    (refusal #(hjson/get-json (str base "/x") {:transport (answering {:status 504}) :clock clock}))
    (is (= [2000 10000] (fake/sleeps clock)))))

(deftest statuses-that-are-not-transient-are-not-repeated
  (doseq [status [400 401 404 501 505]]
    (let [t (answering {:status status})
          clock (fake/clock)]
      (refusal #(hjson/get-json (str base "/x") {:transport t :clock clock}))
      (is (= 1 (count (fake/calls t))) (str status))
      (is (empty? (fake/sleeps clock))))))

(deftest a-rate-limit-waits-as-long-as-the-server-asks
  (let [t (fake/transport [[[:get (str base "/x")] (fake/in-turn {:status 429 :headers {"Retry-After" "3"}} {:body "{}"})]])
        clock (fake/clock)]
    (is (= {} (hjson/get-json (str base "/x") {:transport t :clock clock :retry-pauses-ms [1000]})))
    (is (= [3000] (fake/sleeps clock)) "the longer of the pause and Retry-After")))

(deftest an-exhausted-limit-waits-until-its-reset
  (let [now 1700000000000
        t (fake/transport [[[:get (str base "/x")]
                            (fake/in-turn {:status 403 :headers {"X-RateLimit-Remaining" "0"
                                                                 "X-RateLimit-Reset" (str (+ (quot now 1000) 20))}}
                                          {:body "{}"})]])
        clock (fake/clock now)]
    (is (= {} (hjson/get-json (str base "/x") {:transport t :clock clock :retry-pauses-ms [10]})))
    (is (= [20000] (fake/sleeps clock)))))

(deftest a-wait-over-the-cap-is-refused-at-once-with-the-wait
  (let [t (answering {:status 429 :headers {"Retry-After" "3600"}})
        clock (fake/clock)
        e (caught #(hjson/get-json (str base "/x") {:transport t :clock clock}))]
    (is (= ::hjson/rate-limited (:type (ex-data e))))
    (is (= 3600000 (:wait-ms (ex-data e))))
    (is (empty? (fake/sleeps clock)))
    (is (= 1 (count (fake/calls t))))))

(deftest a-wait-at-the-cap-is-waited-for
  (let [t (fake/transport [[[:get (str base "/x")] (fake/in-turn {:status 503 :headers {"Retry-After" "60"}} {:body "1"})]])
        clock (fake/clock)]
    (is (= 1 (hjson/get-json (str base "/x") {:transport t :clock clock})))
    (is (= [60000] (fake/sleeps clock)))))

(deftest no-pauses-means-no-repeat
  (let [t (answering {:status 503})]
    (is (= ::hjson/server (refusal #(get-json t "/x" {:retry-pauses-ms []}))))
    (is (= 1 (count (fake/calls t))))))

(deftest an-interrupted-wait-is-refused
  (let [clock (reify clock/Clock
                (-wall-ms [_] 0)
                (-mono-ns [_] 0)
                (-sleep-ms [_ _] (throw (InterruptedException.))))]
    (try
      (let [e (caught #(hjson/get-json (str base "/x") {:transport (answering {:status 503}) :clock clock}))
            interrupted? (Thread/interrupted)]
        (is (= ::hjson/interrupted (:type (ex-data e))))
        (is interrupted? "the interrupt flag is set again"))
      (finally (Thread/interrupted)))))

(deftest the-request-deadline-is-measured-on-the-same-clock
  (let [clock (cfake/clock)
        t (fake/transport [[[:get (str base "/x")]
                            (fn [_] (cfake/advance! clock 60000) {:status 200 :body (fake/stalled-body "1")})]])]
    (is (= ::http/timeout (refusal #(hjson/get-json (str base "/x") {:transport t :clock clock})))
        "the fake clock passed the request's 60 s deadline while the server answered")))

;; Rate waits

(deftest rate-wait-ms-reads-retry-after-and-the-rate-limit-headers
  (let [now 1445412480000]
    (doseq [[headers expected] [[{} 0]
                                [{"retry-after" ["120"]} 120000]
                                [{"retry-after" [" 5 "]} 5000]
                                [{"retry-after" ["Wed, 21 Oct 2015 07:28:30 GMT"]} 30000]
                                [{"retry-after" ["Wed, 21 Oct 2015 07:27:00 GMT"]} 0]
                                [{"retry-after" ["soon"]} 0]
                                [{"retry-after" ["-5"]} 0]
                                [{"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["1445412540"]} 60000]
                                [{"x-ratelimit-remaining" ["1"] "x-ratelimit-reset" ["1445412540"]} 0]
                                [{"x-ratelimit-remaining" ["0"]} 0]
                                [{"retry-after" ["10"] "x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["1445412540"]} 60000]]]
      (is (= expected (hjson/rate-wait-ms headers now)) (pr-str headers)))))

(deftest a-rate-wait-beyond-a-long-is-the-longest-long
  (let [date {"retry-after" ["Wed, 21 Oct 2015 07:28:00 GMT"]}
        reset {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["1700000000"]}
        small-reset {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["10"]}
        far-date {"retry-after" ["Fri, 31 Dec 9999 23:59:59 GMT"]}
        far-reset {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["999999999999"]}]
    (doseq [[headers now expected] [[date -9223370591442295806 (dec Long/MAX_VALUE)]
                                    [date -9223370591442295807 Long/MAX_VALUE]
                                    [date -9223370591442295808 Long/MAX_VALUE]
                                    [date Long/MIN_VALUE Long/MAX_VALUE]
                                    [reset -9223370336854775806 (dec Long/MAX_VALUE)]
                                    [reset -9223370336854775807 Long/MAX_VALUE]
                                    [reset -9223370336854775808 Long/MAX_VALUE]
                                    [small-reset -9223372036854765807 Long/MAX_VALUE]
                                    [small-reset Long/MIN_VALUE Long/MAX_VALUE]
                                    [far-date Long/MIN_VALUE Long/MAX_VALUE]
                                    [far-reset Long/MIN_VALUE Long/MAX_VALUE]
                                    [(merge date reset) Long/MIN_VALUE Long/MAX_VALUE]]]
      (is (= expected (hjson/rate-wait-ms headers now)) (pr-str [headers now])))))

(deftest a-rate-wait-before-a-long-is-no-wait
  (let [ancient {"retry-after" ["Mon, 01 Jan 0001 00:00:00 GMT"]}]
    (doseq [now [9223309901257975807 9223309901257975808 9223309901257975809 (dec Long/MAX_VALUE) Long/MAX_VALUE]]
      (is (zero? (hjson/rate-wait-ms ancient now)) (pr-str now)))
    (is (zero? (hjson/rate-wait-ms {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["0"]} Long/MAX_VALUE)))
    (is (zero? (hjson/rate-wait-ms {"retry-after" ["0"]} Long/MIN_VALUE)))))

(deftest a-wall-clock-at-the-smallest-reading-is-refused-as-a-rate-limit
  (let [t (answering {:status 429 :headers {"X-RateLimit-Remaining" "0" "X-RateLimit-Reset" "10"}})
        clock (cfake/clock {:wall-ms Long/MIN_VALUE})
        e (caught #(hjson/get-json (str base "/x") {:transport t :clock clock}))]
    (is (= ::hjson/rate-limited (:type (ex-data e))))
    (is (= Long/MAX_VALUE (:wait-ms (ex-data e))))
    (is (empty? (cfake/sleeps clock)))))

;; Paging

(defn- page-body
  "A JSON array of the numbers from start below end."
  [start end]
  (json/write-string (vec (range start end))))

(deftest pages-follow-the-next-link-until-there-is-none
  (let [t (fake/transport [[[:get (str base "/items?per_page=2")]
                            {:headers {"Link" (str "<" base "/items?per_page=2&page=2>; rel=\"next\", <" base "/items?per_page=2&page=3>; rel=\"last\"")}
                             :body (page-body 0 2)}]
                           [[:get (str base "/items?per_page=2&page=2")]
                            {:headers {"Link" "</items?per_page=2&page=3>; rel=next"} :body (page-body 2 4)}]
                           [[:get (str base "/items?per_page=2&page=3")]
                            {:headers {"Link" (str "<" base "/items?per_page=2&page=1>; rel=\"first\"")} :body (page-body 4 5)}]])]
    (is (= [0 1 2 3 4] (hjson/get-pages (str base "/items") {:transport t :query {"per_page" 2} :clock (fake/clock)})))
    (is (= 3 (count (fake/calls t))) "a relative next link resolves against the page that named it")))

(deftest a-next-link-to-another-origin-is-refused
  (doseq [target ["https://evil.example/items?page=2" "http://api.example.org/items?page=2" "https://api.example.org:8443/items"]]
    (let [t (fake/transport [[[:get (str base "/items")] {:headers {"Link" (str "<" target ">; rel=\"next\"")} :body "[1]"}]])]
      (is (= ::hjson/link-refused (refusal #(hjson/get-pages (str base "/items") {:transport t}))) target)
      (is (= 1 (count (fake/calls t)))))))

(deftest a-malformed-next-link-is-refused
  (let [t (answering {:headers {"Link" "<https://api.example.org/a b>; rel=\"next\""} :body "[1]"})]
    (is (= ::hjson/link-refused (refusal #(hjson/get-pages (str base "/items") {:transport t}))))))

(deftest a-link-header-without-next-ends-the-list-even-with-a-page-param
  (let [t (answering {:headers {"Link" (str "<" base "/items?page=1>; rel=\"first\"")} :body (page-body 0 2)})]
    (is (= [0 1] (hjson/get-pages (str base "/items") {:transport t :page-param "page"})))
    (is (= 1 (count (fake/calls t))))))

(deftest links-ignore-counts-pages-past-a-next-link-on-another-origin
  (let [elsewhere "<http://forge.example:443/items?page=2>; rel=\"next\""
        t (fake/transport [[[:get (str base "/items?page=1")] {:headers {"Link" elsewhere} :body (page-body 0 2)}]
                           [[:get (str base "/items?page=2")] {:headers {"Link" elsewhere} :body (page-body 2 4)}]
                           [[:get (str base "/items?page=3")] {:headers {"Link" elsewhere} :body (page-body 4 5)}]])]
    (is (= [0 1 2 3 4] (hjson/get-pages (str base "/items") {:transport t :page-param "page" :links :ignore})))
    (is (= 3 (count (fake/calls t))))))

(deftest links-ignore-without-a-page-param-reads-the-first-page
  (let [t (answering {:headers {"Link" (str "<" base "/items?page=2>; rel=\"next\"")} :body (page-body 0 2)})]
    (is (= [0 1] (hjson/get-pages (str base "/items") {:transport t :links :ignore})))
    (is (= 1 (count (fake/calls t))))))

(deftest links-takes-follow-or-ignore
  (doseq [links [nil :skip "ignore" true]]
    (is (= ::hjson/invalid-options (refusal #(hjson/get-pages (str base "/items") {:transport (answering {:body "[]"}) :links links})))
        (pr-str links)))
  (let [t (answering {:headers {"Link" "<https://evil.example/items?page=2>; rel=\"next\""} :body "[1]"})]
    (is (= ::hjson/link-refused (refusal #(hjson/get-pages (str base "/items") {:transport t :links :follow})))
        "the default still refuses a next link on another origin")))

(deftest pages-are-counted-until-a-short-page
  (let [t (fake/transport [[[:get (str base "/repos?per_page=3&page=1")] {:body (page-body 0 3)}]
                           [[:get (str base "/repos?per_page=3&page=2")] {:body (page-body 3 6)}]
                           [[:get (str base "/repos?per_page=3&page=3")] {:body (page-body 6 7)}]])]
    (is (= (vec (range 7)) (hjson/get-pages (str base "/repos")
                                            {:transport t :query (array-map "per_page" 3) :page-param "page"})))))

(deftest pages-are-counted-until-an-empty-page
  (let [t (fake/transport [[[:get (str base "/repos?page=1")] {:body (page-body 0 2)}]
                           [[:get (str base "/repos?page=2")] {:body (page-body 2 4)}]
                           [[:get (str base "/repos?page=3")] {:body "[]"}]])]
    (is (= [0 1 2 3] (hjson/get-pages (str base "/repos") {:transport t :page-param "page"})))
    (is (= 3 (count (fake/calls t))))))

(deftest the-first-page-sets-the-page-size-when-the-server-caps-it
  (let [t (fake/transport [[[:get (str base "/repos?per_page=100&page=1")] {:body (page-body 0 30)}]
                           [[:get (str base "/repos?per_page=100&page=2")] {:body (page-body 30 60)}]
                           [[:get (str base "/repos?per_page=100&page=3")] {:body (page-body 60 70)}]])]
    (is (= (vec (range 70)) (hjson/get-pages (str base "/repos")
                                             {:transport t :query (array-map "per_page" 100) :page-param "page"})))))

(deftest without-a-link-or-a-page-param-the-first-page-is-the-list
  (let [t (answering {:body (page-body 0 5)})]
    (is (= [0 1 2 3 4] (hjson/get-pages (str base "/repos") {:transport t})))
    (is (= 1 (count (fake/calls t))))))

(deftest items-takes-the-list-out-of-each-page
  (let [t (fake/transport [[[:get (str base "/runs?page=1")] {:body "{\"total_count\":3,\"workflow_runs\":[1,2]}"}]
                           [[:get (str base "/runs?page=2")] {:body "{\"total_count\":3,\"workflow_runs\":[3]}"}]])]
    (is (= [1 2 3] (hjson/get-pages (str base "/runs") {:transport t :page-param "page" :items :workflow_runs})))))

(deftest a-page-without-a-list-is-a-decode-refusal
  (is (= ::hjson/decode (refusal #(hjson/get-pages (str base "/x") {:transport (answering {:body "{\"a\":1}"})}))))
  (is (= [] (hjson/get-pages (str base "/x") {:transport (answering {:status 204})})) "an empty body is an empty list"))

(deftest a-list-longer-than-max-pages-is-refused
  (let [t (answering {:body (page-body 0 2)})
        e (caught #(hjson/get-pages (str base "/repos") {:transport t :page-param "page" :max-pages 3}))]
    (is (= ::hjson/too-many-pages (:type (ex-data e))))
    (is (= 3 (:limit (ex-data e))))
    (is (= 3 (count (fake/calls t))))))

(deftest a-list-of-exactly-max-pages-is-read
  (let [t (fake/transport [[[:get (str base "/r?page=1")] {:body (page-body 0 2)}]
                           [[:get (str base "/r?page=2")] {:body (page-body 2 3)}]])]
    (is (= [0 1 2] (hjson/get-pages (str base "/r") {:transport t :page-param "page" :max-pages 2})))))

(deftest a-transient-page-is-repeated
  (let [clock (fake/clock)
        t (fake/transport [[[:get (str base "/r?page=1")] {:body (page-body 0 2)}]
                           [[:get (str base "/r?page=2")] (fake/in-turn {:status 502} {:body "[]"})]])]
    (is (= [0 1] (hjson/get-pages (str base "/r") {:transport t :page-param "page" :clock clock :retry-pauses-ms [9]})))
    (is (= [9] (fake/sleeps clock)))))

(deftest a-refused-page-refuses-the-list
  (let [t (fake/transport [[[:get (str base "/r?page=1")] {:body (page-body 0 2)}]
                           [[:get (str base "/r?page=2")] {:status 404}]])]
    (is (= ::hjson/not-found (refusal #(hjson/get-pages (str base "/r") {:transport t :page-param "page"}))))))

;; Over the wire

(deftest the-client-works-over-the-real-transport
  (with-server [s (f/start! (fn [req out]
                              (if (str/includes? (:path req) "page=2")
                                (f/respond! out 200 {"Content-Type" "application/json"} "[3]")
                                (f/respond! out 200 {"Link" "</items?page=2>; rel=\"next\""} "[1,2]")))
                            {})]
    (is (= [1 2 3] (hjson/get-pages (str (:base s) "/items"))))
    (is (= [1 2] (hjson/get-json (str (:base s) "/items"))))))

(def ^:private bad-json-options
  [{:keys :bogus} {:max-depth -1} {:bogus 1} {:pretty? true} {:max-bytes 0}])

(deftest json-options-are-checked-before-the-request-is-sent
  (doseq [json-opts bad-json-options
          call [hjson/get-json hjson/get-pages]]
    (let [t (fake/transport [] {:unmatched {:body "[]"}})
          e (caught #(call (str base "/x") {:transport t :clock (fake/clock) :json json-opts}))]
      (is (= ::hjson/invalid-options (:type (ex-data e))) (pr-str json-opts))
      (is (= :json (:option (ex-data e))) (pr-str json-opts))
      (is (= ::json/invalid-options (:type (ex-data (ex-cause e)))) (pr-str json-opts))
      (is (empty? (fake/calls t)) (pr-str json-opts)))))

(deftest the-option-check-calls-neither-expect-nor-keys
  (let [seen (atom {:expect [] :keys []})
        json-opts {:expect (fn [v] (swap! seen update :expect conj v) (map? v))
                   :keys (fn [k] (swap! seen update :keys conj k) (keyword k))}]
    (is (= {:a 1} (hjson/get-json (str base "/x") {:transport (fake/transport [] {:unmatched {:body "{\"a\":1}"}}) :json json-opts})))
    (is (= {:expect [{:a 1}] :keys ["a"]} @seen))
    (reset! seen {:expect [] :keys []})
    (is (nil? (hjson/get-json (str base "/x") {:transport (fake/transport [] {:unmatched {:status 204 :body ""}}) :json json-opts})))
    (is (= {:expect [] :keys []} @seen))
    (is (nil? (hjson/get-json (str base "/x") {:transport (fake/transport [] {:unmatched {:status 204 :body ""}}) :json {:expect map?}})))))
