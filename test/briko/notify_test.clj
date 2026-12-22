;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.notify-test
  (:require [briko.http :as http]
            [briko.http.fake :as http-fake]
            [briko.json :as json]
            [briko.notify :as notify]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.net URLDecoder)
           (java.nio.charset StandardCharsets)))

;; Stands for a credential: it must never reach a refusal.
(def ^:private token (str "syt_" "c2VjcmV0" "_0123456789abcdef"))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (notify/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(def ^:private change
  [[:code "kube-prod"] ": rolled <b>x</b> & \"y\" by 'ops'"])

(deftest plain-and-html-render-the-segments
  (is (= "kube-prod: rolled <b>x</b> & \"y\" by 'ops'" (notify/plain change)))
  (is (= "<code>kube-prod</code>: rolled &lt;b&gt;x&lt;/b&gt; &amp; &quot;y&quot; by &#39;ops&#39;" (notify/html change)))
  (is (= "a<strong>b</strong><em>c</em>" (notify/html ["a" [:strong "b"] [:em "c"]])))
  (is (= "line one<br/>line two<br/>three" (notify/html "line one\nline two\r\nthree")))
  (is (= "" (notify/plain "")) "an empty message is empty text")
  (is (= "x" (notify/plain ["x"]))))

(deftest markup-in-a-segment-cannot-escape-it
  (is (= "<code>&lt;/code&gt;&lt;a href=&quot;https://evil&quot;&gt;x&lt;/a&gt;</code>"
         (notify/html [[:code "</code><a href=\"https://evil\">x</a>"]]))))

(deftest a-malformed-message-is-refused
  (doseq [bad [nil 5 :x {:text "x"} '("x") [5] [[:b "x"]] [[:code]] [[:code "x" "y"]] [[:code 5]] [nil]]]
    (is (= ::notify/invalid-message (refusal #(notify/plain bad))) (pr-str bad))
    (is (= ::notify/invalid-message (refusal #(notify/slack bad))) (pr-str bad))))

(deftest a-message-beyond-the-bounds-is-refused
  (is (= ::notify/too-long (refusal #(notify/plain (vec (repeat (inc notify/max-segments) "a"))))))
  (is (= ::notify/too-long (refusal #(notify/plain (str/join (repeat (inc notify/max-chars) "a"))))))
  (is (= notify/max-chars (count (notify/plain (str/join (repeat notify/max-chars "a"))))) "exactly the bound")
  (is (= ::notify/too-long (refusal #(notify/plain ["a" (str/join (repeat notify/max-chars "b"))])))
      "the bound covers every segment together"))

(deftest slack-escapes-what-would-form-links-and-mentions
  (is (= {"text" "&lt;!channel&gt; deploy &amp; &lt;https://evil|click&gt;"}
         (notify/slack "<!channel> deploy & <https://evil|click>")))
  (is (= {"text" "kube-prod: ok"} (notify/slack [[:code "kube-prod"] ": ok"]))))

(deftest discord-mentions-nobody
  (is (= {"content" "@everyone look" "allowed_mentions" {"parse" []}} (notify/discord "@everyone look")))
  (is (= ::notify/too-long (refusal #(notify/discord (str/join (repeat 2001 "a"))))))
  (is (= 2000 (count (get (notify/discord (str/join (repeat 2000 "a"))) "content")))))

(deftest matrix-escapes-the-formatted-body
  (is (= {"msgtype" "m.text"
          "body" "kube-prod: rolled <b>x</b> & \"y\" by 'ops'"
          "m.mentions" {}
          "format" "org.matrix.custom.html"
          "formatted_body" "<code>kube-prod</code>: rolled &lt;b&gt;x&lt;/b&gt; &amp; &quot;y&quot; by &#39;ops&#39;"}
         (notify/matrix change)))
  (testing "plain text needs no formatted body"
    (is (= {"msgtype" "m.text" "body" "<b>hi</b>" "m.mentions" {}} (notify/matrix "<b>hi</b>"))))
  (is (= "m.notice" (get (notify/matrix "x" {:msgtype "m.notice"}) "msgtype")))
  (is (= ::notify/invalid-options (refusal #(notify/matrix "x" {:msgtype "m.image"}))))
  (is (= ::notify/too-long (refusal #(notify/matrix (str/join (repeat 30001 "a")))))))

(deftest the-text-services-carry-the-plain-text
  (is (= {"text" "a <b>"} (notify/mattermost "a <b>")))
  (is (= {"text" "a <b>"} (notify/rocketchat "a <b>")))
  (is (= {"text" "a <b>"} (notify/googlechat "a <b>")))
  (is (= {"type" "message" "text" "a <b>"} (notify/teams "a <b>"))))

(deftest ntfy-needs-a-topic
  (is (= {"topic" "ops-alerts" "message" "x" "title" "tik: t"} (notify/ntfy "x" {:topic "ops-alerts" :title "tik: t"})))
  (is (= {"topic" "a_b-1" "message" "x"} (notify/ntfy "x" {:topic "a_b-1"})))
  (doseq [bad [{} {:topic ""} {:topic "a/b"} {:topic "a b"} {:topic (str/join (repeat 65 "a"))} {:topic "a" :title ""}
               {:topic "a" :priority 1}]]
    (is (= ::notify/invalid-options (refusal #(notify/ntfy "x" bad))) (pr-str bad))))

(deftest gotify-defaults-its-priority
  (is (= {"message" "x" "priority" 5} (notify/gotify "x")))
  (is (= {"message" "x" "priority" 8 "title" "t"} (notify/gotify "x" {:priority 8 :title "t"})))
  (doseq [bad [{:priority 11} {:priority -1} {:priority "5"} {:title " "}]]
    (is (= ::notify/invalid-options (refusal #(notify/gotify "x" bad))) (pr-str bad))))

(deftest pushover-needs-token-and-user
  (is (= {"token" "app" "user" "u" "message" "x"} (notify/pushover "x" {:token "app" :user "u"})))
  (doseq [bad [{} {:token "app"} {:user "u"} {:token "" :user "u"}]]
    (is (= ::notify/invalid-options (refusal #(notify/pushover "x" bad))) (pr-str bad))))

(deftest telegram-needs-a-chat
  (is (= {"chat_id" -100123 "text" "x"} (notify/telegram "x" {:chat-id -100123})))
  (is (= {"chat_id" "@ops" "text" "x"} (notify/telegram "x" {:chat-id "@ops"})))
  (is (= ::notify/invalid-options (refusal #(notify/telegram "x" {}))))
  (is (= ::notify/too-long (refusal #(notify/telegram (str/join (repeat 4097 "a")) {:chat-id 1})))))

(deftest opsgenie-pagerduty-and-alertmanager
  (is (= {"message" "x" "alias" "t:merged" "source" "tik"} (notify/opsgenie "x" {:alias "t:merged" :source "tik"})))
  (is (= {"message" "x"} (notify/opsgenie "x")))
  (is (= {"payload" {"summary" "x" "source" "tik" "severity" "info"} "event_action" "trigger"}
         (notify/pagerduty "x" {:source "tik"})))
  (is (= "warning" (get-in (notify/pagerduty "x" {:source "tik" :severity "warning" :routing-key "k"}) ["payload" "severity"])))
  (is (= "k" (get (notify/pagerduty "x" {:source "tik" :routing-key "k"}) "routing_key")))
  (doseq [bad [{} {:source "tik" :severity "high"} {:source ""}]]
    (is (= ::notify/invalid-options (refusal #(notify/pagerduty "x" bad))) (pr-str bad)))
  (is (= [{"labels" {"alertname" "tik_stage_reached" "stage" "merged"} "annotations" {"summary" "x"}}]
         (notify/alertmanager "x" {:labels {"alertname" "tik_stage_reached" "stage" "merged"}})))
  (doseq [bad [{} {:labels {}} {:labels {"stage" "x"}} {:labels {"alertname" "a" "bad-name" "x"}}
               {:labels {"alertname" "a" "n" 1}} {:labels {:alertname "a"}}]]
    (is (= ::notify/invalid-options (refusal #(notify/alertmanager "x" bad))) (pr-str bad))))

(deftest payload-dispatches-on-the-service
  (doseq [[service opts] [[:slack nil] [:discord nil] [:matrix nil] [:mattermost nil] [:rocketchat nil]
                          [:googlechat nil] [:teams nil] [:ntfy {:topic "t"}] [:gotify nil]
                          [:pushover {:token "a" :user "u"}] [:telegram {:chat-id 1}] [:opsgenie nil]
                          [:alertmanager {:labels {"alertname" "a"}}] [:pagerduty {:source "s"}]]]
    (is (= ((notify/builders service) "x" opts) (notify/payload service "x" opts)) (str service)))
  (is (= (set (keys notify/builders))
         #{:slack :discord :matrix :mattermost :rocketchat :googlechat :teams :ntfy :gotify
           :pushover :telegram :opsgenie :alertmanager :pagerduty}))
  (is (= ::notify/invalid-options (refusal #(notify/payload :irc "x"))))
  (testing "unknown options are refused by every builder"
    (doseq [service (keys notify/builders)]
      (is (= ::notify/invalid-options (refusal #(notify/payload service "x" {:colour "red"}))) (str service))
      (is (= ::notify/invalid-options (refusal #(notify/payload service "x" [:not-a-map]))) (str service)))))

(deftest every-payload-writes-as-json
  (doseq [[service opts] [[:matrix nil] [:slack nil] [:alertmanager {:labels {"alertname" "a"}}]]]
    (is (string? (json/write-string (notify/payload service change opts))))))

(deftest path-segments-are-percent-encoded
  (is (= "%21room%3Aexample.org" (notify/encode-path-segment "!room:example.org")))
  (is (= "a%2Fb%3Fc%23d%25e%20f" (notify/encode-path-segment "a/b?c#d%e f")))
  (is (= "Az09-._~" (notify/encode-path-segment "Az09-._~")))
  (is (= "%C3%A4%E6%9D%B1" (notify/encode-path-segment "ä東"))))

(def ^:private gen-text
  "Text of any code points but surrogates, which have no UTF-8 form."
  (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
            (gen/vector (gen/one-of [(gen/choose 0 0xD7FF) (gen/choose 0xE000 0x10FFFF)]) 0 20)))

(deftest any-text-encodes-to-unreserved-characters-and-decodes-back
  (is (:pass? (tc/quick-check
               300
               (prop/for-all [s gen-text]
                 (let [e (notify/encode-path-segment s)]
                   ;; URLDecoder reads + as a space; encode-path-segment never writes one
                   (and (re-matches #"(?:[A-Za-z0-9._~-]|%[0-9A-F]{2})*" e)
                        (= s (URLDecoder/decode ^String e StandardCharsets/UTF_8)))))))))

(deftest escaped-html-holds-no-markup
  (is (:pass? (tc/quick-check
               300
               (prop/for-all [s (gen/one-of [gen-text (gen/fmap str/join (gen/vector (gen/elements ["<" ">" "&" "\"" "'" "a" "amp;" "#39;"]) 0 20))])]
                 (let [h (notify/escape-html s)]
                   (and (not (re-find #"[<>\"']" h))
                        (not (re-find #"&(?!amp;|lt;|gt;|quot;|#39;)" h)))))))))

(deftest a-matrix-send-request-encodes-both-ids
  (let [req (notify/matrix-send-request "https://matrix.example.org/" "!abc:example.org" "gumshoe-1/2"
                                        (notify/matrix change) {:token token})]
    (is (= :put (:method req)))
    (is (= "https://matrix.example.org/_matrix/client/v3/rooms/%21abc%3Aexample.org/send/m.room.message/gumshoe-1%2F2"
           (:url req)))
    (is (= {"Content-Type" "application/json" "Authorization" (str "Bearer " token)} (:headers req)))
    (is (= (notify/matrix change) (json/parse-string (:body req)))))
  (is (= "https://m.example.org/prefix/_matrix/client/v3/rooms/%21r/send/m.room.message/t"
         (:url (notify/matrix-send-request "https://m.example.org/prefix" "!r" "t" {}))))
  (is (not (contains? (:headers (notify/matrix-send-request "https://m.example.org" "!r" "t" {})) "Authorization"))))

(deftest a-matrix-send-request-refuses-what-it-cannot-place
  (doseq [[label f] [["a pre-encoded room id" #(notify/matrix-send-request "https://m.example.org" "%21abc:example.org" "t" {})]
                     ["an alias" #(notify/matrix-send-request "https://m.example.org" "#ops:example.org" "t" {})]
                     ["an empty room" #(notify/matrix-send-request "https://m.example.org" "" "t" {})]
                     ["a room with a space" #(notify/matrix-send-request "https://m.example.org" "!a b" "t" {})]
                     ["a room with a line feed" #(notify/matrix-send-request "https://m.example.org" "!a\nb" "t" {})]
                     ["a long room" #(notify/matrix-send-request "https://m.example.org" (str "!" (str/join (repeat 255 "a"))) "t" {})]
                     ["an empty transaction" #(notify/matrix-send-request "https://m.example.org" "!r" "" {})]
                     ["a homeserver with a query" #(notify/matrix-send-request "https://m.example.org?x=1" "!r" "t" {})]
                     ["a homeserver with user info" #(notify/matrix-send-request (str "https://" "u" ":" "p" "@m.example.org") "!r" "t" {})]
                     ["a relative homeserver" #(notify/matrix-send-request "m.example.org" "!r" "t" {})]
                     ["a ftp homeserver" #(notify/matrix-send-request "ftp://m.example.org" "!r" "t" {})]
                     ["an empty token" #(notify/matrix-send-request "https://m.example.org" "!r" "t" {} {:token ""})]
                     ["an unknown option" #(notify/matrix-send-request "https://m.example.org" "!r" "t" {} {:room "!x"})]]]
    (is (= ::notify/invalid-options (refusal f)) label)))

(deftest no-refusal-carries-the-token
  (let [e (try (notify/matrix-send-request (str "https://m.example.org/" token "?q") "!r" "t" {} {:token token})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e))
    (is (not (str/includes? (str (ex-message e) (pr-str (ex-data e))) token)))))

(deftest a-webhook-request-posts-json
  (is (= {:method :post :url "https://hooks.example.org/x" :headers {"Content-Type" "application/json"}
          :body "{\"text\":\"a\"}"}
         (notify/webhook-request "https://hooks.example.org/x" (notify/slack "a"))))
  (is (= ::notify/invalid-options (refusal #(notify/webhook-request "" {}))))
  (is (= ::notify/invalid-options (refusal #(notify/webhook-request nil {}))))
  (testing "a body briko.json refuses reaches the caller with briko.json's refusal"
    (doseq [[body t] [[{:a (Object.)} :briko.json/not-encodable]
                      [{:a 1 "a" 2} :briko.json/duplicate-key]
                      [(reduce (fn [x _] [x]) 1 (range 1000)) :briko.json/too-deep]]]
      (is (= t (try (notify/webhook-request "https://hooks.example.org/x" body) nil
                    (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
          (str t))
      (is (= t (try (notify/matrix-send-request "https://matrix.example.org" "!r:x" "t1" body) nil
                    (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
          (str "matrix " t)))))

(deftest post-sends-through-the-transport
  (let [url "https://matrix.example.org/_matrix/client/v3/rooms/%21r/send/m.room.message/t1"
        t (http-fake/transport [[[:put url] {:status 200 :body "{\"event_id\":\"$e\"}"}]])
        req (notify/matrix-send-request "https://matrix.example.org" "!r" "t1" (notify/matrix "hi") {:token token})
        resp (notify/post! req {:transport t :timeout-ms 5000 :headers {"User-Agent" "test"}})]
    (is (= 200 (:status resp)))
    (let [[call] (http-fake/calls t)]
      (is (= :put (:method call)))
      (is (= (str "Bearer " token) (get (:headers call) "Authorization")))
      (is (= "test" (get (:headers call) "User-Agent")))
      (is (= {"msgtype" "m.text" "body" "hi" "m.mentions" {}}
             (json/parse-string (String. ^bytes (:body call) StandardCharsets/UTF_8)))))))

(deftest post-keeps-briko-http-rules
  (let [t (http-fake/transport [] {:unmatched {:status 200}})]
    (is (thrown? clojure.lang.ExceptionInfo
                 (notify/post! (notify/webhook-request "http://hooks.example.org/x" {}) {:transport t}))
        "plain http to anything but loopback is refused")
    (is (empty? (http-fake/calls t)))))

;; Stand for webhook credentials carried in a URL's path and query.
(def ^:private path-secret (str "T0KEN" "pathPART" "0123"))
(def ^:private query-secret (str "Q" "uerySECRET" "4567"))
(def ^:private location-secret (str "L0C" "secretPART" "89ab"))

(defn- post-refusal
  "The ex-info post! of a JSON webhook to url with http-opts throws."
  [url http-opts]
  (try
    (notify/post! (notify/webhook-request url {}) http-opts)
    nil
    (catch clojure.lang.ExceptionInfo e e)))

(defn- carries-no-secret?
  "Whether no secret occurs in e's message, its data or its Throwable->map."
  [e]
  (let [text (str (ex-message e) (pr-str (ex-data e)) (pr-str (Throwable->map e)))]
    (not-any? #(str/includes? text %) [path-secret query-secret location-secret])))

(defn- failing-transport
  "A transport whose every hop fails as ::briko.http/connect-failed with cause."
  [cause]
  (reify http/Transport
    (-open [_ _]
      (reify http/Connection
        (-send [_ _] (throw (ex-info "boom" {::http/failure ::http/connect-failed} cause)))
        (-close [_] nil)))))

(deftest post-refusals-name-only-the-origin
  (testing "a network failure names the origin and no path or query"
    (let [url (str "https://hooks.example.org/services/T/B/" path-secret "?k=" query-secret)
          e (post-refusal url {:transport (http-fake/transport [[[:post url] (http-fake/connect-failed)]])})]
      (is (= ::http/connect-failed (:type (ex-data e))))
      (is (= "https://hooks.example.org" (:url (ex-data e))))
      (is (nil? (ex-cause e)))
      (is (carries-no-secret? e))))
  (testing "the port and an IPv6 host are kept"
    (let [url (str "https://[2001:db8::1]:8443/hook/" path-secret)
          e (post-refusal url {:transport (http-fake/transport [[[:post url] (http-fake/timed-out)]])})]
      (is (= ::http/timeout (:type (ex-data e))))
      (is (= "https://[2001:db8::1]:8443" (:url (ex-data e))))
      (is (carries-no-secret? e))))
  (testing "an insecure URL is refused naming its origin"
    (let [t (http-fake/transport [] {:unmatched {:status 200}})
          e (post-refusal (str "http://hooks.example.org/services/T/B/" path-secret) {:transport t})]
      (is (= ::http/insecure-url (:type (ex-data e))))
      (is (= "http://hooks.example.org" (:url (ex-data e))))
      (is (carries-no-secret? e))
      (is (empty? (http-fake/calls t)))))
  (testing "a refused redirect names both origins"
    (let [url (str "https://hooks.example.org/services/T/B/" path-secret)
          t (http-fake/transport [[[:post url] {:status 302
                                                :headers {"location" (str "http://hooks.example.org/moved/" location-secret)}}]])
          e (post-refusal url {:transport t :max-redirects 1})]
      (is (= ::http/redirect-refused (:type (ex-data e))))
      (is (= "https://hooks.example.org" (:url (ex-data e))))
      (is (= "http://hooks.example.org" (:location (ex-data e))))
      (is (carries-no-secret? e))))
  (testing "a Telegram bot token in the path is dropped"
    (let [url (str "https://api.telegram.org/bot" path-secret "/sendMessage")
          e (post-refusal url {:transport (http-fake/transport [[[:post url] (http-fake/connect-failed)]])})]
      (is (= "https://api.telegram.org" (:url (ex-data e))))
      (is (carries-no-secret? e))))
  (testing "a JDK cause stays, an ex-info cause goes"
    (let [url (str "https://hooks.example.org/x/" path-secret)
          refused (java.net.ConnectException. "Connection refused")
          e (post-refusal url {:transport (failing-transport refused)})]
      (is (= ::http/connect-failed (:type (ex-data e))))
      (is (identical? refused (ex-cause e)))
      (is (carries-no-secret? e)))
    (let [url (str "https://hooks.example.org/x/" path-secret)
          e (post-refusal url {:transport (failing-transport (ex-info (str "inner " url) {:url url}))})]
      (is (= ::http/connect-failed (:type (ex-data e))))
      (is (nil? (ex-cause e)))
      (is (carries-no-secret? e))))
  (testing "an exception that is not a refusal of briko.http passes as it is"
    (let [url (str "https://hooks.example.org/x/" path-secret)
          e (post-refusal url {:transport (http-fake/transport [])})]
      (is (= ::http-fake/unscripted (:type (ex-data e))))
      (is (= url (:url (ex-data e)))))))
