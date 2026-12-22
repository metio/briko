;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.notify
  "Builds the bodies chat and alerting services take for a short message,
   as pure data, and the requests that post them through briko.http.

   A message is a string, or a vector of segments: strings, and
   [:code s], [:strong s] or [:em s] for text a service may format.
   `plain` renders it as text and `html` as HTML with every character
   that means something in HTML escaped, so text from a ticket title or a
   cluster cannot add markup, links or mentions to the formatted body. A
   message holds at most `max-segments` segments and `max-chars`
   characters, and every service that refuses longer text has its own
   bound in `service-max-chars`; a longer message is refused, never cut.

   Each service has its own function from a message and options to a body
   ready for briko.json, and `builders` maps the service keywords to them:
   :slack, :discord, :matrix, :mattermost, :rocketchat, :googlechat,
   :teams, :ntfy, :gotify, :pushover, :telegram, :opsgenie, :alertmanager
   and :pagerduty.

   `webhook-request` and `matrix-send-request` turn a body into a request
   map {:method :url :headers :body}; `post!` sends one through
   briko.http/request, so its rules hold and its :transport seam lets
   tests use briko.http.fake.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, except that a refusal of briko.json/write-string for
   a request body (a :briko.json/too-deep, :briko.json/not-encodable or
   :briko.json/duplicate-key refusal) reaches the caller as it is. No
   refusal carries the message or a token; a refusal of briko.http that
   `post!` passes on names only the origin of a URL, because webhook
   services carry their token in the path."
  (:require [briko.http :as http]
            [briko.json :as json]
            [clojure.string :as str])
  (:import (java.net URI URISyntaxException)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-message ::too-long ::invalid-options})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Messages

(def max-segments
  "The most segments a message holds."
  1000)

(def max-chars
  "The most characters (UTF-16 units) a message holds in all."
  65536)

(def ^:private tags
  "The markup a segment may carry, as its HTML element."
  {:code "code" :strong "strong" :em "em"})

(defn- segments
  "The segments of message as [tag text] pairs, tag nil for plain text,
   refused with ::invalid-message unless message is a string or a vector
   of strings and tagged strings, and with ::too-long beyond the bounds."
  [message]
  (let [parts (cond
                (string? message) [[nil message]]
                (vector? message)
                (do (when (< max-segments (count message))
                      (refuse! ::too-long (str "a message holds at most " max-segments " segments")
                               {:limit max-segments}))
                    (mapv (fn [part]
                            (cond
                              (string? part) [nil part]
                              (and (vector? part) (= 2 (count part)) (contains? tags (first part))
                                   (string? (second part)))
                              part
                              :else (refuse! ::invalid-message
                                             "a segment is a string or [:code|:strong|:em string]" {})))
                          message))
                :else (refuse! ::invalid-message "a message is a string or a vector of segments" {}))
        n (transduce (map (fn [[_ ^String s]] (.length s))) + 0 parts)]
    (when (< max-chars n)
      (refuse! ::too-long (str "a message holds at most " max-chars " characters") {:limit max-chars}))
    parts))

(defn plain
  "message as plain text: its segments' text, without markup."
  [message]
  (str/join (map second (segments message))))

(defn escape-html
  "s with &, <, >, \" and ' written as character references, so it reads as
   text wherever HTML is parsed, in an element or in an attribute value."
  [s]
  (str/escape (str s) {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;" \' "&#39;"}))

(defn- html-text
  "s escaped, with each line break written as <br/>, since HTML collapses
   a bare line break into a space."
  [s]
  (str/replace (escape-html s) #"\r?\n" "<br/>"))

(defn html
  "message as HTML: each segment's text escaped (see `escape-html`), line
   breaks as <br/>, and a tagged segment wrapped in its element."
  [message]
  (str/join (map (fn [[tag s]]
                   (if tag
                     (let [element (tags tag)]
                       (str "<" element ">" (html-text s) "</" element ">"))
                     (html-text s)))
                 (segments message))))

(defn- formatted?
  "Whether message has a tagged segment."
  [message]
  (boolean (some first (segments message))))

;; Options

(defn- check-options!
  "Refuses opts unless it is nil or a map whose keys are among allowed."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  opts)

(defn- check!
  "Refuses the option k of opts with ::invalid-options unless (valid? v)
   holds, naming what it must be."
  [opts k valid? wanted]
  (when-not (valid? (get opts k))
    (refuse! ::invalid-options (str k " must be " wanted) {:option k})))

(defn- non-blank?
  "Whether v is a string with a non-space character."
  [v]
  (and (string? v) (not (str/blank? v))))

(defn- optional-text
  "Whether v is nil or a string with a non-space character."
  [v]
  (or (nil? v) (non-blank? v)))

;; Service bounds

(def service-max-chars
  "The longest text, in characters, each service whose API refuses longer
   text accepts: Discord's content (2000), Telegram's text (4096), and the
   Matrix event, of at most 65536 bytes (bounded here by the plain and the
   formatted body together)."
  {:discord 2000
   :telegram 4096
   :matrix 30000})

(defn- within!
  "text, refused with ::too-long when it is longer than service accepts."
  [service ^String text]
  (when-let [limit (service-max-chars service)]
    (when (< (long limit) (.length text))
      (refuse! ::too-long (str (name service) " takes at most " limit " characters") {:limit limit :service service})))
  text)

;; Payloads

(defn slack
  "A Slack incoming-webhook body {\"text\" …}. &, < and > are escaped as
   Slack asks, so text cannot form a link or a mention such as <!channel>.
   No options."
  ([message] (slack message nil))
  ([message opts]
   (check-options! opts #{})
   {"text" (str/escape (plain message) {\& "&amp;" \< "&lt;" \> "&gt;"})}))

(defn discord
  "A Discord webhook body {\"content\" … \"allowed_mentions\" {\"parse\" []}},
   which mentions nobody whatever the text holds (an @everyone in a title
   stays text). Refuses text over 2000 characters, which Discord refuses.
   No options."
  ([message] (discord message nil))
  ([message opts]
   (check-options! opts #{})
   {"content" (within! :discord (plain message))
    "allowed_mentions" {"parse" []}}))

(def ^:private matrix-msgtypes
  #{"m.text" "m.notice"})

(defn matrix
  "The content of a Matrix m.room.message event: \"msgtype\", the plain
   \"body\", and, when message has a tagged segment, \"format\"
   org.matrix.custom.html with the escaped \"formatted_body\" (see `html`).
   An empty \"m.mentions\" says the event mentions nobody, so a @room in
   the text does not notify the room in clients that read it.

   Options: :msgtype, \"m.text\" (the default) or \"m.notice\", which
   clients show as sent by a bot. Refuses text that would not fit an
   event."
  ([message] (matrix message nil))
  ([message opts]
   (check-options! opts #{:msgtype})
   (check! opts :msgtype #(or (nil? %) (matrix-msgtypes %)) "\"m.text\" or \"m.notice\"")
   (let [body (plain message)
         formatted (when (formatted? message) (html message))]
     (within! :matrix (str body formatted))
     (cond-> {"msgtype" (or (:msgtype opts) "m.text")
              "body" body
              "m.mentions" {}}
       formatted (assoc "format" "org.matrix.custom.html" "formatted_body" formatted)))))

(defn mattermost
  "A Mattermost incoming-webhook body {\"text\" …}. Mattermost reads the
   text as Markdown and acts on @channel, @all and @here in it. No
   options."
  ([message] (mattermost message nil))
  ([message opts]
   (check-options! opts #{})
   {"text" (plain message)}))

(defn rocketchat
  "A Rocket.Chat incoming-webhook body {\"text\" …}. No options."
  ([message] (rocketchat message nil))
  ([message opts]
   (check-options! opts #{})
   {"text" (plain message)}))

(defn googlechat
  "A Google Chat incoming-webhook body {\"text\" …}. No options."
  ([message] (googlechat message nil))
  ([message opts]
   (check-options! opts #{})
   {"text" (plain message)}))

(defn teams
  "A Microsoft Teams webhook body {\"type\" \"message\" \"text\" …}. No
   options."
  ([message] (teams message nil))
  ([message opts]
   (check-options! opts #{})
   {"type" "message" "text" (plain message)}))

(defn ntfy
  "An ntfy JSON publish body {\"topic\" \"title\" \"message\"}, posted to the
   server's root URL. Options: :topic (required; 1 to 64 letters, digits,
   - and _, as ntfy allows) and :title."
  [message opts]
  (check-options! opts #{:topic :title})
  (check! opts :topic #(and (string? %) (re-matches #"[-_A-Za-z0-9]{1,64}" %)) "1 to 64 letters, digits, - or _")
  (check! opts :title optional-text "a non-blank string")
  (cond-> {"topic" (:topic opts) "message" (plain message)}
    (:title opts) (assoc "title" (:title opts))))

(defn gotify
  "A Gotify message body {\"title\" \"message\" \"priority\"}. Options:
   :title and :priority, an int from 0 to 10 (5 by default)."
  ([message] (gotify message nil))
  ([message opts]
   (check-options! opts #{:title :priority})
   (check! opts :title optional-text "a non-blank string")
   (check! opts :priority #(or (nil? %) (and (int? %) (<= 0 (long %) 10))) "an int from 0 to 10")
   (cond-> {"message" (plain message) "priority" (or (:priority opts) 5)}
     (:title opts) (assoc "title" (:title opts)))))

(defn pushover
  "A Pushover message body {\"token\" \"user\" \"message\"}. Options: :token
   and :user (both required) and :title."
  [message opts]
  (check-options! opts #{:token :user :title})
  (check! opts :token non-blank? "a non-blank string")
  (check! opts :user non-blank? "a non-blank string")
  (check! opts :title optional-text "a non-blank string")
  (cond-> {"token" (:token opts) "user" (:user opts) "message" (plain message)}
    (:title opts) (assoc "title" (:title opts))))

(defn telegram
  "A Telegram sendMessage body {\"chat_id\" \"text\"}, sent without a
   parse mode, so the text is shown as written. Options: :chat-id
   (required; an int or a non-blank string such as @channel). Refuses
   text over 4096 characters, which Telegram refuses."
  [message opts]
  (check-options! opts #{:chat-id})
  (check! opts :chat-id #(or (int? %) (non-blank? %)) "an int or a non-blank string")
  {"chat_id" (:chat-id opts) "text" (within! :telegram (plain message))})

(defn opsgenie
  "An Opsgenie create-alert body {\"message\" \"alias\" \"source\"}.
   Options: :alias, which deduplicates alerts, and :source."
  ([message] (opsgenie message nil))
  ([message opts]
   (check-options! opts #{:alias :source})
   (check! opts :alias optional-text "a non-blank string")
   (check! opts :source optional-text "a non-blank string")
   (cond-> {"message" (plain message)}
     (:alias opts) (assoc "alias" (:alias opts))
     (:source opts) (assoc "source" (:source opts)))))

(defn- label-map?
  "Whether m maps Prometheus label names to strings and names an alert."
  [m]
  (and (map? m)
       (every? (fn [[k v]] (and (string? k) (re-matches #"[a-zA-Z_][a-zA-Z0-9_]*" k) (string? v))) m)
       (non-blank? (get m "alertname"))))

(defn alertmanager
  "An Alertmanager /api/v2/alerts body: one alert with the :labels given
   and the message as its \"summary\" annotation. Options: :labels
   (required; a map from label name to string holding \"alertname\")."
  [message opts]
  (check-options! opts #{:labels})
  (check! opts :labels label-map? "a map of label names to strings with an \"alertname\"")
  [{"labels" (:labels opts) "annotations" {"summary" (plain message)}}])

(def ^:private pagerduty-severities
  #{"critical" "error" "warning" "info"})

(defn pagerduty
  "A PagerDuty Events API v2 body: a trigger with the message as its
   summary. Options: :source (required), :severity (\"info\" by default,
   or \"critical\", \"error\", \"warning\"), :routing-key and :dedup-key."
  [message opts]
  (check-options! opts #{:source :severity :routing-key :dedup-key})
  (check! opts :source non-blank? "a non-blank string")
  (check! opts :severity #(or (nil? %) (pagerduty-severities %)) "one of critical, error, warning, info")
  (check! opts :routing-key optional-text "a non-blank string")
  (check! opts :dedup-key optional-text "a non-blank string")
  (cond-> {"payload" {"summary" (plain message)
                      "source" (:source opts)
                      "severity" (or (:severity opts) "info")}
           "event_action" "trigger"}
    (:routing-key opts) (assoc "routing_key" (:routing-key opts))
    (:dedup-key opts) (assoc "dedup_key" (:dedup-key opts))))

(def builders
  "The payload function of each service."
  {:slack slack
   :discord discord
   :matrix matrix
   :mattermost mattermost
   :rocketchat rocketchat
   :googlechat googlechat
   :teams teams
   :ntfy ntfy
   :gotify gotify
   :pushover pushover
   :telegram telegram
   :opsgenie opsgenie
   :alertmanager alertmanager
   :pagerduty pagerduty})

(defn payload
  "The body service takes for message, built by its function in
   `builders` with opts. Refuses an unknown service with
   ::invalid-options."
  ([service message] (payload service message nil))
  ([service message opts]
   (if-let [build (builders service)]
     (build message opts)
     (refuse! ::invalid-options (str "unknown service " (pr-str service)) {:option :service}))))

;; Requests

(defn encode-path-segment
  "s percent-encoded as one URL path segment: every byte of its UTF-8 form
   except the unreserved characters of RFC 3986 (letters, digits, - . _ ~)
   written as %XX, so a /, ?, # or % in s cannot change which resource the
   URL names."
  [s]
  (let [sb (StringBuilder.)]
    (doseq [b (.getBytes (str s) StandardCharsets/UTF_8)]
      (let [c (bit-and (long b) 0xff)]
        (if (or (<= 0x41 c 0x5a) (<= 0x61 c 0x7a) (<= 0x30 c 0x39) (#{0x2d 0x2e 0x5f 0x7e} c))
          (.append sb (char c))
          (.append sb (format "%%%02X" c)))))
    (str sb)))

(defn- json-body
  "body as JSON text with hidden code points escaped; a refusal of
   briko.json/write-string reaches the caller as it is."
  [body]
  (json/write-string body))

(defn webhook-request
  "The request map that POSTs body as JSON to url:
   {:method :post :url url :headers {\"Content-Type\" \"application/json\"}
    :body <JSON text>}. url is checked when it is sent by `post!`, whose refusals name only its
   origin. Refuses a blank
   url with ::invalid-options; a body briko.json/write-string refuses (too
   deep, not encodable as JSON, or with map keys that print to the same
   name) is refused with that refusal of briko.json, which reaches the
   caller as it is."
  [url body]
  (when-not (non-blank? url)
    (refuse! ::invalid-options "the URL must be a non-blank string" {:option :url}))
  {:method :post
   :url url
   :headers {"Content-Type" "application/json"}
   :body (json-body body)})

(defn- homeserver-base
  "homeserver without a trailing slash, refused unless it is an absolute
   http or https URL without user info, query or fragment."
  [homeserver]
  (let [^URI uri (try (URI. (str homeserver)) (catch URISyntaxException _ nil))]
    (when-not (and uri
                   (#{"http" "https"} (.getScheme uri))
                   (some? (.getHost uri))
                   (nil? (.getRawUserInfo uri))
                   (nil? (.getRawQuery uri))
                   (nil? (.getRawFragment uri)))
      (refuse! ::invalid-options "the homeserver must be an http or https URL without user info, query or fragment"
               {:option :homeserver}))
    (str/replace (str homeserver) #"/+$" "")))

(defn- identifier?
  "Whether s is a printable identifier of 1 to 255 bytes without spaces."
  [s]
  (and (string? s)
       (<= 1 (alength (.getBytes ^String s StandardCharsets/UTF_8)) 255)
       (not (re-find #"[\s\x00-\x1f\x7f-\x9f]" s))))

(defn matrix-send-request
  "The request map that sends content (see `matrix`) to the room room-id
   as an m.room.message event: PUT
   <homeserver>/_matrix/client/v3/rooms/<room-id>/send/m.room.message/<txn-id>
   with both ids percent-encoded (see `encode-path-segment`). The
   transaction id makes a repeated request send the event once; give each
   new event its own, such as a random UUID.

   room-id is the room's id as Matrix writes it, starting with !, never
   pre-encoded; txn-id and room-id are 1 to 255 bytes without spaces or
   control characters. Options: :token, sent as a Bearer Authorization
   header. Refuses what it cannot send with ::invalid-options; content
   briko.json/write-string refuses is refused with that refusal of
   briko.json, which reaches the caller as it is."
  ([homeserver room-id txn-id content] (matrix-send-request homeserver room-id txn-id content nil))
  ([homeserver room-id txn-id content opts]
   (check-options! opts #{:token})
   (check! opts :token optional-text "a non-blank string")
   (let [base (homeserver-base homeserver)]
     (when-not (and (identifier? room-id) (str/starts-with? room-id "!"))
       (refuse! ::invalid-options "the room id must start with ! and hold no spaces or control characters"
                {:option :room-id}))
     (when-not (identifier? txn-id)
       (refuse! ::invalid-options "the transaction id must hold 1 to 255 bytes without spaces or control characters"
                {:option :txn-id}))
     {:method :put
      :url (str base "/_matrix/client/v3/rooms/" (encode-path-segment room-id)
                "/send/m.room.message/" (encode-path-segment txn-id))
      :headers (cond-> {"Content-Type" "application/json"}
                 (:token opts) (assoc "Authorization" (str "Bearer " (:token opts))))
      :body (json-body content)})))

(defn- origin-of
  "The origin scheme://host[:port] of the URL string s, or nil when s is
   not an absolute URI with a host."
  [s]
  (when (string? s)
    (let [^URI uri (try (URI. s) (catch URISyntaxException _ nil))]
      (when (and uri (.getScheme uri) (.getHost uri))
        (str (.getScheme uri) "://" (.getHost uri)
             (when (not= -1 (.getPort uri)) (str ":" (.getPort uri))))))))

(defn- origin-only
  "data with :url and :location cut to their origins, each removed when
   it has none."
  [data]
  (reduce (fn [m k]
            (if (contains? m k)
              (if-let [o (origin-of (get m k))] (assoc m k o) (dissoc m k))
              m))
          data
          [:url :location]))

(defn- jdk-cause
  "The cause of e when no link of its chain, taken up to 32 links, is an
   ExceptionInfo, whose data could name the URL; else nil."
  [e]
  (let [cause (ex-cause e)]
    (when (not-any? #(instance? clojure.lang.ExceptionInfo %)
                    (take 32 (take-while some? (iterate ex-cause cause))))
      cause)))

(defn post!
  "Sends request, a map from `webhook-request` or `matrix-send-request`,
   through briko.http/request with http-opts (such as :transport,
   :timeout-ms or :connect-timeout-ms; the request's headers are merged
   over any :headers given there) and returns its answer. Every rule and
   refusal of briko.http applies; no refusal carries a header value.

   Webhook services carry their token in the URL's path (Telegram's
   /bot<token>/, Slack's /services/T/B/<secret>, Discord's
   /api/webhooks/<id>/<token>), so a refusal of briko.http is passed on
   with the same :type, message and data, except that :url and :location
   name only the scheme, host and port, and with at most a JDK exception
   as cause. An exception that is not a refusal of briko.http, such as
   briko.http.fake's ::unscripted or one a caller's transport or callback
   throws outside briko.http's contract, passes as it is. The answer's
   :url is the full URL, token included."
  ([request] (post! request nil))
  ([{:keys [method url headers body]} http-opts]
   (try
     (http/request method url (assoc http-opts
                                     :headers (merge (:headers http-opts) headers)
                                     :body body))
     (catch clojure.lang.ExceptionInfo e
       (throw (if (http/refusal? e)
                (ex-info (ex-message e) (origin-only (ex-data e)) (jdk-cause e))
                e))))))
