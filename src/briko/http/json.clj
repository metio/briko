;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http.json
  "Calls JSON HTTP APIs: `get-json` answers the parsed body of one
   resource, `get-pages` every item of a paginated list, and `post-json`
   the parsed answer to a JSON body it posts. All go through
   `briko.http/request` and `briko.json`, so every bound of those holds,
   and both refuse an answer they cannot use with a stable :type.

   A 2xx body is parsed by `briko.json/parse-bytes` within :max-bytes, keys
   as keywords unless :json says otherwise; an empty or blank body is nil.
   Bodies are asked for and decoded as gzip or deflate unless the caller
   passes {:decompress? false}.

   Any other status is refused, classified by what a caller does next:

     - ::auth, 401, and 403 without a rate limit: the credentials are
       missing, wrong or lack the right.
     - ::not-found, 404 and 410.
     - ::rate-limited, 429, and 403 that names a wait (Retry-After) or an
       exhausted limit (X-RateLimit-Remaining: 0). :wait-ms carries the
       wait the server asked for when it names one.
     - ::server, any 5xx.
     - ::client, any other status: 3xx, which is answered when
       :max-redirects is 0 or the redirect was not followed, and the
       remaining 4xx.

   Such a refusal carries :status, :url (scheme, host, port and path, as
   `briko.http/redacted-url` gives it) and :excerpt, the start of the body
   on one line, at most 200 code points, with hidden code points shown as
   \\uXXXX escapes, so a server's answer cannot move a terminal's cursor
   or hide text in a log. A body that is not JSON is refused with
   ::decode. Refusals of `briko.http/request` pass through unchanged;
   briko.json options under :json that briko.json refuses are refused
   with ::invalid-options before any request is sent, the briko.json
   refusal as its cause.

   500, 502, 503, 504 and the rate-limited statuses are transient: the
   request is repeated after each pause of :retry-pauses-ms, or after the
   wait the server asked for when that is longer. A server asking for
   more than :max-wait-ms is refused at once, its wait in :wait-ms, so a
   caller can come back later instead of holding a thread. A GET is
   repeated, so a repeat cannot double an effect, unless it is a
   `post-json` its caller declares idempotent with {:idempotent? true},
   such as a read-only JSON-RPC method; any other POST is sent once and
   a transient answer refused. Waiting goes through the briko.clock
   `Clock` passed as :clock, `briko.clock/system` when nil, so tests do
   not wait; the same clock reaches `briko.http/request`, whose deadline
   it measures.

   `get-pages` follows the Link header's rel=\"next\" URL (RFC 8288) while
   the server sends one; a next URL on another origin than the first URL
   is refused with ::link-refused, because the request headers, the token
   among them, would travel with it. A server that sends no Link header
   is walked by :page-param, the name of its page number parameter:
   pages 1, 2, … until a page is empty or shorter than the first, whose
   length is the size the server pages by, since a server may cap the
   size asked for without saying so. Without either, the first page is
   the list. {:links :ignore} walks by :page-param even when the server
   sends a Link header, for a server whose links name an address the
   client does not reach it at, such as a forge behind an SSH tunnel whose
   links carry its external URL. A list longer than :max-pages pages is refused with
   ::too-many-pages instead of being cut short."
  (:require [briko.clock :as clock]
            [briko.http :as http]
            [briko.json :as json]
            [briko.text :as text]
            [clojure.string :as str])
  (:import (java.net URI)
           (java.nio.charset StandardCharsets)
           (java.time ZonedDateTime)
           (java.time.format DateTimeFormatter)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::auth ::not-found ::rate-limited ::server ::client ::decode
    ::link-refused ::too-many-pages ::invalid-options ::interrupted})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type,
   with cause as its cause."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Options

(def defaults
  "The options of this namespace and their defaults; every other option
   goes to `briko.http/request`, whose :as this namespace sets.

   - :json, options of `briko.json/parse-bytes`: {:keys :keyword}, with
     :max-bytes that of the request unless given, checked before anything
     is sent.
   - :retry-pauses-ms, the pause before each repeat of a transient
     answer, each an int from 0 to `briko.clock/max-sleep-ms`; its length
     is how many repeats a request gets, at most 10: [2000 10000].
   - :max-wait-ms, the longest wait a server may ask for and still be
     waited for, an int from 0 to `briko.clock/max-sleep-ms`: 60 s.
   - :clock, the briko.clock `Clock` to wait and measure on, or nil for
     `briko.clock/system`: nil.

   `get-pages` also takes:

   - :items, a function from a parsed page to its list of items: identity.
   - :page-param, the name of the page number query parameter for a
     server that sends no Link header, or nil to read one page: nil.
   - :max-pages, the most pages to read: 100.
   - :links, :follow to follow the Link header's next URL, or :ignore to
     walk by :page-param alone, never reading the header: :follow.

   `post-json` also takes:

   - :idempotent?, whether the call may be repeated after a transient
     answer without doubling its effect: false, so it is sent once."
  {:json {:keys :keyword}
   :retry-pauses-ms [2000 10000]
   :max-wait-ms 60000
   :clock nil
   :items identity
   :page-param nil
   :max-pages 100
   :links :follow
   :idempotent? false})

(defn- sleep-length?
  "Whether x is an int from 0 to `briko.clock/max-sleep-ms`, a length
   `briko.clock/sleep!` takes."
  [x]
  (and (int? x) (<= 0 (long x) (long clock/max-sleep-ms))))

(def ^:private option-checks
  "key -> [valid? description] for the options of this namespace."
  {:json [(fn [x] (or (nil? x) (map? x))) "nil or a map of briko.json options"]
   :retry-pauses-ms [(fn [x] (and (vector? x) (<= (count x) 10) (every? sleep-length? x)))
                     (str "a vector of at most 10 ints from 0 to " clock/max-sleep-ms)]
   :max-wait-ms [sleep-length? (str "an int from 0 to " clock/max-sleep-ms)]
   :clock [(fn [x] (or (nil? x) (clock/clock? x))) "nil or a briko.clock/Clock"]
   :items [ifn? "a function"]
   :page-param [(fn [x] (or (nil? x) (and (string? x) (not (str/blank? x))))) "nil or a non-blank string"]
   :max-pages [(fn [x] (and (int? x) (pos? (long x)))) "a positive int"]
   :links [#{:follow :ignore} ":follow or :ignore"]
   :idempotent? [boolean? "a boolean"]})

(def ^:private page-options
  "The options only `get-pages` takes."
  #{:items :page-param :max-pages :links})

(defn- check-json-options!
  "Refuses with ::invalid-options the briko.json options json when
   `briko.json/parse-bytes` refuses them. An empty input makes briko.json
   check every option and read no value, so neither a :keys function nor
   :expect is called."
  [json]
  (try
    (json/parse-bytes (byte-array 0) json)
    (catch clojure.lang.ExceptionInfo e
      (when (= ::json/invalid-options (:type (ex-data e)))
        (refuse! ::invalid-options (str ":json holds options briko.json refuses: " (ex-message e))
                 {:option :json} e)))))

(defn- split-options
  "opts split into [the options of this namespace merged over `defaults`,
   the options for `briko.http/request`], refusing with ::invalid-options
   an invalid option, an option of `get-pages` given to another function,
   :idempotent? given to a GET, :as, which this namespace sets, and :body,
   which `post-json` takes as an argument. call is :get-json, :get-pages
   or :post-json."
  [opts call]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (doseq [k [:as :body]]
    (when (contains? opts k)
      (refuse! ::invalid-options (str k " is set by briko.http.json") {:option k})))
  (when-let [k (and (not= :get-pages call) (first (sort (filter page-options (keys opts)))))]
    (refuse! ::invalid-options (str k " applies only to get-pages") {:option k}))
  (when (and (not= :post-json call) (contains? opts :idempotent?))
    (refuse! ::invalid-options ":idempotent? applies only to post-json; a GET is always repeated" {:option :idempotent?}))
  (when (and (= :post-json call) (contains? opts :retry-pauses-ms) (not (:idempotent? opts)))
    (refuse! ::invalid-options ":retry-pauses-ms needs :idempotent? true; a POST is otherwise sent once" {:option :retry-pauses-ms}))
  (let [own (merge defaults (select-keys opts (keys defaults)))]
    (doseq [[k [valid? wanted]] option-checks]
      (when-not (valid? (get own k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    (check-json-options! (:json own))
    [own (cond-> (merge {:decompress? true}
                        (apply dissoc opts (keys defaults))
                        {:as :bytes})
           (:clock own) (assoc :clock (:clock own)))]))

;; Rate limits

(defn- header
  "The first value of the header named name, lower case, in headers, a
   map from lower-cased name to a vector of values as `briko.http/request`
   answers, trimmed; nil when absent."
  [headers name]
  (some-> (first (get headers name)) str/trim))

(defn- seconds
  "s as a count of seconds, when it is 1 to 12 decimal digits; else nil."
  [s]
  (when (and s (re-matches #"[0-9]{1,12}" s))
    (parse-long s)))

(defn- http-date-ms
  "The epoch milliseconds of s, an HTTP date (RFC 1123), or nil."
  [s]
  (when s
    (try (.toEpochMilli (.toInstant (ZonedDateTime/parse ^String s DateTimeFormatter/RFC_1123_DATE_TIME)))
         (catch Exception _ nil))))

(defn- until-ms
  "The milliseconds from now-ms to at-ms, both epoch milliseconds, held
   within Long/MIN_VALUE and Long/MAX_VALUE."
  ^long [at-ms now-ms]
  (let [at (long at-ms)
        now (long now-ms)
        d (unchecked-subtract at now)]
    ;; The difference overflowed when the operands' signs differ and the
    ;; result's sign is not the minuend's.
    (if (neg? (bit-and (bit-xor at now) (bit-xor at d)))
      (if (neg? at) Long/MIN_VALUE Long/MAX_VALUE)
      d)))

(defn rate-wait-ms
  "The milliseconds a server asks for before the next request, read from
   headers, a map from lower-cased name to a vector of values, at now-ms,
   the epoch milliseconds: the longer of Retry-After (seconds or an HTTP
   date) and, once X-RateLimit-Remaining is 0, the time until
   X-RateLimit-Reset (epoch seconds). 0 when the headers ask for no wait
   or name it in a form not read here; Long/MAX_VALUE when the wait is
   longer than a long holds."
  [headers now-ms]
  (let [retry (header headers "retry-after")
        retry-ms (or (some-> (seconds retry) (* 1000))
                     (some-> (http-date-ms retry) (until-ms now-ms)))
        reset-ms (when (= "0" (header headers "x-ratelimit-remaining"))
                   (some-> (seconds (header headers "x-ratelimit-reset")) (* 1000) (until-ms now-ms)))]
    (max 0 (long (or retry-ms 0)) (long (or reset-ms 0)))))

(defn- rate-limited?
  "Whether the answer with status and headers is a rate limit: 429, or
   403 that names a wait or an exhausted limit."
  [status headers]
  (or (= 429 status)
      (and (= 403 status)
           (boolean (or (header headers "retry-after")
                        (= "0" (header headers "x-ratelimit-remaining")))))))

;; Refusals

(defn- excerpt
  "The start of body, bytes read as UTF-8 with malformed bytes replaced,
   as `briko.text/excerpt` writes it: one printable line of at most 200
   columns, … marking the cut, escape sequences removed, runs of
   whitespace turned into one space and every hidden code point written
   as \\uXXXX."
  [^bytes body]
  (text/excerpt (String. body StandardCharsets/UTF_8) {:max-columns 200}))

(defn- status-type
  "The refusal :type of an answer with status and headers."
  [status headers]
  (cond
    (rate-limited? status headers) ::rate-limited
    (#{401 403} status) ::auth
    (#{404 410} status) ::not-found
    (<= 500 status 599) ::server
    :else ::client))

(defn- refuse-status!
  "Refuses the answer resp to a request with method (\"GET\" or
   \"POST\"), a response of `briko.http/request` with a byte body, by its
   status, with extra merged into the data."
  [method {:keys [status headers body url]} extra]
  (let [text (excerpt (or body (byte-array 0)))
        safe-url (http/redacted-url url)]
    (refuse! (status-type status headers)
             (str method " " safe-url " answered " status (when (seq text) (str ": " text)))
             (cond-> (merge {:status status :url safe-url} extra)
               (seq text) (assoc :excerpt text)))))

;; Getting

(def ^:private transient-statuses
  "Statuses a server answers for a moment and then not."
  #{500 502 503 504})

(defn- sleep!
  "Waits ms on clock, refusing with ::interrupted when interrupted."
  [c ms url]
  (try
    (clock/sleep! c ms)
    (catch InterruptedException e
      (.interrupt (Thread/currentThread))
      (refuse! ::interrupted "interrupted while waiting to repeat a request"
               {:url (http/redacted-url url)} e))))

(defn- fetch
  "The 2xx answer of a request of method (:get or :post) to url with the
   request options http-opts, repeating a transient answer as the
   namespace docstring describes under own, the options of this
   namespace; any other answer is refused. A POST is repeated only when
   own says it is idempotent."
  [method url own http-opts]
  (let [c (clock/of (:clock own))
        max-wait (long (:max-wait-ms own))
        label (str/upper-case (name method))]
    (loop [pauses (when (or (= :get method) (:idempotent? own)) (seq (:retry-pauses-ms own)))]
      (let [{:keys [status headers] :as resp} (http/request method url http-opts)]
        (cond
          (<= 200 status 299) resp

          (or (transient-statuses status) (rate-limited? status headers))
          (let [wait (rate-wait-ms headers (clock/wall-ms c))
                extra (when (pos? wait) {:wait-ms wait})]
            (if (or (nil? pauses) (< max-wait wait))
              (refuse-status! label resp extra)
              (do (sleep! c (max (long (first pauses)) wait) url)
                  (recur (next pauses)))))

          :else (refuse-status! label resp nil))))))

(defn- parse
  "The JSON value of the 2xx answer resp to a request with method label
   under own, nil for an empty or blank body, refusing a body briko.json
   does not read with ::decode."
  [label {:keys [body url]} own http-opts]
  (let [^bytes body body]
    (when-not (str/blank? (String. body StandardCharsets/UTF_8))
      (try
        (json/parse-bytes body (merge {:max-bytes (:max-bytes http-opts (:max-bytes http/defaults))}
                                      (:json own)))
        (catch clojure.lang.ExceptionInfo e
          (if (json/refusal? e)
            (refuse! ::decode (str label " " (http/redacted-url url) " answered no JSON that can be read: " (ex-message e))
                     {:url (http/redacted-url url) :reason (:type (ex-data e))} e)
            (throw e)))))))

(defn get-json
  "The parsed JSON body of a GET of url. opts are those of `defaults`
   except the paging ones, and any option of `briko.http/request` other
   than :as, such as :headers, :query, :max-bytes or :transport. Refuses
   as the namespace docstring describes, after repeating a transient
   answer."
  ([url] (get-json url nil))
  ([url opts]
   (let [[own http-opts] (split-options opts :get-json)]
     (parse "GET" (fetch :get url own http-opts) own http-opts))))

(defn- json-headers
  "headers with Content-Type and Accept set to application/json unless a
   string or keyword key names them in any case. Anything that is not a
   map is answered as it is, and keys of other types are left in place,
   so briko.http refuses them as it refuses them for any request."
  [headers]
  (if-not (map? headers)
    headers
    (let [given (into #{} (keep (fn [k] (when (or (string? k) (keyword? k)) (str/lower-case (name k))))) (keys headers))]
      (cond-> headers
        (not (given "content-type")) (assoc "Content-Type" "application/json")
        (not (given "accept")) (assoc "Accept" "application/json")))))

(defn post-json
  "The parsed JSON answer to a POST of body, any value
   `briko.json/write-string` writes, to url as `application/json`. opts
   are those of `get-json` plus :idempotent? (see `defaults`); the
   request carries `Content-Type: application/json` and `Accept:
   application/json` unless :headers names them. Refuses as `get-json`
   does, a :headers that briko.http refuses included. A transient
   answer is repeated only with {:idempotent? true}, and
   :retry-pauses-ms is refused without it, so a call that is not safe
   to repeat is never sent twice."
  ([url body] (post-json url body nil))
  ([url body opts]
   (let [[own http-opts] (split-options opts :post-json)
         http-opts (-> http-opts
                       (assoc :headers (json-headers (get http-opts :headers {})))
                       (assoc :body (.getBytes ^String (json/write-string body) StandardCharsets/UTF_8)))]
     (parse "POST" (fetch :post url own http-opts) own http-opts))))

;; Paging

(defn- link-params-next?
  "Whether the parameters of a Link value, the text after its <URI>,
   name the relation next."
  [params]
  (boolean
   (some (fn [[_ quoted bare]]
           (some #{"next"} (str/split (str/lower-case (str/trim (or quoted bare ""))) #"\s+")))
         (re-seq #"(?i);\s*rel\s*=\s*(?:\"([^\"]*)\"|([^\s;,\"]+))" params))))

(defn- next-link
  "The URI reference of the first rel=\"next\" link in headers, as written,
   or nil."
  [headers]
  (some (fn [[_ target params]] (when (link-params-next? params) target))
        (re-seq #"<([^>]*)>((?:\s*;[^,<]*)*)" (str/join "," (get headers "link")))))

(defn- origin
  "The origin of uri as [scheme host port], lower-cased, with the default
   port of the scheme when the URI names none."
  [^URI uri]
  (let [scheme (some-> (.getScheme uri) str/lower-case)]
    [scheme
     (some-> (.getHost uri) str/lower-case)
     (let [port (.getPort uri)]
       (if (neg? port) (if (= "https" scheme) 443 80) port))]))

(defn- resolve-next
  "The absolute URL of the next link target, resolved against base, the
   URL that answered, refusing with ::link-refused one that is not a
   valid URI or leaves the origin of first-url, the first URL."
  [target base first-url]
  (let [refused (fn [why] (refuse! ::link-refused (str "the next page link " why)
                                   {:url (http/redacted-url base)}))
        ^URI uri (try (.resolve (URI. (str base)) (URI. ^String target))
                      (catch Exception _ (refused "is not a valid URI")))]
    (when-not (= (origin (URI. (str first-url))) (origin uri))
      (refused "leaves the origin of the first page"))
    (str uri)))

(defn get-pages
  "Every item of the paginated list at url, in order, as a vector. opts
   are those of `get-json` plus :items, :page-param, :max-pages and
   :links (see `defaults`). :query applies to the first request and to
   every page :page-param counts; a next link is followed as the server
   wrote it, unless :links is :ignore.
   Refuses as `get-json` does, a page whose items are not sequential
   with ::decode, and the cases the namespace docstring names."
  ([url] (get-pages url nil))
  ([url opts]
   (let [[own http-opts] (split-options opts :get-pages)
         {:keys [items page-param max-pages links]} own
         follow? (= :follow links)
         query (:query http-opts)
         page-opts (fn [page] (cond-> http-opts
                                page-param (assoc :query (assoc query page-param page))))]
     (loop [request-url url
            req-opts (page-opts 1)
            page 1
            size nil
            acc []]
       (let [resp (fetch :get request-url own req-opts)
             xs (items (parse "GET" resp own req-opts))
             _ (when-not (or (nil? xs) (sequential? xs))
                 (refuse! ::decode (str "page " page " of " (http/redacted-url request-url) " holds no list of items")
                          {:url (http/redacted-url request-url) :page page}))
             size (or size (count xs))
             acc (into acc xs)
             target (when follow? (next-link (:headers resp)))
             more? (and (seq xs)
                        (or target
                            (and page-param
                                 (or (not follow?) (nil? (get-in resp [:headers "link"])))
                                 (<= (long size) (count xs)))))]
         (cond
           (not more?) acc

           (<= (long max-pages) page)
           (refuse! ::too-many-pages (format "the list at %s has more than %d pages" (http/redacted-url url) max-pages)
                    {:url (http/redacted-url url) :limit max-pages})

           target
           (recur (resolve-next target (:url resp) url) (dissoc http-opts :query) (inc page) size acc)

           :else
           (recur url (page-opts (inc page)) (inc page) size acc)))))))
