;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http.fake
  "A scripted `briko.http/Transport` for tests: it answers each hop of
   `briko.http/request` from a script instead of opening a connection,
   and records every hop it was handed.

     (def transport
       (fake/transport [[[:get \"https://api.example.org/v1/items\"] {:status 200 :body \"[]\"}]
                        [[:get #(str/starts-with? % \"https://api.example.org/v1/items/\")]
                         {:status 404}]
                        [[:post \"https://api.example.org/v1/items\"] (fake/timed-out)]
                        [(fn [hop] (= :delete (:method hop))) {:status 204}]]))
     (http/request :get \"https://api.example.org/v1/items\" {:transport transport})
     (fake/calls transport) ;; => [{:method :get :url \"https://api.example.org/v1/items\" :headers {} :body nil}]

   A rule is a pair of a matcher and a response, and the first rule whose
   matcher accepts the hop answers. A matcher is a vector of a method
   keyword and a URL, which is a string matching the URL exactly, query
   included, or a predicate of the URL string; or a predicate of the hop
   {:method :url :headers :body}. A response is a map, or a function of
   the hop returning one, for a script whose answers depend on what
   happened before (`in-turn` builds one).

   A response map holds the parts of an answer the test cares about:

     - :status, an int from 100 to 599: 200.
     - :headers, a map from header name to a string or a vector of
       strings: none. Names are lower-cased as `request` reports them.
       State content-length to exercise the refusal of a body declared
       larger than :max-bytes.
     - :body, a string (sent as UTF-8), a byte array, or a function of no
       arguments returning a fresh InputStream, called once per answer:
       empty. `partial-body`, `stalled-body` and `sized-body` build such
       functions. The body of a HEAD answer is always empty, as from a
       server.
     - :failure, one of `briko.http/failures`: the hop fails as that
       instead of answering. `timed-out`, `connect-failed`,
       `connect-timeout` and `tls-failed` build these.

   A hop no rule matches is recorded and then refused with ::unscripted,
   whose message and data name the method and URL, unless the transport
   was built with an :unmatched response. ::unscripted is not a refusal
   of briko.http, so a caller that handles those still fails loudly on a
   hop its script forgot.

   The fake is interchangeable with `briko.http/jdk-transport` for the
   same request. briko.http checks the options, the URL and its scheme
   and the headers before it opens any transport, follows redirects under
   its own rules and reads the body the fake hands back within
   :max-bytes, the deadline, :idle-timeout-ms and the line limits. A
   request the real transport refuses is refused here too, and a body
   over the limit is refused although it came from a script.

   `clock` is a fake `briko.http.json/Clock` whose sleeps return at once
   and move its time forward, so retries are tested without waiting.

   The state of a fake, its log, belongs to the transport value, so two
   tests with two fakes share nothing."
  (:require [briko.http :as http]
            [briko.http.json :as hjson]
            [clojure.string :as str])
  (:import (java.io ByteArrayInputStream IOException InputStream)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::unscripted ::invalid-script ::invalid-response})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Failures

(defn timed-out
  "The response of a hop whose response headers did not arrive within
   its timeout. briko.http refuses it as ::briko.http/timeout, or as
   ::briko.http/idle-timeout when :idle-timeout-ms was the shorter bound."
  []
  {:failure ::http/timeout})

(defn connect-failed
  "The response of a hop whose connection was refused or reset."
  []
  {:failure ::http/connect-failed})

(defn connect-timeout
  "The response of a hop whose connection took longer than
   :connect-timeout-ms to open."
  []
  {:failure ::http/connect-timeout})

(defn tls-failed
  "The response of a hop whose TLS handshake failed."
  []
  {:failure ::http/tls-failed})

;; Bodies

(defn- utf-8
  "The UTF-8 bytes of s."
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- body-bytes
  "x, a string or a byte array, as bytes."
  ^bytes [x]
  (if (string? x) (utf-8 x) x))

(defn- stream
  "An InputStream that reads from the stream in until it ends and then
   calls (at-end), which returns -1 to end the stream or throws. close
   calls (on-close)."
  ^InputStream [^InputStream in at-end on-close]
  (proxy [InputStream] []
    (read
      ([] (let [b (.read in)] (if (neg? b) (long (at-end)) b)))
      ([bs] (let [n (.read in ^bytes bs)] (if (neg? n) (long (at-end)) n)))
      ([bs off len] (let [n (.read in ^bytes bs (int off) (int len))] (if (neg? n) (long (at-end)) n))))
    (close [] (on-close))))

(defn- failing
  "An IOException whose cause carries the failure f, as `briko.http/-send`
   describes for a body stream."
  ^IOException [f]
  (IOException. "the fake body failed" (ex-info "the fake body failed" {::http/failure f})))

(defn partial-body
  "A body that delivers the string or bytes x and then fails as failure,
   one of `briko.http/failures`, instead of ending: ::briko.http/failed,
   a connection reset, by default. ::briko.http/timeout and
   ::briko.http/idle-timeout stand for a transfer cut off by the
   deadline or by silence, without waiting for either."
  ([x] (partial-body x ::http/failed))
  ([x failure]
   (when-not (contains? http/failures failure)
     (refuse! ::invalid-script (str "the failure must be one of " (pr-str (sort http/failures))) {}))
   (let [bs (body-bytes x)]
     (fn []
       (stream (ByteArrayInputStream. bs) (fn [] (throw (failing failure))) (fn []))))))

(defn stalled-body
  "A body that delivers the string or bytes x and then sends nothing
   until it is closed, so the request's own :timeout-ms or
   :idle-timeout-ms cuts it off as it would a stalled server."
  [x]
  (let [bs (body-bytes x)]
    (fn []
      (let [closed (promise)]
        (stream (ByteArrayInputStream. bs)
                (fn [] @closed (throw (IOException. "the fake body was closed")))
                (fn [] (deliver closed true)))))))

(defn sized-body
  "A body of n bytes of the letter a, generated as it is read, for
   bodies too large to hold in a script."
  [n]
  (when-not (and (int? n) (<= 0 (long n)))
    (refuse! ::invalid-script "the size must be a non-negative int" {}))
  (fn []
    (let [left (volatile! (long n))
          fill! (fn [^bytes bs off len]
                  (let [k (min (long len) (long @left))]
                    (if (and (zero? k) (pos? (long len)))
                      -1
                      (do (java.util.Arrays/fill bs (int off) (int (+ (long off) k)) (byte 97))
                          (vswap! left - k)
                          k))))]
      (proxy [InputStream] []
        (read
          ([] (if (pos? (long @left)) (do (vswap! left dec) 97) -1))
          ([bs] (fill! bs 0 (alength ^bytes bs)))
          ([bs off len] (fill! bs off len)))))))

(defn in-turn
  "A response function that answers with each of responses in turn, one
   per hop it is asked for, and with the last once they are used up: a
   server that fails twice and then answers, for instance."
  [& responses]
  (when (empty? responses)
    (refuse! ::invalid-script "in-turn needs at least one response" {}))
  (let [left (atom (vec responses))]
    (fn [_hop]
      (let [[r] (swap-vals! left #(if (next %) (subvec % 1) %))]
        (first r)))))

;; Responses

(defn- header-values?
  "Whether v is a string or a vector of strings."
  [v]
  (or (string? v) (and (vector? v) (every? string? v))))

(def ^:private response-checks
  "key -> [valid? description]."
  {:status [(fn [x] (and (int? x) (<= 100 (long x) 599))) "an int from 100 to 599"]
   :headers [(fn [x] (and (map? x)
                          (every? (fn [[k v]] (and (or (string? k) (keyword? k)) (header-values? v))) x)))
             "a map from header name to a string or a vector of strings"]
   :body [(fn [x] (or (string? x) (bytes? x) (fn? x))) "a string, a byte array or a function returning an InputStream"]
   :failure [http/failures (str "one of " (pr-str (sort http/failures)))]})

(defn- check-response!
  "Returns response, or refuses with type when it is not a map or a key
   is unknown or invalid."
  [type response]
  (when-not (map? response)
    (refuse! type "a response must be a map" {}))
  (doseq [[k v] response
          :let [[valid? wanted] (get response-checks k)]]
    (cond
      (nil? valid?) (refuse! type (str "unknown response key " k) {:key k})
      (not (valid? v)) (refuse! type (str k " must be " wanted) {:key k})))
  response)

;; Rules

(defn- check-matcher!
  "Refuses with ::invalid-script unless m is a function or a vector of a
   method keyword and a URL string or predicate."
  [m]
  (when-not (or (fn? m)
                (and (vector? m) (= 2 (count m)) (keyword? (first m))
                     (or (string? (second m)) (fn? (second m)))))
    (refuse! ::invalid-script
             "a matcher must be [method url], url a string or a predicate of the URL, or a predicate of the hop"
             {})))

(defn- check-rules!
  "Returns rules as a vector of [matcher response], or refuses with
   ::invalid-script."
  [rules]
  (when-not (sequential? rules)
    (refuse! ::invalid-script "the rules must be a sequence of [matcher response] pairs" {}))
  (mapv (fn [rule]
          (when-not (and (vector? rule) (= 2 (count rule)))
            (refuse! ::invalid-script "a rule must be a [matcher response] pair" {}))
          (let [[m r] rule]
            (check-matcher! m)
            (when-not (fn? r) (check-response! ::invalid-script r))
            rule))
        rules))

(defn- matches?
  "Whether the matcher m accepts hop."
  [m {:keys [method url] :as hop}]
  (if (fn? m)
    (boolean (m hop))
    (let [[want-method want-url] m]
      (and (= want-method method)
           (if (fn? want-url) (boolean (want-url url)) (= want-url url))))))

(defn- respond
  "The checked response of the rules, or of unmatched when none matches,
   for hop. Refuses with ::unscripted when neither answers."
  [rules unmatched hop]
  (let [spec (or (some (fn [[m r]] (when (matches? m hop) r)) rules)
                 unmatched
                 (refuse! ::unscripted
                          (str "no rule of the fake transport matches " (pr-str (:method hop)) " " (:url hop))
                          {:method (:method hop) :url (:url hop)}))]
    (check-response! ::invalid-response (if (fn? spec) (spec hop) spec))))

(defn- answer
  "The `briko.http/-send` answer to hop from response: a failure thrown as
   the transport contract describes, or {:status :headers :body} with the
   headers lower-cased into vectors and the body as a fresh InputStream."
  [hop {:keys [status headers body failure]}]
  (when failure
    (throw (ex-info (str "the fake transport fails the hop with " failure) {::http/failure failure})))
  {:status (or status 200)
   :headers (into (sorted-map)
                  (for [[k v] headers]
                    [(str/lower-case (name k)) (if (string? v) [v] v)]))
   :body (cond
           (or (= :head (:method hop)) (nil? body)) (ByteArrayInputStream. (byte-array 0))
           (fn? body) (let [in (body)]
                        (when-not (instance? InputStream in)
                          (refuse! ::invalid-response "a :body function must return an InputStream" {}))
                        in)
           :else (ByteArrayInputStream. (body-bytes body)))})

;; The transport

(defprotocol ^:private Recorder
  "The log of a fake transport."
  (-calls [transport] "Every hop so far, in order."))

(defrecord ^:private FakeTransport [rules unmatched log]
  http/Transport
  (-open [_ opts]
    (let [connect-to (:connect-to opts)]
      (reify http/Connection
        (-send [_ hop]
          (let [hop (cond-> (select-keys hop [:method :url :headers :body])
                      connect-to (assoc :connect-to connect-to))]
            (swap! log conj hop)
            (answer hop (respond rules unmatched hop))))
        (-close [_] nil))))
  Recorder
  (-calls [_] @log))

(defn transport
  "A `briko.http/Transport` answering from rules, a sequence of [matcher
   response] pairs as the namespace docstring describes. Options:

     - :unmatched, the response, map or function, for a hop no rule
       matches: none, so such a hop is refused with ::unscripted.

   Refuses with ::invalid-script when a rule, matcher or response is
   malformed. A response function's answer is checked when it is called,
   and refused there with ::invalid-response."
  ([rules] (transport rules nil))
  ([rules opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-script "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:unmatched} (keys opts)))]
     (refuse! ::invalid-script (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (let [unmatched (:unmatched opts)]
     (when (and (some? unmatched) (not (fn? unmatched)))
       (check-response! ::invalid-script unmatched))
     (->FakeTransport (check-rules! rules) unmatched (atom [])))))

(defn calls
  "Every hop the fake transport was handed, in order, as maps {:method
   :url :headers :body}: :url the URL with the query of the request
   appended, :headers the request headers as briko.http sends them, a
   map from name to value, and :body the request body as a byte array or
   nil. A hop sent with :connect-to also carries it. Each redirect
   followed is a hop of its own. A hop no rule matched is in the log too;
   a request briko.http refused before sending never reached the
   transport and is not."
  [fake]
  (when-not (instance? FakeTransport fake)
    (refuse! ::invalid-script "not a transport built by briko.http.fake/transport" {}))
  (-calls fake))

;; The clock

(defrecord ^:private FakeClock [now slept]
  hjson/Clock
  (-now-ms [_] @now)
  (-sleep-ms [_ ms]
    (swap! slept conj ms)
    (swap! now + (long ms))))

(defn clock
  "A `briko.http.json/Clock` that starts at start-ms, epoch milliseconds
   (0 by default), and records every sleep instead of waiting: a sleep
   returns at once and moves the clock's time forward by its length."
  ([] (clock 0))
  ([start-ms]
   (when-not (int? start-ms)
     (refuse! ::invalid-script "the start time must be an int of epoch milliseconds" {}))
   (->FakeClock (atom (long start-ms)) (atom []))))

(defn sleeps
  "Every sleep the fake clock was asked for, in milliseconds, in order."
  [fake]
  (when-not (instance? FakeClock fake)
    (refuse! ::invalid-script "not a clock built by briko.http.fake/clock" {}))
  @(:slept fake))
