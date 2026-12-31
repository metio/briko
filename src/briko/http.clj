;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http
  "Makes one HTTP request and comes back within a deadline, with a body of
   bounded size, or refuses.

   `request` returns {:status :headers :body :url}: :headers maps each
   lower-cased response header name to the vector of its values, :body is
   a byte array, or a string with {:as :text}, and :url is the URL that
   answered, which differs from the one asked for only after a redirect.
   Every status is an answer, 4xx and 5xx included; `ok?` tells a 2xx.

   Every request is bounded:

     - :connect-timeout-ms bounds opening the connection, including the
       TLS handshake, and :timeout-ms the whole request: connecting,
       sending, every redirect, the response headers and the last byte of
       the body. A server that answers the headers and then sends the body
       one byte at a time is cut off at :timeout-ms like one that never
       answers. java.net.http applies its own request timeout only until
       the headers arrive, so the body is read on a thread of its own and
       abandoned at the deadline.
     - The body is read into memory up to :max-bytes. A response whose
       Content-Length exceeds the limit is refused before its body is
       read, and one without a length is refused as soon as it passes the
       limit; a body is never cut short and returned.
     - The URL must be https, or http to a loopback host as
       briko.net/loopback-host? judges it: `localhost`, an IPv4 address
       in 127.0.0.0/8 in dotted decimal without leading zeros, or ::1 in
       brackets. Host names are never resolved to decide this. Plain http to any
       other host needs {:allow-insecure-http? true}. A URL carrying user
       info is refused, because the credential would travel in the clear
       in every log that records the URL.
     - Redirects are not followed unless :max-redirects is positive; a 3xx
       then comes back as the answer. A followed redirect is checked like
       the first URL, never goes from https to http, whatever
       :allow-insecure-http? says, and drops Authorization,
       Proxy-Authorization and Cookie when it leaves the origin (scheme,
       host and port) the request started at. :allow-redirect? is a
       predicate over each next URL for callers with an allowlist.
     - Request header names must be HTTP tokens and values strings without
       control characters, so no header can smuggle a second header or a
       second request. Headers the HTTP client manages itself (Host,
       Connection, Content-Length, Expect, Upgrade) are refused.

   With {:as {:file path}} the body is streamed to a file instead of
   memory: it goes into a staged file beside path (`briko.fs/atomic-write!`)
   and is renamed over path only once it is complete, within :max-bytes
   and the deadline, and forced to disk unless the map says {:fsync?
   false}. Only a 2xx answer is written; any other status comes back with
   a nil :body and path untouched. A body over the limit, past the
   deadline or cut off by the server removes the staged file and leaves
   path as it was. :body is then the path written.

   With :as :lines the body is read as UTF-8 lines while it arrives, each
   handed to :on-line on the thread reading the body, or collected into a
   vector as :body without one. A line ends at \n or \r\n, which is not part
   of it; the text after the last line end is a last line once the body
   ends. A line longer than :max-line-bytes is refused, or cut to that many
   bytes at a character boundary with {:on-long-line :truncate}. :max-bytes
   bounds the whole body, :max-lines the number of lines: the nth line
   stops the request and it answers with {:truncated :max-lines}. The
   answer carries :lines-read, the lines handed over. This is the one mode
   in which the deadline is not a refusal: a stream still open when
   :timeout-ms ends answers with the lines read so far and {:truncated
   :deadline}, the incomplete line dropped. :on-line is never called after
   `request` returns, unless a call running at the deadline outlasts a
   grace of 10 s; it is then interrupted. A throwing :on-line stops the
   request, which is refused with ::on-line-failed; the exception is not
   kept, since it may quote the line. Only a 2xx answer is read as lines;
   any other status comes back with its body as text, as with :as :text.
   Malformed UTF-8 in a line is replaced, or with {:on-malformed :refuse}
   the request is refused with ::malformed-line at that line.

   :on-response is a function called with {:status :headers :url} of the
   final answer, after every redirect and before any of its body is read,
   on the thread that called `request`, in every body mode. It sees the
   headers as the server sent them, Content-Encoding included. It returns
   nil, or {:max-bytes n} to lower :max-bytes for this body, so a caller
   that admits a long stream can still hold an error answer to a small
   one; a larger n changes nothing. A function that throws or returns
   anything else closes the body unread and the request is refused with
   ::on-response-failed; the exception is not kept, since it may quote a
   header.

   :idle-timeout-ms bounds the silence of a transfer in every body mode:
   each hop must receive its response headers within it, and the body
   must deliver a byte at least that often. A transfer that stalls longer
   is refused with ::idle-timeout, also with :as :lines, and in file mode
   the staged file is removed. A long download can then carry a generous
   :timeout-ms without a stalled connection holding it for that long.

   A HEAD request is answered without a body, so the Content-Length it
   states is the size of the resource and is not held to :max-bytes.

   With {:decompress? true} the request asks for `Accept-Encoding: gzip,
   deflate` unless the caller names an Accept-Encoding, and a body sent
   with Content-Encoding gzip or deflate is decoded as it is read, in
   every body mode. :max-bytes then bounds the decoded bytes and the
   bytes received alike, so neither a small body that expands without
   bound nor an endless stream of empty gzip members gets through. A
   decoded answer drops the Content-Encoding and Content-Length headers,
   which describe the encoded bytes. Any other encoding, or a body that
   does not decode, is refused with ::bad-encoding. Without the option
   the body is returned as it arrived.

   :connect-to {:host :port} sends an https request to another address,
   such as a forwarded local port, while TLS still verifies the URL's host
   and the request names it in SNI and Host. The client reaches that
   address through a CONNECT tunnel briko opens on a loopback port for the
   one request: the tunnel admits only a CONNECT to the URL's host and
   port and dials only :connect-to. A redirect that leaves the URL's
   origin is refused, since it would bypass the address the caller chose.
   :connect-timeout-ms then bounds dialling :connect-to; the TLS
   handshake through the tunnel is bounded by :timeout-ms only, because
   java.net.http applies its connect timeout to the hop to the tunnel.

   :public-only? true is for a service that fetches URLs its callers
   name, which must not let them reach its own network. Every hop must be
   https. Before the first hop to an origin, its host is resolved once
   through :resolver (a briko.net/Resolver, the system's by default)
   within the connect timeout and the deadline, and the request is
   refused with ::address-refused unless every address is public
   (briko.net/public-address?). The connection then goes to the first of
   those addresses through the :connect-to tunnel, so the HTTP client
   never resolves the name itself and a resolver that answers otherwise
   a moment later (DNS rebinding) cannot move the connection. A redirect
   to another origin is checked the same way and gets a connection of
   its own. :public-only? excludes :connect-to and :allow-insecure-http?.

   The client speaks HTTP/1.1, uses the system's trust store unless
   :ssl-context supplies another (`trust-context` builds one that trusts
   only the given certificates) and is closed before `request` returns.

   The :transport option carries the request: `jdk-transport`, the one
   described above, when it is nil, or another `Transport`, such as the
   scripted fake of briko.http.fake. Every check of this namespace runs
   before a transport sees a hop and every limit applies to the body it
   hands back: the options, the URL and its scheme, the headers, the
   deadline, the body limit and the redirect rules. A request a test
   makes through the fake is therefore refused wherever the real
   transport would refuse it.

   A request that cannot complete throws an ex-info whose data carries a
   stable :type, one of `refusal-types`, plus :url with the scheme, host,
   port and path of the URL concerned. Query strings, fragments, user
   info, header values and response bodies never appear in a refusal's
   message or data, so a token in any of them stays out of logs."
  (:require [briko.protocol :as protocol]
            [babashka.fs :as fs]
            [briko.clock :as clock]
            [briko.compress :as compress]
            [briko.fs :as bfs]
            [briko.net :as net]
            [briko.utf8 :as utf8]
            [clojure.string :as str])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream IOException InputStream OutputStream)
           (java.net InetAddress InetSocketAddress ProxySelector ServerSocket Socket URI URLEncoder)
           (java.nio ByteBuffer)
           (java.nio.channels FileChannel)
           (java.net.http HttpClient HttpClient$Builder HttpClient$Redirect HttpClient$Version
                          HttpHeaders HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder
                          HttpResponse HttpResponse$BodyHandlers HttpTimeoutException)
           (java.nio.charset StandardCharsets)
           (java.security KeyStore)
           (java.security.cert CertificateFactory)
           (java.time Duration)
           (java.util Arrays)
           (java.util.concurrent Semaphore TimeUnit)
           (java.util.concurrent.atomic AtomicLong)
           (javax.net.ssl SSLContext TrustManagerFactory)))

(set! *warn-on-reflection* true)

(def defaults
  "The options a request uses where the caller gives none.

   - :headers, a map from header name to string value: none.
   - :query, a map from parameter name to a value or a sequence of values,
     appended to the URL's query string: none.
   - :body, a string (sent as UTF-8) or a byte array: none. Refused for
     :get and :head.
   - :as, the type of the response body: :bytes, :text for a string
     decoded as UTF-8, malformed bytes replaced, :lines for a 2xx body
     read line by line, or {:file path} to stream a 2xx body to the file
     at path, whose directory must exist. The map may add :fsync? (true),
     whether the file reaches the disk before the rename, and
     :on-progress, a function called with the bytes written so far and
     the stated length or nil, on the thread reading the body.
   - :on-line, with :as :lines, a function called with each line as a
     string: none, the lines are collected as :body.
   - :max-line-bytes, with :as :lines, the longest line in bytes without
     its line end: 1 MiB.
   - :on-long-line, with :as :lines, what a longer line does: :refuse,
     or :truncate to cut it to :max-line-bytes.
   - :on-malformed, with :as :lines, what a line that is not valid UTF-8
     does: :replace its malformed bytes, or :refuse.
   - :max-lines, with :as :lines, the most lines to read: none.
   - :on-response, a function called with the status, headers and URL of
     the final answer before its body is read: none.
   - :idle-timeout-ms, the longest wait for the response headers and
     between two reads of the body that deliver bytes: none.
   - :connect-timeout-ms, the longest wait for a connection: 10 s.
   - :timeout-ms, the longest wait for the whole request: 60 s.
   - :max-bytes, the largest response body: 16 MiB. A body held in
     memory must stay below Integer/MAX_VALUE; one streamed to a file may
     be larger.
   - :max-redirects, how many redirects to follow, at most 20: none.
   - :allow-redirect?, a predicate over the next URL string of a
     redirect, refusing it when false: none.
   - :allow-insecure-http?, whether plain http may go to a host that is
     not loopback: false.
   - :ssl-context, the javax.net.ssl.SSLContext for https: the system's.
   - :connect-to, {:host :port} to connect to instead of the https URL's
     host and port, which TLS still verifies: none.
   - :transport, the `Transport` that carries the request, or nil for
     `jdk-transport`: nil.
   - :clock, the briko.clock `Clock` the deadline and the idle timeout
     are measured on, or nil for `briko.clock/system`: nil. A test hands
     a briko.clock.fake clock to the fake transport's request; the real
     transport waits in real time and wants the system clock.
   - :decompress?, whether to ask for and decode gzip and deflate
     bodies: false.
   - :public-only?, whether every host must resolve to public addresses
     only, the connection pinned to a checked one: false.
   - :resolver, with :public-only?, the briko.net/Resolver that resolves
     each host, or nil for briko.net/system-resolver: nil."
  {:headers {}
   :query nil
   :body nil
   :as :bytes
   :connect-timeout-ms 10000
   :timeout-ms 60000
   :max-bytes 16777216
   :max-redirects 0
   :allow-redirect? nil
   :allow-insecure-http? false
   :ssl-context nil
   :connect-to nil
   :on-line nil
   :max-line-bytes 1048576
   :on-long-line :refuse
   :on-malformed :replace
   :max-lines nil
   :on-response nil
   :idle-timeout-ms nil
   :transport nil
   :clock nil
   :decompress? false
   :public-only? false
   :resolver nil})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-url ::insecure-url ::invalid-header ::invalid-trust
    ::connect-failed ::connect-timeout ::tls-failed ::timeout ::too-large
    ::too-many-redirects ::redirect-refused ::file-failed ::failed ::interrupted
    ::idle-timeout ::line-too-long ::on-line-failed ::bad-encoding ::address-refused
    ::malformed-line ::on-response-failed})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type,
   with cause as its cause."
  ([type message] (refuse! type message {} nil))
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Transports

(def failures
  "Every ::failure a transport may report, each also the :type of the
   refusal `request` turns it into."
  #{::connect-failed ::connect-timeout ::tls-failed ::timeout ::idle-timeout ::failed
    ::interrupted ::invalid-header})

(defprotocol Transport
  "What carries the requests of `request` to a server: `jdk-transport`
   over java.net.http, briko.http.fake from a script, or a caller's own.
   `request` checks the method, the URL, the options and the headers,
   follows redirects under its rules and reads every body within its
   limits and deadlines, so a transport only connects, sends one hop at a
   time and hands back each response with its body unread. Call
   `request`, not these methods."
  (-open [transport opts]
    "Opens what carries the hops of one request and returns its
     `Connection`. opts holds :url, the first URL as a string,
     :connect-timeout-ms, :ssl-context, :connect-to and :deadline, the
     briko.clock deadline by which the whole request must end, read with
     `briko.clock/remaining-ms`."))

(defprotocol Connection
  "The hops of one request, opened by a `Transport` and closed by
   `request` before it returns."
  (-send [connection hop]
    "Sends hop, a map {:method :url :headers :body :timeout-ms}: :method
     a keyword of `request`, :url the URL as a string, :headers a map from
     header name to string value, :body a byte array or nil, :timeout-ms
     the longest wait for the response headers. Returns {:status :headers
     :body}: the status as an int, a map from each lower-cased header name
     to the vector of its values, and the body as an unread InputStream,
     empty for a HEAD request. A hop that fails throws an ex-info whose
     data carries ::failure, one of `failures`, and whose cause, if any,
     is the exception that made it fail. A body stream that fails throws
     an IOException; when an ex-info carrying ::failure is in its cause
     chain, the read fails as that.")
  (-close [connection]
    "Releases everything the connection holds."))

;; URLs

(defn- redacted
  "uri as scheme, host, port and path: what a refusal may name. Query,
   fragment and user info are where tokens travel, so they are left out."
  [^URI uri]
  (str (.getScheme uri) "://" (.getHost uri)
       (when (pos? (.getPort uri)) (str ":" (.getPort uri)))
       (.getRawPath uri)))

(defn redacted-url
  "url, a string, as the scheme, host, port and path a refusal may name,
   without query, fragment and user info; nil when it is not an absolute
   URI with a host."
  [url]
  (try (let [uri (URI. (str url))]
         (when (and (.getScheme uri) (.getHost uri))
           (redacted uri)))
       (catch Exception _ nil)))

(defn- parse-url
  "The URI of url, refusing anything but an absolute http or https URL
   with a host and no user info. type is the refusal's :type."
  ^URI [url type]
  (let [^URI uri (try (URI. (str url))
                      (catch Exception _
                        (refuse! type "the URL is not a valid URI" {})))
        scheme (some-> (.getScheme uri) str/lower-case)]
    (when-not (and (#{"http" "https"} scheme) (seq (.getHost uri)))
      (refuse! type "the URL is not an absolute http or https URL with a host"
               (if (and scheme (.getHost uri)) {:url (redacted uri)} {})))
    (when (.getRawUserInfo uri)
      (refuse! type "the URL carries user info; pass credentials in a header" {:url (redacted uri)}))
    uri))

(defn- https?
  "Whether uri has the https scheme."
  [^URI uri]
  (= "https" (str/lower-case (.getScheme uri))))

(defn- check-scheme!
  "Refuses uri with ::insecure-url when it is plain http to a host that
   is not loopback and allow-insecure-http? is false."
  [^URI uri allow-insecure-http?]
  (when-not (or (https? uri) allow-insecure-http? (net/loopback-host? (.getHost uri)))
    (refuse! ::insecure-url
             "plain http is refused for a host that is not loopback; use https or pass :allow-insecure-http? true"
             {:url (redacted uri)})))

(defn- origin
  "The origin of uri as [scheme host port], lower-cased, with the
   default port of the scheme when the URI names none."
  [^URI uri]
  [(str/lower-case (.getScheme uri))
   (str/lower-case (.getHost uri))
   (let [port (.getPort uri)]
     (if (neg? port) (if (https? uri) 443 80) port))])

(defn- encode
  "x, a keyword (by its name) or any value (by its string), encoded for
   a query string."
  ^String [x]
  (URLEncoder/encode (if (keyword? x) (name x) (str x)) "UTF-8"))

(defn- with-query
  "url with the parameters of query appended to its query string."
  [url query]
  (if (empty? query)
    (str url)
    (let [pairs (for [[k v] query
                      value (if (sequential? v) v [v])]
                  (str (encode k) "=" (encode value)))
          [base fragment] (str/split (str url) #"#" 2)]
      (str base (if (str/includes? base "?") "&" "?") (str/join "&" pairs)
           (when fragment (str "#" fragment))))))

;; Headers

(def ^:private token-chars
  (set "!#$%&'*+-.^_`|~0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"))

(def ^:private managed-headers
  #{"connection" "content-length" "expect" "host" "upgrade"})

(def ^:private cross-origin-headers
  #{"authorization" "proxy-authorization" "cookie"})

(defn- header-value?
  "Whether v is a string free of control characters other than tab."
  [v]
  (and (string? v)
       (every? (fn [c] (let [c (int c)] (or (= 9 c) (and (<= 32 c) (not= 127 c))))) v)))

(defn- check-headers!
  "headers as [name value] pairs, refusing an invalid name, an invalid
   value, a header the client manages and a name given twice. A refusal
   names the header, never its value."
  [headers]
  (when-not (map? headers)
    (refuse! ::invalid-options ":headers must be a map from name to string" {:option :headers}))
  (let [named (fn [k] (if (keyword? k) (name k) k))
        pairs (mapv (fn [[k v]] [(named k) v]) headers)]
    (doseq [[k v] pairs]
      (when-not (and (string? k) (seq k) (every? token-chars k))
        (refuse! ::invalid-header "a header name is not an HTTP token"
                 (if (string? k) {:header (str/join (filter token-chars k))} {})))
      (when (managed-headers (str/lower-case k))
        (refuse! ::invalid-header (str "the header " k " is set by the HTTP client") {:header k}))
      (when-not (header-value? v)
        (refuse! ::invalid-header
                 (str "the value of the header " k " is not a string free of control characters")
                 {:header k})))
    (when-let [twice (seq (for [[n c] (frequencies (map (comp str/lower-case first) pairs))
                                :when (< 1 c)]
                            n))]
      (refuse! ::invalid-header (str "headers given twice: " (pr-str (vec twice)))
               {:header (first twice)}))
    pairs))

(defn- without-headers
  "The header pairs without those whose lower-cased name is in names."
  [pairs names]
  (vec (remove (fn [[k]] (names (str/lower-case k))) pairs)))

;; Options

(defn- pos-int-below?
  "Whether x is an int above 0 and below limit."
  [limit x]
  (and (int? x) (pos? (long x)) (< (long x) (long limit))))

(def ^:private method-names
  {:get "GET" :head "HEAD" :post "POST" :put "PUT" :patch "PATCH" :delete "DELETE"
   :options "OPTIONS"})

(defn- file-sink?
  "Whether as is a valid {:file path} map of the :as option."
  [as]
  (and (map? as)
       (every? #{:file :fsync? :on-progress} (keys as))
       (let [f (:file as)]
         (or (and (string? f) (not (str/blank? f)))
             (instance? java.nio.file.Path f)
             (instance? java.io.File f)))
       (boolean? (:fsync? as true))
       (or (nil? (:on-progress as)) (ifn? (:on-progress as)))))

(defn- connect-to?
  "Whether c is nil or a valid :connect-to map {:host :port}."
  [c]
  (or (nil? c)
      (and (map? c)
           (= #{:host :port} (set (keys c)))
           (string? (:host c))
           (boolean (or (re-matches #"[A-Za-z0-9.\-]{1,253}" (:host c))
                        (re-matches #"\[[0-9A-Fa-f:.]{2,45}\]" (:host c))))
           (int? (:port c))
           (<= 1 (long (:port c)) 65535))))

(def ^:private option-checks
  {:as [(fn [as] (or (contains? #{:bytes :text :lines} as) (file-sink? as)))
        "one of :bytes, :text and :lines, or {:file path} with optional :fsync? and :on-progress"]
   :connect-timeout-ms [(partial pos-int-below? Integer/MAX_VALUE) "a positive int"]
   :timeout-ms [(partial pos-int-below? Integer/MAX_VALUE) "a positive int"]
   :max-bytes [(partial pos-int-below? Long/MAX_VALUE) "a positive int"]
   :max-redirects [(fn [n] (and (int? n) (<= 0 (long n) 20))) "an int from 0 to 20"]
   :allow-redirect? [(fn [p] (or (nil? p) (ifn? p))) "nil or a predicate"]
   :allow-insecure-http? [boolean? "a boolean"]
   :ssl-context [(fn [c] (or (nil? c) (instance? SSLContext c))) "nil or a javax.net.ssl.SSLContext"]
   :query [(fn [q] (or (nil? q) (map? q))) "nil or a map"]
   :body [(fn [b] (or (nil? b) (string? b) (bytes? b))) "nil, a string or a byte array"]
   :connect-to [connect-to? "nil or {:host :port} with a host name or IP address and a port from 1 to 65535"]
   :on-line [(fn [f] (or (nil? f) (ifn? f))) "nil or a function"]
   :max-line-bytes [(partial pos-int-below? (- Integer/MAX_VALUE 8)) "a positive int"]
   :on-long-line [#{:refuse :truncate} "one of :refuse and :truncate"]
   :on-malformed [#{:replace :refuse} "one of :replace and :refuse"]
   :on-response [(fn [f] (or (nil? f) (ifn? f))) "nil or a function"]
   :max-lines [(fn [n] (or (nil? n) (pos-int-below? Long/MAX_VALUE n))) "nil or a positive int"]
   :idle-timeout-ms [(fn [n] (or (nil? n) (pos-int-below? Integer/MAX_VALUE n))) "nil or a positive int"]
   :transport [(fn [t] (or (nil? t) (protocol/implements? Transport t))) "nil or a briko.http/Transport"]
   :clock [(fn [c] (or (nil? c) (clock/clock? c))) "nil or a briko.clock/Clock"]
   :decompress? [boolean? "a boolean"]
   :public-only? [boolean? "a boolean"]
   :resolver [(fn [r] (or (nil? r) (protocol/implements? net/Resolver r))) "nil or a briko.net/Resolver"]})

(def ^:private line-options
  #{:on-line :max-line-bytes :on-long-line :on-malformed :max-lines})

(defn- options
  "opts merged over `defaults` for a request with method, refusing with
   ::invalid-options an unknown method, an unknown or invalid option, and
   options that contradict the method or each other."
  [method opts]
  (when-not (contains? method-names method)
    (refuse! ::invalid-options (str "the method must be one of " (pr-str (sort (keys method-names))))
             {:option :method}))
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [raw opts
        opts (merge defaults opts)]
    (doseq [[k [valid? wanted]] option-checks]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    (when (and (:body opts) (#{:get :head} method))
      (refuse! ::invalid-options (str "a " (method-names method) " request carries no body") {:option :body}))
    ;; a body held in memory lives in one array
    (when (and (not (file-sink? (:as opts))) (<= (- Integer/MAX_VALUE 8) (long (:max-bytes opts))))
      (refuse! ::invalid-options ":max-bytes must be below Integer/MAX_VALUE for a body held in memory"
               {:option :max-bytes}))
    (when (and (= :head method) (file-sink? (:as opts)))
      (refuse! ::invalid-options "a HEAD request has no body to write to a file" {:option :as}))
    (when (and (= :head method) (= :lines (:as opts)))
      (refuse! ::invalid-options "a HEAD request has no body to read as lines" {:option :as}))
    (when-let [k (and (not= :lines (:as opts)) (first (sort (filter line-options (keys raw)))))]
      (refuse! ::invalid-options (str k " applies only to :as :lines") {:option k}))
    (when (:public-only? opts)
      (when (:connect-to opts)
        (refuse! ::invalid-options ":public-only? chooses the address itself and excludes :connect-to" {:option :connect-to}))
      (when (:allow-insecure-http? opts)
        (refuse! ::invalid-options ":public-only? requires https and excludes :allow-insecure-http?" {:option :allow-insecure-http?})))
    (when (and (:resolver opts) (not (:public-only? opts)))
      (refuse! ::invalid-options ":resolver applies only with :public-only? true" {:option :resolver}))
    opts))

(defn trust-context
  "An SSLContext that trusts exactly the X.509 certificates in pem, a
   string or byte array of one or more PEM blocks, and nothing from the
   system's trust store. For a private certificate authority or a test
   server's self-signed certificate."
  ^SSLContext [pem]
  (let [bs (cond (string? pem) (.getBytes ^String pem StandardCharsets/UTF_8)
                 (bytes? pem) pem
                 :else (refuse! ::invalid-trust "the certificates must be a string or byte array" {}))
        certs (try (vec (.generateCertificates (CertificateFactory/getInstance "X.509")
                                               (ByteArrayInputStream. ^bytes bs)))
                   (catch Exception e
                     (refuse! ::invalid-trust "the certificates are not valid PEM X.509 certificates" {} e)))
        _ (when (empty? certs)
            (refuse! ::invalid-trust "no certificate found" {}))
        store (doto (KeyStore/getInstance (KeyStore/getDefaultType)) (.load nil nil))]
    (doseq [[i cert] (map-indexed vector certs)]
      (.setCertificateEntry store (str "trusted-" i) cert))
    (let [tmf (doto (TrustManagerFactory/getInstance (TrustManagerFactory/getDefaultAlgorithm))
                (.init store))]
      (doto (SSLContext/getInstance "TLS")
        (.init nil (.getTrustManagers tmf) nil)))))

;; Deadlines

(defn- remaining-ms
  "The ms left until deadline, a briko.clock deadline, rounded up, so a
   partial millisecond counts as time left; 0 once it passed."
  ^long [deadline]
  (clock/remaining-ms deadline))

(defn- timed-out!
  "Refuses a request to uri that overran its deadline of timeout-ms."
  [^URI uri timeout-ms]
  (refuse! ::timeout (format "the request did not complete within %d ms" timeout-ms)
           {:url (redacted uri) :limit timeout-ms}))

(defn- idle-timed-out!
  "Refuses a request to uri whose transfer was silent for longer than
   idle-timeout-ms, with cause."
  ([^URI uri idle-timeout-ms] (idle-timed-out! uri idle-timeout-ms nil))
  ([^URI uri idle-timeout-ms cause]
   (refuse! ::idle-timeout (format "no bytes arrived for %d ms" idle-timeout-ms)
            {:url (redacted uri) :limit idle-timeout-ms} cause)))

(defn- hop-timeout-ms
  "How long one hop may wait for its response headers: the time left
   before the deadline, or the idle timeout when that is shorter."
  ^long [^long remaining idle-timeout-ms]
  (if idle-timeout-ms (min remaining (long idle-timeout-ms)) remaining))

(defn- idle-first?
  "Whether a hop that had remaining ms left was cut off by the idle
   timeout rather than the deadline."
  [remaining idle-timeout-ms]
  (boolean (and remaining idle-timeout-ms (< (long idle-timeout-ms) (long remaining)))))

(defn- progress-of
  "What the body readers record their progress in: the clock of
   deadline and the monotonic reading of the last read that delivered
   bytes, now to begin with."
  [deadline]
  (let [c (:clock deadline)]
    {:clock c :at (AtomicLong. (clock/mono-ns c))}))

(defn- touch!
  "Records in progress that a read delivered bytes just now."
  [{:keys [clock ^AtomicLong at]}]
  (.set at (clock/mono-ns clock)))

(defn- await-reader
  "The value of the future reading, or ::timed-out once the deadline
   passes, or ::idle once progress, the time of the last read that
   delivered bytes, lies idle-timeout-ms back. Whichever bound expires
   first wins. Times are compared by their difference to the clock's
   reading, which stays right where the monotonic counter wraps."
  [reading progress deadline idle-timeout-ms]
  (let [c (:clock deadline)
        ^AtomicLong at (:at progress)]
    (loop []
      (if (realized? reading)
        @reading
        (let [now (clock/mono-ns c)
              deadline-left (unchecked-subtract (long (:at-ns deadline)) now)
              idle-left (when idle-timeout-ms
                          (unchecked-subtract (unchecked-add (.get at) (* 1000000 (long idle-timeout-ms))) now))
              first-left (if idle-left (min (long idle-left) deadline-left) deadline-left)]
          (if (<= first-left 0)
            (if (and idle-left (<= (long idle-left) deadline-left)) ::idle ::timed-out)
            (let [r (deref reading (max 1 (quot (+ first-left 999999) 1000000)) ::waiting)]
              (if (= ::waiting r) (recur) r))))))))

(defn- causes
  "The exception e followed by its chain of causes."
  [^Throwable e]
  (take-while some? (iterate #(.getCause ^Throwable %) e)))

(defn- class-named?
  "Whether the class of e is named with prefix. babashka does not
   resolve every exception class, so some are told apart by name."
  [prefix ^Throwable e]
  (str/starts-with? (.getName (class e)) prefix))

(defn- failure-of
  "The failure of `failures` the exception e stands for: the ::failure of
   the first ex-info in its cause chain carrying one, else what the JDK
   exceptions in the chain say about the connection, else ::failed. JDK
   messages carry no request headers."
  [^Throwable e]
  (let [chain (causes e)]
    (or (some #(::failure (ex-data %)) chain)
        (condp some chain
          #(instance? HttpTimeoutException %) ::timeout
          (partial class-named? "javax.net.ssl.") ::tls-failed
          #(instance? java.net.ConnectException %) ::connect-failed
          ::failed))))

(declare too-large!)

(defn- failed!
  "Refuses the failure f, one of `failures`, of a request to uri under
   opts, with cause as the cause. remaining, the ms the deadline left when
   the hop was sent, or nil once the body is read, tells whether a
   ::timeout was the idle timeout. An ::idle-timeout without an
   :idle-timeout-ms is refused as the deadline, and anything outside
   `failures` as ::failed. ::too-large and ::bad-encoding come from the
   decoding of a body."
  [f ^URI uri {:keys [connect-timeout-ms timeout-ms idle-timeout-ms max-bytes]} remaining ^Throwable cause]
  (let [data {:url (redacted uri)}]
    (case f
      ::connect-timeout
      (refuse! ::connect-timeout (format "connecting took longer than %d ms" connect-timeout-ms)
               (assoc data :limit connect-timeout-ms) cause)

      ::timeout
      (if (idle-first? remaining idle-timeout-ms)
        (idle-timed-out! uri idle-timeout-ms cause)
        (refuse! ::timeout (format "the request did not complete within %d ms" timeout-ms)
                 (assoc data :limit timeout-ms) cause))

      ::idle-timeout
      (if idle-timeout-ms
        (idle-timed-out! uri idle-timeout-ms cause)
        (refuse! ::timeout (format "the request did not complete within %d ms" timeout-ms)
                 (assoc data :limit timeout-ms) cause))

      ::tls-failed (refuse! ::tls-failed "the TLS handshake failed" data cause)
      ::connect-failed (refuse! ::connect-failed "the connection could not be opened" data cause)
      ::interrupted (refuse! ::interrupted "interrupted while waiting for the response" data cause)
      ;; the client's own header checks quote the value in their message,
      ;; so no cause is kept
      ::invalid-header (refuse! ::invalid-header "the HTTP client refused a header" data)
      ;; raised by the decoding of `decoded`, never by a transport
      ::too-large (too-large! uri max-bytes)
      ::bad-encoding (refuse! ::bad-encoding "the body does not decode as its Content-Encoding states" data)
      (refuse! ::failed (str "the request failed"
                             (when cause (str ": " (.getSimpleName (class cause)))))
               data cause))))

(defn- send!
  "Sends hop {:uri :method :headers :body} through connection within the
   time deadline leaves and returns the response the transport hands
   back. Refuses once the deadline has passed, and turns a failure the
   transport reports into its refusal."
  [connection hop deadline opts]
  (let [^URI uri (:uri hop)
        remaining (remaining-ms deadline)]
    (when (zero? remaining)
      (timed-out! uri (:timeout-ms opts)))
    (try
      (-send connection {:method (:method hop)
                         :url (str uri)
                         :headers (into {} (:headers hop))
                         :body (:body hop)
                         :timeout-ms (hop-timeout-ms remaining (:idle-timeout-ms opts))})
      (catch clojure.lang.ExceptionInfo e
        (if-let [f (::failure (ex-data e))]
          (failed! f uri opts remaining (ex-cause e))
          (throw e))))))

(defn- body-failed!
  "Refuses the exception e that reading the body of a response from uri
   threw, by the failure it stands for."
  [^Throwable e ^URI uri opts]
  (failed! (failure-of e) uri opts nil e))

(defn- close-quietly
  "Closes c, ignoring whatever closing throws."
  [^java.io.Closeable c]
  (try (.close c) (catch Exception _ nil)))

(defn- read-limited
  "Reads in to its end, keeping at most max-bytes and touching progress
   after every read that delivers bytes. Returns {:bytes b}, {:too-large
   true} or {:error e}."
  [^InputStream in max-bytes progress]
  (try
    (let [out (ByteArrayOutputStream.)
          buffer (byte-array 8192)]
      (loop []
        (let [n (.read in buffer)]
          (cond
            (neg? n) {:bytes (.toByteArray out)}
            (< (long max-bytes) (+ (.size out) n)) {:too-large true}
            :else (do (touch! progress) (.write out buffer 0 n) (recur))))))
    (catch Exception e {:error e})))

(defn- too-large!
  "Refuses a body from uri that is larger than max-bytes."
  [^URI uri max-bytes]
  (refuse! ::too-large (format "the response body is larger than %d bytes" max-bytes)
           {:url (redacted uri) :limit max-bytes}))

(defn- declared-length
  "The Content-Length the response resp states, or -1."
  ^long [resp]
  (or (some-> (first (get (:headers resp) "content-length")) str/trim parse-long)
      -1))

(defn- check-declared!
  "Refuses before reading when resp states a body longer than max-bytes.
   A HEAD answer states the length of the resource without sending it, so
   it is not held to the limit."
  [resp ^URI uri method max-bytes]
  (when (and (not= :head method) (< (long max-bytes) (declared-length resp)))
    (close-quietly (:body resp))
    (too-large! uri max-bytes)))

(defn- read-body
  "The body of resp as bytes, within max-bytes and the deadline. The read
   runs on a thread of its own so that a server trickling the body is cut
   off at the deadline; the stream is closed whatever happens."
  ^bytes [resp ^URI uri method deadline {:keys [max-bytes timeout-ms idle-timeout-ms] :as opts}]
  (let [^InputStream in (:body resp)]
    (check-declared! resp uri method max-bytes)
    (let [progress (progress-of deadline)
          reading (future (read-limited in max-bytes progress))
          result (try (await-reader reading progress deadline idle-timeout-ms)
                      (catch InterruptedException e
                        (.interrupt (Thread/currentThread))
                        (refuse! ::interrupted "interrupted while reading the response" {:url (redacted uri)} e))
                      (finally
                        (when-not (realized? reading) (future-cancel reading))
                        (close-quietly in)))]
      (cond
        (= ::timed-out result) (timed-out! uri timeout-ms)
        (= ::idle result) (idle-timed-out! uri idle-timeout-ms)
        (:too-large result) (too-large! uri max-bytes)
        (:error result) (body-failed! (:error result) uri opts)
        :else (:bytes result)))))

;; Content decoding

(defn- body-failure
  "An IOException whose cause carries the failure f, so that the reader
   of a body refuses it as f; cause, if any, is the exception behind it."
  ^IOException [f ^Throwable cause]
  (IOException. (str "the body failed: " f) (ex-info "the body failed" {::failure f} cause)))

(defn- tagged
  "The stream in, a response body, whose own failures are rethrown tagged
   with the failure they stand for, so that the decoder above it can tell
   a broken connection from a body that does not decode."
  ^InputStream [^InputStream in]
  (let [guarded (fn [f]
                  (try (f)
                       (catch IOException e
                         (throw (if (some #(::failure (ex-data %)) (causes e))
                                  e
                                  (body-failure (failure-of e) e))))))]
    (proxy [InputStream] []
      (read
        ([] (guarded #(.read in)))
        ([bs] (guarded #(.read in ^bytes bs)))
        ([bs off len] (guarded #(.read in ^bytes bs (int off) (int len)))))
      (available [] (guarded #(.available in)))
      (close [] (.close in)))))

(defn- decoding
  "A stream of the bytes the body in decodes to as format, one of
   briko.compress/formats, by briko.compress/decoding-input over at most
   max-bytes encoded bytes. The decoded bytes are bounded by the reader
   of the body, so no decoded cap is set here. A refusal of
   briko.compress becomes the failure it stands for: ::too-large past
   max-bytes, ::bad-encoding for data that does not decode."
  ^InputStream [^InputStream in format max-bytes]
  (let [decoded (compress/decoding-input (compress/bounded-input (tagged in) max-bytes) format
                                         {:max-bytes nil :max-ratio nil})
        guarded (fn [f]
                  (try (f)
                       (catch clojure.lang.ExceptionInfo e
                         (throw (if (compress/refusal? e)
                                  (body-failure (if (= ::compress/too-large (:type (ex-data e)))
                                                  ::too-large
                                                  ::bad-encoding)
                                                e)
                                  e)))))]
    (proxy [InputStream] []
      (read
        ([] (guarded #(.read decoded)))
        ([bs] (guarded #(.read decoded ^bytes bs)))
        ([bs off len] (guarded #(.read decoded ^bytes bs (int off) (int len)))))
      (available [] (guarded #(.available decoded)))
      (close [] (.close decoded)))))

(def ^:private encodings
  "Content-Encoding value -> the briko.compress format it names.
   `deflate` is the zlib format RFC 9110 names."
  {"gzip" :gzip
   "x-gzip" :gzip
   "deflate" :zlib})

(defn- decoded
  "The response resp of a request to uri with its body decoded as its
   Content-Encoding states, within :max-bytes on the encoded and on the
   decoded bytes, and without the Content-Encoding and Content-Length
   headers. A response without an encoding, or with identity, is returned
   as it is. A stated length over the limit is refused first, and an
   encoding other than gzip and deflate with ::bad-encoding."
  [resp ^URI uri method {:keys [max-bytes]}]
  (let [encoding (some-> (first (get (:headers resp) "content-encoding")) str/trim str/lower-case)]
    (if (contains? #{nil "" "identity"} encoding)
      resp
      (let [format (get encodings encoding)]
        (check-declared! resp uri method max-bytes)
        (when-not format
          (close-quietly (:body resp))
          (refuse! ::bad-encoding "the body has a Content-Encoding other than gzip and deflate"
                   {:url (redacted uri)}))
        (-> resp
            (update :headers dissoc "content-encoding" "content-length")
            (assoc :body (decoding (:body resp) format max-bytes)))))))

(defn- accepting-encodings
  "The header pairs with Accept-Encoding: gzip, deflate, unless they name
   an Accept-Encoding already."
  [pairs]
  (if (some (fn [[k]] (= "accept-encoding" (str/lower-case k))) pairs)
    pairs
    (conj (vec pairs) ["Accept-Encoding" "gzip, deflate"])))

;; Streaming to a file

(def ^:private cleanup-grace-ms
  "How long a refused download waits for the thread writing the staged
   file to remove it, after the deadline closed the stream under it."
  10000)

(defn- write-all!
  "Writes the first n bytes of buffer to channel."
  [^FileChannel channel ^bytes buffer n]
  (let [bb (ByteBuffer/wrap buffer 0 (int n))]
    (while (.hasRemaining bb)
      (.write channel bb))))

(defn- copy-limited!
  "Copies in to channel, refusing past max-bytes, and delivers true to
   body-read once the body ended. A failed read is wrapped in an ex-info,
   which briko.fs passes through unchanged, so that it is told apart from
   a failed write."
  [^InputStream in ^FileChannel channel max-bytes declared on-progress body-read progress]
  (let [buffer (byte-array 65536)]
    (loop [written 0]
      (let [n (long (try (.read in buffer)
                         (catch IOException e
                           (throw (ex-info "the body could not be read" {::read-error e})))))]
        (if (neg? n)
          (deliver body-read true)
          (let [total (+ written n)]
            (when (< (long max-bytes) total)
              (throw (ex-info "the body is too large" {::too-large true})))
            (touch! progress)
            (write-all! channel buffer n)
            (when on-progress
              (on-progress total (when (<= 0 (long declared)) declared)))
            (recur total)))))))

(defn- file-failed!
  "Refuses with ::file-failed a body from uri that could not be written
   to file, naming the briko.fs refusal e as the reason."
  [^URI uri file e]
  (refuse! ::file-failed (str "the response body could not be written to " file)
           {:url (redacted uri) :file (str file) :reason (:type (ex-data e))} e))

(defn- check-file-directory!
  "Refuses with ::file-failed when the directory of file does not exist."
  [^URI uri file]
  (let [p (fs/absolutize file)
        dir (fs/parent p)]
    (when-not (and dir (fs/directory? dir))
      (refuse! ::file-failed (str "the directory of " p " does not exist")
               {:url (redacted uri) :file (str p) :reason ::bfs/no-directory}))))

(defn- write-body-file!
  "Streams the body of resp to the file the :as map names and returns its
   path, within max-bytes and the deadline. The copy runs on a thread of
   its own, inside `briko.fs/atomic-write!`, so a server trickling the
   body is cut off at the deadline; the staged file is then removed by
   that thread, which this function waits for. Once the whole body has
   arrived, the force to disk and the rename are waited for even past the
   deadline, since the file may already be in place."
  [resp ^URI uri deadline {:keys [max-bytes timeout-ms idle-timeout-ms as] :as opts}]
  (let [^InputStream in (:body resp)
        {:keys [file fsync? on-progress] :or {fsync? true}} as
        declared (declared-length resp)
        progress (progress-of deadline)
        body-read (promise)
        finished (promise)
        writing (future
                  (try
                    {:path (bfs/atomic-write! file
                                              (fn [channel]
                                                (copy-limited! in channel max-bytes declared on-progress body-read progress))
                                              {:fsync? fsync?})}
                    #_{:splint/disable [lint/catch-throwable]}
                    (catch Throwable e {:error e})
                    (finally (deliver finished true))))
        result (try
                 (let [r (await-reader writing progress deadline idle-timeout-ms)]
                   (if (and (#{::timed-out ::idle} r) (realized? body-read))
                     (deref writing)
                     r))
                 (catch InterruptedException e
                   (.interrupt (Thread/currentThread))
                   (refuse! ::interrupted "interrupted while reading the response" {:url (redacted uri)} e))
                 (finally
                   (when-not (realized? writing)
                     (future-cancel writing)
                     (close-quietly in)
                     (deref finished cleanup-grace-ms nil))
                   (close-quietly in)))]
    (case result
      ::timed-out (timed-out! uri timeout-ms)
      ::idle (idle-timed-out! uri idle-timeout-ms)
      (let [{:keys [path error]} result
            data (ex-data error)]
        (cond
          path path
          (::too-large data) (too-large! uri max-bytes)
          (::read-error data) (body-failed! (::read-error data) uri opts)
          (bfs/refusal? error) (file-failed! uri file error)
          :else (throw error))))))

;; Reading lines

(defn- utf8-cut
  "The largest index at most limit at which b can be cut without
   splitting a UTF-8 sequence: a continuation byte never starts a cut."
  ^long [^bytes b ^long limit]
  (loop [i limit]
    (if (and (pos? i) (= 0x80 (bit-and 0xC0 (long (aget b i)))))
      (recur (dec i))
      i)))

(defn- line-failure
  "An ex-info marking the line reader's stop for the reason k."
  [k]
  (ex-info "line reading stopped" {k true}))

(defn- read-lines!
  "Reads in to its end and hands every line to emit!, which answers false
   once the request has stopped listening. The line being assembled holds
   at most one byte over max-line-bytes, room for the \r of a line end,
   so a line without end never grows past the bound. Returns {:end :eof},
   {:end :max-lines}, {:stopped true}, {:too-large true}, {:line-too-long
   true}, {:malformed-line true}, {:handler-error true} or {:error e}."
  [^InputStream in {:keys [max-bytes max-line-bytes max-lines on-long-line on-malformed]}
   {:keys [progress ^AtomicLong lines ^AtomicLong shortened emit!]}]
  (let [truncate? (= :truncate on-long-line)
        max-line (long max-line-bytes)
        cap (inc max-line)
        line (ByteArrayOutputStream.)
        over (volatile! false)
        chunk (byte-array 65536)
        text (fn [^bytes b ^long n]
               (if (= :refuse on-malformed)
                 (or (utf8/decode (Arrays/copyOf b (int n)))
                     (throw (line-failure ::malformed-line)))
                 (String. b 0 (int n) StandardCharsets/UTF_8)))
        finish! (fn [terminated?]
                  (let [b (.toByteArray line)
                        n (alength b)
                        n (if (and terminated? (not @over) (pos? n) (= 13 (aget b (dec n)))) (dec n) n)]
                    (.reset line)
                    (vreset! over false)
                    (if (<= n max-line)
                      (emit! (text b n))
                      (if truncate?
                        (do (.incrementAndGet shortened)
                            (emit! (text b (utf8-cut b max-line))))
                        (throw (line-failure ::line-too-long))))))
        append! (fn [^long start ^long end]
                  (let [amount (- end start)
                        room (- cap (.size line))]
                    (cond
                      (<= amount room) (.write line chunk (int start) (int amount))
                      truncate? (do (when (pos? room) (.write line chunk (int start) (int room)))
                                    (vreset! over true))
                      :else (throw (line-failure ::line-too-long)))))
        full? (fn [] (and max-lines (<= (long max-lines) (.get lines))))]
    (try
      (loop [total 0]
        (let [n (.read in chunk)]
          (if (neg? n)
            (if (or (pos? (.size line)) @over)
              (if (finish! false) {:end :eof} {:stopped true})
              {:end :eof})
            (let [total (+ total n)]
              (touch! progress)
              (if (< (long max-bytes) total)
                {:too-large true}
                ;; ISO-8859-1 maps each byte to one char, so the native
                ;; indexOf finds the line ends at their byte offsets
                (let [s (String. chunk 0 n StandardCharsets/ISO_8859_1)
                      r (loop [start 0]
                          (let [i (.indexOf s (int 10) (int start))]
                            (if (neg? i)
                              (do (append! start n) ::more)
                              (do (append! start i)
                                  (cond
                                    (not (finish! true)) ::stopped
                                    (full?) ::max-lines
                                    :else (recur (inc i)))))))]
                  (case r
                    ::more (recur total)
                    ::stopped {:stopped true}
                    ::max-lines {:end :max-lines})))))))
      (catch clojure.lang.ExceptionInfo e
        (let [d (ex-data e)]
          (cond
            (::handler-error d) {:handler-error true}
            (::line-too-long d) {:line-too-long true}
            (::malformed-line d) {:malformed-line true}
            :else {:error e})))
      (catch Exception e {:error e}))))

(defn- read-lines-body
  "Reads the 2xx body of resp as lines within the bounds of opts and
   returns the keys `request` adds to the answer. The read runs on a
   thread of its own. When it has to stop early, the request first stops
   listening and waits up to `cleanup-grace-ms` for a running :on-line
   call, so that no call starts after this function returns."
  [resp ^URI uri method deadline
   {:keys [max-bytes max-line-bytes on-line on-long-line idle-timeout-ms] :as opts}]
  (let [^InputStream in (:body resp)
        _ (check-declared! resp uri method max-bytes)
        progress (progress-of deadline)
        lines (AtomicLong. 0)
        shortened (AtomicLong. 0)
        collected (atom [])
        handler (or on-line #(swap! collected conj %))
        stopped (volatile! false)
        gate (Semaphore. 1)
        emit! (fn [line]
                (.acquire gate)
                (try
                  (if @stopped
                    false
                    (do (try (handler line)
                             #_{:splint/disable [lint/catch-throwable]}
                             (catch Throwable _
                               ;; the exception may quote the line, so only
                               ;; the fact that it was thrown travels on
                               (throw (line-failure ::handler-error))))
                        (.incrementAndGet lines)
                        true))
                  (finally (.release gate))))
        reading (future (read-lines! in opts {:progress progress :lines lines :shortened shortened :emit! emit!}))
        stop! (fn []
                (vreset! stopped true)
                (let [held (try (.tryAcquire gate cleanup-grace-ms TimeUnit/MILLISECONDS)
                                (catch InterruptedException _
                                  (.interrupt (Thread/currentThread))
                                  false))]
                  (future-cancel reading)
                  (close-quietly in)
                  (when held (.release gate))))
        result (try
                 (let [r (await-reader reading progress deadline idle-timeout-ms)]
                   (if (and (keyword? r) (realized? reading)) @reading r))
                 (catch InterruptedException e
                   (.interrupt (Thread/currentThread))
                   (refuse! ::interrupted "interrupted while reading the response" {:url (redacted uri)} e))
                 (finally
                   (when-not (realized? reading) (stop!))
                   (close-quietly in)))
        answer (fn [truncated]
                 (cond-> {:lines-read (.get lines)
                          :body (when-not on-line @collected)}
                   truncated (assoc :truncated truncated)
                   (= :truncate on-long-line) (assoc :lines-truncated (.get shortened))))]
    (cond
      (= ::timed-out result) (answer :deadline)
      (= ::idle result) (idle-timed-out! uri idle-timeout-ms)
      (= :eof (:end result)) (answer nil)
      (= :max-lines (:end result)) (answer :max-lines)
      (:too-large result) (too-large! uri max-bytes)
      (:line-too-long result)
      (refuse! ::line-too-long (format "line %d is longer than %d bytes" (inc (.get lines)) max-line-bytes)
               {:url (redacted uri) :limit max-line-bytes :line (inc (.get lines))})
      (:malformed-line result)
      (refuse! ::malformed-line (format "line %d is not valid UTF-8" (inc (.get lines)))
               {:url (redacted uri) :line (inc (.get lines))})
      (:handler-error result)
      (refuse! ::on-line-failed (format "the :on-line function threw at line %d; the request was stopped"
                                        (inc (.get lines)))
               {:url (redacted uri) :line (inc (.get lines))})
      (:error result) (body-failed! (:error result) uri opts)
      :else (refuse! ::failed "the line reader stopped unexpectedly" {:url (redacted uri)}))))

;; Tunnel

(def ^:private max-tunnel-head
  "The longest CONNECT request head the tunnel reads."
  8192)

(defn- read-tunnel-head
  "The request head up to the blank line as a string, or nil when the
   connection ends first or the head passes `max-tunnel-head`."
  [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop [last4 0]
      (let [b (.read in)]
        (cond
          (or (neg? b) (< (long max-tunnel-head) (.size out))) nil
          :else (let [last4 (bit-and 0xFFFFFFFF (bit-or (bit-shift-left last4 8) b))]
                  (.write out b)
                  (if (= last4 0x0D0A0D0A)
                    (.toString out "ISO-8859-1")
                    (recur last4))))))))

(defn- write-ascii!
  "Writes s as ISO-8859-1 to out and flushes."
  [^OutputStream out ^String s]
  (.write out (.getBytes s StandardCharsets/ISO_8859_1))
  (.flush out))

(defn- authority
  "host:port of uri as a CONNECT request names it, host lower-cased."
  [^URI uri]
  (let [[_ host port] (origin uri)]
    (str host ":" port)))

(defn- pipe!
  "Copies from one socket to the other until the end of the stream, then
   half-closes the other, so data in flight in the opposite direction
   still arrives. Delivers done when the copy ended."
  [^Socket from ^Socket to done]
  (future
    (try
      (.transferTo (.getInputStream from) (.getOutputStream to))
      (catch Exception _ nil)
      (finally
        (try (.shutdownOutput to) (catch Exception _ nil))
        (deliver done true)))))

(defn- dial!
  "A socket connected to :connect-to within the shorter of the connect
   timeout and the deadline, or nil after recording in failure why not."
  ^Socket [{:keys [host port]} deadline connect-timeout-ms failure sockets]
  (let [remaining (remaining-ms deadline)
        timeout (max 1 (min (long connect-timeout-ms) remaining))
        host (str/replace host #"^\[|\]$" "")
        upstream (Socket.)]
    (swap! sockets conj upstream)
    (try
      (.connect upstream (InetSocketAddress. ^String host (int port)) (int timeout))
      upstream
      (catch Exception e
        (reset! failure (cond
                          (not= "java.net.SocketTimeoutException" (.getName (class e))) ::connect-failed
                          (< remaining (long connect-timeout-ms)) ::timeout
                          :else ::connect-timeout))
        nil))))

(defn- serve-tunnel!
  "Answers one connection to the tunnel: a CONNECT to expected, the URL's
   authority, is joined to a new connection to :connect-to; anything else
   is refused with 403."
  [^Socket client expected connect-to deadline connect-timeout-ms failure sockets]
  (try
    (.setSoTimeout client (int (max 1 (remaining-ms deadline))))
    (let [head (read-tunnel-head (.getInputStream client))
          [method target] (some-> head (str/split #"\r\n" 2) first (str/split #" "))
          out (.getOutputStream client)]
      (if-not (and (= "CONNECT" method) (= expected (some-> target str/lower-case)))
        (do (write-ascii! out "HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
            (close-quietly client))
        (if-let [upstream (dial! connect-to deadline connect-timeout-ms failure sockets)]
          (let [up (promise)
                down (promise)]
            ;; the tunnel relays TLS records as they come, so Nagle's
            ;; algorithm would only hold small ones back
            (.setSoTimeout client 0)
            (.setTcpNoDelay client true)
            (.setTcpNoDelay upstream true)
            (write-ascii! out "HTTP/1.1 200 Connection established\r\n\r\n")
            (pipe! client upstream up)
            (pipe! upstream client down)
            (future
              @up
              @down
              (close-quietly client)
              (close-quietly upstream)))
          (do (write-ascii! out "HTTP/1.1 502 Bad Gateway\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
              (close-quietly client)))))
    (catch Exception _
      (close-quietly client))))

(defn- start-tunnel!
  "Listens on a free loopback port for the CONNECT requests of one
   request to uri and joins them to connect-to. Returns {:port :failure
   :close}: :failure holds why the last dial failed, :close closes the
   listener and every connection, and returns once nothing listens on
   the port any more."
  [^URI uri connect-to deadline {:keys [connect-timeout-ms]}]
  (let [server (ServerSocket. 0 8 (InetAddress/getByName "127.0.0.1"))
        sockets (atom [server])
        failure (atom nil)
        closed? (atom false)
        expected (authority uri)
        accepting (future
                    (loop []
                      (when-let [^Socket s (try (.accept server) (catch Exception _ nil))]
                        (swap! sockets conj s)
                        (when-not @closed?
                          (future (serve-tunnel! s expected connect-to deadline connect-timeout-ms failure sockets))
                          (recur)))))]
    {:port (.getLocalPort server)
     :failure failure
     :close (fn []
              (reset! closed? true)
              (close-quietly server)
              ;; The JDK releases a listening socket that another thread is
              ;; blocked accepting on only once that thread has left accept,
              ;; so until then the kernel still completes connections to the
              ;; port and accept may hand one out. Waiting for the accept
              ;; loop makes the port closed when :close returns, and closing
              ;; the sockets afterwards includes any connection accepted in
              ;; that window, which the loop no longer serves. The wait is
              ;; bounded so that an accept that never returns cannot hold
              ;; the request.
              (deref accepting 1000 nil)
              (doseq [s @sockets] (close-quietly s)))}))

;; The JDK transport

(defn- client
  "The java.net.http client of one request under opts; with tunnel-port
   it reaches every host through the CONNECT tunnel on that loopback
   port."
  ^HttpClient [{:keys [connect-timeout-ms ssl-context]} tunnel-port]
  (let [^HttpClient$Builder b (-> (HttpClient/newBuilder)
                                  (.connectTimeout (Duration/ofMillis connect-timeout-ms))
                                  (.followRedirects HttpClient$Redirect/NEVER)
                                  (.version HttpClient$Version/HTTP_1_1))]
    (when ssl-context
      (.sslContext b ^SSLContext ssl-context))
    (when tunnel-port
      (.proxy b (ProxySelector/of (InetSocketAddress. (InetAddress/getByName "127.0.0.1") (int tunnel-port)))))
    (.build b)))

(defn- http-request
  "The java.net.http request of the hop {:method :url :headers :body
   :timeout-ms}."
  ^HttpRequest [{:keys [method ^String url headers body timeout-ms]}]
  (let [^HttpRequest$Builder b (-> (HttpRequest/newBuilder (URI. url))
                                   (.timeout (Duration/ofMillis timeout-ms)))]
    (doseq [[k v] headers]
      (.header b ^String k ^String v))
    (case method
      :get (.GET b)
      :head (.method b "HEAD" (HttpRequest$BodyPublishers/noBody))
      (.method b ^String (method-names method)
               (if body
                 (HttpRequest$BodyPublishers/ofByteArray ^bytes body)
                 (HttpRequest$BodyPublishers/noBody))))
    (.build b)))

(defn- response-headers
  "The headers of resp as a sorted map from each lower-cased name to the
   vector of its values, without HTTP/2 pseudo-headers."
  [^HttpResponse resp]
  (into (sorted-map)
        (for [[k vs] (.map ^HttpHeaders (.headers resp))
              :when (not (str/starts-with? (str k) ":"))]
          [(str/lower-case (str k)) (vec vs)])))

(defn- send-failure
  "The failure of `failures` for the exception e that sending a hop with
   a timeout of timeout-ms threw. tunnel-failure, the tunnel's failure
   atom or nil without a tunnel, names a dial to :connect-to that failed.
   java.net.http reports its request timeout firing while it connects as
   a connect timeout too, so that is the hop timeout whenever the hop
   timeout was the shorter bound. Through the tunnel the client's connect
   timeout covers only the loopback hop and a failed dial is in the atom,
   so there it is always the hop timeout."
  [^Throwable e tunnel-failure connect-timeout-ms timeout-ms]
  (cond
    (some-> tunnel-failure deref) @tunnel-failure

    (and (nil? tunnel-failure)
         (some (partial class-named? "java.net.http.HttpConnectTimeoutException") (causes e))
         (< (long connect-timeout-ms) (long timeout-ms)))
    ::connect-timeout

    :else (failure-of e)))

(defn- transport-failure
  "An ex-info reporting the failure f of a hop, with cause."
  [f message cause]
  (ex-info message {::failure f} cause))

(defn- send-hop
  "Sends hop through the client c and returns its response as `-send`
   describes, or throws the failure the exception that sending threw
   stands for."
  [^HttpClient c hop tunnel-failure connect-timeout-ms]
  (let [req (try (http-request hop)
                 (catch IllegalArgumentException _
                   ;; the client's own header checks; their message quotes
                   ;; the value, so it is not kept as the cause
                   (throw (transport-failure ::invalid-header "the HTTP client refused a header" nil))))]
    (try
      (let [^HttpResponse resp (.send c req (HttpResponse$BodyHandlers/ofInputStream))]
        {:status (.statusCode resp)
         :headers (response-headers resp)
         :body (.body resp)})
      (catch InterruptedException e
        (.interrupt (Thread/currentThread))
        (throw (transport-failure ::interrupted "interrupted while waiting for the response" e)))
      (catch IOException e
        (throw (transport-failure (send-failure e tunnel-failure connect-timeout-ms (:timeout-ms hop))
                                  "the request failed" e))))))

(defn- open-jdk
  "The `Connection` of one request over java.net.http under opts, as
   `-open` describes them: one client for every hop, reaching :connect-to
   through a CONNECT tunnel when it is set. Closing it shuts the client
   down and closes the tunnel."
  [{:keys [url connect-to deadline connect-timeout-ms] :as opts}]
  (let [tunnel (when connect-to (start-tunnel! (URI. url) connect-to deadline opts))
        ^HttpClient c (try (client opts (:port tunnel))
                           #_{:splint/disable [lint/catch-throwable]}
                           (catch Throwable e
                             (when tunnel ((:close tunnel)))
                             (throw e)))]
    (reify Connection
      (-send [_ hop] (send-hop c hop (:failure tunnel) connect-timeout-ms))
      (-close [_]
        (.shutdownNow c)
        (when tunnel ((:close tunnel)))))))

(defrecord ^:private JdkTransport []
  Transport
  (-open [_ opts] (open-jdk opts)))

(def jdk-transport
  "The `Transport` over java.net.http that the namespace docstring
   describes: what `request` uses when :transport is nil."
  (->JdkTransport))

;; Redirects

(def ^:private redirect-statuses #{301 302 303 307 308})

(defn- next-hop
  "The request a redirect from uri to location asks for, as {:uri
   :method :headers :body}, refusing a redirect the rules forbid."
  [^URI uri location {:keys [method headers body]} start-origin
   {:keys [allow-insecure-http? allow-redirect? connect-to]} status]
  (when-not location
    (refuse! ::redirect-refused "the redirect names no location" {:url (redacted uri)}))
  (let [^URI target (parse-url (try (str (.resolve uri ^String location))
                                    (catch Exception _
                                      (refuse! ::redirect-refused "the redirect location is not a valid URI"
                                               {:url (redacted uri)})))
                               ::redirect-refused)]
    (when (and (https? uri) (not (https? target)))
      (refuse! ::redirect-refused "a redirect from https to http is refused"
               {:url (redacted uri) :location (redacted target)}))
    (check-scheme! target allow-insecure-http?)
    (when (and connect-to (not= start-origin (origin target)))
      (refuse! ::redirect-refused "a redirect that leaves the origin is refused with :connect-to"
               {:url (redacted uri) :location (redacted target)}))
    (when (and allow-redirect? (not (allow-redirect? (str target))))
      (refuse! ::redirect-refused "the redirect was refused by :allow-redirect?"
               {:url (redacted uri) :location (redacted target)}))
    (let [to-get? (and (not= :head method)
                       (or (= 303 status) (and (#{301 302} status) (= :post method))))
          headers (cond-> headers
                    (not= start-origin (origin target)) (without-headers cross-origin-headers)
                    to-get? (without-headers #{"content-type"}))]
      {:uri target
       :method (if to-get? :get method)
       :headers headers
       :body (when-not to-get? body)})))

(defn- pinned
  "The :connect-to that reaches the https uri at a public address of its
   host, resolved once through the :resolver of opts within the connect
   timeout and the time left before deadline. Refuses a host that is not
   public with ::address-refused, one that does not resolve with
   ::connect-failed and a resolver that does not answer in time with
   ::connect-timeout."
  [^URI uri {:keys [resolver connect-timeout-ms]} deadline]
  (let [url (redacted uri)
        remaining (remaining-ms deadline)
        timeout (max 1 (min (long connect-timeout-ms) remaining))
        addresses (try (net/resolve-public (.getHost uri) {:resolver resolver :timeout-ms (min timeout 600000)})
                       (catch clojure.lang.ExceptionInfo e
                         (case (:type (ex-data e))
                           ::net/not-public (refuse! ::address-refused "the host resolves to an address that is not on the public internet" {:url url})
                           ::net/unresolved (refuse! ::connect-failed "the host could not be resolved" {:url url})
                           ::net/resolve-timeout (refuse! (if (< remaining (long connect-timeout-ms)) ::timeout ::connect-timeout)
                                                          "resolving the host took too long" {:url url})
                           (throw e))))
        port (if (pos? (.getPort uri)) (.getPort uri) 443)]
    {:host (net/address-text (first addresses)) :port port}))

(defn- announce!
  "Hands the status, headers and url of resp, the final answer from uri,
   to the :on-response of opts and returns opts with the :max-bytes that
   answer lowered. Closes the body and refuses when the function throws
   or returns anything but nil or {:max-bytes n}."
  [resp ^URI uri {:keys [on-response max-bytes] :as opts}]
  (if-not on-response
    opts
    (let [answer (try (on-response {:status (:status resp) :headers (:headers resp) :url (str uri)})
                      ;; the exception may quote a header, so only the fact
                      ;; that it was thrown travels on
                      #_{:splint/disable [lint/catch-throwable]}
                      (catch Throwable _ ::failed))
          limit (when (map? answer) (:max-bytes answer))]
      (cond
        (nil? answer) opts
        (and (map? answer) (= 1 (count answer)) (pos-int-below? Long/MAX_VALUE limit))
        (assoc opts :max-bytes (min (long limit) (long max-bytes)))
        :else (do (close-quietly (:body resp))
                  (refuse! ::on-response-failed
                           "the :on-response function threw or returned neither nil nor {:max-bytes n}"
                           {:url (redacted uri)}))))))

(defn request
  "Sends one HTTP request for method (:get :head :post :put :patch
   :delete :options) to url and returns {:status :headers :body :url}.
   Options and their defaults are in `defaults`; see the namespace for the
   rules every request follows and `refusal-types` for its refusals."
  ([method url] (request method url nil))
  ([method url opts]
   (let [{:keys [timeout-ms max-redirects as connect-to transport public-only?] :as opts} (options method opts)
         headers (cond-> (check-headers! (:headers opts))
                   (:decompress? opts) accepting-encodings)
         ^URI first-uri (parse-url (with-query url (:query opts)) ::invalid-url)
         _ (check-scheme! first-uri (:allow-insecure-http? opts))
         _ (when (and connect-to (not (https? first-uri)))
             (refuse! ::invalid-options ":connect-to needs an https URL" {:option :connect-to :url (redacted first-uri)}))
         _ (when (and public-only? (not (https? first-uri)))
             (refuse! ::insecure-url ":public-only? needs an https URL" {:url (redacted first-uri)}))
         _ (when (map? as) (check-file-directory! first-uri (:file as)))
         body (let [b (:body opts)]
                (if (string? b) (.getBytes ^String b StandardCharsets/UTF_8) b))
         deadline (clock/deadline (clock/of (:clock opts)) timeout-ms)
         start-origin (origin first-uri)
         open! (fn [^URI uri]
                 (-open (or transport jdk-transport)
                        {:url (str uri)
                         :connect-timeout-ms (:connect-timeout-ms opts)
                         :ssl-context (:ssl-context opts)
                         :connect-to (if public-only? (pinned uri opts deadline) connect-to)
                         :deadline deadline}))
         ;; With :public-only? a connection is pinned to one origin's
         ;; checked address, so a hop to another origin opens its own.
         connection (volatile! [start-origin (open! first-uri)])]
     (try
       (loop [hop {:uri first-uri :method method :headers headers :body body}
              followed 0]
         (let [^URI uri (:uri hop)
               _ (when (and public-only? (not= (origin uri) (first @connection)))
                   (let [[_ c] @connection]
                     (vreset! connection nil)
                     (-close c)
                     (vreset! connection [(origin uri) (open! uri)])))
               resp (send! (second @connection) hop deadline opts)
               status (long (:status resp))
               read? (and (not= :head (:method hop)) (or (not (map? as)) (<= 200 status 299)))]
           (if (and (redirect-statuses status) (pos? (long max-redirects)))
             (let [location (first (get (:headers resp) "location"))]
               (close-quietly (:body resp))
               (when (<= (long max-redirects) followed)
                 (refuse! ::too-many-redirects (format "more than %d redirects" max-redirects)
                          {:url (redacted uri) :limit max-redirects}))
               (recur (next-hop uri location hop start-origin opts status) (inc followed)))
             (let [opts (announce! resp uri opts)
                   resp (if (and (:decompress? opts) read?)
                          (decoded resp uri (:method hop) opts)
                          resp)
                   answer {:status (:status resp)
                           :headers (:headers resp)
                           :url (str uri)}]
               (cond
                 (and (= :lines as) (<= 200 status 299))
                 (merge answer (read-lines-body resp uri (:method hop) deadline opts))

                 (= :lines as)
                 (assoc answer :body (String. (read-body resp uri (:method hop) deadline opts) StandardCharsets/UTF_8))

                 (not (map? as))
                 (let [bs (read-body resp uri (:method hop) deadline opts)]
                   (assoc answer :body (if (= :text as) (String. bs StandardCharsets/UTF_8) bs)))

                 (<= 200 status 299)
                 (do (check-declared! resp uri (:method hop) (:max-bytes opts))
                     (assoc answer :body (write-body-file! resp uri deadline opts)))

                 :else
                 (do (close-quietly (:body resp))
                     (assoc answer :body nil)))))))
       (finally
         (when-let [[_ c] @connection] (-close c)))))))

(defn ok?
  "Whether response has a 2xx status."
  [response]
  (boolean (some-> (:status response) (#(<= 200 (long %) 299)))))

(defn header
  "The first value of the response header named name, any case, or nil."
  [response name]
  (first (get (:headers response) (str/lower-case name))))
