;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.loopback
  "Guards the requests an HTTP server bound to a loopback address
   answers, whatever server carries them.

   Binding to 127.0.0.1 keeps other hosts out, but a web page in a local
   browser can still reach the server: it makes its own host name resolve
   to 127.0.0.1 (DNS rebinding), and the browser then sends that name as
   Host and lets the page read the answer. A cross-origin page can also
   post to the server directly. So a request must name the server by a
   loopback name and its own port in Host (`host-refusal`, 421), and a
   request carrying an Origin must come from the server's own origin
   (`origin-refusal`, 403). A surface that acts for somebody, such as an
   MCP endpoint that signs as an actor, also needs a bearer token
   (`bearer-refusal`, 401), compared in constant time. A body is read
   within a byte limit (`read-body`), after its Content-Length was
   checked (`length-refusal`, 413). `guard` applies the Host, Origin and
   Content-Length checks every request needs; the caller adds the bearer
   check on the paths it protects.

   A request is a plain map, so any server can hand it over:

     {:headers {\"host\" \"127.0.0.1:7270\" \"origin\" … \"authorization\" …
                \"content-length\" \"42\"}}

   with header names in lower case and each value a string. A refusal is
   a response map {:status :headers :body} the caller writes back. No
   refusal carries anything from the request, so a header, the body or a
   token never reaches a response or a log through it.

   Host names are judged on their text, never through a resolver, so a
   name that resolves to 127.0.0.1 today does not count as loopback. The
   accepted Host values are `localhost` and the address the server is
   bound to, written canonically: dotted decimal without leading zeros
   for IPv4 and `[::1]` for IPv6. Forms a resolver or `InetAddress` would
   also read as loopback, such as `127.1`, `0x7f.1`, `2130706433`,
   `[0:0:0:0:0:0:0:1]` or `localhost.`, are refused, because browsers
   send none of them and accepting them only widens what has to be
   reasoned about.

   Every refusal of a function, as opposed to a refusal response, is an
   ex-info whose data carries a stable :type, one of `refusal-types`."
  (:require [babashka.fs :as fs]
            [briko.digest :as digest]
            [briko.secret :as secret]
            [clojure.string :as str])
  (:import (java.io InputStream)
           (java.security MessageDigest)
           (java.util Locale)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries. `read-token-file` also passes on the
   refusals of `briko.secret` for a file it cannot read."
  #{::invalid-config ::not-loopback ::invalid-token ::insecure-token-file})

(defn- refuse!
  "Throws an ex-info with message whose data is data plus :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Refusal responses

(defn- plain
  "A plain-text response with status and body, marked nosniff, with
   headers merged over the defaults."
  [status body & [headers]]
  {:status status
   :headers (merge {"Content-Type" "text/plain; charset=utf-8"
                    "X-Content-Type-Options" "nosniff"}
                   headers)
   :body body})

(def refusals
  "The response of each refusal, by name. Each body is fixed text, so a
   refusal never echoes the request."
  {:host (plain 421 "this server answers only to its own loopback address\n")
   :origin (plain 403 "the request comes from a foreign origin\n")
   :bearer (plain 401 "a bearer token is required\n" {"WWW-Authenticate" "Bearer"})
   :too-large (plain 413 "the request body is too large\n")
   :bad-length (plain 400 "the Content-Length header is malformed\n")})

;; Text forms

(def ^:private octet "(?:25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9]?[0-9])")

(def ^:private loopback-ipv4
  (re-pattern (str "127\\." octet "\\." octet "\\." octet)))

(defn- ascii-lower
  "s in lower case when it is printable ASCII without spaces, else nil.
   Refusing anything else first keeps case folding from mapping a
   non-ASCII letter, such as the Kelvin sign, onto an ASCII one."
  [s]
  (when (and (string? s) (re-matches #"[!-~]+" s))
    ;; str/lower-case folds by the default locale, which turns I into a
    ;; dotless i under a Turkish one.
    #_{:splint/disable [style/prefer-clj-string]}
    (.toLowerCase ^String s Locale/ROOT)))

(defn loopback-literal?
  "Whether host is written as a loopback address: `localhost`, an IPv4
   address in 127.0.0.0/8 in dotted decimal without leading zeros, or
   `::1` with or without brackets. Case does not matter. The text alone
   decides; no resolver is asked."
  [host]
  (let [h (ascii-lower host)]
    (boolean (and h (or (= "localhost" h)
                        (= "::1" h)
                        (= "[::1]" h)
                        (re-matches loopback-ipv4 h))))))

(defn- host-names
  "The names a server bound to bind-host answers to in Host and Origin:
   `localhost` and the canonical form of the address it is bound to, or
   both loopback literals when it is bound by the name `localhost`."
  [bind-host]
  (let [h (ascii-lower bind-host)]
    (cond
      (= "localhost" h) #{"localhost" "127.0.0.1" "[::1]"}
      (contains? #{"::1" "[::1]" "0:0:0:0:0:0:0:1"} h) #{"localhost" "[::1]"}
      (and h (re-matches loopback-ipv4 h)) #{"localhost" h}
      :else nil)))

;; Configuration

(defn config
  "A guard configuration for a server bound to :host on :port, with
   every accepted Host value and Origin computed once. Options:

   - :host, the address the server listens on: `localhost`, an IPv4
     address in 127.0.0.0/8 or `::1`. Anything else is refused with
     ::not-loopback, because this guard protects only a loopback server.
   - :port, the port it listens on, 1 to 65535.
   - :max-body-bytes, optional: the largest request body `guard` lets
     through by its Content-Length, a positive int below
     Integer/MAX_VALUE.

   Other options and invalid values are refused with ::invalid-config."
  [{:keys [host port max-body-bytes] :as opts}]
  (when-not (map? opts)
    (refuse! ::invalid-config "the configuration must be a map" {}))
  (when-let [unknown (seq (remove #{:host :port :max-body-bytes} (keys opts)))]
    (refuse! ::invalid-config (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (when-not (and (int? port) (<= 1 (long port) 65535))
    (refuse! ::invalid-config ":port must be an int from 1 to 65535" {:option :port}))
  (when-not (or (nil? max-body-bytes)
                (and (int? max-body-bytes) (< 0 (long max-body-bytes) Integer/MAX_VALUE)))
    (refuse! ::invalid-config ":max-body-bytes must be a positive int below Integer/MAX_VALUE"
             {:option :max-body-bytes}))
  (let [names (or (host-names host)
                  (refuse! ::not-loopback ":host must be localhost, an address in 127.0.0.0/8 or ::1"
                           {:option :host}))
        ;; A browser leaves the port out of Host and Origin when it is
        ;; the scheme's default.
        authorities (into #{} (mapcat (fn [n] (cond-> [(str n ":" port)] (= 80 port) (conj n)))) names)]
    (cond-> {:hosts authorities
             :origins (into #{} (map #(str "http://" %)) authorities)}
      max-body-bytes (assoc :max-body-bytes max-body-bytes))))

;; Checks

(defn- header
  "The value of the header named n, lower-case, in request, or nil."
  [request n]
  (get (:headers request) n))

(defn host-refusal
  "The 421 refusal when the Host header of request does not name the
   server of cfg (from `config`) exactly, else nil. A missing Host is
   refused, since every HTTP/1.1 request carries one. The name is
   compared without regard to case; the port must be the server's and
   may be left out only when that is 80."
  [cfg request]
  (when-not (contains? (:hosts cfg) (ascii-lower (header request "host")))
    (:host refusals)))

(defn origin-refusal
  "The 403 refusal when request carries an Origin header other than the
   server's own origin under cfg (from `config`), else nil. An Origin of
   `null`, which sandboxed and file pages send, is refused. With
   {:required? true} a request without an Origin is refused as well,
   for a form post a browser always sends with its Origin."
  ([cfg request] (origin-refusal cfg request nil))
  ([cfg request {:keys [required?]}]
   (let [origin (header request "origin")]
     (when (if (nil? origin)
             required?
             (not (contains? (:origins cfg) (ascii-lower origin))))
       (:origin refusals)))))

(defn length-refusal
  "The 413 refusal when the Content-Length header of request states more
   than max-bytes, the 400 refusal when it is not a decimal number, else
   nil. A request without the header passes; `read-body` bounds its
   body."
  [max-bytes request]
  (when-let [length (header request "content-length")]
    (cond
      (not (and (string? length) (re-matches #"[0-9]+" length))) (:bad-length refusals)
      ;; 19 digits and more exceed every limit and may not fit a long.
      (or (> (count length) 18) (> (parse-long length) (long max-bytes))) (:too-large refusals))))

(defn guard
  "The first refusal request earns under cfg (from `config`), else nil:
   `host-refusal`, then `origin-refusal`, then `length-refusal` when cfg
   names :max-body-bytes. Host comes first, so a rebinding page learns
   nothing beyond the 421."
  [cfg request]
  (or (host-refusal cfg request)
      (origin-refusal cfg request)
      (when-let [max-bytes (:max-body-bytes cfg)]
        (length-refusal max-bytes request))))

;; Tokens

(def ^:private min-token-chars 32)

(defn- token-text?
  "Whether s is an RFC 6750 b64token, the only text a Bearer credential
   can carry, of at least 32 characters."
  [s]
  (and (string? s)
       (>= (count s) min-token-chars)
       (some? (re-matches #"[A-Za-z0-9._~+/-]+=*" s))))

(defn token
  "The bearer token in text, with surrounding whitespace trimmed. It
   must be an RFC 6750 b64token (letters, digits and `-._~+/`, then
   optional `=`) of at least 32 characters, else it is refused with
   ::invalid-token. The refusal never carries the text."
  [text]
  (let [t (when (string? text) (str/trim text))]
    (if (token-text? t)
      t
      (refuse! ::invalid-token
               (str "the token must be at least " min-token-chars
                    " characters of letters, digits and -._~+/ followed by optional =")
               {}))))

(defn read-token-file
  "The bearer token in the first line of the file at path, checked by
   `token`. The file is read through `briko.secret` as {:file path}, so
   a missing, empty, non-regular, oversized or non-UTF-8 file is refused
   with that namespace's refusal. Where the file system keeps POSIX
   permissions, a file (or the target of a symbolic link) that its
   group or others may read, write or execute is refused with
   ::insecure-token-file before it is read. No refusal carries the
   token."
  [path]
  (let [p (str path)]
    (when (fs/exists? p)
      (when-let [perms (try (fs/posix->str (fs/posix-file-permissions p))
                            (catch UnsupportedOperationException _ nil))]
        (when-not (str/ends-with? perms "------")
          (refuse! ::insecure-token-file
                   (str "token file " p " is " perms "; it must be accessible to its owner only")
                   {:path p :permissions perms}))))
    (token (secret/resolve1 "token file" {:file p}))))

(defn token-matches?
  "Whether the Authorization header value authorization presents the
   token expected (from `token`) with the Bearer scheme, whose name is matched without
   regard to case. The credentials are compared as SHA-256 digests with
   MessageDigest/isEqual, so the time taken depends neither on where
   they first differ nor on their lengths."
  [expected authorization]
  (when-not (token-text? expected)
    (refuse! ::invalid-token "the expected token is not a valid token; read it with `token`" {}))
  (boolean
   (when (string? authorization)
     (when-let [[_ scheme credential] (re-matches #"(?s)(\S+) +(.+)" authorization)]
       (and (.equalsIgnoreCase ^String scheme "bearer")
            (MessageDigest/isEqual (digest/sha256 credential) (digest/sha256 expected)))))))

(defn bearer-refusal
  "The 401 refusal, with `WWW-Authenticate: Bearer`, when the
   Authorization header of request does not present the token expected
   (from `token`), else nil."
  [expected request]
  (when-not (token-matches? expected (header request "authorization"))
    (:bearer refusals)))

;; Bodies

(defn read-body
  "The bytes of the request body stream in, or nil when it holds more
   than max-bytes. At most max-bytes + 1 bytes are read, so an oversized
   body is never held whole; the caller answers nil with the :too-large
   refusal. A nil stream is an empty body. max-bytes is a non-negative
   int below Integer/MAX_VALUE; anything else is refused with
   ::invalid-config."
  ^bytes [^InputStream in max-bytes]
  (when-not (and (int? max-bytes) (<= 0 (long max-bytes)) (< (long max-bytes) Integer/MAX_VALUE))
    (refuse! ::invalid-config "max-bytes must be a non-negative int below Integer/MAX_VALUE"
             {:option :max-bytes}))
  (if (nil? in)
    (byte-array 0)
    (let [bs (.readNBytes in (int (inc (long max-bytes))))]
      (when (<= (alength bs) (long max-bytes))
        bs))))
