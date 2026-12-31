;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http.server
  "What an HTTP server adds to its responses and reads from its
   requests, over plain maps any server hands over: httpkit under
   babashka, com.sun.net.httpserver on the JVM, or a test.

   `security-headers` are the headers every response of a briko-served
   page carries, so a bug that lets untrusted text into a page or an
   image is limited in what it can do: `X-Content-Type-Options: nosniff`
   keeps a browser from reading a text or SVG answer as script, a
   default-deny `Content-Security-Policy` with `frame-ancestors 'none'`
   runs no script, loads nothing and lets no other site frame the page,
   and `Referrer-Policy: no-referrer` keeps a page's URL, and any token
   in its query, out of the requests it links to.
   `with-security-headers` adds them to a response map and
   `wrap-security-headers` to every response of a handler, never over a
   header the response names itself.

   `parse-query` reads URL-encoded text, a query string or a form body,
   into a map from each name to the vector of its values, within bounds
   on its length and its number of pairs, and refuses a malformed
   escape or bytes that are not UTF-8 instead of guessing.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`. No refusal carries the text it refused."
  (:require [briko.utf8 :as utf8]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream)
           (java.nio.charset StandardCharsets)
           (java.util Locale)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::malformed ::too-large})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  ([type message] (refuse! type message {}))
  ([type message data]
   (throw (ex-info message (assoc data :type type)))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Security headers

(def default-csp
  "The Content-Security-Policy `security-headers` sets unless told
   otherwise: nothing may be loaded, run, framed or posted to. A page
   that needs its own styles or forms names a policy of its own."
  "default-src 'none'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'")

(defn- header-value?
  "Whether v can be sent as a header value: a string of printable ASCII
   and spaces, so no header can end early and smuggle another."
  [v]
  (and (string? v) (some? (re-matches #"[ -~]*" v))))

(defn security-headers
  "The security headers of a response, as a map from header name to
   value: `X-Content-Type-Options: nosniff`, the `Content-Security-Policy`
   :csp names (`default-csp` unless given), and `Referrer-Policy:
   no-referrer`. A :csp without `frame-ancestors` is refused, since a
   policy that forgets it lets any site frame the page; a :csp that is
   not printable ASCII is refused too. Other options are refused with
   ::invalid-arguments."
  ([] (security-headers nil))
  ([{:keys [csp] :as opts}]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-arguments "the options must be a map"))
   (when-let [unknown (seq (remove #{:csp} (keys opts)))]
     (refuse! ::invalid-arguments (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (when (some? csp)
     (when-not (and (header-value? csp) (not (str/blank? csp)))
       (refuse! ::invalid-arguments ":csp must be a non-blank string of printable ASCII" {:option :csp}))
     (when-not (re-find #"(?i)(?:^|;)\s*frame-ancestors\s" csp)
       (refuse! ::invalid-arguments ":csp must name frame-ancestors" {:option :csp})))
   {"X-Content-Type-Options" "nosniff"
    "Content-Security-Policy" (or csp default-csp)
    "Referrer-Policy" "no-referrer"}))

(defn- lower
  "The header name n in lower case, by the root locale."
  [n]
  #_{:splint/disable [style/prefer-clj-string]}
  (.toLowerCase (str (if (keyword? n) (name n) n)) Locale/ROOT))

(defn with-security-headers
  "response, a map {:status :headers :body}, with each header of
   `security-headers` (under opts) added unless the response names that
   header itself, whatever the case of its name. A nil response is
   returned as it is, for a handler that answers some requests
   asynchronously."
  ([response] (with-security-headers response nil))
  ([response opts]
   (let [extra (security-headers opts)]
     (when (some? response)
       (when-not (map? response)
         (refuse! ::invalid-arguments "a response must be a map"))
       (let [own (into #{} (map lower) (keys (:headers response)))]
         (update response :headers
                 (fn [hs] (reduce-kv (fn [m k v] (if (own (lower k)) m (assoc m k v)))
                                     (or hs {})
                                     extra))))))))

(defn wrap-security-headers
  "The ring-style handler that answers as handler does, each response
   with `with-security-headers` under opts. The options are checked
   once, here."
  ([handler] (wrap-security-headers handler nil))
  ([handler opts]
   (security-headers opts)
   (fn [request] (with-security-headers (handler request) opts))))

;; Query strings and forms

(def query-defaults
  "The bounds `parse-query` holds a text to where the caller names none:
   at most 1000 pairs (:max-pairs) and 65536 characters (:max-chars)."
  {:max-pairs 1000 :max-chars 65536})

(defn- hex-digit
  "The value of c as an ASCII hex digit (0-9, A-F, a-f), or -1 for any
   other character."
  ^long [c]
  (let [c (long (int (char c)))]
    (cond (<= 48 c 57) (- c 48)
          (<= 65 c 70) (- c 55)
          (<= 97 c 102) (- c 87)
          :else -1)))

(defn- utf8-bytes
  "The UTF-8 bytes of s, refusing a lone surrogate, which has none, with
   ::malformed."
  ^bytes [^String s]
  (let [bs (.getBytes s StandardCharsets/UTF_8)]
    (when-not (= s (String. bs StandardCharsets/UTF_8))
      (refuse! ::malformed "the text holds a lone surrogate"))
    bs))

(defn- decode-part
  "The URL-encoded text s decoded: `+` as a space and each `%XX` as the
   byte XX, XX two ASCII hex digits, the bytes read as strict UTF-8.
   Refuses a malformed escape, a lone surrogate and bytes that are not
   UTF-8 with ::malformed."
  [^String s]
  (let [n (count s)
        out (ByteArrayOutputStream. n)]
    (loop [i 0]
      (when (< i n)
        (let [c (.charAt s i)]
          (case c
            \+ (do (.write out (int 32)) (recur (inc i)))
            \% (let [hi (if (< (+ i 2) n) (hex-digit (.charAt s (inc i))) -1)
                     lo (if (< (+ i 2) n) (hex-digit (.charAt s (+ i 2))) -1)]
                 (when (or (neg? hi) (neg? lo))
                   (refuse! ::malformed "the text holds a % that is not followed by two ASCII hex digits"))
                 (.write out (int (+ (* 16 hi) lo)))
                 (recur (+ i 3)))
            (let [j (long (loop [j i]
                            (if (and (< j n) (not (#{\% \+} (.charAt s j)))) (recur (inc j)) j)))
                  bs (utf8-bytes (subs s i j))]
              (.write out bs 0 (alength bs))
              (recur j))))))
    (or (utf8/decode (.toByteArray out))
        (refuse! ::malformed "the decoded text is not valid UTF-8"))))

(defn parse-query
  "The pairs of text, URL-encoded as a query string or an
   application/x-www-form-urlencoded body, as a map from each decoded
   name to the vector of its decoded values in order. A pair without `=`
   has the value \"\", empty pairs and pairs with an empty name are
   skipped, and a nil text is no pairs. A leading `?` is not part of a
   query string; pass the text after it.

   Refuses a text longer than :max-chars or with more than :max-pairs
   pairs with ::too-large, and a `%` not followed by two ASCII hex
   digits or escapes that decode to bytes which are not UTF-8 with
   ::malformed.
   Characters outside ASCII are taken as they are. Options and their
   defaults are in `query-defaults`; other options are refused with
   ::invalid-arguments."
  ([text] (parse-query text nil))
  ([text opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-arguments "the options must be a map"))
   (when-let [unknown (seq (remove #{:max-pairs :max-chars} (keys opts)))]
     (refuse! ::invalid-arguments (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (let [{:keys [max-pairs max-chars]} (merge query-defaults opts)]
     (when-not (and (int? max-pairs) (< 0 (long max-pairs) Integer/MAX_VALUE)
                    (int? max-chars) (< 0 (long max-chars) Integer/MAX_VALUE))
       (refuse! ::invalid-arguments ":max-pairs and :max-chars must be positive ints below Integer/MAX_VALUE"))
     (when-not (or (nil? text) (string? text))
       (refuse! ::invalid-arguments "the text must be a string or nil"))
     (let [^String text (or text "")]
       (when (< (long max-chars) (count text))
         (refuse! ::too-large (str "the text is longer than " max-chars " characters") {:limit max-chars}))
       (let [pairs (remove str/blank? (str/split text #"&"))]
         (when (< (long max-pairs) (count pairs))
           (refuse! ::too-large (str "the text holds more than " max-pairs " pairs") {:limit max-pairs}))
         (reduce (fn [m ^String pair]
                   (let [i (.indexOf pair "=")
                         k (decode-part (if (neg? i) pair (subs pair 0 i)))
                         v (if (neg? i) "" (decode-part (subs pair (inc i))))]
                     (if (= "" k) m (update m k (fnil conj []) v))))
                 {}
                 pairs))))))
