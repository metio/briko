;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http.fake-server
  "A scripted HTTP server on a loopback address, for tests of clients
   that need real sockets: deadlines, stalls, drips, resets, TLS and
   what a client actually sends. Tests that only need answers script a
   briko.http.fake transport instead, which opens no socket.

     (fake-server/with-server
       (fn [request] {:status 200 :headers {\"Content-Type\" \"text/plain\"} :body \"hi\"})
       (fn [{:keys [url] :as server}]
         (http/request :get (str url \"/x\"))
         (fake-server/requests server)))

   It is written on plain sockets, so it runs under babashka, which
   lacks com.sun.net.httpserver, and gives a test control of every byte
   and every pause. It binds a loopback address only (127.0.0.1 unless
   :bind names another loopback literal) on a port the kernel chooses,
   so a test never opens a port to the network.

   Each connection carries one request. The request head is read within
   64 KiB and 100 headers and the body within :max-body-bytes (16 MiB),
   by its Content-Length or as chunks; a request beyond those bounds is
   answered 400 or 413 and not handed to the script. The request handed
   to `respond` and recorded is

     {:method \"GET\" :path \"/x\" :query \"a=1\" or nil
      :headers {lower-case name value} :body \"…\" :body-bytes bytes
      :sni \"forge.example\" (over TLS, the name the client asked for)}

   with a header sent more than once joined by \", \".

   `respond` is a function of the request returning the response, or a
   response map answering every request. A response is a map:

     - :status, an int: 200.
     - :headers, a map of header name to string value: none. A body sent
       whole gets a Content-Length unless the map names one, and every
       response `Connection: close`.
     - :body, a string (sent as UTF-8) or bytes: empty.
     - :chunks, a sequence of strings or bytes written in turn instead of
       :body, :pause-ms apart, and framed as chunks with
       {:chunked? true}; without it and without a Content-Length header,
       the end of the connection ends the body.
     - :pause-ms, the pause before each chunk: 0.
     - :hold-ms, how long the connection stays open after the response
       was written, for a client that must not wait for the close: 0.
     - :silent? true, read the request and never answer; the connection
       stays open until the server stops.
     - :reset? true, end the connection with a TCP reset instead of an
       answer.
     - :write, a function of the connection's OutputStream that writes
       the whole response itself, for anything the keys above cannot
       say; every other key is then ignored.

   Options of `start!`:
     - :bind, the loopback address: \"127.0.0.1\".
     - :ssl-context, a javax.net.ssl.SSLContext holding the server's key
       and certificate, to serve HTTPS. No key ships with briko; a test
       builds the context from its own throwaway certificate.
     - :silent? true, accept every connection and never read or answer
       it, for connect and idle timeouts.
     - :stall-handshake? true, with :ssl-context, accept connections and
       never answer the TLS handshake.
     - :linger-zero? true, end every connection with a TCP reset.
     - :max-body-bytes, the largest request body read: 16 MiB.
     - :max-connections, the connections held open at once, beyond which
       a new one is closed at once: 64.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.net :as net]
            [clojure.string :as str])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream DataInputStream InputStream OutputStream)
           (java.net InetAddress ServerSocket Socket)
           (java.nio.charset StandardCharsets)
           (javax.net.ssl SSLContext SSLSocket)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(defn- invalid!
  "Throws the ::invalid-arguments refusal with message."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(def ^:private max-head-bytes 65536)
(def ^:private max-headers 100)

;; Reading a request

(defn- read-head
  "The request line and headers up to the blank line, as ISO-8859-1
   text, :too-large past max-head-bytes, or nil when the connection ends
   first."
  [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop [last4 0 n 0]
      (let [b (.read in)]
        (cond
          (neg? b) nil
          (<= (long max-head-bytes) n) :too-large
          :else (let [last4 (bit-and 0xFFFFFFFF (bit-or (bit-shift-left last4 8) b))]
                  (.write out b)
                  (if (= last4 0x0D0A0D0A)
                    (.toString out "ISO-8859-1")
                    (recur last4 (inc n)))))))))

(defn- read-exactly
  "n bytes of in, or nil when the stream ends first."
  ^bytes [^InputStream in n]
  (let [bs (byte-array n)]
    (loop [off 0]
      (if (< off (long n))
        (let [r (.read in bs off (- (long n) off))]
          (when (pos? r) (recur (+ off r))))
        bs))))

(defn- read-line-crlf
  "One CRLF-terminated line of in as text, at most 1024 bytes, or nil."
  [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop [prev -1 n 0]
      (let [b (.read in)]
        (cond
          (or (neg? b) (< 1024 n)) nil
          (and (= 13 prev) (= 10 b)) (let [bs (.toByteArray out)]
                                       (String. bs 0 (int (max 0 (dec (alength bs)))) StandardCharsets/ISO_8859_1))
          :else (do (.write out b) (recur b (inc n))))))))

(defn- read-chunked
  "The body of a chunked request, or :too-large past max-bytes, or nil
   when it is malformed or cut short."
  [^InputStream in max-bytes]
  (let [out (ByteArrayOutputStream.)]
    (loop []
      (let [line (read-line-crlf in)
            size (when line (try (Long/parseLong (str/trim (first (str/split line #";"))) 16)
                                 (catch NumberFormatException _ nil)))]
        (cond
          (or (nil? size) (neg? (long size))) nil
          (< (long max-bytes) (+ (.size out) (long size))) :too-large
          (zero? (long size)) (do (read-line-crlf in) (.toByteArray out))
          :else (when-let [bs (read-exactly in size)]
                  (.write out bs 0 (alength bs))
                  (read-line-crlf in)
                  (recur)))))))

(defn- parse-request
  "The request read from in, or {:refused status} for one beyond the
   bounds, or nil when the connection ends first."
  [^InputStream in max-body-bytes]
  (let [head (read-head in)]
    (cond
      (nil? head) nil
      (= :too-large head) {:refused 431}
      :else
      (let [[line & header-lines] (str/split-lines head)
            [method target] (str/split (str line) #" ")
            header-lines (remove str/blank? header-lines)]
        (if (< (long max-headers) (count header-lines))
          {:refused 431}
          (let [headers (reduce (fn [m l]
                                  (if-let [i (str/index-of l ":")]
                                    (let [k (str/lower-case (subs l 0 i))
                                          v (str/trim (subs l (inc i)))]
                                      (assoc m k (if-let [old (get m k)] (str old ", " v) v)))
                                    m))
                                {} header-lines)
                length (some-> (get headers "content-length") parse-long)
                chunked? (some-> (get headers "transfer-encoding") str/lower-case (str/includes? "chunked"))
                body (cond
                       chunked? (read-chunked in max-body-bytes)
                       (nil? length) (byte-array 0)
                       (< (long max-body-bytes) (long length)) :too-large
                       :else (read-exactly in length))
                [path query] (str/split (str target) #"\?" 2)]
            (cond
              (= :too-large body) {:refused 413}
              (nil? body) {:refused 400}
              :else {:method method :path path :query query :headers headers
                     :body (String. ^bytes body StandardCharsets/UTF_8) :body-bytes body})))))))

;; Writing a response

(defn- as-bytes
  "x as bytes: a string as UTF-8, bytes as they are, nil as none."
  ^bytes [x]
  (cond (nil? x) (byte-array 0)
        (bytes? x) x
        :else (.getBytes (str x) StandardCharsets/UTF_8)))

(defn- write!
  "Writes bs to out and flushes."
  [^OutputStream out ^bytes bs]
  (.write out bs)
  (.flush out))

(defn- head
  "The status line and headers of a response, ending in the blank line."
  [status headers]
  (str "HTTP/1.1 " status " Scripted\r\n"
       (str/join (for [[k v] headers] (str k ": " v "\r\n")))
       "Connection: close\r\n\r\n"))

(defn- named?
  "Whether headers name the header n, whatever its case."
  [headers n]
  (some #(= n (str/lower-case (name %))) (keys headers)))

(defn- hold!
  "Waits ms milliseconds, or until the promise stopped is delivered,
   whichever comes first; nil ms waits for stopped alone."
  [stopped ms]
  (if (nil? ms)
    (deref stopped)
    (when (pos? (long ms))
      (deref stopped ms nil))))

(defn- write-response!
  "Writes response to out, as the namespace docstring describes."
  [stopped ^Socket socket ^OutputStream out
   {:keys [status headers body chunks chunked? pause-ms hold-ms silent? reset? write]
    :or {status 200 pause-ms 0 hold-ms 0}}]
  (cond
    write (write out)
    reset? (.setSoLinger socket true 0)
    silent? (hold! stopped nil)
    chunks (do (write! out (as-bytes (head status (cond-> headers chunked? (assoc "Transfer-Encoding" "chunked")))))
               (doseq [c chunks]
                 (hold! stopped pause-ms)
                 (let [bs (as-bytes c)]
                   (write! out (if chunked?
                                 (as-bytes (str (Integer/toHexString (alength bs)) "\r\n" (String. bs StandardCharsets/ISO_8859_1) "\r\n"))
                                 bs))))
               (when chunked? (write! out (as-bytes "0\r\n\r\n")))
               (hold! stopped hold-ms))
    :else (let [bs (as-bytes body)]
            (write! out (as-bytes (head status (cond-> (or headers {})
                                                 (not (named? headers "content-length")) (assoc "Content-Length" (str (alength bs)))))))
            (hold! stopped pause-ms)
            (write! out bs)
            (hold! stopped hold-ms))))

;; TLS

(defn- read-client-hello
  "The first TLS record the client sends, as bytes, and the SNI host name
   its ClientHello asks for, or nil: {:consumed :sni}. babashka exposes
   neither ExtendedSSLSession nor SNIMatcher, so the server reads the name
   itself before the handshake, from a ClientHello in one record."
  [^InputStream in]
  (let [din (DataInputStream. in)
        header (byte-array 5)
        _ (.readFully din header)
        n (bit-or (bit-shift-left (bit-and 0xFF (aget header 3)) 8) (bit-and 0xFF (aget header 4)))
        body (byte-array n)
        _ (.readFully din body)
        u8 (fn [i] (bit-and 0xFF (aget body (int i))))
        u16 (fn [i] (bit-or (bit-shift-left (long (u8 i)) 8) (long (u8 (inc (long i))))))
        sni (try
              (let [;; handshake type 1, length 3, version 2, random 32
                    i 38
                    i (+ i 1 (long (u8 i)))   ; session id
                    i (+ i 2 (long (u16 i)))  ; cipher suites
                    i (+ i 1 (long (u8 i)))   ; compression methods
                    end (+ i 2 (long (u16 i)))]
                (loop [i (+ i 2)]
                  (when (< i end)
                    (let [type (u16 i)
                          len (long (u16 (+ i 2)))]
                      (if (zero? (long type))
                        ;; server_name_list length 2, name type 1, name length 2
                        (String. body (int (+ i 9)) (int (u16 (+ i 7))) StandardCharsets/US_ASCII)
                        (recur (+ i 4 len)))))))
              (catch Exception _ nil))
        out (ByteArrayOutputStream.)]
    (.write out header)
    (.write out body)
    {:consumed (.toByteArray out) :sni sni}))

;; The server

(defn- close-quietly
  "Closes c, ignoring any failure."
  [^java.io.Closeable c]
  (try (.close c) (catch Exception _ nil)))

(defn- check-options!
  "Refuses options `start!` does not take or cannot use."
  [respond {:keys [bind ssl-context max-body-bytes max-connections stall-handshake?] :as opts}]
  (when-not (or (fn? respond) (map? respond))
    (invalid! "respond must be a function of the request or a response map"))
  (when-not (or (nil? opts) (map? opts))
    (invalid! "the options must be a map"))
  (when-let [unknown (seq (remove #{:bind :ssl-context :silent? :stall-handshake? :linger-zero?
                                    :max-body-bytes :max-connections}
                                  (keys opts)))]
    (invalid! (str "unknown options " (pr-str (vec unknown)))))
  (when-not (or (nil? bind) (and (net/loopback-host? bind) (not= "localhost" (str/lower-case bind))))
    (invalid! ":bind must be a loopback address: 127.0.0.0/8 or ::1"))
  (when-not (or (nil? ssl-context) (instance? SSLContext ssl-context))
    (invalid! ":ssl-context must be a javax.net.ssl.SSLContext"))
  (when (and stall-handshake? (nil? ssl-context))
    (invalid! ":stall-handshake? needs :ssl-context"))
  (doseq [[k v] {:max-body-bytes max-body-bytes :max-connections max-connections}]
    (when-not (or (nil? v) (and (int? v) (< 0 (long v) Integer/MAX_VALUE)))
      (invalid! (str k " must be a positive int below Integer/MAX_VALUE")))))

(defn start!
  "Starts the server on a free port of a loopback address and returns
   {:port :host :url :requests :stop}: :url the base URL (http or https,
   no trailing slash), :requests an atom of the vector of every request
   handed to respond, and :stop a function closing the listener and
   every connection, idempotent. Options and responses are described in
   the namespace docstring; invalid ones are refused with
   ::invalid-arguments."
  ([respond] (start! respond nil))
  ([respond {:keys [bind ssl-context silent? stall-handshake? linger-zero? max-body-bytes max-connections]
             :or {bind "127.0.0.1" max-body-bytes 16777216 max-connections 64}
             :as opts}]
   (check-options! respond opts)
   (let [address (InetAddress/getByName (str/replace bind #"^\[|\]$" ""))
         server (ServerSocket. 0 50 address)
         sockets (atom #{})
         requests (atom [])
         stopped (promise)
         host (if (str/includes? (.getHostAddress address) ":") (str "[" (.getHostAddress address) "]") (.getHostAddress address))
         answer (fn [request] (if (fn? respond) (respond request) respond))
         serve (fn [^Socket plain]
                 (try
                   (let [hello (when ssl-context (read-client-hello (.getInputStream plain)))
                         ^Socket s (if ssl-context
                                     (doto ^SSLSocket (.createSocket (.getSocketFactory ^SSLContext ssl-context)
                                                                     plain
                                                                     (ByteArrayInputStream. ^bytes (:consumed hello))
                                                                     true)
                                       (.setUseClientMode false))
                                     plain)
                         _ (swap! sockets conj s)
                         req (parse-request (.getInputStream s) max-body-bytes)]
                     (cond
                       (nil? req) nil
                       (:refused req) (write-response! stopped s (.getOutputStream s) {:status (:refused req) :body ""})
                       :else (let [req (cond-> req ssl-context (assoc :sni (:sni hello)))]
                               (swap! requests conj req)
                               (write-response! stopped s (.getOutputStream s) (answer req)))))
                   (catch Exception _ nil)
                   (finally
                     (close-quietly plain)
                     (swap! sockets (fn [ss] (into #{} (remove #(.isClosed ^Socket %)) ss))))))
         accept-loop (fn []
                       (when-let [^Socket s (try (.accept server) (catch Exception _ nil))]
                         (if (<= (long max-connections) (count @sockets))
                           (close-quietly s)
                           (do (when linger-zero? (.setSoLinger s true 0))
                               (swap! sockets conj s)
                               (when-not (or silent? stall-handshake?)
                                 (doto (Thread. ^Runnable (fn [] (serve s)) "briko-fake-server-connection")
                                   (.setDaemon true)
                                   (.start)))))
                         (recur)))]
     (doto (Thread. ^Runnable accept-loop "briko-fake-server-accept")
       (.setDaemon true)
       (.start))
     {:port (.getLocalPort server)
      :host host
      :url (str (if ssl-context "https" "http") "://" host ":" (.getLocalPort server))
      :requests requests
      :stop (fn []
              (when-not (realized? stopped)
                (deliver stopped true)
                (close-quietly server)
                (run! close-quietly @sockets)))})))

(defn requests
  "Every request server handed to its script, in order."
  [server]
  @(:requests server))

(defn stop!
  "Stops server: closes its listener and every connection. Idempotent."
  [server]
  ((:stop server)))

(defn with-server
  "Starts a server with respond and opts (see `start!`), calls (f
   server), and stops the server once f returns or throws. Returns what f
   returns."
  ([respond f] (with-server respond nil f))
  ([respond opts f]
   (let [server (start! respond opts)]
     (try (f server)
          (finally (stop! server))))))
