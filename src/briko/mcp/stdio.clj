;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.stdio
  "The stdio transport of a Model Context Protocol server: one JSON-RPC
   message per line of input, one answer per line of output, flushed
   after each.

   Lines are read as bytes and handed to briko.mcp/handle-line as bytes,
   so a line that is not valid UTF-8 answers -32700 naming the rule
   instead of being read with replacement characters. At most
   :max-message-bytes bytes of a line are held: the rest of a longer line
   is read and dropped, the line answers -32700, and the next line is
   read as usual. A line feed never occurs inside a UTF-8 sequence, so
   splitting bytes on it splits the text on it.

   Input and output go through a `Port`, so a test hands `serve` a
   scripted port (briko.mcp.stdio.fake) and production the process's
   own stdin and stdout (`system-port`).

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.protocol :as protocol]
            [briko.clock :as clock]
            [briko.mcp :as mcp]
            [briko.mcp.inflight :as inflight]
            [briko.mcp.session :as session]
            [briko.mcp.subscriptions :as subscriptions])
  (:import (java.io ByteArrayOutputStream InputStream OutputStream)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(defprotocol Port
  "Where a stdio server reads its input and writes its answers."
  (read-bytes [port buf]
    "Reads at most (alength buf) bytes into the byte array buf, blocking
     until at least one is there; returns how many, or -1 once the input
     has ended.")
  (write-line [port line]
    "Writes the String line in UTF-8 and a line feed, then flushes."))

(defn stream-port
  "A port reading the InputStream `in` and writing the OutputStream `out`."
  [^InputStream in ^OutputStream out]
  (reify Port
    (read-bytes [_ buf] (.read in ^bytes buf))
    (write-line [_ line]
      (.write out (.getBytes (str line "\n") StandardCharsets/UTF_8))
      (.flush out))))

(defn system-port
  "The port of this process's stdin and stdout."
  []
  (stream-port System/in System/out))

(defn- index-of-newline
  "The index of the first line feed in buf from `from` below `to`, or -1."
  ^long [^bytes buf ^long from ^long to]
  (loop [i from]
    (cond (>= i to) -1
          (== 10 (aget buf i)) i
          :else (recur (inc i)))))

(defn- line-reader
  "A function returning the next line of `port` on each call: the line's
   bytes without its line feed (and a carriage return before it),
   ::too-long for a line of more than `limit` bytes, or nil once the
   input has ended. It holds at most `limit` + 1 bytes of a line plus one
   read buffer."
  [port ^long limit]
  (let [buf (byte-array 8192)
        state (volatile! {:start 0 :end 0 :ended? false})
        line (volatile! (ByteArrayOutputStream.))
        finish (fn [skipping?]
                 (let [^ByteArrayOutputStream out @line
                       bs (.toByteArray out)
                       n (alength bs)
                       bs (if (and (pos? n) (== 13 (aget bs (dec n)))) (java.util.Arrays/copyOf bs (dec n)) bs)]
                   ;; a long line leaves a large buffer behind; start afresh
                   (vreset! line (if (> n 65536) (ByteArrayOutputStream.) (doto out (.reset))))
                   (if (or skipping? (> (alength ^bytes bs) limit)) ::too-long bs)))]
    (fn next-line []
      (loop [skipping? false]
        (let [{:keys [^long start ^long end ended?]} @state
              ^ByteArrayOutputStream out @line]
          (cond
            (< start end)
            (let [nl (index-of-newline buf start end)
                  stop (if (neg? nl) end nl)
                  skipping? (or skipping? (> (+ (.size out) (- stop start)) (inc limit)))]
              (if skipping? (.reset out) (.write out buf (int start) (int (- stop start))))
              (vswap! state assoc :start (if (neg? nl) end (inc nl)))
              (if (neg? nl) (recur skipping?) (finish skipping?)))

            ended?
            (when (or skipping? (pos? (.size out))) (finish skipping?))

            :else
            (let [n (long (read-bytes port buf))]
              (if (neg? n)
                (vswap! state assoc :ended? true)
                (vswap! state assoc :start 0 :end n))
              (recur skipping?))))))))

(defn- too-long-answer
  "The -32700 answer to a line longer than `limit` bytes, with a null
   id, naming the rule too-large."
  [^long limit]
  {:jsonrpc "2.0" :id nil
   :error {:code mcp/parse-error
           :message (format "parse error: the input is larger than %d bytes" limit)
           :data {:rule "too-large"}}})

(defn- error-answer
  "A JSON-RPC error response for `id` with `code` and `message`."
  [id code message data]
  {:jsonrpc "2.0" :id id :error (cond-> {:code code :message message} data (assoc :data data))})

(defn- outcome-answer
  "The response a request's briko.mcp.inflight outcome `o` writes for
   `id`, or nil when it writes none: a cancelled request is answered
   nothing, as the specification asks."
  [id o]
  (case (:outcome o)
    :done (:response (:value o))
    :failed (error-answer id mcp/internal-error "internal error: the request failed" nil)
    :deadline (error-answer id mcp/internal-error "internal error: the request ran past its deadline" {:reason "deadline"})
    :cancelled nil))

(defn- unanswered
  "The entries of `pending`, a map of request key to briko.mcp.inflight
   outcome promise, whose outcome is not delivered yet."
  [pending]
  (into {} (remove (comp realized? val)) pending))

(defn- await-outcomes
  "Waits until every outcome promise in the map `pending` is delivered or
   `ms` milliseconds passed on the monotonic reading of clock `c`, which
   a step of the wall clock does not move. Returns the entries still
   undelivered."
  [c pending ^long ms]
  (let [until (clock/deadline c ms)]
    (doseq [p (vals pending)]
      (deref p (clock/remaining-ms until) nil))
    (unanswered pending)))

(defn- open-channel!
  "Attaches the legacy notification channel of session `sid` to `hub`
   and writes what arrives on it through `write!` on a daemon thread,
   with the dynamic bindings of the calling thread, until the channel
   ends. Returns the subscriber, or nil when the hub has no room."
  [hub sid write!]
  (let [ch (subscriptions/attach! hub {:session sid})]
    (when-not (keyword? ch)
      (doto (let [^Runnable pump (bound-fn []
                                   (let [m (subscriptions/next! ch 200)]
                                     (cond
                                       (map? m) (do (write! m) (recur))
                                       (nil? m) (recur)
                                       :else nil)))]
              (Thread. pump "briko-mcp-channel"))
        (.setDaemon true)
        (.start))
      ch)))

(defn serve
  "Answers one JSON-RPC message per line of input with `server` (from
   briko.mcp/server), one answer per line of output, until the input
   ends. A notification writes nothing. A handler's notifications about
   its request (briko.mcp/notify!, progress!, briko.mcp.logging/log!)
   are written as lines of their own before its answer; writes never
   interleave.

   `opts`:
   - :port, a `Port` (`system-port` unless given);
   - :max-message-bytes, the longest line in bytes (briko.mcp/defaults
     unless given);
   - :inflight, a briko.mcp.inflight registry. With it every request
     runs on a thread of its own, the next line is read while it runs,
     `notifications/cancelled` reaches it (when the server registers
     briko.mcp.inflight/feature over the same registry), answers arrive
     in the order requests finish, and a request past the registry's
     deadline answers -32603. A request beyond the registry's bound
     answers -32603 at once, and one reusing the id of a running request
     -32600. Without it, requests run one after another on this thread.
   - :sessions, a briko.mcp.session registry: the connection is one
     legacy session, opened when serve starts and closed when it ends.
   - :subscriptions, a briko.mcp.subscriptions hub. Once a legacy client
     sends `initialize`, the connection is its session's channel: list
     changes, and updates of the resources it subscribed to, are written
     as they arrive. The channel ends when the hub closes it or its queue
     overflows. A modern client's `subscriptions/listen` needs :inflight,
     so the stream stays open while the next lines are read.
   - :shutdown-ms, how long serve lets running requests finish once the
     input ended, before it cancels those still running (1000 unless
     given), measured on the monotonic reading of :clock, so a step of
     the wall clock neither extends nor cuts it short;
   - :clock, a briko.clock `Clock` (`briko.clock/system` unless given).

   With :inflight, serve returns once the answer of every request it
   started is written, or once the requests still running after
   :shutdown-ms are cancelled and have had 100 milliseconds more to end.
   A cancelled request is answered nothing, and nothing at all is
   written once serve returns. Closing cancels only the requests this
   connection started, so a registry shared with another transport
   keeps that transport's requests running.

   Other options, a :port that is no Port, a registry of another kind
   and bounds that are no positive ints are refused with
   ::invalid-arguments."
  ([server] (serve server nil))
  ([server opts]
   (when-not (or (nil? opts) (map? opts))
     (throw (ex-info "the options must be a map" {:type ::invalid-arguments})))
   (when-let [unknown (seq (remove #{:port :max-message-bytes :inflight :sessions :shutdown-ms :subscriptions :clock} (keys opts)))]
     (throw (ex-info (str "unknown options " (pr-str (vec unknown))) {:type ::invalid-arguments :unknown (vec unknown)})))
   (let [{:keys [port max-message-bytes inflight sessions shutdown-ms] hub :subscriptions c :clock}
         (merge {:max-message-bytes (:max-message-bytes mcp/defaults) :shutdown-ms 1000} opts)]
     (when-not (and (int? max-message-bytes) (< 0 (long max-message-bytes) Integer/MAX_VALUE))
       (throw (ex-info ":max-message-bytes must be a positive int below Integer/MAX_VALUE"
                       {:type ::invalid-arguments :option :max-message-bytes})))
     (when-not (or (nil? port) (protocol/implements? Port port))
       (throw (ex-info ":port must be a briko.mcp.stdio/Port" {:type ::invalid-arguments :option :port})))
     (when-not (or (nil? inflight) (inflight/registry? inflight))
       (throw (ex-info ":inflight must come from briko.mcp.inflight/registry" {:type ::invalid-arguments :option :inflight})))
     (when-not (or (nil? sessions) (session/registry? sessions))
       (throw (ex-info ":sessions must come from briko.mcp.session/registry" {:type ::invalid-arguments :option :sessions})))
     (when-not (or (nil? hub) (subscriptions/hub? hub))
       (throw (ex-info ":subscriptions must come from briko.mcp.subscriptions/hub" {:type ::invalid-arguments :option :subscriptions})))
     (when-not (or (nil? c) (clock/clock? c))
       (throw (ex-info ":clock must be a briko.clock/Clock" {:type ::invalid-arguments :option :clock})))
     (when-not (and (int? shutdown-ms) (pos? (long shutdown-ms)))
       (throw (ex-info ":shutdown-ms must be a positive int" {:type ::invalid-arguments :option :shutdown-ms})))
     (let [port (or port (system-port))
           lock (Object.)
           closed? (volatile! false)
           ;; Every write takes the lock and checks closed?, so no line
           ;; follows serve's return: not an answer decided while serve
           ;; closed, nor a notification of a handler that ignores its
           ;; cancellation.
           write-line! (fn [line]
                         (locking lock
                           (when-not @closed? (write-line port line) true)))
           write! (fn [msg] (write-line! (mcp/write-response msg)))
           ;; The emit of one request: it serialises outside the lock and
           ;; checks open? under it, so a notification either lands before
           ;; the answer, which closes open? under the same lock first, or
           ;; is reported unsent.
           request-emit (fn [open?]
                          (fn [m]
                            (let [line (mcp/write-response m)]
                              (locking lock (and @open? (write-line! line))))))
           close-emit! (fn [open?] (locking lock (vreset! open? false)))
           ;; Request key -> outcome promise of the requests started here.
           ;; briko.mcp.inflight frees a key before :on-outcome writes the
           ;; answer and delivers the promise after it, so a delivered
           ;; promise is the sign that the answer is written.
           pending (atom {})
           sid (when sessions (session/open! sessions))
           channel (volatile! nil)
           next-line (line-reader port max-message-bytes)
           opts-for (fn [emit] {:max-message-bytes max-message-bytes :emit emit :session sid})]
       (try
         (loop []
           (when-let [l (next-line)]
             (if (= ::too-long l)
               (write! (too-long-answer max-message-bytes))
               (let [msg (when (or inflight hub) (mcp/read-json l {:max-message-bytes max-message-bytes}))
                     {:keys [kind id method]} (if (and msg (not= ::mcp/unreadable msg)) (mcp/classify msg) {:kind :other})]
                 (when (and hub (nil? @channel) (= :request kind) (= "initialize" method))
                   (vreset! channel (open-channel! hub sid write!)))
                 (if (or (nil? inflight) (not= :request kind))
                   (let [open? (volatile! true)
                         response (:response (mcp/handle-line server l (opts-for (request-emit open?))))]
                     (close-emit! open?)
                     (when response (write! response)))
                   (let [open? (volatile! true)
                         emit (request-emit open?)
                         started (inflight/start! inflight [sid id]
                                                  (fn [token] (mcp/handle-message server msg (assoc (opts-for emit) :signal token :streams? true)))
                                                  {:method method
                                                   :on-outcome (fn [o]
                                                                 (close-emit! open?)
                                                                 (when-let [r (outcome-answer id o)] (write! r)))})]
                     (when-not (keyword? started)
                       (swap! pending #(assoc (unanswered %) [sid id] started)))
                     (case started
                       :busy (write! (error-answer id mcp/internal-error "internal error: too many requests in flight" {:reason "busy"}))
                       :duplicate (write! (error-answer id mcp/invalid-request "invalid request: a request with this id is in flight" nil))
                       nil)))))
             (recur)))
         (finally
           (when inflight
             (let [left (await-outcomes (clock/of c) @pending shutdown-ms)]
               (doseq [k (keys left)] (inflight/cancel! inflight k :closed))
               (await-outcomes (clock/of c) left 100)))
           (locking lock (vreset! closed? true))
           (when-let [ch @channel] (subscriptions/detach! hub ch))
           (when sid (session/close! sessions sid))))))))
