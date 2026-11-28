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
  (:require [briko.mcp :as mcp])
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

(defn serve
  "Answers one JSON-RPC message per line of input with `server` (from
   briko.mcp/server), one answer per line of output, until the input
   ends. A notification writes nothing. `opts`: :port, a `Port`
   (`system-port` unless given); :max-message-bytes, the longest line in
   bytes (briko.mcp/defaults unless given). Other options, a :port that
   is no Port and a :max-message-bytes that is no positive int below
   Integer/MAX_VALUE are refused with ::invalid-arguments."
  ([server] (serve server nil))
  ([server opts]
   (when-not (or (nil? opts) (map? opts))
     (throw (ex-info "the options must be a map" {:type ::invalid-arguments})))
   (when-let [unknown (seq (remove #{:port :max-message-bytes} (keys opts)))]
     (throw (ex-info (str "unknown options " (pr-str (vec unknown))) {:type ::invalid-arguments :unknown (vec unknown)})))
   (let [{:keys [port max-message-bytes]} (merge {:max-message-bytes (:max-message-bytes mcp/defaults)} opts)]
     (when-not (and (int? max-message-bytes) (< 0 (long max-message-bytes) Integer/MAX_VALUE))
       (throw (ex-info ":max-message-bytes must be a positive int below Integer/MAX_VALUE"
                       {:type ::invalid-arguments :option :max-message-bytes})))
     (when-not (or (nil? port) (satisfies? Port port))
       (throw (ex-info ":port must be a briko.mcp.stdio/Port" {:type ::invalid-arguments :option :port})))
     (let [port (or port (system-port))
           next-line (line-reader port max-message-bytes)]
       (loop []
         (when-let [l (next-line)]
           (when-let [response (if (= ::too-long l)
                                 (too-long-answer max-message-bytes)
                                 (:response (mcp/handle-line server l {:max-message-bytes max-message-bytes})))]
             (write-line port (mcp/write-response response)))
           (recur)))))))
