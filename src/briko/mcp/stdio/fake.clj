;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.stdio.fake
  "Scripted briko.mcp.stdio Ports for tests. `port` reads a fixed input
   in chunks of a chosen size; `pipe` hands out what the test feeds it,
   when it feeds it, so a test can send a line while the server runs an
   earlier request. Both record every line written."
  (:require [briko.clock :as clock]
            [briko.mcp.stdio :as stdio])
  (:import (java.io ByteArrayInputStream)
           (java.nio.charset StandardCharsets)
           (java.util.concurrent LinkedBlockingQueue)))

(set! *warn-on-reflection* true)

(defrecord FakePort [^ByteArrayInputStream in out chunk-bytes]
  stdio/Port
  (read-bytes [_ buf] (.read in ^bytes buf 0 (int (min (long chunk-bytes) (alength ^bytes buf)))))
  (write-line [_ line] (swap! out conj line)))

(defn port
  "A port whose input is `input`, a String (written as UTF-8) or a byte
   array, handed out at most :chunk-bytes bytes per read (8192 unless
   given), so a test can split a line or a UTF-8 sequence across reads.
   `written` returns what the server wrote."
  ([input] (port input nil))
  ([input {:keys [chunk-bytes] :or {chunk-bytes 8192}}]
   (->FakePort (ByteArrayInputStream. (if (bytes? input) ^bytes input (.getBytes (str input) StandardCharsets/UTF_8)))
               (atom [])
               chunk-bytes)))

(defn written
  "Every line the server wrote to fake `port`, in order, without line
   feeds."
  [port]
  @(:out port))

(defrecord PipePort [^LinkedBlockingQueue queue out]
  stdio/Port
  (read-bytes [_ buf]
    (let [^bytes chunk (.take queue)]
      (if (zero? (alength chunk))
        (do (.put queue chunk) -1)
        (do (System/arraycopy chunk 0 buf 0 (alength chunk)) (alength chunk)))))
  (write-line [_ line] (swap! out conj line)))

(defn pipe
  "A port whose reads block until the test calls `feed!` or `end!`."
  []
  (->PipePort (LinkedBlockingQueue.) (atom [])))

(defn feed!
  "Hands the String `line` and a line feed to the server reading `pipe`;
   the line must fit one read (8192 bytes)."
  [pipe ^String line]
  (.put ^LinkedBlockingQueue (:queue pipe) (.getBytes (str line "\n") StandardCharsets/UTF_8)))

(defn end!
  "Ends the input of `pipe`."
  [pipe]
  (.put ^LinkedBlockingQueue (:queue pipe) (byte-array 0)))

(defn await-written
  "Waits up to `ms` milliseconds until `pred` holds for the lines written
   to `port`, and returns those lines either way."
  [port pred ms]
  (let [until (clock/deadline clock/system ms)]
    (loop []
      (let [w @(:out port)]
        (if (or (pred w) (clock/expired? until))
          w
          (do (Thread/sleep 5) (recur)))))))
