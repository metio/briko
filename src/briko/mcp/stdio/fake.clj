;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.stdio.fake
  "A scripted briko.mcp.stdio Port for tests: it reads a fixed input in
   chunks of a chosen size and records every line written."
  (:require [briko.mcp.stdio :as stdio])
  (:import (java.io ByteArrayInputStream)
           (java.nio.charset StandardCharsets)))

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
