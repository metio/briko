;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.http.fake
  "A recording briko.mcp.http/Responder for tests: it keeps the response
   or the stream of events briko.mcp.http/serve! sends, and can play a
   client that goes away after a number of events."
  (:require [briko.mcp.http :as http]))

(set! *warn-on-reflection* true)

(defrecord FakeResponder [log accept-events]
  http/Responder
  (respond! [_ response] (swap! log conj [:respond response]) nil)
  (open-stream! [_ headers] (swap! log conj [:open headers]) nil)
  (send-event! [_ data]
    (let [sent (count (filter #(= :event (first %)) @log))]
      (if (and accept-events (<= (long accept-events) sent))
        false
        (do (swap! log conj [:event data]) true))))
  (close-stream! [_] (swap! log conj [:close]) nil))

(defn responder
  "A responder that records everything. `opts`: :accept-events, after
   that many events every send-event! fails as if the client had gone."
  ([] (responder nil))
  ([{:keys [accept-events]}]
   (->FakeResponder (atom []) accept-events)))

(defn log
  "What `serve!` sent through fake `r`, in order: `[:respond response]`,
   `[:open headers]`, `[:event data]` and `[:close]`."
  [r]
  @(:log r))
