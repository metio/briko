;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.sse
  "Reads the events of a text/event-stream body, as the client of a
   Streamable HTTP endpoint needs them: the data of each `message` event,
   within a bound.

   The reader takes the lines briko.http hands over with :as :lines,
   which end at \\n or \\r\\n. A carriage return standing alone ends a line
   of an event stream too, so the reader splits the line it is given
   there; a stream that uses nothing else as its line end reaches the
   reader only once a line feed or the end of the body completes a line.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.utf8 :as utf8]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::event-too-large})

(defn- field
  "The [name value] of an event stream line: the text around its first
   colon, less one space after it, or the whole line as the name."
  [^String line]
  (let [i (.indexOf line ":")]
    (cond
      (neg? i) [line ""]
      (str/starts-with? (subs line (inc i)) " ") [(subs line 0 i) (subs line (+ i 2))]
      :else [(subs line 0 i) (subs line (inc i))])))

(defn event-reader
  "A function of one line, a string without its line end, that returns
   the data of the events the line completes, in order: a vector of
   strings, or nil when it completes none. More than one event ends in a
   line only where it holds carriage returns.

   The `data` lines of an event are joined with a line feed. A byte order
   mark before the first line is dropped. Comments, `id`, `retry`,
   unknown fields, events without data or with empty data, and events
   whose type is not `message` are skipped. An event the stream ends
   inside is never returned, as the event stream standard asks.

   `opts`: :max-event-bytes, required, the most bytes of UTF-8 the data
   of one event may take, beyond which the line is refused with
   ::event-too-large. The function keeps the event being read, so one
   thread at a time calls it."
  [{:keys [max-event-bytes] :as opts}]
  (when-not (and (map? opts) (= #{:max-event-bytes} (set (keys opts)))
                 (int? max-event-bytes) (pos? (long max-event-bytes)))
    (throw (ex-info "an event reader takes :max-event-bytes, a positive int" {:type ::invalid-arguments})))
  ;; :data is one buffer, so what an event holds grows with its bytes and not
  ;; with the number of its lines; :size is -1 until its first data line
  (let [fresh (fn [] {:data (StringBuilder.) :size -1 :type nil})
        event (volatile! (fresh))
        first? (volatile! true)
        end! (fn []
               (let [{:keys [data size type]} @event]
                 (vreset! event (fresh))
                 (when (and (pos? (long size)) (contains? #{nil "" "message"} type))
                   (str data))))
        take! (fn [line]
                (if (= "" line)
                  (end!)
                  (let [[k v] (field line)]
                    (case k
                      ;; :size counts the line feed before each data line but the first
                      "data" (let [size (+ (long (:size @event)) 1 (Math/abs (utf8/encoded-length v)))]
                               (when (< (long max-event-bytes) size)
                                 (throw (ex-info (format "an event holds more than %d bytes of data" max-event-bytes)
                                                 {:type ::event-too-large :limit max-event-bytes})))
                               (let [^StringBuilder data (:data @event)]
                                 (when-not (neg? (long (:size @event))) (.append data "\n"))
                                 (.append data ^String v))
                               (vswap! event assoc :size size))
                      "event" (vswap! event assoc :type v)
                      nil)
                    nil)))]
    (fn [^String line]
      (let [line (if (and @first? (str/starts-with? line "\uFEFF")) (subs line 1) line)]
        (vreset! first? false)
        ;; one piece at a time, since a line may hold millions of them
        (loop [from 0
               events []]
          (let [end (.indexOf line "\r" from)
                data (take! (subs line from (if (neg? end) (count line) end)))
                events (if data (conj events data) events)]
            (if (neg? end)
              (not-empty events)
              (recur (inc end) events))))))))
