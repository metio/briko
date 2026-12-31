;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-sse-test
  (:require [briko.mcp.sse :as sse]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- events
  "The data of every event the lines complete."
  ([lines] (events 1000 lines))
  ([limit lines]
   (into [] (mapcat (sse/event-reader {:max-event-bytes limit})) lines)))

(deftest an-event-ends-at-a-blank-line
  (let [read! (sse/event-reader {:max-event-bytes 100})]
    (is (nil? (read! "data: a")))
    (is (= ["a"] (read! "")))
    (is (nil? (read! "")) "a second blank line completes nothing")))

(deftest data-lines-are-joined-and-one-space-is-dropped
  (is (= ["a\nb\n c\n"] (events ["data: a" "data:b" "data:  c" "data" ""]))))

(deftest what-is-no-message-is-skipped
  (is (= ["1" "2" "3"]
         (events [": comment" "" "id: 7" "retry: 10" "" "data:" "" "unknown: x" "data: 1" ""
                  "event: message" "data: 2" "" "event: endpoint" "data: no" "" "data: 3" ""]))
      "the type of one event does not reach the next"))

(deftest a-byte-order-mark-is-dropped-before-the-first-line-only
  (is (= ["a"] (events ["\uFEFFdata: a" "" "\uFEFFdata: b" ""]))))

(deftest a-carriage-return-ends-a-line
  (is (= ["a\nb"] (events ["data: a\rdata: b\r"  ""])))
  (is (= ["a" "b"] (events ["data: a\r\rdata: b\r\r"])) "two events in one line are both returned"))

(deftest empty-data-lines-count-their-line-feeds
  (is (= ["\n\n"] (events 2 ["data" "data:" "data: " ""])))
  (is (= ["\n\n"] (events 2 ["data\rdata:\rdata: \r"])))
  (is (= ::sse/event-too-large
         (try (events 2 (repeat 4 "data")) (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))

(deftest an-event-the-stream-ends-inside-is-dropped
  (is (= ["a"] (events ["data: a" "" "data: b"]))))

(deftest the-data-of-an-event-is-bounded-in-bytes
  (is (= ["äb"] (events 3 ["data: äb" ""])))
  (is (= ["a\nb"] (events 3 ["data: a" "data: b" ""])))
  (is (= ["abc" "def"] (events 3 ["data: abc" "" "data: def" ""])) "each event has the whole limit")
  (doseq [lines [["data: ääb"] ["data: ab" "data: c"]]]
    (is (= ::sse/event-too-large
           (try (events 3 lines) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))

(deftest the-options-are-checked
  (doseq [opts [nil {} {:max-event-bytes 0} {:max-event-bytes 1 :other 2}]]
    (is (= ::sse/invalid-arguments
           (try (sse/event-reader opts) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))

(deftest any-data-comes-back-however-it-is-split-into-lines
  (let [text (gen/fmap str/join (gen/vector (gen/elements ["a" " " ":" "data" "ä" "\n" "😀" "event: x" "\uFEFF"]) 1 20))
        result (tc/quick-check
                300
                (prop/for-all [messages (gen/vector text 1 5)
                               cr? gen/boolean]
                  (let [lines (mapcat (fn [m] (concat (map #(str "data: " %) (str/split m #"\n" -1)) [""])) messages)
                        lines (if cr? [(str (str/join "\r" lines) "\r")] lines)]
                    (= messages (events lines)))))]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))
