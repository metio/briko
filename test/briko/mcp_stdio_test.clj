;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp-stdio-test
  (:require [briko.mcp :as mcp]
            [briko.mcp.stdio :as stdio]
            [briko.mcp.stdio.fake :as fake]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private server
  (mcp/server {:server-info {:name "demo" :version "1"}
               :features [(mcp/tools [{:name "echo" :inputSchema {:type "object" :properties {:text {:type "string"}}}
                                       :call (fn [args _] {:text (get args "text")})}])]}))

(defn- answers
  "The answers serve writes for input `in`, parsed, under `opts` (and
   :chunk-bytes for the fake port)."
  ([in] (answers in nil))
  ([in {:keys [chunk-bytes] :as opts}]
   (let [p (fake/port in (when chunk-bytes {:chunk-bytes chunk-bytes}))]
     (stdio/serve server (assoc (dissoc opts :chunk-bytes) :port p))
     (mapv json/parse-string (fake/written p)))))

(defn- ping-line [id] (str "{\"jsonrpc\":\"2.0\",\"id\":" id ",\"method\":\"ping\"}"))

(defn- ping-with [x] (str "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"ping\",\"params\":{\"x\":\"" x "\"}}"))

(deftest one-answer-per-request-line
  (let [in (str "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\"}\n"
                "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}\n"
                "not json\n"
                "{\"jsonrpc\":\"2.0\",\"id\":99,\"method\":\"tools/list\"}\n")
        out (answers in)]
    (is (= [1 nil 99] (mapv #(get % "id") out)) "the notification wrote nothing")
    (is (= -32700 (get-in out [1 "error" "code"])))
    (is (= "echo" (get-in out [2 "result" "tools" 0 "name"])))))

(deftest lines-split-across-reads-are-joined
  (doseq [n [1 2 3 7 64]]
    (is (= [1 2 3] (mapv #(get % "id") (answers (str (ping-line 1) "\n" (ping-line 2) "\r\n" (ping-line 3)) {:chunk-bytes n})))
        (str n " bytes per read")))
  (testing "a UTF-8 sequence split across reads"
    (is (= "ä€" (get-in (answers "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"echo\",\"arguments\":{\"text\":\"ä€\"}}}\n"
                                 {:chunk-bytes 1})
                        [0 "result" "content" 0 "text"])))))

(deftest a-line-that-is-not-utf-8-answers-a-parse-error
  (let [bad (byte-array (concat (.getBytes "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"p" "UTF-8")
                                [(unchecked-byte 0xff)]
                                (.getBytes "\"}" "UTF-8")))
        in (byte-array (concat bad [10] (.getBytes (str (ping-line 2) "\n") "UTF-8")))
        out (answers in)]
    (is (= [nil 2] (mapv #(get % "id") out)))
    (is (= "invalid-utf8" (get-in out [0 "error" "data" "rule"])))))

(deftest a-line-over-the-bound-is-refused-and-the-next-read
  (let [limit 100
        long-line (ping-with (str/join (repeat 200 "a")))
        out (answers (str (ping-line 1) "\n" long-line "\n" (ping-line 3) "\n") {:max-message-bytes limit})]
    (is (= [1 nil 3] (mapv #(get % "id") out)))
    (is (= {"code" -32700 "message" "parse error: the input is larger than 100 bytes" "data" {"rule" "too-large"}}
           (get (second out) "error"))))
  (testing "a line over the bound longer than the read buffer"
    (let [out (answers (str (str/join (repeat 50000 "x")) "\n" (ping-line 2) "\n") {:max-message-bytes 1000})]
      (is (= [nil 2] (mapv #(get % "id") out)))
      (is (= "too-large" (get-in out [0 "error" "data" "rule"])))))
  (testing "a last line over the bound without a line feed"
    (is (= ["too-large"] (mapv #(get-in % ["error" "data" "rule"]) (answers (str/join (repeat 300 "x")) {:max-message-bytes 100})))))
  (testing "the bound counts bytes"
    (let [two-byte (ping-with (str/join (repeat 40 "ä")))]
      (is (< (count two-byte) 100 (count (.getBytes ^String two-byte "UTF-8"))) "positive control: chars fit, bytes do not")
      (is (= "too-large" (get-in (answers (str two-byte "\n") {:max-message-bytes 100}) [0 "error" "data" "rule"])))))
  (testing "a line of exactly the bound, also before a carriage return, is read"
    (let [l (ping-line 1)]
      (is (= [1] (mapv #(get % "id") (answers (str l "\n") {:max-message-bytes (count l)}))))
      (is (= [1] (mapv #(get % "id") (answers (str l "\r\n") {:max-message-bytes (count l)}))))
      (is (= ["too-large"] (mapv #(get-in % ["error" "data" "rule"]) (answers (str l "\n") {:max-message-bytes (dec (count l))})))
          "negative control: one byte less refuses it"))))

(deftest an-empty-line-answers-a-parse-error-and-empty-input-nothing
  (is (= ["no-value"] (mapv #(get-in % ["error" "data" "rule"]) (answers "\n"))))
  (is (= [] (answers ""))))

(defn- endless-line
  "An InputStream of n bytes of x, a line feed and then `tail`, generated
   as it is read rather than held."
  ^java.io.InputStream [^long n ^String tail]
  (let [pos (volatile! 0)
        tail-bytes (.getBytes tail "UTF-8")
        total (+ n 1 (alength tail-bytes))
        byte-at (fn [^long i] (cond (< i n) 120 (= i n) 10 :else (aget tail-bytes (- i n 1))))]
    (proxy [java.io.InputStream] []
      (available [] 0)
      (read
        ([] (let [i (long @pos)] (if (< i total) (do (vswap! pos inc) (byte-at i)) -1)))
        ([b] (.read ^java.io.InputStream this b 0 (alength ^bytes b)))
        ([b off len]
         (let [i (long @pos)]
           (if (>= i total)
             -1
             (let [k (min (long len) (- total i))]
               (dotimes [j k] (aset-byte b (+ (long off) j) (byte (byte-at (+ i j)))))
               (vreset! pos (+ i k))
               k))))))))

(deftest an-over-long-line-is-dropped-as-it-is-read
  (let [run (fn [n limit]
              (let [out (java.io.ByteArrayOutputStream.)]
                (stdio/serve server {:port (stdio/stream-port (endless-line n (str (ping-line 9) "\n")) out)
                                     :max-message-bytes limit})
                (mapv json/parse-string (str/split-lines (String. (.toByteArray out) "UTF-8")))))]
    (let [out (run 2000000 1024)]
      (is (= [nil 9] (mapv #(get % "id") out)))
      (is (= "too-large" (get-in out [0 "error" "data" "rule"]))))
    (testing "negative control: under a bound above the line it is parsed, and refused as no JSON"
      (is (= "malformed" (get-in (run 2000000 4000000) [0 "error" "data" "rule"]))))))

(deftest a-line-is-answered-before-the-next-arrives
  (let [released (promise)
        first-line (.getBytes (str (ping-line 1) "\n") "UTF-8")
        sent (volatile! false)
        in (proxy [java.io.InputStream] []
             (available [] 0)
             (read
               ([] (throw (UnsupportedOperationException.)))
               ([b] (.read ^java.io.InputStream this b 0 (alength ^bytes b)))
               ([b off len]
                (if-not @sent
                  (do (System/arraycopy first-line 0 b off (alength first-line))
                      (vreset! sent true)
                      (alength first-line))
                  (do (deref released 10000 nil) -1)))))
        out (java.io.ByteArrayOutputStream.)
        text #(locking out (String. (.toByteArray out) "UTF-8"))
        done (future (stdio/serve server {:port (stdio/stream-port in out)}))
        deadline (+ (System/currentTimeMillis) 10000)]
    (try
      (while (and (not (str/includes? (text) "\"id\":1")) (< (System/currentTimeMillis) deadline))
        (Thread/sleep 10))
      (is (str/includes? (text) "\"id\":1") "the answer was written while the input stayed open")
      (finally
        (deliver released true)
        (deref done 10000 nil)))))

(deftest invalid-options-are-refused
  (doseq [opts [{:max-message-bytes 0} {:max-message-bytes "16"} {:max-message-bytes Integer/MAX_VALUE}
                {:port "stdin"} {:other 1} [:port]]]
    (is (= ::stdio/invalid-arguments
           (:type (ex-data (try (stdio/serve server opts) nil (catch clojure.lang.ExceptionInfo e e)))))
        (pr-str opts)))
  (is (contains? stdio/refusal-types ::stdio/invalid-arguments))
  (testing "negative control: valid options are taken"
    (is (nil? (stdio/serve server {:port (fake/port "") :max-message-bytes 2})))))

(deftest the-system-port-is-a-port
  (is (satisfies? stdio/Port (stdio/system-port))))
