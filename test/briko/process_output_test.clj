;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process-output-test
  (:require [babashka.fs :as fs]
            [briko.process.output :as po]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io IOException)
           (java.nio.charset StandardCharsets)))

(defn- bytes-of
  "The UTF-8 bytes of s."
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- pour
  "The finished part of sink after every string of chunks was consumed."
  [sink & chunks]
  (doseq [c chunks
          :let [bs (bytes-of c)]]
    ((:consume sink) bs (alength bs)))
  ((:finish sink)))

(defn- feed
  "Hands each string of chunks to the sink, without finishing it."
  [sink & chunks]
  (doseq [c chunks
          :let [bs (bytes-of c)]]
    ((:consume sink) bs (alength bs))))

(defn- text
  "The bytes of a sink's part decoded as UTF-8."
  [part]
  (String. ^bytes (:bytes part) StandardCharsets/UTF_8))

(deftest a-capture-sink-keeps-the-head-or-the-tail
  (let [head (pour (po/capture-sink :head 4) "01" "2345")
        tail (pour (po/capture-sink :tail 4) "01" "2345")
        whole (pour (po/capture-sink :head 4) "0123")]
    (is (= ["0123" true] [(text head) (:dropped? head)]))
    (is (= ["2345" true] [(text tail) (:dropped? tail)]))
    (is (= ["0123" false] [(text whole) (:dropped? whole)]))
    (is (= "€" (text (pour (po/capture-sink :tail 4) "€€"))) "a cut tail starts at a whole character")))

(deftest a-finished-sink-accepts-nothing
  (let [sink (po/capture-sink :head 10)
        bs (bytes-of "late")]
    (pour sink "early")
    (is (not ((:consume sink) bs (alength bs))))
    (is (= "early" (text ((:finish sink)))))))

(deftest a-discard-sink-keeps-nothing
  (let [part (pour (po/discard-sink) "anything")]
    (is (= ["" false] [(text part) (:dropped? part)]))))

(deftest stdout-sink-follows-the-options
  (let [dir (fs/create-temp-dir {:prefix "briko-output-test-"})]
    (try
      (is (= "ab" (text (pour (po/stdout-sink {:out nil :out-keep :head :max-out-bytes 2}) "abc"))))
      (let [target (fs/path dir "out")]
        (is (= {:written 3 :error nil} (pour (po/stdout-sink {:out {:file (str target)}}) "abc")))
        (is (= "abc" (slurp (str target)))))
      (let [link (fs/create-sym-link (fs/path dir "link") (fs/path dir "out"))
            {:keys [failure]} (po/stdout-sink {:out {:file (str link)}})]
        (is (re-find #"^could not open the stdout file: .*not a regular file" failure)))
      (finally (fs/delete-tree dir)))))

(deftest results-have-the-documented-shape
  (let [out {:bytes (bytes-of "o") :dropped? false}
        err {:bytes (bytes-of "e") :dropped? true}]
    (is (= {:exit 3 :out "o" :err "e" :timed-out? false :launched? true :out-truncated? false :err-truncated? true}
           (po/result 3 false {} out err)))
    (is (= {:exit 0 :out nil :out-bytes 5 :out-error nil :err "e" :timed-out? false :launched? true
            :out-truncated? false :err-truncated? true}
           (po/result 0 false {:out {:file "f"}} {:written 5 :error nil} err)))
    (is (= {:exit 127 :out "" :err "why" :timed-out? false :launched? false :out-truncated? false :err-truncated? false}
           (po/launch-failure "why" {})))
    (is (= {:out nil :out-bytes 0 :out-error nil}
           (select-keys (po/launch-failure "why" {:out {:file "f"}}) [:out :out-bytes :out-error])))
    (is (= {:out "o" :err "e" :out-truncated? false :err-truncated? true} (po/output-of {} out err)))))

(deftest reason-names-the-exception
  (is (= "gone" (po/reason (IOException. "gone"))))
  (is (= "java.io.IOException" (po/reason (IOException.)))))

(deftest a-watched-sink-splits-lines-for-watchers
  (let [log (po/line-log)
        sink (po/watched (po/capture-sink :head 100) log)
        early (promise)
        later (promise)
        crlf (promise)]
    (feed sink "boot\nready on 1\r\n")
    (testing "a watcher sees the lines before it"
      ((po/watch! log #"^ready on 1$" crlf))
      (is (realized? crlf) "a carriage return before the newline is not part of the line"))
    (let [unwatch (po/watch! log #"^up$" later)]
      (is (not (realized? later)))
      (feed sink "u")
      (is (not (realized? later)) "a partial line is not a line")
      (feed sink "p")
      ((:eof sink))
      (is (realized? later) "the last line ends with the stream")
      (unwatch))
    ((po/watch! log #"^boot$" early))
    (is (realized? early))))
