;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process-output-test
  (:require [babashka.fs :as fs]
            [briko.process.output :as po]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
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

(deftest a-watcher-finds-its-line-in-the-kept-output
  (let [log (po/line-log)
        sink (po/watched (po/capture-sink :tail 100) log)
        seen (promise)]
    ;; deliver calls the matched value with true, so a function stands in
    ;; for the promise and reads the kept output at that moment
    (po/watch! log #"^ready$" (fn [_] (deliver seen ((:peek sink)))))
    (feed sink "ready\n")
    (let [kept (deref seen 1000 :never)]
      (is (= "ready\n" (String. ^bytes (:bytes kept) "UTF-8"))))))

(deftest a-watched-sink-answers-what-its-sink-answers
  (let [bs (.getBytes "line\n" "UTF-8")]
    (doseq [answer [true false]]
      (let [sink (po/watched {:consume (fn [_ _] answer)} (po/line-log))]
        (is (= answer ((:consume sink) bs (alength bs))))))))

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

;; Lines

(defn- holds?
  "Runs property through quick-check n times and asserts it held."
  [n property]
  (let [result (tc/quick-check n property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :shrunk])))))

(defn- split-lines-of
  "The lines po/lines hands over for chunks with a limit, and the bytes
   the wrapped sink received."
  [limit chunks]
  (let [seen (atom [])
        failures (atom [])
        sink (po/lines (po/capture-sink :head 1000000) #(swap! seen conj %) limit #(swap! failures conj %))]
    (doseq [c chunks
            :let [bs (bytes-of c)]]
      ((:consume sink) bs (alength bs)))
    ((:eof sink))
    {:lines @seen :failures @failures :captured (text ((:finish sink)))}))

(deftest lines-are-split-across-chunks
  (is (= {:lines ["a" "b" "cd" "" "e"] :failures [] :captured "a\nb\ncd\r\n\ne"}
         (split-lines-of 100 ["a" "\nb\nc" "d\r" "\n\ne"]))))

(deftest a-carriage-return-alone-stays-in-the-line
  (is (= ["a\rb"] (:lines (split-lines-of 100 ["a\rb\n"])))))

(deftest a-line-at-the-limit-keeps-its-carriage-return-out
  (is (= ["abcd" "x"] (:lines (split-lines-of 4 ["abcd\r\nx"]))))
  (is (= ["abcd"] (:lines (split-lines-of 4 ["abcde\r\n"]))) "a longer line is cut"))

(deftest a-cut-never-splits-a-character
  (is (= ["é"] (:lines (split-lines-of 3 ["éé\n"]))))
  (is (= [""] (:lines (split-lines-of 1 ["é\n"])))))

(deftest a-throwing-callback-is-reported-once-and-reading-goes-on
  (let [calls (atom 0)
        failures (atom [])
        sink (po/lines (po/capture-sink :head 100) (fn [_] (swap! calls inc) (throw (ex-info "no" {}))) 10 #(swap! failures conj %))]
    (doseq [c ["a\n" "b\n" "c"]
            :let [bs (bytes-of c)]]
      (is (true? ((:consume sink) bs (alength bs))) "the sink keeps reading"))
    ((:eof sink))
    (is (= 1 @calls))
    (is (= ["no"] (map ex-message @failures)))
    (is (= "a\nb\nc" (text ((:finish sink)))))))


(deftest a-run-that-returned-hands-no-more-lines
  (testing "a chunk the sink refuses, and the partial line after it"
    (let [seen (atom [])
          open (atom true)
          sink (po/lines {:consume (fn [_ _] @open)} #(swap! seen conj %) 100 (fn [_]))]
      (feed sink "a\n")
      (reset! open false)
      (feed sink "late\npartial")
      ((:eof sink))
      (is (= ["a"] @seen))))
  (testing "a partial line held when the sink was finished"
    (let [seen (atom [])
          sink (po/lines (po/capture-sink :head 100) #(swap! seen conj %) 100 (fn [_]))]
      (feed sink "a\npartial")
      ((:finish sink))
      ((:eof sink))
      (is (= ["a"] @seen)))))

(deftest a-run-that-returned-decodes-no-held-bytes
  (let [pieces (atom [])
        sink (po/texts (po/capture-sink :head 100) #(swap! pieces conj %) (fn [_]))
        e-acute (bytes-of "é")]
    ((:consume sink) e-acute 1)
    ((:finish sink))
    ((:eof sink))
    (is (= [] @pieces))))

(deftest lines-match-a-split-of-the-whole-text
  (let [piece (gen/elements ["a" "é" "\n" "\r" "\r\n" "xyz" "東"])]
    (holds? 200
            (prop/for-all [pieces (gen/vector piece 0 30)
                           cuts (gen/vector (gen/choose 0 40) 0 5)
                           limit (gen/choose 1 12)]
              (let [whole (str/join pieces)
                    bs (bytes-of whole)
                    points (sort (distinct (filter #(<= % (alength bs)) cuts)))
                    bounds (concat [0] points [(alength bs)])
                    chunks (map (fn [[a b]] (java.util.Arrays/copyOfRange bs (int a) (int b))) (partition 2 1 bounds))
                    seen (atom [])
                    sink (po/lines (po/discard-sink) #(swap! seen conj %) limit (fn [_]))
                    _ (doseq [^bytes c chunks] ((:consume sink) c (alength c)))
                    _ ((:eof sink))
                    expected (->> (str/split whole #"\n" -1)
                                  (#(if (= "" (last %)) (butlast %) %))
                                  (map #(cond-> % (str/ends-with? % "\r") (subs 0 (dec (count %)))))
                                  (map (fn [^String l]
                                         (loop [l l]
                                           (if (< limit (alength (bytes-of l))) (recur (subs l 0 (dec (count l)))) l)))))]
                (= (vec expected) @seen))))))
