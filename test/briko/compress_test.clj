;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.compress-test
  (:require [babashka.fs :as fs]
            [briko.compress :as compress]
            [briko.fs :as bfs]
            [briko.fs.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream InputStream IOException)
           (java.nio.charset StandardCharsets)
           (java.util Arrays)
           (java.util.zip Deflater DeflaterOutputStream GZIPOutputStream)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (or (compress/refusal? e) (bfs/refusal? e)) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- refusal-data
  "The ex-data of the refusal (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- utf-8
  "The UTF-8 bytes of s."
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- encode
  "bs compressed as format by the JDK's writers."
  ^bytes [format ^bytes bs]
  (let [out (ByteArrayOutputStream.)]
    (with-open [^java.io.OutputStream o (case format
                                          :gzip (GZIPOutputStream. out)
                                          :zlib (DeflaterOutputStream. out (Deflater. 9 false))
                                          :raw (DeflaterOutputStream. out (Deflater. 9 true)))]
      (.write o bs))
    (.toByteArray out)))

(defn- zeros-gzip
  "A gzip stream of n zero bytes, written in chunks so no n-byte array is
   held."
  ^bytes [n]
  (let [out (ByteArrayOutputStream.)
        chunk (byte-array (* 1024 1024))]
    (with-open [g (GZIPOutputStream. out)]
      (loop [left (long n)]
        (when (pos? left)
          (.write g chunk 0 (int (min left (alength chunk))))
          (recur (- left (alength chunk))))))
    (.toByteArray out)))

(defn- in-temp-dir
  "(f dir), dir a new temporary directory removed afterwards."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "briko-compress-"})]
    (try (f (str dir)) (finally (fs/delete-tree dir)))))

(defn- failing-stream
  "An InputStream that yields bs and then throws e instead of ending."
  ^InputStream [^bytes bs ^Throwable e]
  (let [in (ByteArrayInputStream. bs)]
    (proxy [InputStream] []
      (read
        ([] (let [b (.read in)] (if (neg? b) (throw e) b)))
        ([buf] (let [n (.read in ^bytes buf)] (if (neg? n) (throw e) n)))
        ([buf off len] (let [n (.read in ^bytes buf (int off) (int len))] (if (neg? n) (throw e) n))))
      (available [] (.available in))
      (close [] (.close in)))))

(def ^:private ^"[B" text (utf-8 (str/join "\n" (map #(str "line " % " of a text that repeats") (range 2000)))))

(deftest every-format-decodes-what-the-jdk-encodes
  (doseq [format [:gzip :zlib :raw]]
    (testing format
      (is (Arrays/equals text (compress/decode-bytes (encode format text) format)))
      (is (Arrays/equals (byte-array 0) (compress/decode-bytes (encode format (byte-array 0)) format))))))

(deftest gzip-members-in-a-row-decode-one-after-another
  (let [a (encode :gzip (utf-8 "first "))
        b (encode :gzip (utf-8 "second"))
        both (byte-array (concat (seq a) (seq b)))]
    (is (= "first second" (String. (compress/decode-bytes both :gzip) StandardCharsets/UTF_8)))))

(deftest single-byte-reads-give-the-same-bytes
  (doseq [format [:gzip :zlib :raw]]
    (with-open [in (compress/decoding-input (ByteArrayInputStream. (encode format text)) format)]
      (let [out (ByteArrayOutputStream.)]
        (loop []
          (let [b (.read in)]
            (when-not (neg? b) (.write out b) (recur))))
        (is (Arrays/equals text (.toByteArray out)) (str format))))))

(deftest the-decoded-bytes-are-capped
  (let [bs (encode :gzip text)]
    (is (= ::compress/too-large (refusal #(compress/decode-bytes bs :gzip {:max-bytes 100}))))
    (is (= {:limit :max-bytes :max 100}
           (select-keys (refusal-data #(compress/decode-bytes bs :gzip {:max-bytes 100})) [:limit :max])))
    (is (= (alength text) (alength (compress/decode-bytes bs :gzip {:max-bytes (alength text)})))
        "exactly the cap decodes whole")
    (is (= ::compress/too-large (refusal #(compress/decode-bytes bs :gzip {:max-bytes (dec (alength text))})))
        "one byte past the cap is refused")))

(deftest a-gzip-bomb-is-refused-by-the-ratio-past-the-grace
  (let [bomb (zeros-gzip (* 8 1024 1024))]
    (is (< (alength bomb) (* 16 1024)) "control: 8 MiB of zeros compress below 16 KiB")
    (is (= {:type ::compress/too-large :limit :max-ratio :max 100}
           (select-keys (refusal-data #(compress/decode-bytes bomb :gzip)) [:type :limit :max])))
    (is (= (* 8 1024 1024) (alength (compress/decode-bytes bomb :gzip {:max-ratio nil})))
        "with the ratio off, the byte cap alone applies")
    (is (= ::compress/too-large (refusal #(compress/decode-bytes bomb :gzip {:max-ratio nil :max-bytes (* 1024 1024)}))))))

(deftest a-small-input-of-repeated-bytes-is-within-the-grace
  (let [zeros (zeros-gzip compress/ratio-grace-bytes)]
    (is (> (/ compress/ratio-grace-bytes (alength zeros)) 100) "control: the ratio is above the cap")
    (is (= compress/ratio-grace-bytes (alength (compress/decode-bytes zeros :gzip))))))

(deftest data-that-does-not-decode-is-corrupt
  (doseq [format [:gzip :zlib :raw]]
    (testing format
      (is (= ::compress/corrupt (refusal #(compress/decode-bytes (byte-array (map unchecked-byte (range 0xff 0x7f -1))) format))))))
  (testing "a gzip checksum that does not match"
    (let [bs (encode :gzip text)
          n (alength bs)]
      (aset-byte bs (- n 8) (unchecked-byte (bit-xor 0xff (aget bs (- n 8)))))
      (is (= ::compress/corrupt (refusal #(compress/decode-bytes bs :gzip)))))))

(deftest data-cut-short-is-truncated
  (doseq [format [:gzip :zlib :raw]]
    (let [bs (encode format text)]
      (is (= ::compress/truncated (refusal #(compress/decode-bytes (Arrays/copyOf bs (quot (alength bs) 2)) format)))
          (str format)))))

(defn- deflate-with-dictionary
  "bs compressed as zlib by a Deflater given the preset dictionary dict."
  ^bytes [^bytes bs ^bytes dict]
  (let [d (doto (Deflater.) (.setDictionary dict) (.setInput bs) (.finish))
        out (ByteArrayOutputStream.)
        buf (byte-array 8192)]
    (try
      (while (not (.finished d))
        (.write out buf 0 (.deflate d buf)))
      (finally (.end d)))
    (.toByteArray out)))

(deftest a-zlib-stream-that-needs-a-preset-dictionary-is-corrupt
  (testing "a zlib header that sets FDICT"
    (is (= ::compress/corrupt
           (refusal #(compress/decode-bytes (byte-array (map unchecked-byte [0x78 0xBB 0 0 0 1 0x4b 0x04 0 0 0 0])) :zlib)))))
  (let [bs (deflate-with-dictionary text (utf-8 "line of a text that repeats"))]
    (testing "a stream a Deflater wrote with a dictionary"
      (is (= ::compress/corrupt (refusal #(compress/decode-bytes bs :zlib))))
      (is (= ::compress/corrupt (refusal #(.read ^InputStream (compress/decoding-input (ByteArrayInputStream. bs) :zlib)))) "a single-byte read")
      (is (= ::compress/corrupt (refusal #(.readAllBytes ^InputStream (compress/decoding-input (ByteArrayInputStream. bs) :zlib)))) "read whole")))
  (testing "control: the same text without a dictionary decodes back"
    (is (Arrays/equals text ^bytes (compress/decode-bytes (encode :zlib text) :zlib))))
  (testing "control: a dictionary id cut short is truncated"
    (is (= ::compress/truncated (refusal #(compress/decode-bytes (byte-array (map unchecked-byte [0x78 0xBB 0 0])) :zlib))))))

(deftest a-failure-of-the-source-passes-through-unchanged
  (let [bs (encode :gzip text)
        broken (IOException. "connection reset")]
    (let [thrown (try
                   (with-open [in (compress/decoding-input (failing-stream (Arrays/copyOf bs 100) broken) :gzip)]
                     (.readAllBytes ^InputStream in))
                   nil
                   (catch IOException e e))]
      (is (identical? broken thrown)))
    (let [refused (ex-info "a caller's own refusal" {:type ::upstream})
          thrown (try
                   (with-open [in (compress/decoding-input (failing-stream (Arrays/copyOf bs 100) refused) :gzip)]
                     (.readAllBytes ^InputStream in))
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
      (is (identical? refused thrown)))))

(deftest the-decoder-is-made-on-the-first-read
  (let [reads (atom 0)
        in (proxy [InputStream] []
             (read
               ([] (swap! reads inc) -1)
               ([_] (swap! reads inc) -1)
               ([_ _ _] (swap! reads inc) -1))
             (available [] 0)
             (close [] nil))
        decoded (compress/decoding-input in :gzip)]
    (is (zero? @reads) "making the stream reads nothing")
    (is (= ::compress/truncated (refusal #(.read ^InputStream decoded))))
    (is (pos? @reads))))

(deftest bounded-input-caps-what-is-read-through-it
  (let [bs (byte-array 1000)]
    (is (= 1000 (alength (.readAllBytes (compress/bounded-input (ByteArrayInputStream. bs) 1000)))))
    (is (= ::compress/too-large (refusal #(.readAllBytes (compress/bounded-input (ByteArrayInputStream. bs) 999)))))
    (is (= {:limit :max-bytes :max 999}
           (select-keys (refusal-data #(.readAllBytes (compress/bounded-input (ByteArrayInputStream. bs) 999)))
                        [:limit :max])))
    (let [in (compress/bounded-input (ByteArrayInputStream. (byte-array 3)) 2)]
      (is (zero? (.read in)))
      (is (zero? (.read in)))
      (is (= ::compress/too-large (refusal #(.read in))) "the single-byte read counts too"))))

(deftest bounded-input-under-a-decoder-caps-the-encoded-bytes
  (let [bs (encode :gzip text)]
    (is (= ::compress/too-large
           (refusal #(.readAllBytes (compress/decoding-input (compress/bounded-input (ByteArrayInputStream. bs) 50)
                                                             :gzip {:max-bytes nil :max-ratio nil})))))))

(deftest options-are-checked
  (doseq [[label f] [["a format outside formats" #(compress/decode-bytes (byte-array 1) :brotli)]
                     ["an unknown option" #(compress/decode-bytes (byte-array 1) :gzip {:max-size 1})]
                     ["options that are no map" #(compress/decode-bytes (byte-array 1) :gzip [])]
                     ["a cap that is no positive integer" #(compress/decode-bytes (byte-array 1) :gzip {:max-bytes 0})]
                     ["a ratio that is no positive integer" #(compress/decode-bytes (byte-array 1) :gzip {:max-ratio 1.5})]
                     ["a bounded-input cap of nil" #(compress/bounded-input (ByteArrayInputStream. (byte-array 1)) nil)]]]
    (testing label
      (is (= ::compress/invalid-options (refusal f)))))
  (doseq [[label f] [["bytes that are no byte array" #(compress/decode-bytes "x" :gzip)]
                     ["a stream that is no InputStream" #(compress/decoding-input (byte-array 1) :gzip)]
                     ["a source that is no path" #(compress/decode-file! 1 "/tmp/x" :gzip)]]]
    (testing label
      (is (= ::compress/invalid-input (refusal f))))))

(deftest decode-file-writes-the-decoded-file-whole
  (in-temp-dir
   (fn [dir]
     (let [source (str dir "/a.gz")
           target (str dir "/a")]
       (fs/write-bytes source (encode :gzip text))
       (is (= target (compress/decode-file! source target :gzip)))
       (is (Arrays/equals text ^bytes (fs/read-all-bytes target)))
       (testing "a missing source"
         (is (= ::compress/invalid-input (refusal #(compress/decode-file! (str dir "/missing.gz") target :gzip)))))))))

(deftest decode-file-refuses-a-bomb-without-writing-past-the-cap
  (in-temp-dir
   (fn [dir]
     (let [source (str dir "/bomb.gz")
           target (str dir "/bomb")
           cap (* 1024 1024)
           ops (fake/scripted (constantly nil))]
       (fs/write-bytes source (zeros-gzip (* 32 1024 1024)))
       (is (= ::compress/too-large
              (refusal #(compress/decode-file! source target :gzip {:max-bytes cap :max-ratio nil :ops ops}))))
       (let [written (reduce + 0 (keep (fn [[step _ n]] (when (= :write step) n)) (fake/steps ops)))]
         (is (pos? written) "control: the fake saw the writes")
         (is (<= written cap) "never more than the cap reached the staged file"))
       (is (not (fs/exists? target)))
       (is (= ["bomb.gz"] (mapv #(str (fs/file-name %)) (fs/list-dir dir))) "no staged file is left")))))

(deftest decode-file-keeps-the-target-when-a-write-fails
  (in-temp-dir
   (fn [dir]
     (let [source (str dir "/a.gz")
           target (str dir "/a")]
       (fs/write-bytes source (encode :gzip text))
       (spit target "old")
       (is (= ::bfs/failed (refusal #(compress/decode-file! source target :gzip {:ops (fake/failing :write 1)}))))
       (is (= "old" (slurp target)))))))

(defn- fifo!
  "Makes a FIFO at path and whether it could."
  [path]
  (try (zero? (.waitFor (.start (ProcessBuilder. ^java.util.List (vec ["mkfifo" path]))))) (catch Exception _ false)))

(deftest decode-file-refuses-a-source-that-is-no-valid-name-or-a-directory
  (in-temp-dir
   (fn [dir]
     (let [target (str dir "/out")]
       (spit target "kept")
       (doseq [source ["/tmp/briko-a\u0000b" (java.io.File. "/tmp/briko-a\u0000b") dir]]
         (testing (pr-str (str source))
           (is (= ::compress/invalid-input (refusal #(compress/decode-file! source target :gzip))))
           (is (not (str/includes? (str (try (compress/decode-file! source target :gzip) (catch Exception e (ex-message e)))) "\u0000")))
           (is (= "kept" (slurp target)))))
       (testing "a target that is no valid name is briko.fs's refusal"
         (let [source (str dir "/in.gz")]
           (fs/write-bytes source (encode :gzip (utf-8 "hello")))
           (is (= ::bfs/invalid-input (refusal #(compress/decode-file! source "/tmp/briko-a\u0000b" :gzip))))))))))

(deftest decode-file-reads-a-fifo
  (in-temp-dir
   (fn [dir]
     (let [fifo (str dir "/in.gz")
           target (str dir "/out")]
       (if (fifo! fifo)
         (let [writer (future (with-open [out (java.io.FileOutputStream. fifo)]
                                (.write out ^bytes (encode :gzip (utf-8 "through a fifo")))))]
           (compress/decode-file! fifo target :gzip)
           @writer
           (is (= "through a fifo" (slurp target))))
         (println "SKIPPED a FIFO source: mkfifo is missing"))))))
