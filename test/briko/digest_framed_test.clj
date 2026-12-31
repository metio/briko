;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.digest-framed-test
  (:require [babashka.fs :as fs]
            [briko.digest :as digest]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.io ByteArrayOutputStream RandomAccessFile)
           (java.nio.charset StandardCharsets)))

(defn- refusal
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (digest/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- refusal-message
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- in-temp-dir
  [f]
  (let [dir (str (fs/create-temp-dir {:prefix "briko-digest-framed-"}))]
    (try (f dir) (finally (fs/delete-tree dir)))))

(defn- utf8
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- frame
  "The framed byte stream of `parts` (strings or byte arrays), built
   independently of briko.digest, so the tests check the format itself."
  ^bytes [parts width]
  (let [out (ByteArrayOutputStream.)]
    (doseq [p parts]
      (let [^bytes bs (if (string? p) (utf8 p) p)
            n (alength bs)]
        (dotimes [i width]
          (.write out (int (bit-and 0xff (bit-shift-right n (* 8 (- (long width) 1 i)))))))
        (.write out bs 0 n)))
    (.toByteArray out)))

(deftest each-part-is-its-big-endian-length-then-its-bytes
  (doseq [width [4 8]
          parts [[] ["a" "bc"] ["" "" ""] ["Größe" (byte-array [(unchecked-byte 0xff) 0 1])]]]
    (testing (pr-str width parts)
      (is (= (digest/sha256-hex (frame parts width))
             (digest/sha256-hex-framed parts {:length-bytes width})))
      (is (= (digest/sha512-hex (frame parts width))
             (digest/sha512-hex-framed parts {:length-bytes width})))))
  (testing "the default width is 8 bytes"
    (is (= (digest/sha256-hex-framed ["a"] {:length-bytes 8}) (digest/sha256-hex-framed ["a"])))
    (is (= (digest/sha512-hex-framed ["a"] {:length-bytes 8}) (digest/sha512-hex-framed ["a"] nil)))))

(deftest moving-a-boundary-changes-the-digest
  (is (not= (digest/sha256-hex-framed ["a" "bc"]) (digest/sha256-hex-framed ["ab" "c"])))
  (is (not= (digest/sha256-hex-framed ["abc"]) (digest/sha256-hex-framed ["abc" ""])))
  (is (not= (digest/sha256-hex-framed []) (digest/sha256-hex-framed [""])))
  (testing "a part holding a NUL cannot pass for two parts"
    (is (not= (digest/sha256-hex-framed [(str "a" (char 0) "b")])
              (digest/sha256-hex-framed ["a" "b"])))))

(deftest the-empty-list-digests-the-empty-input
  (is (= (digest/sha256-hex "") (digest/sha256-hex-framed [])))
  (is (= (digest/sha256-hex "") (digest/sha256-hex-framed () {:length-bytes 4})))
  (is (= 32 (alength (digest/sha256-framed []))))
  (is (= 64 (alength (digest/sha512-framed [])))))

;; Computed with kajero.merkle/framed at kajero 6f82a3c (2026-11-30), whose
;; frames are 4-byte lengths; the Merkle roots kajero signed depend on them.
(deftest four-byte-frames-match-kajero-merkle
  (is (= "57ab4fff2f9e60d07a93e41a8c635e41fd416df69554ec549b0f570ebe39c40d"
         (digest/sha256-hex-framed ["kajero-merkle-empty/1"] {:length-bytes 4})))
  (is (= "44bc7b11b6ff51185eb45903f217c27ed525b8dffc8c14dad4c4238240d3c37f"
         (digest/sha256-hex-framed ["" "a" "Größe" (str "x" (char 0x202e) "y")] {:length-bytes 4})))
  (is (= "b534ce16ac9c8b36823f39a395ce8e0e3c7ad9605b82b5444f18cadacd217a5d"
         (digest/sha256-hex-framed ["a" "bc"] {:length-bytes 4})))
  (is (= "f2939f903016e5bb29b1e4a61cdbd376220ca03a24180b39995f2d50f2e0a647"
         (digest/sha256-hex-framed ["ab" "c"] {:length-bytes 4}))))

(deftest a-file-part-digests-like-its-bytes
  (in-temp-dir
   (fn [dir]
     (doseq [size [0 1 65535 65536 65537 200000]]
       (let [bs (byte-array (map #(unchecked-byte (* 7 %)) (range size)))
             f (str dir "/f" size)]
         (fs/write-bytes f bs)
         (doseq [width [4 8]]
           (testing (str size " bytes, width " width)
             (is (= (digest/sha256-hex-framed ["head" bs "tail"] {:length-bytes width})
                    (digest/sha256-hex-framed ["head" {:file f} "tail"] {:length-bytes width})))
             (is (= (digest/sha512-hex-framed [bs] {:length-bytes width})
                    (digest/sha512-hex-framed [{:file (fs/path f)}] {:length-bytes width})))
             (is (= (digest/sha256-hex-framed [bs])
                    (digest/sha256-hex-framed [{:file (fs/file f)}]))))))))))

(deftest a-symbolic-link-to-a-file-is-followed
  (in-temp-dir
   (fn [dir]
     (let [target (str dir "/t")
           link (str dir "/l")]
       (spit target "content")
       (fs/create-sym-link link target)
       (is (= (digest/sha256-hex-framed ["content"]) (digest/sha256-hex-framed [{:file link}])))))))

(deftest file-parts-that-are-no-regular-file-are-refused
  (in-temp-dir
   (fn [dir]
     (let [dangling (str dir "/dangling")]
       (fs/create-sym-link dangling (str dir "/nowhere"))
       (is (= ::digest/not-a-file (refusal #(digest/sha256-framed [{:file dir}]))))
       (is (= ::digest/not-a-file (refusal #(digest/sha256-framed [{:file (str dir "/missing")}]))))
       (is (= ::digest/not-a-file (refusal #(digest/sha256-framed [{:file dangling}]))))
       (testing "a FIFO is refused before it is opened, so it cannot block"
         (let [fifo (str dir "/fifo")
               made (try (zero? (.waitFor (.start (ProcessBuilder. ^java.util.List (vec ["mkfifo" fifo]))))) (catch Exception _ false))]
           (if made
             (is (= ::digest/not-a-file (refusal #(digest/sha256-framed [{:file fifo}]))))
             (println "SKIPPED a FIFO part: mkfifo is missing"))))))))

(deftest a-file-too-long-for-four-byte-frames-is-refused
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/sparse")]
       ;; A sparse file: its size is set without writing its bytes.
       (with-open [raf (RandomAccessFile. f "rw")]
         (.setLength raf (inc 0xFFFFFFFF)))
       (is (= ::digest/too-long (refusal #(digest/sha256-framed [{:file f}] {:length-bytes 4}))))
       (let [data (try (digest/sha256-framed [{:file f}] {:length-bytes 4})
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]
         (is (= {:length (inc 0xFFFFFFFF) :length-bytes 4} (select-keys data [:length :length-bytes]))))))))

(deftest shapes-and-options-other-than-documented-are-refused
  (doseq [parts [nil "ab" #{"a"} {:file "x"} 42]]
    (testing (pr-str parts)
      (is (= ::digest/invalid-input (refusal #(digest/sha256-framed parts))))))
  (doseq [part [nil 1 :a 'a {:file "x" :other 1} {:path "x"} {} [1] (Object.)]]
    (testing (pr-str part)
      (is (= ::digest/invalid-input (refusal #(digest/sha256-framed ["ok" part]))))
      (is (= ::digest/invalid-input (refusal #(digest/sha512-hex-framed [part]))))))
  (is (= ::digest/invalid-input (refusal #(digest/sha256-framed [{:file 42}]))))
  (doseq [opts [{:length-bytes 2} {:length-bytes 16} {:length-bytes "4"} {:length-bytes nil}
                {:length-bytes 4 :algorithm :md5} {:width 4} [] "opts"]]
    (testing (pr-str opts)
      (is (= ::digest/invalid-input (refusal #(digest/sha256-framed ["a"] opts)))))))

(deftest refusals-print-a-path-without-control-characters
  (in-temp-dir
   (fn [dir]
     (let [message (refusal-message #(digest/sha256-framed [{:file (str dir "/a" (char 27) "[31m" (char 0x202e) "b")}]))]
       (is (string? message))
       (is (not (re-find #"[\x00-\x1f\x7f\x{202e}]" message)))))))

(def ^:private gen-part
  (gen/one-of [gen/string
               (gen/fmap byte-array (gen/vector gen/byte 0 8))]))

(defn- bytes-of
  [part]
  (vec (if (string? part) (utf8 part) part)))

(deftest framing-is-injective
  (testing "different lists of parts frame to different bytes"
    (holds? 300 (prop/for-all [a (gen/vector gen-part 0 5)
                               b (gen/vector gen-part 0 5)
                               width (gen/elements [4 8])]
                  (let [same-parts (= (mapv bytes-of a) (mapv bytes-of b))
                        same-frame (= (vec (frame a width)) (vec (frame b width)))]
                    (= same-parts same-frame)))))
  (testing "the digest is that of the frames"
    (holds? 100 (prop/for-all [parts (gen/vector gen-part 0 5)
                               width (gen/elements [4 8])]
                  (= (digest/sha256-hex (frame parts width))
                     (digest/sha256-hex-framed parts {:length-bytes width}))))))

(deftest splitting-a-string-moves-the-digest
  (holds? 100 (prop/for-all [s (gen/such-that #(< 1 (count %)) gen/string-alphanumeric 50)
                             cut gen/nat]
                (let [i (inc (mod cut (dec (count s))))]
                  (not= (digest/sha256-hex-framed [s])
                        (digest/sha256-hex-framed [(subs s 0 i) (subs s i)]))))))

(deftest a-file-part-whose-path-is-no-valid-name-is-refused-as-invalid-input
  (doseq [p ["/tmp/briko-a\u0000b" (java.io.File. "/tmp/briko-a\u0000b")]
          f [#(digest/sha256-framed [{:file p}]) #(digest/sha512-framed ["a" {:file p}])]]
    (is (= ::digest/invalid-input (refusal f)))
    (is (not (str/includes? (str (try (f) (catch Exception e (ex-message e)))) "\u0000")))))
