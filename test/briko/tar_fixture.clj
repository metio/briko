;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.tar-fixture
  "Builds tar archives from bytes for the briko.tar tests, hostile ones
   included, so no binary fixture is committed."
  (:require [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream)
           (java.nio.charset StandardCharsets)
           (java.util Arrays)
           (java.util.zip GZIPOutputStream)))

(set! *warn-on-reflection* true)

(defn utf-8
  "The UTF-8 bytes of s."
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- put!
  "Writes the bytes of s into buf at off, at most len of them."
  [^bytes buf off len s]
  (let [^bytes bs (if (bytes? s) s (utf-8 (str s)))]
    (System/arraycopy bs 0 buf (int off) (int (min (alength bs) (long len))))))

(defn octal
  "n as an octal field of width len: digits padded with zeros, then NUL."
  [n len]
  (let [digits (Long/toString (long n) 8)]
    (str (str/join (repeat (- (long len) 1 (count digits)) \0)) digits)))

(defn checksum!
  "Writes the checksum of the header buf into it and returns buf."
  ^bytes [^bytes buf]
  (Arrays/fill buf 148 156 (byte 32))
  (let [sum (reduce + (map #(bit-and (long %) 0xff) buf))]
    (put! buf 148 8 (octal sum 7))
    (aset-byte buf 155 (byte 32))
    buf))

(defn header
  "A 512-byte header block. Keys: :name, :mode (default 0644), :size
   (default 0), :flag (a char, default \\0), :link, :format (:posix, the
   default, :gnu or :v7), :prefix, :size-field (raw bytes for the size
   field), :extra (a function of the buffer, applied before the checksum)
   and :checksum? (default true)."
  ^bytes [{:keys [name mode size flag link format prefix size-field extra checksum?]
           :or {mode 0644 size 0 flag \0 format :posix checksum? true}}]
  (let [buf (byte-array 512)]
    (put! buf 0 100 name)
    (put! buf 100 8 (octal mode 8))
    (put! buf 108 8 (octal 0 8))
    (put! buf 116 8 (octal 0 8))
    (if size-field
      (put! buf 124 12 size-field)
      (put! buf 124 12 (octal size 12)))
    (put! buf 136 12 (octal 0 12))
    (aset-byte buf 156 (byte (int flag)))
    (when link (put! buf 157 100 link))
    (case format
      :posix (do (put! buf 257 6 (byte-array (map byte [117 115 116 97 114 0])))
                 (put! buf 263 2 "00"))
      :gnu (put! buf 257 8 (byte-array (map byte [117 115 116 97 114 32 32 0])))
      :v7 nil)
    (when prefix (put! buf 345 155 prefix))
    (when extra (extra buf))
    (if checksum? (checksum! buf) buf)))

(defn padded
  "data followed by NULs up to the next 512-byte boundary."
  ^bytes [^bytes data]
  (Arrays/copyOf data (int (* 512 (quot (+ (alength data) 511) 512)))))

(defn concat-bytes
  "The byte arrays in parts, one after another."
  ^bytes [parts]
  (let [out (ByteArrayOutputStream.)]
    (doseq [^bytes p parts] (.write out p 0 (alength p)))
    (.toByteArray out)))

(def end-marker
  "Two zero blocks."
  (byte-array 1024))

(defn member
  "The blocks of one member: its header and padded data. entry takes the
   keys of `header` plus :data, a string or bytes whose length is the
   size unless :size is given."
  ^bytes [{:keys [data] :as entry}]
  (let [^bytes data (cond (nil? data) (byte-array 0) (bytes? data) data :else (utf-8 data))]
    (concat-bytes [(header (merge {:size (alength data)} (dissoc entry :data))) (padded data)])))

(defn pax-record
  "One pax record for key and value, its length counting itself."
  [k v]
  (let [body (str " " k "=" v "\n")
        n (alength (utf-8 body))
        n (loop [guess (inc n)]
            (let [total (+ n (count (str guess)))]
              (if (= total guess) total (recur total))))]
    (str n body)))

(defn pax
  "A pax extended header (flag \\x, or \\g with global?) holding records,
   a map of key to value."
  (^bytes [records] (pax records false))
  (^bytes [records global?]
   (member {:name "PaxHeaders/x" :flag (if global? \g \x)
            :data (str/join (map (fn [[k v]] (pax-record k v)) records))})))

(defn gnu-long
  "A GNU long name (\\L) or long link (\\K) header for text."
  ^bytes [flag text]
  (member {:name "././@LongLink" :flag flag :format :gnu :data (concat-bytes [(utf-8 text) (byte-array 1)])}))

(defn archive
  "A tar archive of members (maps for `member`, or byte arrays used as
   they are) and the end marker."
  ^bytes [& members]
  (concat-bytes (concat (map #(if (bytes? %) % (member %)) members) [end-marker])))

(defn gzip
  "bs gzip-compressed."
  ^bytes [^bytes bs]
  (let [out (ByteArrayOutputStream.)]
    (with-open [gz (GZIPOutputStream. out)]
      (.write gz bs 0 (alength bs)))
    (.toByteArray out)))

(defn sparse
  "A GNU sparse member (\\S) named name whose full size is real-size and
   whose data chunks are [offset text] pairs. Up to 4 chunks sit in the
   header; the rest go to extension blocks of 21."
  ^bytes [name real-size chunks]
  (let [stored (concat-bytes (map (comp utf-8 second) chunks))
        slots (map (fn [[offset text]] [offset (alength (utf-8 text))]) chunks)
        [in-header more] (split-at 4 slots)
        extensions (partition-all 21 more)
        write-slots! (fn [^bytes buf start slots]
                       (doseq [[i [offset length]] (map-indexed vector slots)]
                         (put! buf (+ (long start) (* 24 (long i))) 12 (octal offset 12))
                         (put! buf (+ (long start) (* 24 (long i)) 12) 12 (octal length 12))))
        head (header {:name name :flag \S :format :gnu :size (alength stored)
                      :extra (fn [^bytes buf]
                               (write-slots! buf 386 in-header)
                               (when (seq extensions) (aset-byte buf 482 (byte 1)))
                               (put! buf 483 12 (octal real-size 12)))})
        ext-blocks (map-indexed (fn [i slots]
                                  (let [buf (byte-array 512)]
                                    (write-slots! buf 0 slots)
                                    (when (< (inc (long i)) (count extensions)) (aset-byte buf 504 (byte 1)))
                                    buf))
                                extensions)]
    (concat-bytes (concat [head] ext-blocks [(padded stored)]))))
