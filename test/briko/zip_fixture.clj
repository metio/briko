;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.zip-fixture
  "Builds zip archives as bytes, byte by byte, so a test can make every
   field lie: names the JDK writer refuses (duplicates, `..`), Unix
   modes of any type, sizes and checksums that disagree with the data,
   local headers that disagree with the central directory."
  (:require [babashka.fs :as fs]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream)
           (java.nio.charset StandardCharsets)
           (java.util.zip CRC32 Deflater DeflaterOutputStream ZipEntry ZipOutputStream)))

(set! *warn-on-reflection* true)

(defn utf-8
  "The UTF-8 bytes of s, or s itself when it is bytes already."
  ^bytes [s]
  (if (bytes? s) s (.getBytes ^String (str s) StandardCharsets/UTF_8)))

(defn deflate
  "bs compressed as raw deflate (no zlib wrapper), as zip entries hold it."
  ^bytes [bs]
  (let [out (ByteArrayOutputStream.)]
    (with-open [d (DeflaterOutputStream. out (Deflater. 9 true))]
      (.write d (utf-8 bs)))
    (.toByteArray out)))

(defn crc
  "The CRC-32 of bs."
  [bs]
  (.getValue (doto (CRC32.) (.update (utf-8 bs)))))

(defn- le!
  "Writes the n low bytes of v to out, little-endian."
  [^ByteArrayOutputStream out v n]
  (dotimes [i n]
    (.write out (int (bit-and (bit-shift-right (long v) (* 8 (long i))) 0xff)))))

(defn- bytes!
  "Writes bs to out."
  [^ByteArrayOutputStream out ^bytes bs]
  (.write out bs 0 (alength bs)))

(defn archive
  "A zip archive as bytes holding entries, each a map:

   - :name, a string or bytes; :local-name, the name its local header
     gives, the same by default;
   - :data, a string or bytes (none for a directory);
   - :method, :deflate (default) or :stored;
   - :mode, the full Unix mode with its type bits, such as 0100644 or
     0120777; without it the entry is recorded as made on MS-DOS;
   - :attributes, the MS-DOS attributes, 0 by default;
   - :crc, :usize, :csize, :flags and :offset override what the central
     directory records.

   opts :prefix (bytes prepended to the archive), :comment (the archive
   comment) and :count (the entry count the end record declares)."
  (^bytes [entries] (archive entries nil))
  (^bytes [entries {:keys [prefix comment count]}]
   (let [out (ByteArrayOutputStream.)
         _ (when prefix (bytes! out (utf-8 prefix)))
         base (.size out)
         placed (mapv (fn [{:keys [name local-name data method] :or {method :deflate} :as e}]
                        (let [raw (utf-8 (or data ""))
                              stored (if (= :stored method) raw (deflate raw))
                              offset (- (.size out) base)
                              n (utf-8 name)
                              ln (utf-8 (or local-name name))
                              code (if (= :stored method) 0 8)]
                          (le! out 0x04034b50 4)
                          (le! out 20 2)
                          (le! out (or (:flags e) 0x800) 2)
                          (le! out code 2)
                          (le! out 0 4)
                          (le! out (or (:crc e) (crc raw)) 4)
                          (le! out (or (:csize e) (alength stored)) 4)
                          (le! out (or (:usize e) (alength raw)) 4)
                          (le! out (alength ln) 2)
                          (le! out 0 2)
                          (bytes! out ln)
                          (bytes! out stored)
                          (assoc e :n n :raw raw :stored stored :offset (or (:offset e) offset) :code code)))
                      entries)
         cd-start (- (.size out) base)]
     (doseq [{:keys [n raw stored offset code mode attributes] :as e} placed]
       (le! out 0x02014b50 4)
       (le! out (if mode 0x031e 0x0014) 2)
       (le! out 20 2)
       (le! out (or (:flags e) 0x800) 2)
       (le! out code 2)
       (le! out 0 4)
       (le! out (or (:crc e) (crc raw)) 4)
       (le! out (or (:csize e) (alength ^bytes stored)) 4)
       (le! out (or (:usize e) (alength ^bytes raw)) 4)
       (le! out (alength ^bytes n) 2)
       (le! out 0 2)
       (le! out 0 2)
       (le! out 0 2)
       (le! out 0 2)
       (le! out (bit-or (bit-shift-left (long (or mode 0)) 16) (long (or attributes 0))) 4)
       (le! out offset 4)
       (bytes! out n))
     (let [cd-size (- (.size out) base cd-start)
           c (utf-8 (or comment ""))]
       (le! out 0x06054b50 4)
       (le! out 0 2)
       (le! out 0 2)
       (le! out (or count (clojure.core/count entries)) 2)
       (le! out (or count (clojure.core/count entries)) 2)
       (le! out cd-size 4)
       (le! out cd-start 4)
       (le! out (alength c) 2)
       (bytes! out c))
     (.toByteArray out))))

(defn local-entry
  "The local header and data of a stored entry named name holding data,
   as bytes, to hide inside another entry's data."
  ^bytes [name data]
  (let [out (ByteArrayOutputStream.)
        n (utf-8 name)
        d (utf-8 data)]
    (le! out 0x04034b50 4)
    (le! out 20 2)
    (le! out 0x800 2)
    (le! out 0 2)
    (le! out 0 4)
    (le! out (crc d) 4)
    (le! out (alength d) 4)
    (le! out (alength d) 4)
    (le! out (alength n) 2)
    (le! out 0 2)
    (bytes! out n)
    (bytes! out d)
    (.toByteArray out)))

(defn jdk-archive
  "A zip archive as bytes written by java.util.zip.ZipOutputStream from
   entries, each {:name :data}, a name ending in / being a directory.
   The JDK writes ZIP64 records once there are more than 65535 entries."
  ^bytes [entries]
  (let [out (ByteArrayOutputStream.)]
    (with-open [z (ZipOutputStream. out)]
      (doseq [{:keys [name data]} entries]
        (.putNextEntry z (ZipEntry. ^String name))
        (when-not (str/ends-with? name "/")
          (.write z (utf-8 (or data ""))))
        (.closeEntry z)))
    (.toByteArray out)))

(defn in-temp-dir
  "(f dir), dir a new temporary directory removed afterwards."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "briko-zip-"})]
    (try
      (f (str dir))
      (finally (fs/delete-tree dir)))))

(defn tree
  "The files and directories below dir, as a sorted map of relative path
   to the file's content as a string, or :dir."
  [dir]
  (into (sorted-map)
        (map (fn [p]
               [(str (fs/relativize dir p))
                (if (fs/directory? p {:nofollow-links true}) :dir (slurp (str p)))]))
        (fs/glob dir "**" {:hidden true})))
