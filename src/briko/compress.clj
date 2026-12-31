;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.compress
  "Decodes compressed data that may come from anywhere, within a cap on
   the decoded bytes and on the compression ratio, so a small input cannot
   expand to fill memory or a disk.

   Three formats are read: :gzip (RFC 1952, one member or several in a
   row), :zlib (RFC 1950, which HTTP calls `deflate`) and :raw (RFC 1951
   deflate without a wrapper, as zip entries hold it). `decoding-input`
   decodes a stream as it is read, `decode-bytes` a byte array, and
   `decode-file!` a file into another file written whole through
   briko.fs. `bounded-input` caps any stream, encoded or not, by the bytes
   read through it.

   The caps are :max-bytes, the decoded bytes, and :max-ratio, the decoded
   bytes per byte read from the source once more than
   `ratio-grace-bytes` were decoded (`defaults`). Either may be nil to
   leave it off, for a caller that bounds the decoded bytes itself. The
   read that would pass a cap is refused before its bytes are handed
   out.

   A failure of the source stream itself, such as a broken connection, is
   rethrown as it is, so a caller can tell it from data that does not
   decode. Every refusal is an ex-info whose data carries a stable :type,
   one of `refusal-types`, and for ::too-large the :limit passed."
  (:require [briko.fs :as bfs]
            [clojure.string :as str])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream EOFException InputStream IOException)
           (java.nio.file Files LinkOption OpenOption Path)
           (java.util Arrays)
           (java.util.zip GZIPInputStream Inflater InflaterInputStream)))

(set! *warn-on-reflection* true)

(def formats
  "The compressed formats this namespace decodes."
  #{:gzip :zlib :raw})

(def defaults
  "The caps a decoding uses where the caller gives none.

   - :max-bytes, the most bytes the input may decode to: 64 MiB, as
     briko.tar's total.
   - :max-ratio, the most decoded bytes per byte read from the source:
     100. Text and binaries compress by a factor below 10, while deflate
     reaches about 1000 only on runs of one byte, which is what a
     decompression bomb holds."
  {:max-bytes (* 64 1024 1024)
   :max-ratio 100})

(def ratio-grace-bytes
  "How many bytes an input decodes to before :max-ratio applies: 1 MiB.
   A small input of repeated bytes, such as a file of zeros, may compress
   past any ratio and still be harmless."
  (* 1024 1024))

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-options ::invalid-input ::corrupt ::truncated ::too-large})

(defn- refuse!
  "Throws an ex-info with message and data, its :type set to type and its
   cause to cause, if given."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- cap?
  "Whether v is a cap: nil (off) or a positive integer."
  [v]
  (or (nil? v) (pos-int? v)))

(defn- options
  "opts merged over `defaults`, refused unless it is a map whose keys are
   in allowed and whose caps are nil or positive integers."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [k [:max-bytes :max-ratio]]
      (when-not (cap? (get opts k))
        (refuse! ::invalid-options (str k " must be nil or a positive integer") {:option k})))
    opts))

(defn- check-format!
  "Refuses with ::invalid-options a format outside `formats`."
  [format]
  (when-not (contains? formats format)
    (refuse! ::invalid-options (str "the format must be one of " (sort formats)) {:option :format})))

(defn- input-stream
  "in when it is an InputStream, or an ::invalid-input refusal."
  ^InputStream [in]
  (when-not (instance? InputStream in)
    (refuse! ::invalid-input "the input must be an InputStream" {}))
  in)

(defn- too-large!
  "Refuses with ::too-large, naming the cap k and its value n."
  [k n what]
  (refuse! ::too-large (str what " more than " n (if (= :max-ratio k) " times what was read" " bytes"))
           {:limit k :max n}))

(defn bounded-input
  "An InputStream over the bytes of in that refuses with ::too-large
   (:limit :max-bytes) the read that would take more than max-bytes bytes
   from it in all; up to max-bytes bytes read whole. Closing it closes in.
   Failures of in pass through unchanged."
  ^InputStream [in max-bytes]
  (let [^InputStream in (input-stream in)
        _ (when-not (pos-int? max-bytes)
            (refuse! ::invalid-options "max-bytes must be a positive integer" {:option :max-bytes}))
        total (volatile! 0)
        add! (fn [^long n]
               (when (pos? n)
                 (when (> (+ (long @total) n) (long max-bytes))
                   (too-large! :max-bytes max-bytes "the input holds"))
                 (vswap! total + n))
               n)]
    (proxy [InputStream] []
      (read
        ([] (let [b (.read in)] (when-not (neg? b) (add! 1)) b))
        ([bs] (add! (.read in ^bytes bs)))
        ([bs off len] (add! (.read in ^bytes bs (int off) (int len)))))
      (available [] (.available in))
      (close [] (.close in)))))

(defn- counting
  "An InputStream over in that adds every byte read to the volatile
   consumed and keeps, in the volatile failed, the last IOException in
   threw, so the decoder above can tell a failure of in from data that
   does not decode."
  ^InputStream [^InputStream in consumed failed]
  (let [guarded (fn [f]
                  (try
                    (f)
                    (catch IOException e
                      (vreset! failed e)
                      (throw e))))
        add! (fn [^long n]
               (when (pos? n) (vswap! consumed + n))
               n)]
    (proxy [InputStream] []
      (read
        ([] (let [b (long (guarded #(.read in)))]
              (when-not (neg? b) (vswap! consumed inc))
              b))
        ([bs] (add! (long (guarded #(.read in ^bytes bs)))))
        ([bs off len] (add! (long (guarded #(.read in ^bytes bs (int off) (int len)))))))
      (available [] (long (guarded #(.available in))))
      (close [] (.close in)))))

(defn- decoder
  "The JDK stream decoding format from in, with the Inflater it made, if
   any, kept in the volatile inflater: an InflaterInputStream given its
   own Inflater does not end it on close, so the caller ends it."
  ^InputStream [format ^InputStream in inflater]
  (if (= :gzip format)
    (GZIPInputStream. in 8192)
    (InflaterInputStream. in (vreset! inflater (Inflater. (= :raw format))) 8192)))

(defn decoding-input
  "An InputStream of the bytes the stream in decodes to as format, one of
   `formats`, decoded as it is read. The decoder is made on the first
   read, on the thread that reads, since a gzip decoder reads its header
   when it is made. Closing the stream closes in.

   Refuses, on the read that finds it, with ::too-large past :max-bytes
   decoded bytes or past :max-ratio decoded bytes per byte read from in
   (`defaults`, `ratio-grace-bytes`), with ::truncated when in ends inside
   the compressed data and with ::corrupt when the data does not decode,
   needs a preset dictionary, which no option supplies, or a checksum does
   not match. An exception of in itself passes through unchanged. Decoding
   ends where the compressed data ends; a gzip input may hold several
   members in a row, which decode one after another.
   Options :max-bytes and :max-ratio."
  (^InputStream [in format] (decoding-input in format nil))
  (^InputStream [in format opts]
   (let [{:keys [max-bytes max-ratio]} (options opts #{:max-bytes :max-ratio})
         _ (check-format! format)
         in (input-stream in)
         consumed (volatile! 0)
         failed (volatile! nil)
         source (counting in consumed failed)
         state (volatile! nil)
         inflater (volatile! nil)
         current (fn [] (or @state (vreset! state (decoder format source inflater))))
         decoded (volatile! 0)
         add! (fn [^long n]
                (when (pos? n)
                  (let [total (+ (long @decoded) n)]
                    (when (and max-bytes (> total (long max-bytes)))
                      (too-large! :max-bytes max-bytes "the input decodes to"))
                    (when (and max-ratio
                               (> total (long ratio-grace-bytes))
                               (> (double total) (* (double max-ratio) (double @consumed))))
                      (too-large! :max-ratio max-ratio "the input decodes to"))
                    (vreset! decoded total)))
                n)
         guarded (fn [f]
                   (try
                     (let [n (long (f))]
                       (when (and (neg? n) (some-> ^Inflater @inflater .needsDictionary))
                         (refuse! ::corrupt (str "the data is not valid " (name format) ": it needs a preset dictionary") {}))
                       (add! n))
                     (catch IOException e
                       (cond
                         (identical? e @failed) (throw e)
                         (instance? EOFException e)
                         (refuse! ::truncated "the compressed data ends before its end" {} e)
                         :else
                         (refuse! ::corrupt (str "the data is not valid " (name format) ": "
                                                 (or (ex-message e) (.getName (class e))))
                                  {} e)))))]
     (proxy [InputStream] []
       (read
         ([] (let [one (byte-array 1)
                   n (long (guarded #(.read ^InputStream (current) one 0 1)))]
               (if (neg? n) -1 (bit-and (aget one 0) 0xff))))
         ([bs] (guarded #(.read ^InputStream (current) ^bytes bs)))
         ([bs off len] (guarded #(.read ^InputStream (current) ^bytes bs (int off) (int len)))))
       (available [] (if-let [^InputStream d @state] (.available d) 0))
       (close []
         (try
           (if-let [^InputStream d @state] (.close d) (.close in))
           (finally (some-> ^Inflater @inflater .end))))))))

(defn- read-all
  "The bytes in yields to its end."
  ^bytes [^InputStream in]
  (let [out (ByteArrayOutputStream.)
        buf (byte-array 65536)]
    (loop []
      (let [n (.read in buf)]
        (when-not (neg? n)
          (.write out buf 0 n)
          (recur))))
    (.toByteArray out)))

(defn decode-bytes
  "The bytes the byte array bs decodes to as format, one of `formats`.
   Refuses as `decoding-input` does, and with ::invalid-input anything but
   a byte array. Options :max-bytes and :max-ratio (`defaults`)."
  (^bytes [bs format] (decode-bytes bs format nil))
  (^bytes [bs format opts]
   (when-not (bytes? bs)
     (refuse! ::invalid-input "the input must be a byte array" {}))
   (with-open [in (decoding-input (ByteArrayInputStream. bs) format opts)]
     (read-all in))))

(defn- write-stream!
  "Writes everything in yields to channel, chunk by chunk through the
   briko.fs/FileOps ops, so a fake ops sees and can fail every write."
  [ops ^InputStream in channel]
  (let [buf (byte-array 65536)]
    (loop []
      (let [n (.read in buf)]
        (when (pos? n)
          (bfs/-write! ops channel (if (= n (alength buf)) buf (Arrays/copyOf buf n))))
        (when-not (neg? n) (recur))))))

(defn- source-path
  "The Path of source, a non-blank string, a Path or a File, or an
   ::invalid-input refusal, which never quotes it, for anything else, a
   name holding NUL or one the platform cannot encode, and a directory."
  ^Path [source]
  (when-not (or (and (string? source) (not (str/blank? source)))
                (instance? Path source) (instance? java.io.File source))
    (refuse! ::invalid-input "the source must be a non-blank string, a Path or a File" {}))
  (let [^Path path (try
                     (.toPath (java.io.File. (str source)))
                     ;; InvalidPathException, which babashka does not expose
                     (catch IllegalArgumentException e
                       (refuse! ::invalid-input "the source is not a valid path name" {} e)))]
    (when (Files/isDirectory path (make-array LinkOption 0))
      (refuse! ::invalid-input "the source is a directory" {}))
    path))

(defn decode-file!
  "Decodes the file at the path source as format, one of `formats`, into
   the file at the path target, and returns target's path as a string.
   target is written with briko.fs/atomic-write!: the decoded bytes go to
   a staged file that replaces target only once the whole input decoded
   within the caps, so a refusal leaves target as it was and no staged
   bytes behind, and never more than :max-bytes of them are written.

   Refuses as `decoding-input` does, with ::invalid-input when source
   is not a path, is a directory or cannot be opened, and with briko.fs's refusals for the write. Options
   :max-bytes and :max-ratio (`defaults`), and :fsync? and :ops, passed to
   briko.fs/atomic-write!, whose :ops also performs each write of the
   decoded bytes."
  ([source target format] (decode-file! source target format nil))
  ([source target format opts]
   (let [opts (options opts #{:max-bytes :max-ratio :fsync? :ops})
         _ (check-format! format)
         write-opts (select-keys (merge bfs/defaults opts) [:fsync? :ops])
         ^Path path (source-path source)]
     (with-open [^InputStream raw (try
                                    (Files/newInputStream path (make-array OpenOption 0))
                                    (catch IOException e
                                      (refuse! ::invalid-input (str "the source " source " cannot be opened: "
                                                                    (ex-message e))
                                               {} e)))
                 in (decoding-input raw format (select-keys opts [:max-bytes :max-ratio]))]
       (bfs/atomic-write! target (fn [channel] (write-stream! (:ops write-opts) in channel)) write-opts)))))
