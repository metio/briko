;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.tar
  "Reads tar archives that may come from anywhere, plain or
   gzip-compressed, and unpacks them inside a directory, without handing
   untrusted input to the tar program.

   The reader understands ustar, GNU long names and long link names, GNU
   sparse files and pax extended headers (path, linkpath and size; other
   keys carry metadata that is not restored). It is pure over an
   InputStream: `reduce-entries` and `entries` give each member as data and
   touch no file system. `unpack!` writes what the reader yields through
   briko.fs.

   Every name is checked before it is used: valid UTF-8, no absolute
   path, no `..`, no NUL, nothing longer than :max-path-bytes. A symbolic link may only point
   inside the archive's root, by a target whose `..` components all come
   first and climb no higher than the root; a hard link only at a file
   the archive holds before it. Device files, FIFOs and every entry type the reader
   does not know are refused rather than skipped, as are the types the
   caller leaves out of :types. While unpacking, no entry is written
   through a symbolic link or a file on its way, so a link the archive
   created cannot lead a later entry outside the root.

   Caps hold by default: entry headers, total bytes, bytes per entry and
   path length (`defaults`). Sizes are checked from the headers before any
   data is read, so a small archive declaring a large entry is refused at
   once, and the data read is bounded by the caps whatever the
   compression ratio. A gzip stream is read to its end, past the archive's
   end marker, so its checksum is verified.

   An archive must end with its end-of-archive marker; one that stops
   earlier, also on a block boundary, is refused as truncated. Every
   header checksum is verified.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and, where it concerns one, the :entry name. Refusals
   of briko.fs pass through `unpack!` unchanged."
  (:require [babashka.fs :as fs]
            [briko.compress :as compress]
            [briko.fs :as bfs]
            [briko.utf8 :as utf8]
            [clojure.string :as str])
  (:import (java.util Arrays)
           (java.io BufferedInputStream ByteArrayInputStream EOFException InputStream IOException)
           (java.nio ByteBuffer)
           (java.nio.channels FileChannel)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption OpenOption Path StandardOpenOption)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(set! *warn-on-reflection* true)

(def entry-types
  "The member types an archive may carry, as :types names them."
  #{:file :dir :symlink :hardlink})

(def defaults
  "The options a read uses where the caller gives none.

   - :strip, how many leading path components to drop from every member
     name, as GNU tar's --strip-components counts them (a leading `./` is
     one): 0. A member left with no name is skipped.
   - :types, the member types allowed: all of `entry-types`. A member of
     another type is refused.
   - :max-entries, how many headers the archive may hold, metadata headers
     and sparse extension blocks included: 20000.
   - :max-bytes, the sum of the sizes all headers declare, a sparse file
     counted at its full size and a hard link at the size of the file it
     names, which it copies: 64 MiB.
   - :max-entry-bytes, the largest size one member may declare: 16 MiB.
   - :max-path-bytes, the longest member name or link target in UTF-8
     bytes: 4096, Linux's PATH_MAX.
   - :max-ratio, for a gzip-compressed archive, the most archive bytes
     per compressed byte read, as briko.compress/decoding-input counts
     them: nil, off, since the other caps bound what is read whatever the
     ratio. The key is shared with briko.zip, so one limits map serves
     both.
   - :on-narrowed, for `unpack!` only, briko.fs's option of that name for
     every file it writes: nil, a member whose mode holds permissions the
     umask removed is refused where they cannot be added back safely:
     without /proc/self/fd (macOS) and with every directory on the way
     open to other users. A function keeps the umask's narrower mode and
     is told each such file. Shared with briko.zip."
  {:strip 0
   :types entry-types
   :max-entries 20000
   :max-bytes (* 64 1024 1024)
   :max-entry-bytes (* 16 1024 1024)
   :max-path-bytes 4096
   :max-ratio nil
   :on-narrowed nil})

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-options ::invalid-input ::corrupt ::truncated ::too-large ::unsupported-type ::escapes ::failed})

(def ^:private block 512)

(def ^:private max-meta-bytes
  "The largest pax extended header the reader takes: pax records name
   paths and small attributes, so a larger one is refused before it is
   held in memory."
  (* 1024 1024))

(def ^:private max-trailer-bytes
  "How much a gzip stream may still hold after the end-of-archive marker
   (padding to a record, 10 KiB with GNU tar's defaults) before the reader
   refuses rather than reads on to the gzip checksum."
  (* 1024 1024))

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

(defn- options
  "opts merged over `defaults`, refused unless every key is known and
   every value fits."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [strip types] :as opts} (merge defaults opts)]
    (when-not (nat-int? strip)
      (refuse! ::invalid-options ":strip must be a natural number" {:option :strip}))
    (when-not (and (set? types) (every? entry-types types))
      (refuse! ::invalid-options (str ":types must be a set of " (sort entry-types)) {:option :types}))
    (doseq [k [:max-entries :max-bytes :max-entry-bytes :max-path-bytes]]
      (when-not (pos-int? (get opts k))
        (refuse! ::invalid-options (str k " must be a positive integer") {:option k})))
    (when-not (or (nil? (:max-ratio opts)) (pos-int? (:max-ratio opts)))
      (refuse! ::invalid-options ":max-ratio must be nil or a positive integer" {:option :max-ratio}))
    (when-not (or (nil? (:on-narrowed opts)) (fn? (:on-narrowed opts)))
      (refuse! ::invalid-options ":on-narrowed must be nil or a function" {:option :on-narrowed}))
    opts))

;; Reading the stream

(defn- truncated!
  "Refuses with ::truncated, caused by cause if given: the archive ended
   before its end-of-archive marker."
  ([] (truncated! nil))
  ([cause]
   (refuse! ::truncated "the archive ends before its end-of-archive marker" {} cause)))

(defn- unreadable!
  "Refuses for the stream failure e: ::truncated for an EOFException,
   ::corrupt for any other IOException, such as a bad gzip header or CRC."
  [^IOException e]
  (if (instance? EOFException e)
    (truncated! e)
    (refuse! ::corrupt (str "the archive cannot be read: " (or (ex-message e) (.getName (class e)))) {} e)))

(defn- undecodable!
  "Refuses for the briko.compress refusal e of the gzip layer: ::truncated,
   ::corrupt or ::too-large (:limit :max-ratio) as briko.compress names
   it. Any other exception is rethrown."
  [e]
  (let [{:keys [type limit]} (ex-data e)]
    (case type
      ::compress/truncated (truncated! e)
      ::compress/corrupt (refuse! ::corrupt (str "the archive cannot be read: " (ex-message e)) {} e)
      ::compress/too-large (refuse! ::too-large (str "the archive " (ex-message e)) {:limit limit} e)
      (throw e))))

(defn- reading
  "(f), a read of the archive stream, with a failure of the stream or of
   its gzip layer turned into a refusal."
  [f]
  (try
    (f)
    (catch IOException e (unreadable! e))
    (catch clojure.lang.ExceptionInfo e
      (if (compress/refusal? e) (undecodable! e) (throw e)))))

(defn- read-into!
  "Reads up to len bytes from in into buf at off as InputStream.read does,
   turning a failure of the stream into a refusal."
  ^long [^InputStream in ^bytes buf off len]
  (long (reading #(.read in buf (int off) (int len)))))

(defn- read-block!
  "Fills buf from in. Returns false when the stream ends before its first
   byte, true when buf is full, and refuses a stream that ends in between."
  [^InputStream in ^bytes buf]
  (let [n (alength buf)]
    (loop [off 0]
      (if (= off n)
        true
        (let [r (read-into! in buf off (- n off))]
          (cond
            (pos? r) (recur (+ off r))
            (zero? off) false
            :else (truncated!)))))))

(defn- skip!
  "Reads and drops n bytes of in, refusing a stream that ends first."
  [^InputStream in n]
  (let [buf (byte-array (min 65536 (max 1 (long n))))]
    (loop [left (long n)]
      (when (pos? left)
        (let [r (read-into! in buf 0 (min left (alength buf)))]
          (when-not (pos? r) (truncated!))
          (recur (- left r)))))))

(defn- padding
  "The bytes after size bytes of data up to the next block."
  ^long [^long size]
  (mod (- block (mod size block)) block))

(defn- read-data!
  "The size bytes of a header's data, with its padding consumed."
  ^bytes [in size]
  (let [buf (byte-array size)]
    (when (and (pos? (long size)) (not (read-block! in buf)))
      (truncated!))
    (skip! in (padding size))
    buf))

(defn- bounded
  "An InputStream over the next n bytes of in, which ends after them and
   refuses as truncated when in ends first. remaining is a volatile the
   stream counts down, so the reader can skip what the consumer left."
  ^InputStream [^InputStream in remaining]
  (proxy [InputStream] []
    (read
      ([]
       (if (<= (long @remaining) 0)
         -1
         (let [b (long (reading #(.read in)))]
           (when (neg? b) (truncated!))
           (vswap! remaining dec)
           b)))
      ([buf]
       (let [^bytes buf buf]
         (if (<= (long @remaining) 0)
           -1
           (let [r (read-into! in buf 0 (min (alength buf) (long @remaining)))]
             (when (neg? r) (truncated!))
             (vswap! remaining - r)
             r))))
      ([buf off len]
       (if (<= (long @remaining) 0)
         -1
         (let [r (read-into! in buf off (min (long len) (long @remaining)))]
           (when (neg? r) (truncated!))
           (vswap! remaining - r)
           r))))))

(defn- open-input
  "in, decoded by briko.compress within max-ratio when it starts with the
   gzip magic bytes, as [stream gzip?]."
  [^InputStream in max-ratio]
  (try
    (let [in (BufferedInputStream. in 65536)]
      (.mark in 2)
      (let [magic [(.read in) (.read in)]]
        (.reset in)
        (if (= [0x1f 0x8b] magic)
          [(BufferedInputStream. (compress/decoding-input in :gzip {:max-bytes nil :max-ratio max-ratio}) 65536) true]
          [in false])))
    (catch IOException e (unreadable! e))))

;; Headers

(defn- strict-text
  "The text len bytes of buf at off hold in UTF-8 (`briko.utf8/decode`).
   Refuses malformed UTF-8 with ::corrupt, naming what the bytes are:
   decoding them with replacement characters would let two different
   names in one archive arrive as the same name."
  ^String [^bytes buf off len what]
  (or (utf8/decode (Arrays/copyOfRange buf (int off) (int (+ (long off) (long len)))))
      (refuse! ::corrupt (str "a " what " in the archive is not valid UTF-8") {})))

(defn- field-bytes
  "The NUL-terminated bytes in len bytes of buf at off."
  ^bytes [^bytes buf off len]
  (let [off (long off)
        end (+ off (long len))
        stop (loop [i off]
               (if (and (< i end) (not (zero? (aget buf i)))) (recur (inc i)) i))]
    (Arrays/copyOfRange buf (int off) (int stop))))

(defn- field-text
  "The NUL-terminated UTF-8 text in len bytes of buf at off, a name or
   link target, refused as `strict-text` refuses it."
  ^String [^bytes buf off len]
  (let [bs (field-bytes buf off len)]
    (strict-text bs 0 (alength bs) "name")))

(defn- number
  "A numeric header field: octal digits between optional spaces and
   NUL/space padding, or a positive base-256 number when the first byte
   has its high bit set. Refuses anything else, a negative number and one
   beyond a long."
  ^long [^bytes buf off len what]
  (let [off (long off)
        end (+ off (long len))
        first-byte (bit-and (aget buf off) 0xff)]
    (if (>= first-byte 0x80)
      (do (when (= 0xff first-byte)
            (refuse! ::corrupt (str "the header field " what " is negative") {}))
          (loop [i (inc off)
                 n (long (bit-and first-byte 0x7f))]
            (if (= i end)
              n
              (do (when (> n (quot Long/MAX_VALUE 256))
                    (refuse! ::corrupt (str "the header field " what " is too large") {}))
                  (recur (inc i) (+ (* n 256) (bit-and (aget buf i) 0xff)))))))
      (let [text (String. buf (int off) (int len) StandardCharsets/US_ASCII)]
        (if-let [[_ digits] (re-matches #" *([0-7]*)[ \x00]*" text)]
          (if (str/blank? digits) 0 (Long/parseLong digits 8))
          (refuse! ::corrupt (str "the header field " what " is not an octal number") {}))))))

(defn- checksum-ok?
  "Whether the header in buf carries the unsigned sum of its bytes, with
   the checksum field counted as spaces."
  [^bytes buf]
  (let [stored (number buf 148 8 "checksum")
        sum (loop [i 0 sum 0]
              (if (= i block)
                sum
                (recur (inc i) (+ sum (if (<= 148 i 155) 32 (bit-and (aget buf i) 0xff))))))]
    (= stored sum)))

(defn- zero-block?
  "Whether every byte of the header block buf is zero, as in the
   end-of-archive marker."
  [^bytes buf]
  (loop [i 0]
    (cond
      (= i block) true
      (zero? (aget buf i)) (recur (inc i))
      :else false)))

(defn- posix?
  "Whether the header carries the POSIX ustar magic, the only format whose
   bytes 345-499 hold a name prefix (GNU keeps times and the sparse map
   there)."
  [^bytes buf]
  (and (= "ustar" (String. buf 257 5 StandardCharsets/US_ASCII)) (zero? (aget buf 262))))

(defn- header
  "The fields of the header block buf. :name and :link are the UTF-8 text
   of their fields, or nil when the bytes are not valid UTF-8: a pax or
   GNU long name record before the header may replace them, and GNU tar
   cuts a long non-ASCII name into the field wherever 100 bytes end, in
   the middle of a character. `member` refuses a nil it has to use."
  [^bytes buf]
  (let [text (fn [off len] (utf8/decode (field-bytes buf off len)))
        name (text 0 100)
        prefix (if (posix? buf) (text 345 155) "")]
    {:name (when (and name prefix) (if (seq prefix) (str prefix "/" name) name))
     :mode (number buf 100 8 "mode")
     :size (number buf 124 12 "size")
     :flag (char (aget buf 156))
     :link (text 157 100)}))

(defn- kind
  "The member type of a type flag, or nil for one that is no member of
   its own."
  [flag]
  (case flag
    (\0 \u0000 \7) :file
    \5 :dir
    \2 :symlink
    \1 :hardlink
    \3 :char-device
    \4 :block-device
    \6 :fifo
    nil))

(defn pax-records
  "The key-value records of a pax extended header, given as bytes, as a
   map of strings. Each record is `<length> <key>=<value>\\n`, its length
   counting the bytes of the whole record; a record that does not fit
   that shape, and a path or linkpath value that is not valid UTF-8, is
   refused with ::corrupt."
  [^bytes data]
  (let [total (alength data)]
    (loop [at 0
           records {}]
      (if (= at total)
        records
        (let [space (loop [i at]
                      (cond
                        (>= i (min total (+ at 19))) nil
                        (= 32 (aget data i)) i
                        (<= 48 (aget data i) 57) (recur (inc i))
                        :else nil))
              n (when (and space (> (long space) at))
                  (Long/parseLong (String. data (int at) (int (- (long space) at)) StandardCharsets/US_ASCII)))
              end (when n (+ at (long n)))]
          (when-not (and end (< (long space) end) (<= end total) (= 10 (aget data (dec (long end)))))
            (refuse! ::corrupt "a pax extended header holds a malformed record" {}))
          (let [start (inc (long space))
                stop (dec (long end))
                eq (loop [i start]
                     (cond (>= i stop) nil
                           (= 61 (aget data i)) i
                           :else (recur (inc i))))]
            (when-not (and eq (> (long eq) start))
              (refuse! ::corrupt "a pax extended header holds a record without a key" {}))
            (let [k (String. data (int start) (int (- (long eq) start)) StandardCharsets/UTF_8)
                  value-at (inc (long eq))
                  ;; names must decode exactly; other values, such as the
                  ;; binary extended attributes GNU tar records, need not
                  v (if (contains? #{"path" "linkpath"} k)
                      (strict-text data value-at (- stop value-at) k)
                      (String. data (int value-at) (int (- stop value-at)) StandardCharsets/UTF_8))]
              (recur (long end) (assoc records k v)))))))))

(defn- sparse-chunks
  "The [offset length] chunks of n map slots of 24 bytes at start in buf;
   a slot whose first byte is NUL is unused."
  [^bytes buf start n]
  (into []
        (comp (map #(+ (long start) (* 24 (long %))))
              (remove #(zero? (aget buf (long %))))
              (map (fn [at] [(number buf at 12 "sparse offset") (number buf (+ (long at) 12) 12 "sparse length")])))
        (range n)))

(defn- sum
  "a + b for sizes, which are never negative: a sum past Long/MAX_VALUE
   is Long/MAX_VALUE, so it still exceeds every cap and is refused as
   that cap rather than as an arithmetic overflow."
  ^long [^long a ^long b]
  (let [s (unchecked-add a b)]
    (if (neg? s) Long/MAX_VALUE s)))

(defn- check-sparse!
  "Refuses a sparse map whose chunks overlap, go backwards, reach past
   real-size or do not add up to the stored size."
  [chunks ^long size ^long real-size name]
  (let [stored (reduce (fn [^long end [^long offset ^long length]]
                         (when (or (< offset end) (> (sum offset length) real-size))
                           (refuse! ::corrupt (str "the sparse map of " name " is inconsistent") {:entry name}))
                         (sum offset length))
                       0 chunks)]
    (when-not (= size (reduce sum 0 (map second chunks)))
      (refuse! ::corrupt (str "the sparse map of " name " does not match its size") {:entry name}))
    stored))

;; Names and links

(defn- check-length!
  "Refuses with ::too-large when s, a name or link target described by
   what, is longer than :max-path-bytes in UTF-8. A name holding a
   surrogate standing alone has no UTF-8 length (`briko.utf8/encoded-length`
   answers -1) and is refused as one beyond any limit."
  [^String s {:keys [max-path-bytes]} what]
  (when (let [n (utf8/encoded-length s)] (or (neg? n) (> n (long max-path-bytes))))
    (refuse! ::too-large (str "a " what " is longer than " max-path-bytes " bytes")
             {:limit :max-path-bytes})))

(defn- checked-parts
  "The components of the archive name, refused with ::escapes as
   briko.fs/relative-parts refuses them."
  [name]
  (try
    (bfs/relative-parts name)
    (catch clojure.lang.ExceptionInfo e
      (if (= ::bfs/escapes (:type (ex-data e)))
        (refuse! ::escapes (str "the entry " (pr-str name) " would unpack outside the root") {:entry name} e)
        (throw e)))))

(defn strip-path
  "The relative path the archive name unpacks to once strip leading
   components are dropped, counted as GNU tar's --strip-components counts
   them (a leading `./` is one), or nil when nothing is left. Refuses with
   ::escapes a name that is absolute or holds `..` or NUL anywhere, the
   stripped part included."
  [name strip]
  (checked-parts name)
  (let [kept (->> (str/split name #"/")
                  (remove str/blank?)
                  (drop strip)
                  (remove #{"."}))]
    (when (seq kept) (str/join "/" kept))))

(defn- check-symlink!
  "Refuses with ::escapes a symbolic link at path whose target could
   resolve outside the root, as briko.fs/link-within? decides it, the one
   check briko.zip shares."
  [path target name]
  (when-not (bfs/link-within? path target)
    (refuse! ::escapes (str "the symbolic link " (pr-str name) " points outside the root") {:entry name})))

;; Entries

(defn- member
  "The entry the reader yields for header h, with the overrides of the
   metadata headers before it applied, or nil for a member that :strip
   leaves without a name. Refuses a type outside :types and every name or
   link that could leave the root."
  [{:keys [flag mode] :as h} overrides {:keys [strip types] :as opts}]
  (let [name (or (get overrides "path") (:name h)
                 (refuse! ::corrupt "a name in the archive is not valid UTF-8" {}))
        type (kind flag)
        link (or (get overrides "linkpath") (:link h)
                 (when (#{:symlink :hardlink} type)
                   (refuse! ::corrupt "a link target in the archive is not valid UTF-8" {})))]
    (check-length! name opts "member name")
    (when-not (contains? types type)
      (refuse! ::unsupported-type (str "the entry " (pr-str name) " is "
                                       (if type (clojure.core/name type) (str "of type " (pr-str (str flag))))
                                       ", which is not unpacked")
               {:entry name :entry-type (or type (str flag))}))
    (when-let [path (strip-path name strip)]
      (cond-> {:name name :path path :type type :mode (bit-and (long mode) 07777)}
        (= :symlink type) (assoc :link (do (check-length! link opts "link target")
                                           (check-symlink! path link name)
                                           link))
        (= :hardlink type) (assoc :link (do (check-length! link opts "link target")
                                            (or (strip-path link strip)
                                                (refuse! ::escapes (str "the hard link " (pr-str name)
                                                                        " points at no file inside the root")
                                                         {:entry name}))))))))

(defn- input-of
  "in as an InputStream: an InputStream as it is, a byte array read from
   memory, or an ::invalid-input refusal."
  ^InputStream [in]
  (cond
    (instance? InputStream in) in
    (bytes? in) (ByteArrayInputStream. in)
    :else (refuse! ::invalid-input "the archive must be an InputStream or a byte array" {})))

(defn- drain-trailer!
  "Reads a gzip stream past the end-of-archive marker to its end, so
   the gzip decoder verifies the checksum in its trailer."
  [^InputStream in]
  (let [buf (byte-array 8192)]
    (loop [total 0]
      (let [r (read-into! in buf 0 (alength buf))]
        (when (pos? r)
          (when (> (+ total r) (long max-trailer-bytes))
            (refuse! ::too-large (str "the archive holds more than " max-trailer-bytes
                                      " bytes after its end-of-archive marker")
                     {:limit :trailer}))
          (recur (+ total r)))))))

(defn reduce-entries
  "Reduces f over the members of the tar archive in, an InputStream or a
   byte array, plain or gzip-compressed, and returns the result: (f acc
   entry) for each member in archive order, starting from init.

   An entry is a map: :name as the archive records it, :path the relative
   path it unpacks to after :strip, :type (one of `entry-types`), :mode
   the permission bits including setuid, setgid and sticky, :size in
   bytes, :in an InputStream over its data, valid only during the call,
   and for links :link, the target (a hard link's after :strip). A hard
   link also has :link-size, the size of the file it names. A sparse
   file also has :sparse, its [offset length] chunks in order, and :in
   then yields only the stored chunks, one after another, while :size is
   the full size. f need not read :in; what it leaves is skipped.

   Members :strip leaves without a name are skipped. A reduced value ends
   the reduction early, before the rest of the archive is checked. in is
   read but not closed. Options :strip, :types, :max-entries, :max-bytes,
   :max-entry-bytes and :max-path-bytes (see `defaults`).

   Refuses with ::corrupt (a bad checksum or field, a malformed pax
   record or sparse map, a hard link to no file the archive holds before
   it), ::truncated (the archive ends before its
   end-of-archive marker), ::too-large (a cap is passed; :limit names it),
   ::unsupported-type (a device, a FIFO, an unknown header type, a pax
   sparse file, or a type outside :types) and ::escapes (a name or link
   that could leave the root). A refusal can come after f has seen
   earlier members."
  [f init in opts]
  (let [{:keys [max-entries max-bytes max-entry-bytes max-path-bytes max-ratio] :as opts} (options opts)
        [^InputStream in gzip?] (open-input (input-of in) max-ratio)
        buf (byte-array block)
        count! (fn [^long headers ^long bytes]
                 (when (> headers (long max-entries))
                   (refuse! ::too-large (str "the archive holds more than " max-entries " headers")
                            {:limit :max-entries}))
                 (when (> bytes (long max-bytes))
                   (refuse! ::too-large (str "the archive declares more than " max-bytes " bytes")
                            {:limit :max-bytes})))]
    ;; files maps the path of every file yielded so far, a hard link's
    ;; included, to its size: a hard link may name only one of them, and
    ;; counts its size, since it copies the file whatever it declares.
    (loop [acc init
           overrides {}
           headers 0
           total 0
           files {}]
      (when-not (read-block! in buf)
        (truncated!))
      (if (zero-block? buf)
        (do (when gzip? (drain-trailer! in))
            acc)
        (let [_ (when-not (checksum-ok? buf)
                  (refuse! ::corrupt "a header checksum does not match: the file is no tar archive or is damaged" {}))
              h (header buf)
              size (long (if-let [s (get overrides "size")]
                           (if (re-matches #"[0-9]{1,18}" s)
                             (Long/parseLong s)
                             (refuse! ::corrupt "a pax size record is not a number" {}))
                           (:size h)))
              headers (inc headers)]
          (count! headers (sum total size))
          (case (:flag h)
            (\x \g)
            (do (when (> size (long max-meta-bytes))
                  (refuse! ::too-large (str "a pax extended header is larger than " max-meta-bytes " bytes")
                           {:limit :pax}))
                (let [records (pax-records (read-data! in size))]
                  (when (some #(str/starts-with? % "GNU.sparse.") (keys records))
                    (refuse! ::unsupported-type "the archive holds a pax sparse file, which is not unpacked" {}))
                  (recur acc (if (= \x (:flag h)) (merge overrides records) overrides) headers (sum total size) files)))

            (\L \K)
            (do (when (> size (inc (long max-path-bytes)))
                  (refuse! ::too-large (str "a GNU long name is longer than " max-path-bytes " bytes")
                           {:limit :max-path-bytes}))
                (let [text (field-text (read-data! in size) 0 size)]
                  (recur acc
                         (if (= \L (:flag h))
                           (cond-> overrides (not (contains? overrides "path")) (assoc "path" text))
                           (cond-> overrides (not (contains? overrides "linkpath")) (assoc "linkpath" text)))
                         headers (sum total size) files)))

            (let [sparse? (= \S (:flag h))
                  ;; the full size is read before extension blocks reuse buf
                  real-size (when sparse? (number buf 483 12 "sparse size"))
                  [chunks extensions]
                  (when sparse?
                    (loop [chunks (sparse-chunks buf 386 4)
                           extended? (not (zero? (aget buf 482)))
                           n 0]
                      (if extended?
                        (do (count! (+ headers n 1) (sum total size))
                            (when-not (read-block! in buf) (truncated!))
                            (recur (into chunks (sparse-chunks buf 0 21)) (not (zero? (aget buf 504))) (inc n)))
                        [chunks n])))
                  ;; a sparse member unpacks as a regular file
                  h (if sparse? (assoc h :flag \0) h)
                  headers (+ headers (long (or extensions 0)))
                  full (long (or real-size size))
                  total (sum total full)]
              (when sparse?
                (count! headers total)
                (check-sparse! chunks size full (:name h)))
              (when (> full (long max-entry-bytes))
                (refuse! ::too-large (str "the entry " (pr-str (get overrides "path" (:name h)))
                                          " is larger than " max-entry-bytes " bytes")
                         {:limit :max-entry-bytes :entry (get overrides "path" (:name h))}))
              (let [entry (member h overrides opts)
                    link-size (when (= :hardlink (:type entry))
                                (or (get files (:link entry))
                                    (refuse! ::corrupt (str "the hard link " (pr-str (:name entry)) " points at "
                                                            (pr-str (:link entry)) ", which is no file read before it")
                                             {:entry (:name entry)})))
                    total (sum total (long (or link-size 0)))
                    _ (when link-size (count! headers total))
                    files (case (:type entry)
                            nil files
                            :file (assoc files (:path entry) full)
                            :hardlink (assoc files (:path entry) link-size)
                            (dissoc files (:path entry)))
                    remaining (volatile! size)
                    acc (if entry
                          (f acc (cond-> (assoc entry :size full :in (bounded in remaining))
                                   sparse? (assoc :sparse chunks)
                                   link-size (assoc :link-size link-size)))
                          acc)]
                (skip! in (+ (long @remaining) (padding size)))
                (if (reduced? acc)
                  @acc
                  (recur acc {} headers total files))))))))))

(defn entries
  "The members of the tar archive in, an InputStream or a byte array, as
   a vector of the entries `reduce-entries` yields, each with its data as
   the byte array :data in place of :in. For archives small enough to
   hold in memory, which the caps bound. Options and refusals as
   `reduce-entries`."
  ([in] (entries in nil))
  ([in opts]
   (reduce-entries (fn [acc {:keys [^InputStream in] :as entry}]
                     (conj acc (-> entry (dissoc :in) (assoc :data (.readAllBytes in)))))
                   [] in opts)))

;; Unpacking

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- path-of
  "The path p names, a non-blank string, a Path or a File, or an
   ::invalid-input refusal naming what, also for a name holding NUL or
   one the platform cannot encode. The refusal never quotes the name."
  ^Path [p what]
  (when-not (or (and (string? p) (not (str/blank? p))) (instance? Path p) (instance? java.io.File p))
    (refuse! ::invalid-input (str what " must be a non-blank string, a Path or a File") {}))
  (try
    (fs/path p)
    ;; InvalidPathException, which babashka does not expose
    (catch IllegalArgumentException e
      (refuse! ::invalid-input (str what " is not a valid path name") {} e))))

(defn permissions
  "The permission string a member with the tar mode bits mode is
   unpacked with: its rwx bits, setuid, setgid and sticky dropped, and
   the owner always able to read and write, and to enter a directory."
  [mode directory?]
  (let [bits (bit-or (bit-and (long mode) 0777) (if directory? 0700 0600))]
    (str/join (map (fn [i c] (if (bit-test bits (- 8 (long i))) c \-)) (range 9) "rwxrwxrwx"))))

(defn- write-all!
  "Writes the first n bytes of buf to channel at position, without moving
   the channel's own position."
  [^FileChannel channel ^bytes buf n position]
  (let [bb (ByteBuffer/wrap buf 0 n)]
    (loop [at (long position)]
      (when (.hasRemaining bb)
        (recur (+ at (.write channel bb at)))))))

(defn- copy!
  "Copies length bytes from in into channel from position on."
  [^InputStream in ^FileChannel channel position length]
  (let [buf (byte-array 65536)]
    (loop [at (long position)
           left (long length)]
      (when (pos? left)
        (let [r (.read in buf 0 (int (min left (alength buf))))]
          (when (neg? r) (truncated!))
          (write-all! channel buf r at)
          (recur (+ at r) (- left r)))))))

(defn- file-content
  "The channel function that writes entry's data: its chunks at their
   offsets for a sparse file, with the holes left unwritten and the file
   extended to its full size."
  [{:keys [^InputStream in size sparse]}]
  (fn [^FileChannel channel]
    (if sparse
      (do (doseq [[offset length] sparse]
            (copy! in channel offset length))
          (when (and (pos? (long size)) (< (.size channel) (long size)))
            (write-all! channel (byte-array 1) 1 (dec (long size)))))
      (copy! in channel 0 size))))

(defn- unpack-dir!
  "Makes target a directory with the permissions of the tar mode bits
   mode: an existing directory is kept, anything else at target is removed
   first."
  [^Path target mode]
  (when-not (Files/isDirectory target no-follow)
    (Files/deleteIfExists target)
    (Files/createDirectory target (make-array FileAttribute 0)))
  (Files/setPosixFilePermissions target (PosixFilePermissions/fromString (permissions mode true))))

(defn- unpack-hardlink!
  "Copies the regular file the hard link entry names, unpacked before it,
   to target with its permissions. The file may be no larger than the
   :link-size the reader counted for it: on a file system that folds case
   or normalizes names, two names of the archive can share one file."
  [dest target {:keys [name link link-size]} on-narrowed]
  (let [source (fs/path (bfs/resolve-within dest link))]
    (when-not (Files/isRegularFile source no-follow)
      (refuse! ::corrupt (str "the hard link " (pr-str name) " points at " (pr-str link)
                              ", which is no file unpacked before it")
               {:entry name}))
    (when (> (Files/size source) (long link-size))
      (refuse! ::corrupt (str "the hard link " (pr-str name) " points at " (pr-str link)
                              ", which a later member of another name replaced")
               {:entry name}))
    (bfs/atomic-write! target
                       (fn [^FileChannel channel]
                         (with-open [from (FileChannel/open source (into-array OpenOption [StandardOpenOption/READ
                                                                                           LinkOption/NOFOLLOW_LINKS]))]
                           (let [size (.size from)]
                             (loop [at 0]
                               (when (< at size)
                                 (recur (+ at (.transferTo from at (- size at) channel))))))))
                       {:mode (bfs/permissions source) :fsync? false :on-narrowed on-narrowed})))

(defn unpack!
  "Unpacks the tar archive at the path archive, plain or gzip-compressed,
   into the existing directory dest and returns {:entries n :bytes n}, the
   members unpacked and the bytes they declare.

   Each member is written below dest through briko.fs: its parents are
   created by briko.fs/create-parents-within!, so none is reached through
   a symbolic link or a file; a file is written whole with
   briko.fs/atomic-write! and replaces what is at its path, a link
   included, without following it; a symbolic link is placed with
   briko.fs/replace-symlink!; a hard link copies the file it names, which
   must be a regular file unpacked before it. Permissions are the
   member's rwx bits, with the owner always able to read and write (and
   enter a directory); owner, group, times, setuid, setgid and sticky bits
   are not restored. Nothing is forced to disk. Permissions the umask
   removed are added back as briko.fs/atomic-write! does; where that
   cannot be done safely, the member is refused unless :on-narrowed is
   given, which keeps the narrower mode (see `defaults`).

   Refuses as `reduce-entries` does, with ::corrupt for a hard link to no
   earlier file, with ::invalid-input for an archive that is not a
   path, is a directory or cannot be opened, or a dest that is no directory, with ::failed when a directory
   cannot be created, and with briko.fs's refusals,
   :briko.fs/through-symlink among them. A refusal leaves what was unpacked before it: unpack into a new
   directory and remove it when the call throws. Options as
   `reduce-entries`."
  ([archive dest] (unpack! archive dest nil))
  ([archive dest opts]
   (let [source (path-of archive "the archive")
         on-narrowed (:on-narrowed opts)]
     (when-not (Files/isDirectory (path-of dest "the destination") (make-array LinkOption 0))
       (refuse! ::invalid-input (str "the destination " dest " is no directory") {}))
     (when (Files/isDirectory source (make-array LinkOption 0))
       (refuse! ::invalid-input "the archive is a directory" {}))
     (with-open [^InputStream in (try
                                   (Files/newInputStream source (make-array OpenOption 0))
                                   (catch IOException e
                                     (refuse! ::invalid-input (str "the archive " archive " cannot be opened: " (ex-message e))
                                              {} e)))]
       (reduce-entries
        (fn [acc {:keys [name path type mode link size] :as entry}]
          (let [target (fs/path (bfs/create-parents-within! dest path))]
            (try
              (case type
                :dir (unpack-dir! target mode)
                :file (bfs/atomic-write! target (file-content entry)
                                         {:mode (permissions mode false) :fsync? false :on-narrowed on-narrowed})
                :symlink (bfs/replace-symlink! target link {:replace-file? true :fsync? false})
                :hardlink (unpack-hardlink! dest target entry on-narrowed))
              (catch IOException e
                (refuse! ::failed (str "the entry " (pr-str name) " cannot be unpacked: " (ex-message e))
                         {:entry name} e)))
            (-> acc (update :entries inc) (update :bytes + size))))
        {:entries 0 :bytes 0}
        in opts)))))

(defn readable?
  "Whether the file at the path archive starts like a tar archive this
   namespace reads, plain or gzip-compressed: its first block is a header
   with a matching checksum. Reads one block and never throws."
  [archive]
  (try
    (with-open [raw (Files/newInputStream (path-of archive "the archive") (make-array OpenOption 0))]
      (let [[in] (open-input raw nil)
            buf (byte-array block)]
        (boolean (and (read-block! in buf) (not (zero-block? buf)) (checksum-ok? buf)))))
    #_{:splint/disable [lint/catch-throwable]}
    (catch Exception _ false)))
