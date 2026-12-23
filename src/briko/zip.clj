;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.zip
  "Reads zip archives that may come from anywhere and unpacks them inside
   a directory, with the caps and refusals of briko.tar.

   The reader takes everything from the central directory, located from
   the end of the archive (ZIP64 included, data prepended to the archive
   allowed): names, sizes, checksums, Unix modes and entry types. Each
   entry's local header must agree with it on name and method, and no two
   entries' data may overlap, so one byte of compressed data cannot be
   unpacked twice. Entries are stored or deflated; encryption, other
   methods and archives split over several disks are refused.

   The whole directory is checked before any entry is handed out: the
   caps, every name, and the paths entries unpack to. Every name must be
   valid UTF-8 with no absolute path, `..`, NUL or backslash, and no
   longer than :max-path-bytes. Two entries unpacking to one path are
   refused, as is a file or a link at a path another entry needs as a
   directory; a directory listed twice is allowed. A zero-length entry
   whose name ends in / is a directory whatever its Unix mode says, as
   unzip reads it; one holding data is refused.

   A symbolic link (a Unix mode of type link; its data is the target) is
   unpacked when :types allows it, as briko.tar allows it by default, and
   only when its target resolves inside the root by
   briko.fs/link-within?, the check briko.tar applies: a relative target
   whose `..` components all come first and climb no higher than the
   link's directory. Every target is read and checked with the directory,
   before any entry is handed out, and no entry may unpack through a
   link, so a link can neither leave the root nor lead a later entry out
   of it. Devices, FIFOs and sockets are refused.

   Caps hold by default (`defaults`, shared in shape with briko.tar so one
   limits map serves both): entries, total bytes, bytes per entry, path
   length and compression ratio, checked from the central directory
   before any data is read. An entry's data is then decoded within its
   declared size and refused when it decodes to more or less, or to bytes
   whose CRC-32 differs, so no write passes the caps whatever the archive
   claims.

   `reduce-entries` and `entries` give the entries as data and touch no
   file system. `unpack!` writes them through briko.fs: parents by
   briko.fs/create-parents-within!, so none is reached through a symbolic
   link or a file; each file whole by briko.fs/atomic-write!, every write
   of its bytes through the FileOps given as :ops.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and, where it concerns one, the :entry name. Refusals
   of briko.fs pass through `unpack!` unchanged."
  (:require [briko.protocol :as protocol]
            [babashka.fs :as fs]
            [briko.compress :as compress]
            [briko.fs :as bfs]
            [briko.tar :as tar]
            [briko.text :as text]
            [briko.utf8 :as utf8]
            [clojure.string :as str])
  (:import (java.io ByteArrayInputStream IOException InputStream)
           (java.nio ByteBuffer)
           (java.nio.channels FileChannel)
           (java.nio.file Files LinkOption OpenOption Path StandardOpenOption)
           (java.nio.file.attribute PosixFilePermissions)
           (java.util Arrays)
           (java.util.zip CRC32)))

(set! *warn-on-reflection* true)

(def entry-types
  "The entry types an archive may carry, as :types names them."
  #{:file :dir :symlink})

(def defaults
  "The options a read uses where the caller gives none.

   - :strip, :max-entries, :max-bytes, :max-entry-bytes and
     :max-path-bytes as in briko.tar/defaults, with the same values:
     leading components dropped (0), central directory records (20000),
     the sum of the sizes entries declare (64 MiB), the largest size one
     entry may declare (16 MiB) and the longest name in UTF-8 bytes
     (4096).
   - :types, the entry types allowed, as in briko.tar/defaults and with
     its value, so one limits map unpacks links in both or in neither:
     every type of briko.tar/entry-types. An entry of a type left out is
     refused; :hardlink is accepted and never met, since zip has no hard
     links.
   - :max-ratio, the most bytes an entry may declare per byte of its
     compressed data, applied to entries declaring more than
     briko.compress/ratio-grace-bytes: 100. nil turns it off. The
     absolute caps bound what an archive can write whatever its ratio;
     this one refuses an implausible archive before any of it is read.
   - :skip-prefixes, entries left out: one whose normalised name followed
     by / starts with one of these strings, such as \"__MACOSX/\" for the
     resource forks macOS adds. Its name is still checked. Default none.
   - :ops, for `unpack!`, the briko.fs/FileOps that write each file:
     briko.fs/real-ops.
   - :on-narrowed, for `unpack!`, as in briko.tar/defaults: nil."
  (merge (select-keys tar/defaults [:strip :types :max-entries :max-bytes :max-entry-bytes :max-path-bytes
                                    :on-narrowed])
         {:max-ratio 100
          :skip-prefixes []
          :ops bfs/real-ops}))

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-options ::invalid-input ::corrupt ::truncated ::too-large ::unsupported ::unsupported-type
    ::escapes ::duplicate ::failed})

(defn- refuse!
  "Throws an ex-info with message and data, its :type set to type and its
   cause to cause, if given."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn- shown
  "The untrusted text s as a message shows it: quoted, one printable line
   of at most 200 columns (`briko.text/excerpt`), so a name cannot carry
   escape sequences or hidden code points into a terminal or a log. The
   :entry of a refusal's data keeps the name as the archive holds it."
  [s]
  (str "\"" (text/excerpt s {:max-columns 200}) "\""))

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
  (let [{:keys [strip types max-ratio skip-prefixes ops] :as opts} (merge defaults opts)]
    (when-not (nat-int? strip)
      (refuse! ::invalid-options ":strip must be a natural number" {:option :strip}))
    (when-not (and (set? types) (every? tar/entry-types types))
      (refuse! ::invalid-options (str ":types must be a set of " (sort tar/entry-types)) {:option :types}))
    (doseq [k [:max-entries :max-bytes :max-entry-bytes :max-path-bytes]]
      (when-not (pos-int? (get opts k))
        (refuse! ::invalid-options (str k " must be a positive integer") {:option k})))
    (when-not (or (nil? max-ratio) (pos-int? max-ratio))
      (refuse! ::invalid-options ":max-ratio must be nil or a positive integer" {:option :max-ratio}))
    (when-not (and (coll? skip-prefixes) (not (map? skip-prefixes))
                   (every? #(and (string? %) (not (str/blank? %))) skip-prefixes))
      (refuse! ::invalid-options ":skip-prefixes must be a collection of non-blank strings" {:option :skip-prefixes}))
    (when-not (protocol/implements? bfs/FileOps ops)
      (refuse! ::invalid-options ":ops must implement briko.fs/FileOps" {:option :ops}))
    (when-not (or (nil? (:on-narrowed opts)) (fn? (:on-narrowed opts)))
      (refuse! ::invalid-options ":on-narrowed must be nil or a function" {:option :on-narrowed}))
    opts))

;; Reading the archive at positions

(defn- path-of
  "The Path p names, or an ::invalid-input refusal naming it what for a
   name holding NUL or one the platform cannot encode. The refusal never
   quotes the name."
  ^Path [p what]
  (try
    (fs/path p)
    ;; InvalidPathException, which babashka does not expose
    (catch IllegalArgumentException e
      (refuse! ::invalid-input (str what " is not a valid path name") {} e))))

(defn- source-of
  "A source over the archive: {:size n :read! (fn [position buf off len])
   -> bytes read}. A byte array is read from memory; a path is opened as
   a FileChannel, returned under :close."
  [archive]
  (cond
    (bytes? archive)
    (let [^bytes bs archive]
      {:size (alength bs)
       :read! (fn [^long position ^bytes buf off len]
                (let [n (min (long len) (- (alength bs) position))]
                  (if (pos? n)
                    (do (System/arraycopy bs position buf (int off) (int n)) n)
                    -1)))
       :close (fn [])})

    (or (and (string? archive) (not (str/blank? archive))) (instance? Path archive) (instance? java.io.File archive))
    (let [^Path path (path-of archive "the archive")
          _ (when (Files/isDirectory path (make-array LinkOption 0))
              (refuse! ::invalid-input "the archive is a directory" {}))
          ^FileChannel channel (try
                                 (FileChannel/open path (into-array OpenOption [StandardOpenOption/READ]))
                                 (catch IOException e
                                   (refuse! ::invalid-input (str "the archive " archive " cannot be opened: " (ex-message e))
                                            {} e)))]
      {:size (.size channel)
       :read! (fn [^long position ^bytes buf off len]
                (.read channel (ByteBuffer/wrap buf (int off) (int len)) position))
       :close (fn [] (.close channel))})

    :else (refuse! ::invalid-input "the archive must be a byte array, or a non-blank string, a Path or a File" {})))

(defn- read-at
  "The n bytes of the source at position, refused with ::truncated when
   the archive ends first."
  ^bytes [{:keys [size read!]} ^long position ^long n]
  (when (or (neg? position) (> (+ position n) (long size)))
    (refuse! ::truncated "the archive ends before the data its directory names" {}))
  (let [buf (byte-array n)]
    (loop [at 0]
      (when (< at n)
        (let [r (long (try (read! (+ position at) buf at (- n at))
                           (catch IOException e
                             (refuse! ::failed (str "the archive cannot be read: " (ex-message e)) {} e))))]
          (when-not (pos? r)
            (refuse! ::truncated "the archive ends before the data its directory names" {}))
          (recur (+ at r)))))
    buf))

(defn- slice-input
  "An InputStream over the n bytes of the source at position."
  ^InputStream [{:keys [read!]} ^long position ^long n]
  (let [at (volatile! 0)
        take! (fn [^bytes buf off len]
                (let [left (- n (long @at))]
                  (cond
                    (zero? (long len)) 0
                    (<= left 0) -1
                    :else
                    (let [r (long (read! (+ position (long @at)) buf off (min left (long len))))]
                      (when-not (pos? r)
                        (refuse! ::truncated "the archive ends inside an entry's data" {}))
                      (vswap! at + r)
                      r))))]
    (proxy [InputStream] []
      (read
        ([] (let [one (byte-array 1)
                  r (long (take! one 0 1))]
              (if (neg? r) -1 (bit-and (aget one 0) 0xff))))
        ([buf] (take! buf 0 (alength ^bytes buf)))
        ([buf off len] (take! buf off len)))
      (available [] (int (min Integer/MAX_VALUE (- n (long @at))))))))

(defn- u16
  "The unsigned 16-bit little-endian number in bs at i."
  ^long [^bytes bs ^long i]
  (bit-or (bit-and (aget bs i) 0xff) (bit-shift-left (bit-and (aget bs (inc i)) 0xff) 8)))

(defn- u32
  "The unsigned 32-bit little-endian number in bs at i."
  ^long [^bytes bs ^long i]
  (bit-or (u16 bs i) (bit-shift-left (u16 bs (+ i 2)) 16)))

(defn- u64
  "The 64-bit little-endian number in bs at i, refused with ::corrupt
   beyond a long."
  ^long [^bytes bs ^long i]
  (let [n (bit-or (u32 bs i) (bit-shift-left (u32 bs (+ i 4)) 32))]
    (when (neg? n)
      (refuse! ::corrupt "a ZIP64 field is larger than any archive" {}))
    n))

;; The end of central directory

(def ^:private eocd-signature 0x06054b50)
(def ^:private locator-signature 0x07064b50)
(def ^:private zip64-eocd-signature 0x06064b50)
(def ^:private central-signature 0x02014b50)
(def ^:private local-signature 0x04034b50)

(defn- find-eocd
  "The position of the end of central directory record: the last one
   whose comment reaches exactly to the end of the archive, else the very
   last one when its comment ends inside the file, so bytes appended after
   the archive are read past as the JDK's ZipFile and unzip read past them.
   An earlier record is never taken in that case: it would name another
   archive than the one unzip reads."
  ^long [src]
  (let [size (long (:size src))
        _ (when (< size 22)
            (refuse! ::corrupt "the file is too short to be a zip archive" {}))
        tail (min size (+ 22 65535))
        start (- size tail)
        buf (read-at src start tail)]
    (or (some (fn [^long i]
                (when (and (= eocd-signature (u32 buf i))
                           (= (u16 buf (+ i 20)) (- tail i 22)))
                  (+ start i)))
              (range (- tail 22) -1 -1))
        (when-let [i (some (fn [^long i] (when (= eocd-signature (u32 buf i)) i)) (range (- tail 22) -1 -1))]
          (when (<= (u16 buf (+ (long i) 20)) (- tail (long i) 22))
            (+ start (long i))))
        (refuse! ::corrupt "the file has no end of central directory: it is no zip archive or is damaged" {}))))

(defn- directory
  "Where the central directory lies and what it holds: {:start :size
   :count :shift}, :shift being the bytes prepended to the archive, which
   every offset the directory records is moved by. Reads the ZIP64 end
   record wherever a ZIP64 locator precedes the plain one, which then
   lies between the directory and the plain record."
  [src]
  (let [eocd (find-eocd src)
        e (read-at src eocd 22)
        disk (u16 e 4)
        cd-disk (u16 e 6)
        here (u16 e 8)
        total (u16 e 10)
        cd-size (u32 e 12)
        cd-offset (u32 e 16)
        locator (- eocd 20)
        ;; a ZIP64 locator decides, also where no field overflowed: a
        ;; streamed archive carries ZIP64 records for one small entry
        zip64? (and (>= locator 0) (= locator-signature (u32 (read-at src locator 4) 0)))]
    (if zip64?
      (let [l (read-at src locator 20)
            record (- locator 56)
            _ (when-not (and (zero? (u32 l 4)) (= 1 (u32 l 16)))
                (refuse! ::unsupported "the archive is split over several disks" {}))
            _ (when (neg? record)
                (refuse! ::corrupt "the ZIP64 end of central directory is missing" {}))
            r (read-at src record 56)]
        (when-not (and (= zip64-eocd-signature (u32 r 0)) (= 44 (u64 r 4)))
          (refuse! ::corrupt "the ZIP64 end of central directory is missing or of an unknown size" {}))
        (when-not (and (zero? (u32 r 16)) (zero? (u32 r 20)) (= (u64 r 24) (u64 r 32)))
          (refuse! ::unsupported "the archive is split over several disks" {}))
        (let [cd-size (u64 r 40)
              start (- record cd-size)]
          {:start start :size cd-size :count (u64 r 32) :shift (- start (u64 r 48))}))
      (do (when-not (and (zero? disk) (zero? cd-disk) (= here total))
            (refuse! ::unsupported "the archive is split over several disks" {}))
          (let [start (- eocd cd-size)]
            {:start start :size cd-size :count total :shift (- start cd-offset)})))))

;; Central directory records

(defn- zip64-fields
  "The values of the ZIP64 extended information extra field in the
   extra bytes at off (len bytes) for the keys of wanted, in that order,
   or a ::corrupt refusal when the field is missing or too short."
  [^bytes bs off len wanted name]
  (let [off (long off)
        end (+ off (long len))]
    (loop [at off]
      (when (> (+ at 4) end)
        (refuse! ::corrupt (str "the entry " (shown name) " lacks its ZIP64 sizes") {:entry name}))
      (let [id (u16 bs at)
            size (u16 bs (+ at 2))
            data (+ at 4)]
        (when (> (+ data size) end)
          (refuse! ::corrupt (str "the entry " (shown name) " has a malformed extra field") {:entry name}))
        (if (= 1 id)
          (do (when (> (* 8 (count wanted)) size)
                (refuse! ::corrupt (str "the entry " (shown name) " lacks its ZIP64 sizes") {:entry name}))
              (zipmap wanted (map #(u64 bs (+ data (* 8 (long %)))) (range (count wanted)))))
          (recur (+ data size)))))))

(def ^:private unix-types
  "The file type bits of a Unix mode -> the type they name."
  {0040000 :dir 0100000 :file 0120000 :symlink 0020000 :char-device 0060000 :block-device
   0010000 :fifo 0140000 :socket})

(defn- entry-type
  "The type of a central directory record declaring usize bytes, refused
   with ::unsupported-type unless types holds it. A name ending in / is a
   directory when it declares no bytes, whatever the Unix mode says:
   archivers such as goxz record their top directory with the mode of a
   regular file, and unzip reads it as a directory. One declaring bytes
   is refused with ::corrupt. Otherwise the Unix mode's type bits decide,
   then the MS-DOS directory attribute, and a file is the default."
  [name unix? attributes usize types]
  (let [attributes (long attributes)
        fmt (bit-and (bit-shift-right attributes 16) 0170000)
        unix-type (when (and unix? (pos? fmt)) (get unix-types fmt :unknown))
        type (cond
               (str/ends-with? name "/")
               (if (zero? (long usize))
                 :dir
                 (refuse! ::corrupt (str "the entry " (shown name) " ends with / but holds data") {:entry name}))
               unix-type unix-type
               (and (not unix?) (bit-test attributes 4)) :dir
               :else :file)]
    (when-not (contains? types type)
      (refuse! ::unsupported-type (str "the entry " (shown name) " is a "
                                       (clojure.core/name type) ", which is not unpacked")
               {:entry name :entry-type type}))
    type))

(defn- record
  "The central directory record at the position at of src, as {:name
   :raw-name :type :mode :method :crc :csize :usize :offset :end}, :end
   being where the next record starts. Reads the fixed part, then the
   name and extra field, never the comment. Refuses what this namespace
   does not read and every record that runs past limit."
  [src at limit shift {:keys [max-path-bytes types]}]
  (let [at (long at)
        limit (long limit)
        _ (when (> (+ at 46) limit)
            (refuse! ::corrupt "the central directory is damaged" {}))
        ^bytes fixed (read-at src at 46)
        _ (when-not (= central-signature (u32 fixed 0))
            (refuse! ::corrupt "the central directory is damaged" {}))
        name-len (u16 fixed 28)
        extra-len (u16 fixed 30)
        end (+ at 46 name-len extra-len (u16 fixed 32))
        _ (when (> end limit)
            (refuse! ::corrupt "the central directory is damaged" {}))
        _ (when (> name-len (long max-path-bytes))
            (refuse! ::too-large (str "an entry name is longer than " max-path-bytes " bytes")
                     {:limit :max-path-bytes}))
        ^bytes tail (read-at src (+ at 46) (+ name-len extra-len))
        made-by (u16 fixed 4)
        flags (u16 fixed 8)
        method (u16 fixed 10)
        name (or (utf8/decode (Arrays/copyOf tail (int name-len)))
                 (refuse! ::corrupt "an entry name is not valid UTF-8" {}))
        unix? (= 3 (bit-shift-right made-by 8))
        attributes (u32 fixed 38)
        raw {:usize (u32 fixed 24) :csize (u32 fixed 20) :offset (u32 fixed 42)}
        wanted (filterv #(= 0xffffffff (get raw %)) [:usize :csize :offset])
        sizes (merge raw (when (seq wanted) (zip64-fields tail name-len extra-len wanted name)))
        perms (bit-and (bit-shift-right attributes 16) 07777)]
    (when (or (bit-test flags 0) (bit-test flags 6))
      (refuse! ::unsupported (str "the entry " (shown name) " is encrypted") {:entry name}))
    (when-not (#{0 8} method)
      (refuse! ::unsupported (str "the entry " (shown name) " uses compression method " method
                                  ", only stored and deflate are read")
               {:entry name :method method}))
    (when-not (zero? (u16 fixed 34))
      (refuse! ::unsupported "the archive is split over several disks" {}))
    (when (str/includes? name "\\")
      (refuse! ::escapes (str "the entry " (shown name) " holds a backslash") {:entry name}))
    (let [type (entry-type name unix? attributes (:usize sizes) types)]
      (when (and (= :dir type) (pos? (long (:usize sizes))))
        (refuse! ::corrupt (str "the directory entry " (shown name) " holds data") {:entry name}))
      (when (and (= :symlink type) (> (long (:usize sizes)) (long max-path-bytes)))
        (refuse! ::too-large (str "the link target of " (shown name) " is longer than " max-path-bytes " bytes")
                 {:limit :max-path-bytes :entry name}))
      (when (and (zero? method) (not= (:usize sizes) (:csize sizes)))
        (refuse! ::corrupt (str "the stored entry " (shown name) " declares two sizes") {:entry name}))
      (assoc sizes
             :name name
             :raw-name (Arrays/copyOf tail (int name-len))
             :type type
             :mode (when (and unix? (pos? perms)) perms)
             :method method
             :crc (u32 fixed 16)
             :offset (+ (long (:offset sizes)) (long shift))
             :end end))))

;; Names and paths

(defn- checked-parts
  "The components of the entry name, refused with ::escapes as
   briko.fs/relative-parts refuses them."
  [name]
  (try
    (bfs/relative-parts name)
    (catch clojure.lang.ExceptionInfo e
      (if (= ::bfs/escapes (:type (ex-data e)))
        (refuse! ::escapes (str "the entry " (shown name) " would unpack outside the root") {:entry name} e)
        (throw e)))))

(defn- path-of-entry
  "The relative path name unpacks to once strip leading components are
   dropped, counted as briko.tar/strip-path counts them, or nil when
   nothing is left."
  [name strip]
  (checked-parts name)
  (let [kept (->> (str/split name #"/")
                  (remove str/blank?)
                  (drop strip)
                  (remove #{"."}))]
    (when (seq kept) (str/join "/" kept))))

(defn- skipped?
  "Whether :skip-prefixes leaves the entry name out."
  [name skip-prefixes]
  (let [normal (str (str/join "/" (checked-parts name)) "/")]
    (some #(str/starts-with? normal %) skip-prefixes)))

(defn- check-paths!
  "Refuses with ::duplicate two entries unpacking to one path, unless both
   are directories, and a file or a symbolic link at a path another entry
   needs as a directory, so no entry unpacks through a link the archive
   holds, whichever comes first."
  [entries]
  (let [{:keys [files]}
        (reduce (fn [acc {:keys [name path type]}]
                  (when (or (contains? (:files acc) path)
                            (and (not= :dir type) (contains? (:dirs acc) path)))
                    (refuse! ::duplicate (str "the entry " (shown name) " unpacks to " (shown path)
                                              ", which another entry unpacks to")
                             {:entry name}))
                  (update acc (if (= :dir type) :dirs :files) assoc path name))
                {:files {} :dirs {}} entries)
        parents (set (mapcat (fn [{:keys [path]}]
                               (let [parts (str/split path #"/")]
                                 (map #(str/join "/" (take % parts)) (range 1 (count parts)))))
                             entries))]
    (when-let [path (some #(when (contains? parents %) %) (keys files))]
      (refuse! ::duplicate (str "the entry " (shown (get files path)) " is a file at " (shown path)
                                ", which another entry needs as a directory")
               {:entry (get files path)}))
    nil))

(defn- check-caps!
  "Refuses entries beyond the caps of opts: one declaring more than
   :max-entry-bytes or compressing better than :max-ratio, and all
   together declaring more than :max-bytes."
  [entries {:keys [max-bytes max-entry-bytes max-ratio]}]
  (reduce (fn [^long total {:keys [name usize csize]}]
            (let [usize (long usize)]
              (when (> usize (long max-entry-bytes))
                (refuse! ::too-large (str "the entry " (shown name) " is larger than " max-entry-bytes " bytes")
                         {:limit :max-entry-bytes :entry name}))
              (when (and max-ratio
                         (> usize (long compress/ratio-grace-bytes))
                         (> (double usize) (* (double max-ratio) (double csize))))
                (refuse! ::too-large (str "the entry " (shown name) " decodes to more than " max-ratio
                                          " times its compressed size")
                         {:limit :max-ratio :entry name}))
              (let [total (+ total usize)]
                (when (> total (long max-bytes))
                  (refuse! ::too-large (str "the archive declares more than " max-bytes " bytes")
                           {:limit :max-bytes}))
                total)))
          0 entries))

(defn- locate-data
  "The entries with :data, where each one's compressed data starts, after
   checking its local header against the central directory, and with no
   entry's header or data overlapping another's or the directory."
  [src entries cd-start]
  (let [located (mapv (fn [{:keys [name raw-name method offset csize] :as e}]
                        (let [h (read-at src offset 30)
                              _ (when-not (= local-signature (u32 h 0))
                                  (refuse! ::corrupt (str "the local header of " (shown name) " is missing") {:entry name}))
                              name-len (u16 h 26)
                              local-name (read-at src (+ (long offset) 30) name-len)
                              data (+ (long offset) 30 name-len (u16 h 28))]
                          (when-not (and (Arrays/equals ^bytes raw-name ^bytes local-name) (= method (u16 h 8)))
                            (refuse! ::corrupt (str "the local header of " (shown name)
                                                    " disagrees with the central directory")
                                     {:entry name}))
                          (assoc e :data data :data-end (+ data (long csize)))))
                      entries)]
    (let [by-offset (sort-by :offset located)]
      (doseq [[{end :data-end} {:keys [name offset data-end]}] (map vector (cons {:data-end 0} by-offset) by-offset)]
        (when (< (long offset) (long end))
          (refuse! ::corrupt (str "the entry " (shown name) " overlaps another entry") {:entry name}))
        (when (> (long data-end) (long cd-start))
          (refuse! ::corrupt (str "the data of " (shown name) " runs into the central directory") {:entry name}))))
    located))

(defn- read-directory
  "The entries of the archive in src, in central directory order, each as
   `record` gives it plus :path, :skip? and :data, after every check that
   needs no entry data."
  [src {:keys [strip max-entries skip-prefixes] :as opts}]
  (let [{:keys [start size count shift]} (directory src)
        n (long count)
        start (long start)
        end (+ start (long size))]
    (when (> n (long max-entries))
      (refuse! ::too-large (str "the archive holds more than " max-entries " entries") {:limit :max-entries}))
    (when (or (neg? start) (neg? (long shift)))
      (refuse! ::corrupt "the end of central directory points outside the archive" {}))
    (let [records (loop [at start
                         records (transient [])]
                    (if (= (clojure.core/count records) n)
                      (do (when-not (= at end)
                            (refuse! ::corrupt "the central directory holds more than it counts" {}))
                          (persistent! records))
                      (let [r (record src at end shift opts)]
                        (recur (long (:end r)) (conj! records r)))))
          entries (mapv (fn [{:keys [name] :as r}]
                          (let [skip? (boolean (skipped? name skip-prefixes))]
                            (assoc r :skip? skip? :path (path-of-entry name strip))))
                        records)
          kept (filterv #(and (:path %) (not (:skip? %))) entries)]
      (check-caps! kept opts)
      (check-paths! kept)
      (let [located (locate-data src entries start)]
        (filterv #(and (:path %) (not (:skip? %))) located)))))

;; Entry data

(defn- undecodable!
  "Refuses for the briko.compress refusal e of the entry name as
   ::truncated or ::corrupt. Any other exception is rethrown."
  [e name]
  (case (:type (ex-data e))
    ::compress/truncated (refuse! ::truncated (str "the data of " (shown name) " ends early") {:entry name} e)
    ::compress/corrupt (refuse! ::corrupt (str "the data of " (shown name) " does not decode") {:entry name} e)
    (throw e)))

(defn- entry-input
  "An InputStream of the decoded data of entry, refused with ::corrupt
   when it decodes to more than its declared size, or, at its end, to
   fewer bytes or bytes whose CRC-32 differs from the directory's."
  ^InputStream [src {:keys [name method data csize usize crc]}]
  (let [slice (slice-input src data csize)
        ^InputStream in (if (zero? (long method))
                          slice
                          (compress/decoding-input slice :raw {:max-bytes nil :max-ratio nil}))
        checksum (CRC32.)
        total (volatile! 0)
        guarded (fn [f]
                  (try (f)
                       (catch IOException e
                         (refuse! ::failed (str "the archive cannot be read: " (ex-message e)) {:entry name} e))
                       (catch clojure.lang.ExceptionInfo e
                         (if (compress/refusal? e) (undecodable! e name) (throw e)))))
        checked (fn [^bytes buf off n]
                  (let [n (long n)]
                    (if (neg? n)
                      (do (when-not (and (= (long @total) (long usize)) (= (.getValue checksum) (long crc)))
                            (refuse! ::corrupt (str "the data of " (shown name)
                                                    " does not match its size or checksum")
                                     {:entry name}))
                          -1)
                      (do (when (> (+ (long @total) n) (long usize))
                            (refuse! ::corrupt (str "the data of " (shown name) " is longer than it declares")
                                     {:entry name}))
                          (.update checksum buf (int off) (int n))
                          (vswap! total + n)
                          n))))]
    (proxy [InputStream] []
      (read
        ([] (let [one (byte-array 1)
                  n (long (checked one 0 (guarded #(.read in one 0 1))))]
              (if (neg? n) -1 (bit-and (aget one 0) 0xff))))
        ([buf] (checked buf 0 (guarded #(.read in ^bytes buf))))
        ([buf off len] (checked buf off (guarded #(.read in ^bytes buf (int off) (int len))))))
      (available [] (.available in)))))

(defn- link-target
  "The target of the symbolic link entry, read from its data and
   verified, refused with ::corrupt when it is not UTF-8 and with
   ::escapes unless briko.fs/link-within? admits it at the entry's path.
   `record` bounded its size by :max-path-bytes."
  [src {:keys [name path] :as entry}]
  (let [target (or (utf8/decode (.readAllBytes (entry-input src entry)))
                   (refuse! ::corrupt (str "the link target of " (shown name) " is not valid UTF-8") {:entry name}))]
    (when-not (bfs/link-within? path target)
      (refuse! ::escapes (str "the symbolic link " (shown name) " points outside the root") {:entry name}))
    target))

(defn- with-link-targets
  "The entries, each symbolic link with its checked target as :link, so
   every link is known safe before the first entry is handed out."
  [src entries]
  (mapv #(if (= :symlink (:type %)) (assoc % :link (link-target src %)) %) entries))

(defn- with-source
  "(f src) over the archive opened as a source, closed afterwards."
  [archive f]
  (let [{:keys [close] :as src} (source-of archive)]
    (try
      (f src)
      (finally (close)))))

(defn reduce-entries
  "Reduces f over the entries of the zip archive, a byte array or the
   path of a file, and returns the result: (f acc entry) for each entry
   in central directory order, starting from init.

   An entry is a map: :name as the archive records it, :path the relative
   path it unpacks to after :strip, :type (:file, :dir or :symlink),
   :mode the Unix permission bits the archive records, setuid, setgid and
   sticky included, or nil when it records none, :size in bytes, and :in,
   an InputStream over its decoded data, valid only during the call.
   Reading :in to its end verifies the size and CRC-32; f need not read
   it. A symbolic link carries its target as :link, its :size is 0 and
   its :in is empty, as briko.tar gives a link.

   The whole central directory is checked before f is called: caps,
   names, entry types, paths, the placement of every entry's data and the
   target of every symbolic link, read from its data.
   Entries :strip leaves without a name and entries :skip-prefixes names
   are left out. A reduced value ends the reduction early.

   Refuses with ::invalid-input (an archive that is neither bytes nor a
   path, a directory, or one that cannot be opened), ::corrupt (no zip archive, a damaged directory, a local
   header that disagrees with it, overlapping entries, a name that is not
   UTF-8, data that does not decode or match its size or CRC-32),
   ::truncated (the archive or an entry's data ends early), ::too-large
   (a cap is passed; :limit names it), ::unsupported (encryption, a
   compression method other than stored and deflate, several disks),
   ::unsupported-type (a device, FIFO or socket, or a type :types leaves
   out), ::escapes (a name that is absolute or holds `..`, NUL or a
   backslash, a link whose target could resolve outside the root),
   ::duplicate (two entries at one path, a file or link where a
   directory is needed) and ::failed (the archive cannot be read).
   Options :strip, :types, :max-entries, :max-bytes, :max-entry-bytes,
   :max-path-bytes, :max-ratio and :skip-prefixes (see `defaults`)."
  [f init archive opts]
  (let [opts (options opts)]
    (with-source archive
      (fn [src]
        (reduce (fn [acc {:keys [name path type mode usize link] :as e}]
                  (f acc (if (= :symlink type)
                           {:name name :path path :type type :mode mode :size 0 :link link
                            :in (ByteArrayInputStream. (byte-array 0))}
                           {:name name :path path :type type :mode mode :size usize
                            :in (entry-input src e)})))
                init (with-link-targets src (read-directory src opts)))))))

(defn entries
  "The entries of the zip archive, a byte array or the path of a file, as
   a vector of the maps `reduce-entries` yields, each with its data as
   the byte array :data in place of :in, read and verified. For archives
   small enough to hold in memory, which the caps bound. Options and
   refusals as `reduce-entries`."
  ([archive] (entries archive nil))
  ([archive opts]
   (reduce-entries (fn [acc {:keys [^InputStream in] :as entry}]
                     (conj acc (-> entry (dissoc :in) (assoc :data (.readAllBytes in)))))
                   [] archive opts)))

;; Unpacking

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

(def ^:private follow (make-array LinkOption 0))

(defn- unpack-dir!
  "Creates the directory at path below dest, and every directory on the
   way, through briko.fs/create-parents-within!, and gives it the
   permissions of mode when the archive records one."
  [dest path mode]
  ;; create-parents-within! creates the parents of a file; a name below
  ;; path makes it create path itself, checked as every parent is.
  (let [dir (fs/path (fs/parent (bfs/create-parents-within! dest (str path "/.briko-zip"))))]
    (when mode
      (Files/setPosixFilePermissions dir (PosixFilePermissions/fromString (tar/permissions mode true))))))

(defn unpack!
  "Unpacks the zip archive, a byte array or the path of a file, into the
   existing directory dest and returns {:entries n :bytes n}, the entries
   unpacked and the bytes they hold.

   Each entry is written below dest through briko.fs: its parents are
   created by briko.fs/create-parents-within!, so none is reached through
   a symbolic link or a file; a file is written whole with
   briko.fs/atomic-write!, every chunk of its bytes through the FileOps
   :ops, and replaces what is at its path without following a link; a
   symbolic link is placed with briko.fs/replace-symlink!, through :ops.
   Permissions are the entry's Unix rwx bits with the owner always able to
   read and write (and enter a directory), as briko.tar/permissions gives
   them, or the umask's when the archive records none. Owner, times,
   setuid, setgid and sticky bits are not restored. Nothing is forced to
   disk. A mode the umask narrowed that cannot be restored safely (see
   briko.fs/defaults) is refused unless :on-narrowed keeps it narrower
   (see `defaults`).

   Refuses as `reduce-entries` does, with ::invalid-input for a dest that
   is no directory, with ::failed when an entry cannot be written, and
   with briko.fs's refusals, :briko.fs/through-symlink among them. The
   directory is checked before anything is written, so a refusal from it
   leaves dest untouched; a refusal from an entry's data leaves the
   entries unpacked before it, never part of a file: unpack into a new
   directory and remove it when the call throws. Options as
   `reduce-entries`, and :ops."
  ([archive dest] (unpack! archive dest nil))
  ([archive dest opts]
   (let [{:keys [ops on-narrowed] :as opts} (options opts)]
     (when-not (and (or (and (string? dest) (not (str/blank? dest))) (instance? Path dest) (instance? java.io.File dest))
                    (Files/isDirectory (path-of dest "the destination") follow))
       (refuse! ::invalid-input (str "the destination " dest " is no directory") {}))
     (reduce-entries
      (fn [acc {:keys [name path type mode size in link]}]
        (try
          (case type
            :dir (unpack-dir! dest path mode)
            :symlink (bfs/replace-symlink! (bfs/create-parents-within! dest path) link
                                           {:replace-file? true :fsync? false :ops ops})
            :file (bfs/atomic-write! (bfs/create-parents-within! dest path)
                                     (fn [channel] (write-stream! ops in channel))
                                     (cond-> {:fsync? false :ops ops :on-narrowed on-narrowed}
                                       mode (assoc :mode (tar/permissions mode false)))))
          (catch IOException e
            (refuse! ::failed (str "the entry " (shown name) " cannot be unpacked: " (ex-message e))
                     {:entry name} e)))
        (-> acc (update :entries inc) (update :bytes + size)))
      {:entries 0 :bytes 0}
      archive opts))))
