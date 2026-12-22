;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.digest
  "SHA-256 and SHA-512 digests of bytes, text, streams and files,
   checksums for verifying published MD5 and SHA-1 sums, and lowercase
   hex.

   MD5 and SHA-1 are broken for collisions, so they are offered only
   through `checksum-hex` and its stream and file forms, named for the
   one use left to them: comparing a download with the checksum its
   publisher printed in that algorithm. Anything briko or its callers
   hash for their own records uses SHA-256 or SHA-512.

   Streams and files are digested in chunks of 64 KiB, so a digest takes
   the same memory whatever the size of its input. Text is digested as
   its UTF-8 bytes; a string holding a surrogate standing alone has no
   UTF-8 form and is refused with ::invalid-input, so no two strings
   digest alike through a replacement character.

   `sha256-framed`, `sha512-framed` and their hex forms digest a list of
   parts, each written as its length in bytes and then its bytes, so no
   two lists of parts digest alike: [\"a\" \"bc\"] and [\"ab\" \"c\"] differ,
   which separators cannot promise once a part may hold the separator.
   A part is a string (as UTF-8), a byte array or {:file path}, a file
   streamed in chunks.

   The hex form carries no prefix. The formats that print one disagree
   (`sha256-<hex>` names tik events and kajero records, `sha256:<hex>`
   names files in a skill manifest), and each is frozen by the hashes and
   signatures already made in it, so the caller that owns a format adds
   its own prefix.

   `hmac-sha256` authenticates a message with a shared key (RFC 2104),
   as a webhook signature or a keyed pseudonym does, and
   `hmac-sha256-matches?` checks a signature it is handed. Comparisons of
   secrets go through `constant-time=`, so how long a comparison takes
   tells nothing about where two values first differ, nor about their
   lengths.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [babashka.fs :as fs]
            [briko.text :as text])
  (:import (java.io IOException InputStream)
           (java.nio ByteBuffer CharBuffer)
           (java.nio.channels FileChannel)
           (java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets)
           (java.nio.file Files OpenOption StandardOpenOption)
           (java.security MessageDigest)
           (java.util HexFormat)
           (javax.crypto Mac)
           (javax.crypto.spec SecretKeySpec)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-input ::not-a-file ::too-long ::unreadable})

(defn- refuse!
  "Throws an ex-info carrying `type` as its :type beside `data`."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def ^:private chunk-bytes 65536)

(def ^:private algorithm-names
  {:md5 "MD5" :sha1 "SHA-1" :sha256 "SHA-256" :sha512 "SHA-512"})

(def checksum-algorithms
  "The algorithms `checksum-hex` and its stream and file forms take."
  (set (keys algorithm-names)))

(defn- instance
  "A fresh MessageDigest for `algorithm`, a key of `algorithm-names`;
   any other algorithm is refused with ::invalid-input."
  ^MessageDigest [algorithm]
  (if-let [n (get algorithm-names algorithm)]
    (MessageDigest/getInstance ^String n)
    (refuse! ::invalid-input (str "unknown checksum algorithm " (pr-str algorithm)
                                  "; one of " (pr-str (sort checksum-algorithms)))
             {:algorithm algorithm})))

(defn hex
  "The bytes bs as lowercase hex, two digits a byte."
  ^String [bs]
  (when-not (bytes? bs)
    (refuse! ::invalid-input "hex takes a byte array" {}))
  (.formatHex (HexFormat/of) ^bytes bs))

(defn- utf8-bytes
  "The UTF-8 bytes of the string s. A surrogate standing alone has no
   UTF-8 form, and the JDK's lenient encoder would write `?` in its place,
   so two different strings would digest alike; such a string is refused
   with ::invalid-input instead."
  ^bytes [^String s]
  (let [encoder (doto (.newEncoder StandardCharsets/UTF_8)
                  (.onMalformedInput CodingErrorAction/REPORT)
                  (.onUnmappableCharacter CodingErrorAction/REPORT))]
    (try
      (let [out (.encode encoder (CharBuffer/wrap s))
            bs (byte-array (.remaining out))]
        (.get out bs)
        bs)
      (catch CharacterCodingException _
        (refuse! ::invalid-input "a string holding a surrogate standing alone has no UTF-8 form" {})))))

(defn- digest-bytes
  "The digest in `algorithm` of `x`, a byte array or a string as UTF-8;
   `fname` names the public function in a refusal."
  ^bytes [algorithm fname x]
  (let [md (instance algorithm)]
    (cond
      (bytes? x) (.digest md ^bytes x)
      (string? x) (.digest md (utf8-bytes x))
      :else (refuse! ::invalid-input (str fname " takes a byte array or a string; a file goes to " fname "-file") {}))))

(defn- digest-stream
  "The digest in `algorithm` of the rest of `in`, read in chunks."
  ^bytes [algorithm ^InputStream in]
  (let [md (instance algorithm)
        buffer (byte-array chunk-bytes)]
    (loop []
      (let [n (.read in buffer)]
        (when (pos? n)
          (.update md buffer 0 n))
        (when-not (neg? n)
          (recur))))
    (.digest md)))

(defn- digest-input-stream
  "`digest-stream` of `in` once it is known to be an InputStream, a read
   error refused with ::unreadable."
  ^bytes [algorithm fname in]
  (when-not (instance? InputStream in)
    (refuse! ::invalid-input (str fname "-stream takes an InputStream") {}))
  (instance algorithm)
  (try
    (digest-stream algorithm in)
    (catch IOException e
      (refuse! ::unreadable (str "the stream cannot be read: " (or (ex-message e) (str e))) {} e))))

(defn- path-of
  "The path `path` names, or an ::invalid-input refusal naming it `what`
   for a name holding NUL or one the platform cannot encode. The refusal
   never quotes the name."
  ^java.nio.file.Path [path what]
  (try
    (fs/path path)
    ;; InvalidPathException, which babashka does not expose
    (catch IllegalArgumentException e
      (refuse! ::invalid-input (str what " is not a valid path name") {} e))))

(defn- digest-file
  "The digest in `algorithm` of the regular file at `path`, anything but
   a regular file refused with ::not-a-file."
  ^bytes [algorithm fname path]
  (when-not (or (string? path) (instance? java.nio.file.Path path) (instance? java.io.File path))
    (refuse! ::invalid-input (str fname "-file takes a string, a Path or a File") {}))
  (instance algorithm)
  (let [path (path-of path (str fname "-file's path"))
        file (str path)]
    (when-not (fs/regular-file? path)
      (refuse! ::not-a-file (str file " is not a regular file") {:file file}))
    (try
      (with-open [^InputStream in (Files/newInputStream path (make-array OpenOption 0))]
        (digest-stream algorithm in))
      (catch IOException e
        (refuse! ::unreadable (str file " cannot be read: " (or (ex-message e) (str e))) {:file file} e)))))

(defn sha256
  "The SHA-256 digest of x, a byte array or a string (as UTF-8), as 32
   bytes."
  ^bytes [x]
  (digest-bytes :sha256 "sha256" x))

(defn sha256-stream
  "The SHA-256 digest of everything left in the InputStream in, as 32
   bytes. Reads in to its end and leaves it open."
  ^bytes [in]
  (digest-input-stream :sha256 "sha256" in))

(defn sha256-file
  "The SHA-256 digest of the regular file at path, as 32 bytes. Anything
   but a regular file is refused with ::not-a-file, so a FIFO cannot
   block the read, and a path that is not a valid path name with
   ::invalid-input."
  ^bytes [path]
  (digest-file :sha256 "sha256" path))

(defn sha256-hex
  "The SHA-256 digest of x, a byte array or a string (as UTF-8), as 64
   lowercase hex digits."
  ^String [x]
  (hex (sha256 x)))

(defn sha256-hex-stream
  "The SHA-256 digest of the rest of the InputStream in as 64 lowercase
   hex digits; see `sha256-stream`."
  ^String [in]
  (hex (sha256-stream in)))

(defn sha256-hex-file
  "The SHA-256 digest of the regular file at path as 64 lowercase hex
   digits; see `sha256-file`."
  ^String [path]
  (hex (sha256-file path)))

(defn sha512
  "The SHA-512 digest of x, a byte array or a string (as UTF-8), as 64
   bytes."
  ^bytes [x]
  (digest-bytes :sha512 "sha512" x))

(defn sha512-stream
  "The SHA-512 digest of everything left in the InputStream in, as 64
   bytes. Reads in to its end and leaves it open."
  ^bytes [in]
  (digest-input-stream :sha512 "sha512" in))

(defn sha512-file
  "The SHA-512 digest of the regular file at path, as 64 bytes. Anything
   but a regular file is refused with ::not-a-file, so a FIFO cannot
   block the read, and a path that is not a valid path name with
   ::invalid-input."
  ^bytes [path]
  (digest-file :sha512 "sha512" path))

(defn sha512-hex
  "The SHA-512 digest of x, a byte array or a string (as UTF-8), as 128
   lowercase hex digits."
  ^String [x]
  (hex (sha512 x)))

(defn sha512-hex-stream
  "The SHA-512 digest of the rest of the InputStream in as 128 lowercase
   hex digits; see `sha512-stream`."
  ^String [in]
  (hex (sha512-stream in)))

(defn sha512-hex-file
  "The SHA-512 digest of the regular file at path as 128 lowercase hex
   digits; see `sha512-file`."
  ^String [path]
  (hex (sha512-file path)))

;; Length-framed parts

(def framed-length-bytes
  "The widths of the length field `sha256-framed` and its siblings take
   as :length-bytes, each with the longest part it can express: 8 bytes
   (the default) up to Long/MAX_VALUE, 4 bytes up to 2^32 - 1."
  {4 0xFFFFFFFF
   8 Long/MAX_VALUE})

(defn- framed-options
  "The length width of `opts`, refusing anything but nil or a map holding
   only :length-bytes, one of the keys of `framed-length-bytes`."
  ^long [fname opts]
  (when-not (or (nil? opts) (and (map? opts) (every? #{:length-bytes} (keys opts))))
    (refuse! ::invalid-input (str fname " takes only :length-bytes as an option") {}))
  (let [width (get opts :length-bytes 8)]
    (when-not (contains? framed-length-bytes width)
      (refuse! ::invalid-input (str fname " takes :length-bytes 4 or 8") {}))
    (long width)))

(defn- update-length!
  "Feeds `n` to `md` as `width` bytes, most significant first, refusing a
   length the field cannot express."
  [^MessageDigest md ^long width ^long n]
  (when (> n (long (get framed-length-bytes width)))
    (refuse! ::too-long (str "a part of " n " bytes does not fit a length field of " width " bytes")
             {:length n :length-bytes width}))
  (let [field (byte-array width)]
    (dotimes [i width]
      (aset-byte field i (unchecked-byte (bit-shift-right n (* 8 (- width 1 i))))))
    (.update md field)))

(defn- update-file!
  "Feeds the regular file at `path` to `md` as one framed part. The length
   is the size of the opened file, and the read must end exactly there,
   so a file that grows or shrinks meanwhile is refused instead of
   framed with a length its bytes do not match."
  [^MessageDigest md ^long width path]
  (when-not (or (string? path) (instance? java.nio.file.Path path) (instance? java.io.File path))
    (refuse! ::invalid-input "a {:file path} part takes a string, a Path or a File" {}))
  (let [path (path-of path "the path of a {:file path} part")
        file (str path)
        shown (text/printable file)]
    (when-not (fs/regular-file? path)
      (refuse! ::not-a-file (str shown " is not a regular file") {:file file}))
    (try
      (with-open [^FileChannel ch (FileChannel/open path ^"[Ljava.nio.file.OpenOption;"
                                                    (into-array OpenOption [StandardOpenOption/READ]))]
        (let [size (.size ch)
              buffer (ByteBuffer/allocate chunk-bytes)]
          (update-length! md width size)
          (loop [seen 0]
            (.clear buffer)
            (let [n (.read ch buffer)]
              (if (neg? n)
                (when-not (= seen size)
                  (refuse! ::unreadable (str shown " changed while it was read") {:file file}))
                (let [seen (+ seen n)]
                  (when (> seen size)
                    (refuse! ::unreadable (str shown " changed while it was read") {:file file}))
                  (.update md (.array buffer) 0 n)
                  (recur seen)))))))
      (catch IOException e
        (refuse! ::unreadable (str shown " cannot be read: " (text/printable (or (ex-message e) (str e))))
                 {:file file} e)))))

(defn- update-part!
  "Feeds one part, a string, a byte array or {:file path}, to `md`
   behind its length."
  [^MessageDigest md ^long width part]
  (cond
    (string? part) (let [bs (utf8-bytes part)]
                     (update-length! md width (alength bs))
                     (.update md bs))
    (bytes? part) (do (update-length! md width (alength ^bytes part))
                      (.update md ^bytes part))
    (and (map? part) (= #{:file} (set (keys part)))) (update-file! md width (:file part))
    :else (refuse! ::invalid-input "a part is a string, a byte array or {:file path}" {})))

(defn- framed-bytes
  "The digest in `algorithm` of `parts` framed as `opts` says."
  ^bytes [algorithm fname parts opts]
  (let [width (framed-options fname opts)]
    (when-not (sequential? parts)
      (refuse! ::invalid-input (str fname " takes the parts as a sequential collection, in order") {}))
    (let [md (instance algorithm)]
      (doseq [part parts]
        (update-part! md width part))
      (.digest md))))

(defn sha256-framed
  "The SHA-256 digest, as 32 bytes, of `parts` written one after another,
   each as its length in bytes (big-endian, :length-bytes wide, 8 unless
   `opts` says 4) followed by its bytes. `parts` is a sequential
   collection, in the order that counts, of strings (as UTF-8), byte
   arrays and {:file path} maps naming a regular file (symbolic links are
   followed, as `sha256-file` does), read in chunks of 64 KiB.

   Two different lists of parts frame to different bytes, so their
   digests differ unless SHA-256 collides; an empty list digests the empty
   input. The 4-byte width reproduces the frames kajero's Merkle tree
   writes; new formats take the default.

   Refused with ::invalid-input: parts that are not sequential (a set has
   no order to digest), a part of another shape (nil included), an option
   other than :length-bytes 4 or 8, a string part holding a surrogate
   standing alone, a {:file path} part whose path is not a valid path
   name. A part longer than its length field can express is refused with ::too-long, a file part that is no regular
   file with ::not-a-file, and one that cannot be read, or whose size
   changes while it is read, with ::unreadable."
  (^bytes [parts] (sha256-framed parts nil))
  (^bytes [parts opts] (framed-bytes :sha256 "sha256-framed" parts opts)))

(defn sha256-hex-framed
  "`sha256-framed` of `parts` as 64 lowercase hex digits."
  (^String [parts] (sha256-hex-framed parts nil))
  (^String [parts opts] (hex (sha256-framed parts opts))))

(defn sha512-framed
  "The SHA-512 digest, as 64 bytes, of `parts` framed as `sha256-framed`
   frames them, with the same options and refusals."
  (^bytes [parts] (sha512-framed parts nil))
  (^bytes [parts opts] (framed-bytes :sha512 "sha512-framed" parts opts)))

(defn sha512-hex-framed
  "`sha512-framed` of `parts` as 128 lowercase hex digits."
  (^String [parts] (sha512-hex-framed parts nil))
  (^String [parts opts] (hex (sha512-framed parts opts))))

;; Published checksums

(defn checksum-hex
  "The checksum of x, a byte array or a string (as UTF-8), in algorithm,
   one of `checksum-algorithms` (:md5, :sha1, :sha256, :sha512), as
   lowercase hex. For comparing with a checksum a publisher printed; MD5
   and SHA-1 prove nothing against a party who chose the content."
  ^String [algorithm x]
  (hex (digest-bytes algorithm "checksum-hex" x)))

(defn checksum-hex-stream
  "The checksum of the rest of the InputStream in, in algorithm, as
   lowercase hex; reads in to its end and leaves it open. See
   `checksum-hex`."
  ^String [algorithm in]
  (hex (digest-input-stream algorithm "checksum-hex" in)))

(defn checksum-hex-file
  "The checksum of the regular file at path, in algorithm, as lowercase
   hex. Anything but a regular file is refused. See `checksum-hex`."
  ^String [algorithm path]
  (hex (digest-file algorithm "checksum-hex" path)))

;; Message authentication

(defn- input-bytes
  "x as bytes: a byte array as it is, a string as its UTF-8 bytes.
   Refuses anything else with ::invalid-input naming what."
  ^bytes [x what]
  (cond
    (bytes? x) x
    (string? x) (utf8-bytes x)
    :else (refuse! ::invalid-input (str what " must be a byte array or a string") {})))

(defn hmac-sha256
  "The HMAC-SHA256 of data under key (RFC 2104), as 32 bytes. key and
   data are byte arrays or strings, a string taken as its UTF-8 bytes.
   An empty key is refused with ::invalid-input: a webhook receiver whose
   secret is unset would otherwise accept every signature made with an
   empty one."
  ^bytes [key data]
  (let [k (input-bytes key "the key")
        d (input-bytes data "the data")]
    (when (zero? (alength k))
      (refuse! ::invalid-input "the key must not be empty" {}))
    (let [mac (Mac/getInstance "HmacSHA256")]
      (.init mac (SecretKeySpec. k "HmacSHA256"))
      (.doFinal mac d))))

(defn hmac-sha256-hex
  "The HMAC-SHA256 of data under key, as 64 lowercase hex digits; see
   `hmac-sha256`."
  [key data]
  (hex (hmac-sha256 key data)))

(defn constant-time=
  "Whether a and b, byte arrays or strings (as UTF-8), are equal,
   compared as SHA-256 digests with MessageDigest/isEqual, so the time
   taken depends neither on where they first differ nor on their
   lengths. Anything else is refused with ::invalid-input."
  [a b]
  (MessageDigest/isEqual (sha256 (input-bytes a "a value compared"))
                         (sha256 (input-bytes b "a value compared"))))

(defn hmac-sha256-matches?
  "Whether signature, the HMAC-SHA256 of data under key as 64 hex
   digits in either case, is the right one, compared with
   `constant-time=`. A signature that is no such text is false, never a
   refusal, since it comes from whoever sent the message; a scheme that
   prefixes it, such as GitHub's `sha256=`, strips its prefix first. An
   empty key is refused as `hmac-sha256` refuses it."
  [key data signature]
  (let [expected (hmac-sha256-hex key data)]
    (boolean
     (and (string? signature)
          (re-matches #"[0-9a-fA-F]{64}" signature)
          #_{:splint/disable [style/prefer-clj-string]}
          (constant-time= expected (.toLowerCase ^String signature java.util.Locale/ROOT))))))
