;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.slh-dsa
  "Verification of FIPS 205 SLH-DSA-SHA2-256s signatures in pure mode
   under a context string, in Clojure on the JDK's SHA-256 and SHA-512,
   so babashka and the JVM run the same code without BouncyCastle or an
   openssl program.

   Only verification is here: it reads public data alone, so it needs no
   constant-time care. `verify-sha2-256s` fails closed: bytes in, a
   boolean out, false for every malformed input and never an exception."
  (:import (java.nio ByteBuffer)
           (java.security MessageDigest)
           (java.util Arrays)))

(set! *warn-on-reflection* true)

;; SLH-DSA-SHA2-256s (FIPS 205, Table 2)

(def ^:private ^:const n 32)
(def ^:private ^:const h-prime 8)
(def ^:private ^:const layers 8)
(def ^:private ^:const a 14)
(def ^:private ^:const k 22)
(def ^:private ^:const lg-w 4)
(def ^:private ^:const w 16)
(def ^:private ^:const len1 64)
(def ^:private ^:const len2 3)
(def ^:private ^:const len 67)
(def ^:private ^:const m 47)

(def public-key-bytes
  "The size of an SLH-DSA-SHA2-256s public key: PK.seed and PK.root."
  (* 2 n))

(def signature-bytes
  "The size of an SLH-DSA-SHA2-256s signature: R, the FORS signature of
   k trees of height a, and d XMSS signatures of len + h' nodes."
  (* n (+ 1 (* k (inc a)) (* layers (+ len h-prime)))))

;; Addresses (FIPS 205 section 4.2), as the long array
;; [layer tree type key-pair chain-or-height hash-or-index]

(def ^:private ^:const wots-hash 0)
(def ^:private ^:const wots-pk 1)
(def ^:private ^:const tree 2)
(def ^:private ^:const fors-tree 3)
(def ^:private ^:const fors-roots 4)

(defn- set-type-and-clear!
  "Sets the type of adrs and clears the three words after it."
  [^longs adrs type]
  (aset adrs 2 (long type))
  (aset adrs 3 0)
  (aset adrs 4 0)
  (aset adrs 5 0)
  adrs)

(defn- compressed
  "The 22-byte compressed address ADRSc of the SHA2 instances (FIPS 205
   section 11.2): the layer, the low 8 bytes of the tree address, the
   type, and the last three words."
  ^bytes [^longs adrs]
  (let [b (ByteBuffer/allocate 22)]
    (.put b (unchecked-byte (aget adrs 0)))
    (.putLong b (aget adrs 1))
    (.put b (unchecked-byte (aget adrs 2)))
    (.putInt b (unchecked-int (aget adrs 3)))
    (.putInt b (unchecked-int (aget adrs 4)))
    (.putInt b (unchecked-int (aget adrs 5)))
    (.array b)))

;; The hash functions of security category 5 (FIPS 205 section 11.2.2)

(defn- digest
  "The digest named algorithm over the byte arrays of parts."
  ^bytes [^String algorithm & parts]
  (let [md (MessageDigest/getInstance algorithm)]
    (doseq [^bytes p parts] (.update md p))
    (.digest md)))

(defn- seeded
  "The hash states F and H start from, a block of PK.seed and zeros each:
   SHA-256 after PK.seed ‖ toByte(0, 64 − n) and SHA-512 after PK.seed ‖
   toByte(0, 128 − n). Every call clones one instead of hashing the block
   again."
  [^bytes pk-seed]
  [(doto (MessageDigest/getInstance "SHA-256") (.update pk-seed) (.update (byte-array (- 64 n))))
   (doto (MessageDigest/getInstance "SHA-512") (.update pk-seed) (.update (byte-array (- 128 n))))])

(defn- truncate
  "The first n bytes of b."
  ^bytes [^bytes b]
  (Arrays/copyOf b (int n)))

(defn- f
  "F: Trunc_n(SHA-256(PK.seed ‖ toByte(0, 64 − n) ‖ ADRSc ‖ m1)), from
   the `seeded` states."
  ^bytes [hashes ^longs adrs ^bytes m1]
  (let [md (.clone ^MessageDigest (nth hashes 0))]
    (.update ^MessageDigest md (compressed adrs))
    (.update ^MessageDigest md m1)
    (truncate (.digest ^MessageDigest md))))

(defn- t-l
  "H and T_l: Trunc_n(SHA-512(PK.seed ‖ toByte(0, 128 − n) ‖ ADRSc ‖ m)),
   m the byte arrays of parts, from the `seeded` states."
  ^bytes [hashes ^longs adrs & parts]
  (let [md (.clone ^MessageDigest (nth hashes 1))]
    (.update ^MessageDigest md (compressed adrs))
    (doseq [^bytes p parts] (.update ^MessageDigest md p))
    (truncate (.digest ^MessageDigest md))))

(defn- mgf1-sha512
  "The first `length` bytes of MGF1 with SHA-512 over seed (RFC 8017)."
  ^bytes [^bytes seed ^long length]
  (let [out (java.io.ByteArrayOutputStream.)]
    (loop [counter 0]
      (when (< (.size out) length)
        (.write out ^bytes (digest "SHA-512" seed (byte-array (map #(unchecked-byte (bit-shift-right counter %)) [24 16 8 0]))))
        (recur (inc counter))))
    (Arrays/copyOf (.toByteArray out) (int length))))

(defn- h-msg
  "H_msg: MGF1-SHA-512(R ‖ PK.seed ‖ SHA-512(R ‖ PK.seed ‖ PK.root ‖ M), m)."
  ^bytes [^bytes r ^bytes seed ^bytes root ^bytes message]
  (let [inner (digest "SHA-512" r seed root message)
        mgf-seed (byte-array (+ n n (alength inner)))]
    (System/arraycopy r 0 mgf-seed 0 n)
    (System/arraycopy seed 0 mgf-seed n n)
    (System/arraycopy inner 0 mgf-seed (* 2 n) (alength inner))
    (mgf1-sha512 mgf-seed m)))

;; WOTS+, XMSS, the hypertree and FORS (FIPS 205 sections 5 to 8)

(defn- base-2b
  "The out-len integers of b bits each that the bytes of x hold, most
   significant first (FIPS 205 Algorithm 4)."
  ^longs [^bytes x ^long offset ^long b ^long out-len]
  (let [out (long-array out-len)]
    (loop [i 0 at offset bits 0 total 0]
      (cond
        (= i out-len) out
        (< bits b) (recur i (inc at) (+ bits 8)
                          (bit-or (bit-shift-left total 8) (bit-and 0xff (aget x at))))
        :else (let [bits (- bits b)]
                (aset out i (bit-and (unsigned-bit-shift-right total bits) (dec (bit-shift-left 1 b))))
                (recur (inc i) at bits (bit-and total (dec (bit-shift-left 1 bits)))))))))

(defn- slice
  "The bytes of b from `from`, `count` of them."
  ^bytes [^bytes b ^long from ^long count]
  (Arrays/copyOfRange b (int from) (int (+ from count))))

(defn- wots-pk-from-sig
  "The WOTS+ public key the signature at `offset` of sig over the n-byte
   message msg yields (FIPS 205 Algorithm 8)."
  ^bytes [^bytes sig offset ^bytes msg hashes ^longs adrs]
  (let [digits (base-2b msg 0 lg-w len1)
        csum (bit-shift-left (reduce + (map #(- (dec w) (long %)) digits)) 4)
        csum-digits (base-2b (byte-array [(unchecked-byte (bit-shift-right csum 8)) (unchecked-byte csum)])
                             0 lg-w len2)
        digits (long-array (concat digits csum-digits))
        nodes (java.io.ByteArrayOutputStream.)]
    (dotimes [i len]
      (aset adrs 4 (long i))
      (let [^bytes end (loop [j (aget digits i) tmp (slice sig (+ (long offset) (* i n)) n)]
                         (if (< j (dec w))
                           (do (aset adrs 5 j)
                               (recur (inc j) (f hashes adrs tmp)))
                           tmp))]
        (.write nodes end)))
    (let [pk-adrs (aclone adrs)]
      (set-type-and-clear! pk-adrs wots-pk)
      (aset pk-adrs 3 (aget adrs 3))
      (t-l hashes pk-adrs (.toByteArray nodes)))))

(defn- climb
  "The root reached from node at leaf index idx through the `height`
   authentication nodes at `offset` of sig, adrs set to the tree's type
   (FIPS 205 Algorithms 11 and 17)."
  ^bytes [^bytes node idx ^bytes sig offset height hashes ^longs adrs]
  (loop [j 0 node node]
    (if (< j height)
      (let [auth (slice sig (+ offset (* j n)) n)
            index (aget adrs 5)]
        (aset adrs 4 (inc j))
        (if (even? (bit-shift-right idx j))
          (do (aset adrs 5 (quot index 2))
              (recur (inc j) (t-l hashes adrs node auth)))
          (do (aset adrs 5 (quot (dec index) 2))
              (recur (inc j) (t-l hashes adrs auth node)))))
      node)))

(defn- xmss-pk-from-sig
  "The XMSS root that the signature at `offset` of sig over the n-byte
   message msg yields for leaf idx (FIPS 205 Algorithm 11)."
  ^bytes [idx ^bytes sig offset ^bytes msg hashes ^longs adrs]
  (set-type-and-clear! adrs wots-hash)
  (aset adrs 3 (long idx))
  (let [leaf (wots-pk-from-sig sig offset msg hashes adrs)]
    (set-type-and-clear! adrs tree)
    (aset adrs 5 (long idx))
    (climb leaf idx sig (+ offset (* len n)) h-prime hashes adrs)))

(defn- ht-verify
  "Whether the hypertree signature at `offset` of sig over the n-byte
   message msg leads to root (FIPS 205 Algorithm 13)."
  [^bytes msg ^bytes sig offset hashes idx-tree idx-leaf ^bytes root]
  (let [adrs (long-array 6)
        xmss-bytes (* (+ len h-prime) n)]
    (loop [j 0 node msg idx-tree (long idx-tree) idx-leaf (long idx-leaf)]
      (if (< j layers)
        (do (aset adrs 0 j)
            (aset adrs 1 idx-tree)
            (let [node (xmss-pk-from-sig idx-leaf sig (+ offset (* j xmss-bytes)) node hashes adrs)]
              (recur (inc j) node
                     (unsigned-bit-shift-right idx-tree h-prime)
                     (bit-and idx-tree (dec (bit-shift-left 1 h-prime))))))
        (MessageDigest/isEqual ^bytes node root)))))

(defn- fors-pk-from-sig
  "The FORS public key that the signature at `offset` of sig over the
   message digest md yields (FIPS 205 Algorithm 17)."
  ^bytes [^bytes sig offset ^bytes md hashes ^longs adrs]
  (let [^longs indices (base-2b md 0 a k)
        roots (java.io.ByteArrayOutputStream.)]
    (dotimes [i k]
      (let [at (+ offset (* i (inc a) n))
            idx (aget indices i)]
        (aset adrs 4 0)
        (aset adrs 5 (+ (bit-shift-left i a) idx))
        (let [^bytes root (climb (f hashes adrs (slice sig at n)) idx sig (+ at n) a hashes adrs)]
          (.write roots root))))
    (let [pk-adrs (aclone adrs)]
      (set-type-and-clear! pk-adrs fors-roots)
      (aset pk-adrs 3 (aget adrs 3))
      (t-l hashes pk-adrs (.toByteArray roots)))))

(defn- verify-internal
  "Whether sig is the SLH-DSA-SHA2-256s signature by pk over the
   formatted message m' (FIPS 205 Algorithm 20)."
  [^bytes pk ^bytes m' ^bytes sig]
  (let [seed (slice pk 0 n)
        root (slice pk n n)
        r (slice sig 0 n)
        dig (h-msg r seed root m')
        md-bytes (quot (+ (* k a) 7) 8)
        tree-bytes (quot (+ (- (* h-prime layers) h-prime) 7) 8)
        leaf-bytes (quot (+ h-prime 7) 8)
        be (fn [^long from ^long count]
             (reduce (fn [^long acc ^long i] (bit-or (bit-shift-left acc 8) (bit-and 0xff (aget dig (+ from i)))))
                     0 (range count)))
        idx-tree (bit-and (long (be md-bytes tree-bytes))
                          (dec (bit-shift-left 1 (- (* h-prime layers) h-prime))))
        idx-leaf (bit-and (long (be (+ md-bytes tree-bytes) leaf-bytes))
                          (dec (bit-shift-left 1 h-prime)))
        adrs (long-array 6)]
    (aset adrs 1 idx-tree)
    (set-type-and-clear! adrs fors-tree)
    (aset adrs 3 idx-leaf)
    (let [hashes (seeded seed)
          fors-pk (fors-pk-from-sig sig n (slice dig 0 md-bytes) hashes adrs)]
      (ht-verify fors-pk sig (+ n (* k (inc a) n)) hashes idx-tree idx-leaf root))))

(defn verify-sha2-256s
  "Whether `signature` is an SLH-DSA-SHA2-256s signature in pure mode by
   the 64-byte `public-key` over `message` under the context string
   `ctx`, all byte arrays, ctx of at most 255 bytes (FIPS 205 Algorithm
   24). False for every malformed input."
  [public-key ctx message signature]
  (boolean
   (when (and (bytes? public-key) (= public-key-bytes (alength ^bytes public-key))
              (bytes? signature) (= signature-bytes (alength ^bytes signature))
              (bytes? ctx) (<= (alength ^bytes ctx) 255)
              (bytes? message))
     (let [^bytes ctx ctx
           ^bytes message message
           m' (byte-array (+ 2 (alength ctx) (alength message)))]
       (aset m' 1 (unchecked-byte (alength ctx)))
       (System/arraycopy ctx 0 m' 2 (alength ctx))
       (System/arraycopy message 0 m' (+ 2 (alength ctx)) (alength message))
       (try
         (verify-internal public-key m' signature)
         ;; Every input of the right sizes is decodable, so this guards
         ;; only the fail-closed contract against a defect.
         (catch Exception _ false))))))
