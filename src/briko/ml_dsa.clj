;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ml-dsa
  "Verification of FIPS 204 ML-DSA-87 signatures in pure mode under a
   context string, in Clojure alone, so babashka and the JVM run the same
   code without BouncyCastle or an openssl program.

   Only verification is here: it reads public data alone, so it needs no
   constant-time care, and signing stays with the backends of
   briko.composite. SHAKE128 and SHAKE256 are implemented here because
   the JDK's SHAKE digests have a fixed output length, and ExpandA and
   SampleInBall read as many bytes as their rejection sampling takes.

   `verify-87` fails closed: bytes in, a boolean out, false for every
   malformed input and never an exception."
  (:import (java.math BigInteger)
           (java.security MessageDigest)
           (java.util Arrays)))

(set! *warn-on-reflection* true)

;; Keccak-f[1600] and the SHAKE sponges (FIPS 202)

(def ^:private round-constants
  (long-array
   (map #(.longValue (BigInteger. ^String % 16))
        ["0000000000000001" "0000000000008082" "800000000000808a" "8000000080008000"
         "000000000000808b" "0000000080000001" "8000000080008081" "8000000000008009"
         "000000000000008a" "0000000000000088" "0000000080008009" "000000008000000a"
         "000000008000808b" "800000000000008b" "8000000000008089" "8000000000008003"
         "8000000000008002" "8000000000000080" "000000000000800a" "800000008000000a"
         "8000000080008081" "8000000000008080" "0000000080000001" "8000000080008008"])))

(def ^:private rotations
  "The rotation offset of lane x + 5y."
  [0 1 62 28 27 36 44 6 55 20 3 10 43 25 39 41 45 15 21 8 18 2 61 56 14])

(defmacro ^:private keccak-rounds
  "The 24 rounds of Keccak-f[1600] over the lanes of the long array `a`,
   unrolled into straight-line code on 25 locals: babashka interprets
   array indexing and loops slowly, and this keeps the sponge fast enough
   for ExpandA there."
  [a rc]
  (let [rot (fn [v n] (if (zero? n)
                        v
                        `(bit-or (bit-shift-left ~v ~n) (unsigned-bit-shift-right ~v ~(- 64 n)))))
        lane (vec (for [i (range 25)] (symbol (str "a" i))))
        c (vec (for [x (range 5)] (symbol (str "c" x))))
        dd (vec (for [x (range 5)] (symbol (str "d" x))))
        b (vec (for [i (range 25)] (symbol (str "b" i))))
        round (gensym "round")
        ;; π: lane x + 5y moves to y + 5(2x + 3y mod 5)
        b-of (into {} (for [x (range 5) y (range 5)]
                        [(+ y (* 5 (rem (+ (* 2 x) (* 3 y)) 5))) [x (+ x (* 5 y))]]))]
    `(let [~@(mapcat (fn [i s] [s `(aget ~a ~i)]) (range 25) lane)]
       (loop [~round 0 ~@(mapcat (fn [s] [s s]) lane)]
         (if (< ~round 24)
           (let [~@(mapcat (fn [x s] [s `(bit-xor ~@(for [y (range 5)] (lane (+ x (* 5 y)))))])
                           (range 5) c)
                 ~@(mapcat (fn [x s] [s `(bit-xor ~(c (rem (+ x 4) 5)) ~(rot (c (rem (inc x) 5)) 1))])
                           (range 5) dd)
                 ~@(mapcat (fn [j s]
                             (let [[x i] (b-of j)
                                   t (gensym "t")]
                               [t `(bit-xor ~(lane i) ~(dd x))
                                s (rot t (rotations i))]))
                           (range 25) b)]
             (recur (inc ~round)
                    ~@(for [y (range 5) x (range 5)]
                        (let [row (* 5 y)
                              chi `(bit-xor ~(b (+ x row))
                                            (bit-and (bit-not ~(b (+ (rem (inc x) 5) row)))
                                                     ~(b (+ (rem (+ x 2) 5) row))))]
                          (if (= 0 x y) `(bit-xor ~chi (aget ~rc ~round)) chi)))))
           (do ~@(map (fn [i s] `(aset ~a ~i ~s)) (range 25) lane)
               ~a))))))

(defn- keccak-f!
  "Applies the 24 rounds of Keccak-f[1600] to the 25 lanes of a."
  [^longs a]
  (let [^longs rc round-constants]
    (keccak-rounds a rc)))

(defn- shake
  "A source of the output of the SHAKE sponge of `rate` bytes over the
   byte arrays of `inputs`: each call of the function it returns gives the
   next n bytes."
  [rate & inputs]
  (let [rate (long rate)
        ^bytes input (let [out (java.io.ByteArrayOutputStream.)]
                       (doseq [^bytes p inputs] (.write out p 0 (alength p)))
                       (.toByteArray out))
        len (alength input)
        padded (byte-array (* rate (inc (quot len rate))))
        state (long-array 25)
        lanes (quot rate 8)
        position (volatile! 0)]
    (System/arraycopy input 0 padded 0 len)
    (aset padded len (unchecked-byte (bit-xor (aget padded len) 0x1f)))
    (let [last-byte (dec (alength padded))]
      (aset padded last-byte (unchecked-byte (bit-xor (aget padded last-byte) 0x80))))
    (loop [block 0]
      (when (< block (alength padded))
        (dotimes [i lanes]
          (let [at (+ block (* 8 i))
                lane (loop [j 7 acc 0]
                       (if (neg? j)
                         acc
                         (recur (dec j) (bit-or (bit-shift-left acc 8)
                                                (bit-and 0xff (aget padded (+ at j)))))))]
            (aset state i (bit-xor (aget state i) (long lane)))))
        (keccak-f! state)
        (recur (+ block rate))))
    (let [block (byte-array rate)
          fill! (fn []
                  (dotimes [i lanes]
                    (let [lane (aget state i)
                          at (* 8 i)]
                      (dotimes [j 8]
                        (aset block (+ at j) (unchecked-byte (unsigned-bit-shift-right lane (* 8 j))))))))]
      (fill!)
      (fn squeeze [n]
        (let [n (long n)
              out (byte-array n)]
          (loop [i 0]
            (when (< i n)
              (when (= rate (long @position))
                (keccak-f! state)
                (fill!)
                (vreset! position 0))
              (let [p (long @position)
                    take (min (- rate p) (- n i))]
                (System/arraycopy block p out i take)
                (vreset! position (+ p take))
                (recur (+ i take)))))
          out)))))

(defn- shake128
  "A SHAKE128 output source over inputs."
  [& inputs]
  (apply shake 168 inputs))

(defn- shake256
  "The first n bytes of SHAKE256 over inputs."
  ^bytes [n & inputs]
  ((apply shake 136 inputs) n))

;; ML-DSA-87 (FIPS 204, Table 1)

(def ^:private ^:const q 8380417)
(def ^:private ^:const k 8)
(def ^:private ^:const l 7)
(def ^:private ^:const d 13)
(def ^:private ^:const tau 60)
(def ^:private ^:const gamma1 524288)
(def ^:private ^:const gamma2 261888)
(def ^:private ^:const beta 120)
(def ^:private ^:const omega 75)
(def ^:private ^:const c-tilde-bytes 64)

(def public-key-bytes
  "The size of an ML-DSA-87 public key: ρ and the 10-bit t1 of k
   polynomials."
  (+ 32 (* k 320)))

(def signature-bytes
  "The size of an ML-DSA-87 signature: c̃, the 20-bit z of l polynomials,
   and the ω + k bytes of the hint."
  (+ c-tilde-bytes (* l 640) omega k))

(defmacro ^:private mod-q
  "x reduced into [0, q), inline because babashka calls a function
   slowly. babashka resolves Math/floorMod of two longs to an overload
   that truncates, so the remainder is corrected by hand."
  [x]
  `(long (let [r# (rem ~x q)]
           (if (neg? r#) (+ r# q) r#))))

(def ^:private zetas
  "ζ^brv8(i) mod q for i from 0 to 255, ζ = 1753."
  (long-array
   (for [i (range 256)]
     (let [brv (reduce (fn [acc bit] (bit-or acc (bit-shift-left (bit-and 1 (bit-shift-right i bit)) (- 7 bit))))
                       0 (range 8))]
       (.longValue (.modPow (BigInteger/valueOf 1753) (BigInteger/valueOf brv) (BigInteger/valueOf q)))))))

(defn- ntt!
  "The number-theoretic transform of the 256 coefficients of w, in place
   (FIPS 204 Algorithm 41)."
  ^longs [^longs w]
  (let [^longs z zetas]
    (loop [len 128 m 0]
      (when (pos? len)
        (let [m (long (loop [start 0 m m]
                        (if (< start 256)
                          (let [m (inc m)
                                zeta (aget z m)]
                            (dotimes [i len]
                              (let [j (+ start i)
                                    t (mod-q (* zeta (aget w (+ j len))))]
                                (aset w (+ j len) (mod-q (- (aget w j) t)))
                                (aset w j (mod-q (+ (aget w j) t)))))
                            (recur (+ start (* 2 len)) m))
                          m)))]
          (recur (quot len 2) m))))
    w))

(defn- ntt-inverse!
  "The inverse of `ntt!`, in place (FIPS 204 Algorithm 42)."
  ^longs [^longs w]
  (let [^longs z zetas]
    (loop [len 1 m 256]
      (when (< len 256)
        (let [m (long (loop [start 0 m m]
                        (if (< start 256)
                          (let [m (dec m)
                                zeta (- q (aget z m))]
                            (dotimes [i len]
                              (let [j (+ start i)
                                    t (aget w j)]
                                (aset w j (mod-q (+ t (aget w (+ j len)))))
                                (aset w (+ j len) (mod-q (* zeta (- t (aget w (+ j len))))))))
                            (recur (+ start (* 2 len)) m))
                          m)))]
          (recur (* 2 len) m))))
    (dotimes [j 256]
      (aset w j (mod-q (* 8347681 (aget w j)))))
    w))

(defn- unpack
  "The 256 coefficients of `bits` bits each, little-endian, that start at
   byte `offset` of b."
  ^longs [^bytes b ^long offset ^long bits]
  (let [out (long-array 256)
        mask (dec (bit-shift-left 1 bits))]
    (loop [i 0 at offset acc 0 n 0]
      (cond
        (= i 256) out
        (>= n bits) (do (aset out i (bit-and acc mask))
                        (recur (inc i) at (unsigned-bit-shift-right acc bits) (- n bits)))
        :else (recur i (inc at) (bit-or acc (bit-shift-left (bit-and 0xff (aget b at)) n)) (+ n 8))))))

(defn- rej-ntt-poly
  "A polynomial in the NTT domain sampled from SHAKE128 over seed
   (FIPS 204 Algorithm 30), read a block of 168 bytes at a time."
  ^longs [^bytes seed]
  (let [squeeze (shake128 seed)
        out (long-array 256)]
    (loop [i 0 ^bytes b (squeeze 168) at 0]
      (cond
        (= i 256) out
        (= at 168) (recur i (squeeze 168) 0)
        :else (let [c (bit-or (bit-and 0xff (aget b at))
                              (bit-shift-left (bit-and 0xff (aget b (inc at))) 8)
                              (bit-shift-left (bit-and 0x7f (aget b (+ at 2))) 16))]
                (if (< c q)
                  (do (aset out i c) (recur (inc i) b (+ at 3)))
                  (recur i b (+ at 3))))))))

(defn- sample-in-ball
  "The challenge polynomial of c̃, τ coefficients ±1 (FIPS 204 Algorithm
   29), its coefficients reduced mod q."
  ^longs [^bytes c-tilde]
  (let [squeeze (shake 136 c-tilde)
        ^bytes sign-bytes (squeeze 8)
        signs (loop [j 7 acc 0]
                (if (neg? j) acc (recur (dec j) (bit-or (bit-shift-left acc 8) (bit-and 0xff (aget sign-bytes j))))))
        c (long-array 256)]
    (dotimes [t tau]
      (let [i (+ (- 256 tau) t)
            j (long (loop []
                      (let [j (bit-and 0xff (aget ^bytes (squeeze 1) 0))]
                        (if (> j i) (recur) j))))]
        (aset c i (aget c j))
        (aset c j (long (if (zero? (bit-and 1 (unsigned-bit-shift-right signs t))) 1 (dec q))))))
    c))

(defn- hint
  "The k hint polynomials of the ω + k bytes of b at offset, or nil when
   they are no canonical encoding (FIPS 204 Algorithm 21)."
  [^bytes b ^long offset]
  (let [y #(bit-and 0xff (aget b (+ offset (long %))))
        h (vec (repeatedly k #(long-array 256)))]
    (loop [i 0 index 0]
      (if (< i k)
        (let [end (long (y (+ omega i)))]
          (when (and (<= index end) (<= end omega))
            (when-let [_ (loop [at index]
                           (cond
                             (= at end) true
                             (and (> at index) (>= (long (y (dec at))) (long (y at)))) false
                             :else (do (aset ^longs (h i) (long (y at)) 1) (recur (inc at)))))]
              (recur (inc i) end))))
        (when (every? #(zero? (long (y %))) (range index omega))
          h)))))

(defn- use-hint
  "The high bits of r, corrected by the hint bit h (FIPS 204 Algorithms
   36 and 40, γ2 = (q-1)/32)."
  ^long [^long h ^long r]
  (let [r0 (let [r0 (rem r (* 2 gamma2))] (if (> r0 gamma2) (- r0 (* 2 gamma2)) r0))
        [r1 r0] (if (= (- r r0) (dec q)) [0 (dec r0)] [(quot (- r r0) (* 2 gamma2)) r0])
        r1 (long r1)]
    (cond
      (zero? h) r1
      (pos? (long r0)) (bit-and 15 (inc r1))
      :else (bit-and 15 (dec r1)))))

(defn- verify-internal
  "Whether sig is the ML-DSA-87 signature by pk over the formatted
   message m' (FIPS 204 Algorithm 8)."
  [^bytes pk ^bytes m' ^bytes sig]
  (let [rho (Arrays/copyOfRange pk 0 32)
        c-tilde (Arrays/copyOfRange sig 0 (int c-tilde-bytes))
        z (mapv (fn [i]
                  (let [^longs v (unpack sig (+ c-tilde-bytes (* 640 (long i))) 20)]
                    (dotimes [j 256] (aset v j (long (- gamma1 (aget v j)))))
                    v))
                (range l))
        h (hint sig (+ c-tilde-bytes (* 640 l)))]
    (when (and h
               (every? (fn [^longs v] (every? #(< (Math/abs (long %)) (- gamma1 beta)) v)) z))
      (let [z-hat (mapv (fn [^longs v] (ntt! (amap v j _ (mod-q (aget v j))))) z)
            c-hat (ntt! (sample-in-ball c-tilde))
            tr (shake256 64 pk)
            mu (shake256 64 tr m')
            w1 (byte-array (* k 128))]
        (dotimes [r k]
          (let [^longs t1 (unpack pk (+ 32 (* 320 r)) 10)
                _ (dotimes [j 256] (aset t1 j (bit-shift-left (aget t1 j) d)))
                ^longs t1-hat (ntt! t1)
                ^longs acc (long-array 256)]
            (dotimes [s l]
              (let [^longs a (rej-ntt-poly (byte-array (concat rho [(unchecked-byte s) (unchecked-byte r)])))
                    ^longs zs (z-hat s)]
                (dotimes [j 256]
                  ;; seven products below 2^46 each stay far from overflow
                  (aset acc j (+ (aget acc j) (* (aget a j) (aget zs j)))))))
            (dotimes [j 256]
              (aset acc j (mod-q (- (aget acc j) (* (aget ^longs c-hat j) (aget t1-hat j))))))
            (ntt-inverse! acc)
            (let [^longs hr (h r)]
              (dotimes [j 128]
                (let [lo (use-hint (aget hr (* 2 j)) (aget acc (* 2 j)))
                      hi (use-hint (aget hr (inc (* 2 j))) (aget acc (inc (* 2 j))))]
                  (aset w1 (+ (* 128 r) j) (unchecked-byte (bit-or lo (bit-shift-left hi 4)))))))))
        (MessageDigest/isEqual c-tilde (shake256 c-tilde-bytes mu w1))))))

(defn verify-87
  "Whether `signature` is an ML-DSA-87 signature in pure mode by the raw
   2592-byte `public-key` over `message` under the context string `ctx`,
   all byte arrays, ctx of at most 255 bytes (FIPS 204 Algorithm 3).
   False for every malformed input."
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
