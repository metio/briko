;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite.libcrypto
  "Verifies the ECDSA P-384 half of briko.composite on the host's OpenSSL
   libcrypto, 3.0 or later, in this process. Requires the foreign
   function API (Java 22 or later) and is reached only through
   briko.composite, never under babashka, which has no such API.

   `selection` decides once per process whether libcrypto is used. It
   opens the exact soname libcrypto.so.3, on Linux only: darwin has no
   such library, and its own libcrypto.dylib aborts a process that loads
   it. Every failure on
   the way, known answers included, selects the JDK, so `verify` runs only
   on a library that answered correctly in this process.

   Loading this namespace opens no library and makes no downcall, so a
   native image may initialise it where it is built. The image registers
   the downcalls through the reachability-metadata.json briko ships under
   META-INF/native-image."
  (:import (java.lang.foreign AddressLayout Arena FunctionDescriptor Linker Linker$Option MemoryLayout
                              MemorySegment SymbolLookup ValueLayout ValueLayout$OfByte)
           (java.lang.invoke MethodHandle)
           (java.util HexFormat List)))

(set! *warn-on-reflection* true)

(def ^:private soname "libcrypto.so.3")

(def ^:private oldest-version
  "OpenSSL 3.0.0 as OpenSSL_version_num reports it."
  0x30000000)

(def ^:private point-at-infinity
  "The error code of ERR_LIB_EC (16) with EC_R_POINT_AT_INFINITY (106)."
  0x0800006A)

(def ^:private spki-header
  "A P-384 SubjectPublicKeyInfo up to its 97-byte uncompressed point, in
   hex."
  "3076301006072a8648ce3d020106052b81040022036200")

(def ^:private functions
  "The libcrypto functions used, each with its C name, return type and
   parameter types. reachability-metadata.json registers the same types."
  {:version-num        ["OpenSSL_version_num" :long []]
   :peek-error         ["ERR_peek_error" :long []]
   :clear-error        ["ERR_clear_error" :void []]
   :decode-key         ["d2i_PUBKEY_ex" :pointer [:pointer :pointer :long :pointer :pointer]]
   :new-context        ["EVP_MD_CTX_new" :pointer []]
   :free-context       ["EVP_MD_CTX_free" :void [:pointer]]
   :free-key           ["EVP_PKEY_free" :void [:pointer]]
   :digest-verify-init ["EVP_DigestVerifyInit_ex" :int [:pointer :pointer :pointer :pointer :pointer :pointer :pointer]]
   :digest-verify      ["EVP_DigestVerify" :int [:pointer :pointer :long :pointer :long]]})

(defn- layout
  "The memory layout of a C type on the LP64 platforms OpenSSL's
   libcrypto.so.3 is built for."
  ^MemoryLayout [c-type]
  (case c-type
    :int ValueLayout/JAVA_INT
    :long ValueLayout/JAVA_LONG
    :pointer ValueLayout/ADDRESS))

(defn- descriptor
  "The function descriptor of a return type and parameter types."
  ^FunctionDescriptor [return-type parameter-types]
  (let [parameters (into-array MemoryLayout (map layout parameter-types))]
    (if (= :void return-type)
      (FunctionDescriptor/ofVoid parameters)
      (FunctionDescriptor/of (layout return-type) parameters))))

(defn- bind
  "The functions of `functions` found through lookup, as Clojure functions
   by keyword, or nil when one is missing."
  [^SymbolLookup lookup]
  (let [linker (Linker/nativeLinker)
        found (into {}
                    (map (fn [[k [c-name]]] [k (.orElse (.find lookup ^String c-name) nil)]))
                    functions)]
    (when (every? some? (vals found))
      (into {}
            (map (fn [[k [_ return-type parameter-types]]]
                   (let [^MethodHandle mh (.downcallHandle linker
                                                           ^MemorySegment (get found k)
                                                           (descriptor return-type parameter-types)
                                                           ^"[Ljava.lang.foreign.Linker$Option;"
                                                           (into-array Linker$Option []))]
                     [k (fn [& args] (.invokeWithArguments mh ^List (vec args)))])))
            functions))))

;; Verification

(defn- null
  "The C null pointer."
  ^MemorySegment []
  MemorySegment/NULL)

(defn- null?
  "Whether p is the C null pointer."
  [^MemorySegment p]
  (zero? (.address p)))

(defn- unhex
  "The bytes of the hex text s."
  ^bytes [^String s]
  (.parseHex (HexFormat/of) s))

(defn- fail!
  "Throws the ::briko.composite/backend refusal of a libcrypto function
   that failed for a reason that says nothing about the signature."
  [c-name data]
  (throw (ex-info (str "libcrypto failed in " c-name)
                  (assoc data :type :briko.composite/backend :backend :libcrypto :function c-name))))

(defn- copy-in
  "A copy of the bytes of b in arena."
  ^MemorySegment [^Arena arena ^bytes b]
  (.allocateFrom arena ^ValueLayout$OfByte ValueLayout/JAVA_BYTE b))

(defn- verdict
  "The answer of EVP_DigestVerify for the initialised context ctx.

   A signature whose verification point is infinity is invalid, and the
   holder of the key can make one, but OpenSSL reports it as -1 like an
   internal error, so the reason in the error queue tells the two apart.
   The queue belongs to the native thread, and a virtual thread that
   blocks may continue on another, so nothing that could block stands
   between the three calls."
  [{:keys [clear-error digest-verify peek-error]} ctx sig sig-length m' m'-length]
  (clear-error)
  (let [result (long (digest-verify ctx sig sig-length m' m'-length))
        error (if (neg? result) (long (peek-error)) 0)]
    (cond
      (= 1 result) true
      (or (zero? result) (= (long point-at-infinity) error)) false
      :else (fail! "EVP_DigestVerify" {:result result :error error}))))

(defn- verify-with-key
  "`verify` over the decoded public key `pkey`."
  [{:keys [new-context free-context digest-verify-init] :as calls} ^Arena arena pkey ^bytes m' ^bytes sig]
  (let [ctx (new-context)]
    (when (null? ctx)
      (fail! "EVP_MD_CTX_new" {}))
    (try
      (let [sha384 (.allocateFrom arena "SHA384")
            sig-in (copy-in arena sig)
            m'-in (copy-in arena m')
            result (long (digest-verify-init ctx (null) sha384 (null) (null) pkey (null)))]
        (when-not (= 1 result)
          (fail! "EVP_DigestVerifyInit_ex" {:result result}))
        (verdict calls ctx sig-in (long (alength sig)) m'-in (long (alength m'))))
      (finally (free-context ctx)))))

(defn- verify-with
  "`verify` through calls, the functions of `bind`."
  [{:keys [decode-key free-key clear-error] :as calls} ^bytes q ^bytes m' ^bytes sig]
  (with-open [arena (Arena/ofConfined)]
    (let [header (unhex spki-header)
          spki (byte-array (+ (alength header) (alength q)))
          _ (System/arraycopy header 0 spki 0 (alength header))
          _ (System/arraycopy q 0 spki (alength header) (alength q))
          ;; d2i functions take a pointer to the input pointer and advance it
          cursor (.allocateFrom arena ^AddressLayout ValueLayout/ADDRESS (copy-in arena spki))]
      (try
        (let [pkey (decode-key (null) cursor (long (alength spki)) (null) (null))]
          (if (null? pkey)
            false
            (try
              (verify-with-key calls arena pkey m' sig)
              (finally (free-key pkey)))))
        (finally (clear-error))))))

;; Selection

(def ^:private known-answers
  "Signatures by one throwaway key over one message, in hex, with the
   answers a correct library gives. The infinity signature is
   r = -e/d mod n and s = 1, for which u1*G + u2*Q is the point at
   infinity."
  (let [q (str "0450c353b553cc23efeb10eac233f40a46c928e02772f11cb6ecf399f7c87750819d426832d94de4f014f3cc20d6814c"
               "aac27399ed45a27f98d46f497001d68ef8dacea9d7e609095e26acf5f51cb59c449de6fed683c4628defe5a6e0dd57df"
               "31")
        ;; "briko.composite.libcrypto probe", then with its first byte changed
        m' "6272696b6f2e636f6d706f736974652e6c696263727970746f2070726f6265"
        tampered (str "63" (subs m' 2))
        sig (str "3065023100dbcedc4f3c2ec160e3d4caff0c8a634e38028d5d53dab063cc38dff10559b80397f4bc69ac5d0f418cba8f"
                 "e4972111b0023033bffb38213890fecd8ab5e078200f12c61bbd71aabe4f23f07a09ec3b7cc7d673e586af78465d452d"
                 "c7f17aed2247a7")
        infinity (str "30350230285e8ad3a8029848091bbe5f266d95468b70f5995143ceb96def64e06c74be74f92c32ce27b11f4558b3a9a0"
                      "09811d7b020101")]
    [{:name :valid :q q :m' m' :sig sig :answer true}
     {:name :tampered :q q :m' tampered :sig sig :answer false}
     {:name :infinity :q q :m' m' :sig infinity :answer false}]))

(defn- answers-correctly?
  "Whether verification through calls gives every known answer. A refusal
   of the library is a wrong answer."
  [calls]
  (try
    (every? (fn [{:keys [q m' sig answer]}]
              (= answer (verify-with calls (unhex q) (unhex m') (unhex sig))))
            known-answers)
    (catch Exception _ false)))

(defn- version-text
  "The major.minor.patch text of an OpenSSL_version_num of 3.0 or later."
  [n]
  (let [n (long n)]
    (str (bit-shift-right n 28) "."
         (bit-and 0xff (bit-shift-right n 20)) "."
         (bit-and 0xff (bit-shift-right n 4)))))

(defn- jdk
  "The state in which the JDK verifies, for reason."
  [reason]
  {:selection {:verifier :jdk :reason reason}})

(defn- judge
  "The state calls lead to: libcrypto when it is new enough and gives the
   known answers."
  [calls]
  (let [version (long ((:version-num calls)))]
    (cond
      (< version (long oldest-version)) (jdk :old-version)
      (not (answers-correctly? calls)) (jdk :probe-failed)
      :else {:selection {:verifier :libcrypto :version (version-text version)}
             :calls calls})))

(defn- native-access?
  "Whether our code may make restricted calls without a warning."
  []
  (.isNativeAccessEnabled (.getModule (class native-access?))))

(defn- open-library
  "The symbols of the host's libcrypto, or nil when it cannot be loaded."
  []
  (try
    (SymbolLookup/libraryLookup ^String soname (Arena/global))
    (catch IllegalArgumentException _ nil)))

(defn- decide
  "The state of this process, from the first step that fails."
  []
  (try
    (cond
      (not= "Linux" (System/getProperty "os.name")) (jdk :not-linux)
      (not (native-access?)) (jdk :no-native-access)
      :else (if-let [lookup (open-library)]
              (if-let [calls (bind lookup)]
                (judge calls)
                (jdk :missing-symbol))
              (jdk :no-library)))
    ;; A native image without the registered downcalls fails with an Error,
    ;; and every failure means the JDK verifies.
    #_{:splint/disable [lint/catch-throwable]}
    (catch Throwable _ (jdk :failed))))

(def ^:private state
  "What `decide` found, once per process."
  (delay (decide)))

(defn selection
  "Which implementation verifies in this process, decided on the first
   call: {:verifier :libcrypto :version \"3.0.20\"}, or {:verifier :jdk
   :reason r} with r one of :not-linux, :no-native-access, :no-library,
   :missing-symbol, :old-version, :probe-failed (a known answer came out
   wrong) and :failed."
  []
  (:selection @state))

(defn verify
  "Whether sig, an Ecdsa-Sig-Value in exact DER with r and s in [1, n-1],
   is the ECDSA signature with SHA-384 over m' by the uncompressed P-384
   point q. A point libcrypto refuses, such as one off the curve, answers
   false. Throws an ex-info of :type :briko.composite/backend when
   libcrypto fails for a reason that says nothing about the signature.
   Only for a process whose `selection` is :libcrypto."
  [q m' sig]
  (let [{:keys [calls]} @state]
    (when-not calls
      (fail! soname (selection)))
    (verify-with calls q m' sig)))
