;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite.signers
  "Signers lines for composite keys: the lines of an allowed-signers
   style file that grant an RFC 10073 id-MLDSA87-ECDSA-P384-SHA512 public
   key to one principal for an exact set of context strings, their public
   key lines, and verification of a composite signature against them.

   A signers line reads

     <principal> namespaces=\"<ctx>,<ctx>\" mldsa87-p384 <base64> [comment]

   and a public key line

     mldsa87-p384 <base64> [comment]

   The base64 is the canonical standard encoding of the 2689-byte raw
   public key, whose P-384 half must be an uncompressed point; one key has
   exactly one text. The principal is one plain name of letters, digits
   and `._@+-`, because in an allowed-signers line `*`, `?`, `!` and `,`
   are patterns that would grant other principals. Every namespace is
   listed exactly and must be one of the context strings the caller
   passes as `contexts`: a pattern such as `app-*` is refused, so a key
   gains a context only by naming it.

   The caller owns the context set. Each function that judges a line
   takes it as a parameter, a non-empty collection of namespace names
   (see `namespace?`), so two applications can share this format and
   still grant only their own contexts.

   A line that breaks any rule grants nothing, and a key named on more
   than one line grants nothing on any of them, so a later line can
   never widen or transfer what an earlier one granted. Lines that name
   no composite key, such as OpenSSH allowed-signers lines, comments and
   blank lines, are left alone: `parse-line` answers nil for them, and
   OpenSSH and briko.sshsig skip a composite line as a key they cannot
   read, so one file can serve both readers.

   Pure: strings in, data out. `verify` and `find-signer` reach
   briko.composite's ML-DSA backend; nothing else touches a file, a
   process or the clock. A caller error, such as a malformed context set,
   throws an ex-info whose :type is ::invalid-input; a line that breaks a
   rule is data, `{:error message :reason reason}` with a reason from
   `line-reasons`."
  (:require [briko.composite :as composite]
            [clojure.string :as str])
  (:import (java.nio.charset StandardCharsets)
           (java.util Base64)))

(set! *warn-on-reflection* true)

(def scheme
  "The composite a signers line names."
  composite/mldsa87-ecdsa-p384-sha512)

(def key-type
  "The key type token that names `scheme` in a signers line and in a
   public key line."
  "mldsa87-p384")

(def refusal-types
  "Every :type a refusal carries:
     ::invalid-input  a context set, principal, namespace list, public key
                      or comment a line could not carry exactly"
  #{::invalid-input})

(def line-reasons
  "Every :reason of a line that grants nothing:
     ::control-character  the line holds a control character
     ::malformed          not <principal> namespaces=\"…\" <type> <base64>
                          [comment], or another option beside namespaces
     ::principal          the principal is not one plain name
     ::namespaces         the namespace list is empty, holds a pattern, an
                          empty or repeated entry, or a namespace outside
                          the caller's context set
     ::key-type           a composite key type other than `key-type`
     ::public-key         the base64 is not one canonical public key
     ::duplicate          the key is named on another line too"
  #{::control-character ::malformed ::principal ::namespaces ::key-type ::public-key ::duplicate})

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- refuse!
  "Throws an ex-info carrying ::invalid-input as its :type beside `data`."
  [message data]
  (throw (ex-info message (assoc data :type ::invalid-input))))

(def ^:private control-character #"[\x00-\x1f\x7f]")

;; Names

(defn principal?
  "Whether `s` may stand as the principal of a signers line: one or more
   letters, digits and `._@+-`. In an allowed-signers line the principal
   field is a comma-separated list of patterns, so `*`, `?`, `,` and `!`
   would grant other principals, and whitespace or a quote would start
   the options field."
  [s]
  (boolean (and (string? s) (re-matches #"[A-Za-z0-9._@+-]+" s))))

(defn namespace?
  "Whether `s` may stand as a namespace, the context string a signature
   is made under: one to 255 letters, digits and `._@+-`. That leaves out
   the pattern characters `*?![]`, the list separator, quotes and
   whitespace, and keeps the context within the 255 bytes RFC 10073
   allows."
  [s]
  (boolean (and (string? s) (re-matches #"[A-Za-z0-9._@+-]{1,255}" s))))

(defn- check-contexts!
  "The context set `contexts` as a set of strings, or a refusal."
  [contexts]
  (when-not (and (coll? contexts) (not (map? contexts)) (seq contexts) (every? namespace? contexts))
    (refuse! "the contexts must be a non-empty collection of namespaces: 1 to 255 of A-Z a-z 0-9 . _ @ + -"
             {:argument :contexts}))
  (set contexts))

;; Public keys

(defn fingerprint
  "The lowercase hex SHA-256 of the raw composite public key `public-key`."
  ^String [public-key]
  (composite/fingerprint scheme public-key))

(defn- encode
  "The standard base64 text of the bytes b."
  ^String [^bytes b]
  (.encodeToString (Base64/getEncoder) b))

(defn- public-key?
  "Whether `pk` is a raw composite public key whose P-384 half is an
   uncompressed point."
  [pk]
  (and (bytes? pk)
       (= (long (:public-key-bytes scheme)) (alength ^bytes pk))
       (= 0x04 (aget ^bytes pk (int (get-in scheme [:mldsa :public-key-bytes]))))))

(defn decode-public-key
  "The composite public key whose canonical base64 is `b64`, or nil
   unless it is exactly one: 2689 bytes whose P-384 half is an
   uncompressed point, written as the one base64 text those bytes have."
  ^bytes [b64]
  (when (and (string? b64) (re-matches #"[A-Za-z0-9+/]+={0,2}" b64))
    (let [pk (try (.decode (Base64/getDecoder) ^String b64)
                  (catch IllegalArgumentException _ nil))]
      (when (and (public-key? pk) (= b64 (encode pk)))
        pk))))

(defn- check-public-key!
  "Refuses `pk` unless it is a raw composite public key."
  [pk]
  (when-not (public-key? pk)
    (refuse! (str "not an " (:name scheme) " public key: it must be "
                  (:public-key-bytes scheme) " bytes with an uncompressed P-384 point")
             {:argument :public-key
              :length (when (bytes? pk) (alength ^bytes pk))})))

(defn- check-comment!
  "Refuses a comment a line cannot carry as it is."
  [comment]
  (when-not (or (nil? comment)
                (and (string? comment)
                     (not (re-find control-character comment))
                     (= comment (str/trim comment))
                     (not (str/blank? comment))))
    (refuse! "a comment is a non-blank string without control characters or surrounding whitespace"
             {:argument :comment})))

(defn public-key-line
  "The public key line of the composite public key `public-key`,
   `mldsa87-p384 <base64>`, followed by `comment` when one is given."
  (^String [public-key] (public-key-line public-key nil))
  (^String [public-key comment]
   (check-public-key! public-key)
   (check-comment! comment)
   (cond-> (str key-type " " (encode public-key))
     comment (str " " comment))))

(defn parse-public-key-line
  "The composite public key of the public key line `s`, or nil when `s`
   is no such line: `mldsa87-p384 <base64>` with an optional comment, on
   one line without control characters."
  ^bytes [s]
  (when (and (string? s) (not (re-find control-character (str/trim s))))
    (let [[t b64] (str/split (str/trim s) #" " 3)]
      (when (= key-type t)
        (decode-public-key b64)))))

;; Signers lines

(defn- line-error
  "A line that grants nothing, for `reason`."
  [reason message]
  {:error message :reason reason})

(defn- check-namespaces
  "The namespaces of the quoted list `s` as a set, or the line error that
   says why it grants nothing under `contexts`."
  [s contexts]
  (let [names (str/split s #"," -1)
        unknown (remove contexts names)]
    (cond
      (str/blank? s) (line-error ::namespaces "the namespaces list is empty")
      (some #(re-find #"[*?!\[\]]" %) names)
      (line-error ::namespaces (str "namespaces=\"" s "\" holds a pattern; list each namespace exactly"))
      (some str/blank? names)
      (line-error ::namespaces (str "namespaces=\"" s "\" has an empty entry"))
      (not= (count names) (count (set names)))
      (line-error ::namespaces (str "namespaces=\"" s "\" names a namespace twice"))
      (seq unknown)
      (line-error ::namespaces (str "unknown namespace" (when (< 1 (count unknown)) "s") " "
                                    (str/join ", " unknown)
                                    "; one of " (str/join ", " (sort contexts))))
      :else {:namespaces (set names)})))

(def ^:private openssh-key-type
  "A key type token as OpenSSH reads one in an allowed-signers line."
  #"ssh-[a-z0-9]+|ecdsa-sha2-[a-z0-9]+|sk-[a-z0-9@.-]+|[a-z0-9@.-]+-cert-v01@openssh\.com")

(defn composite-line?
  "Whether the line `line` names a composite key, so `parse-line` judges
   it: the first key type token after the principal starts with `mldsa`.
   Every other line, an OpenSSH allowed-signers line, a comment or a
   blank line, is someone else's to read."
  [line]
  (let [[principal & more] (str/split (str/trim (str line)) #"\s+")]
    (boolean
     (and (seq principal)
          (not (str/starts-with? principal "#"))
          (some-> (some #(when (or (str/starts-with? % "mldsa") (re-matches openssh-key-type %)) %)
                        more)
                  (str/starts-with? "mldsa"))))))

(defn- parse-checked
  "`parse-line` under the checked context set `contexts`."
  [line contexts]
  (when (composite-line? line)
    (let [l (str/trim (str line))]
      (if (re-find control-character l)
        (line-error ::control-character "the line holds a control character")
        (if-let [[_ principal nss t b64 comment]
                 (re-matches #"(\S+)\s+namespaces=\"([^\"]*)\"\s+(\S+)\s+(\S+)(?:\s+(.*))?" l)]
          (let [{:keys [namespaces] :as checked} (check-namespaces nss contexts)
                pk (decode-public-key b64)]
            (cond
              (not (principal? principal))
              (line-error ::principal (str "the principal " (pr-str principal)
                                           " is not one plain name: letters, digits and ._@+- only"))
              (:error checked) checked
              (not= key-type t)
              (line-error ::key-type (str "unknown composite key type " t "; only " key-type " is read"))
              (nil? pk)
              (line-error ::public-key (str "not a " key-type " public key: it must be the canonical base64 of "
                                            (:public-key-bytes scheme) " bytes"))
              :else {:principal principal :namespaces namespaces :public-key pk
                     :fingerprint (fingerprint pk) :comment (some-> comment str/trim not-empty)}))
          (line-error ::malformed (str "a composite key line reads <principal> namespaces=\"<list>\" " key-type
                                       " <base64> [comment], with no other options")))))))

(defn parse-line
  "The composite key grant of the signers line `line` under the context
   set `contexts`: {:principal :namespaces :public-key :fingerprint
   :comment} when it grants one, {:error :reason} when it names a
   composite key and breaks a rule, and nil when it names none (a blank
   line, a comment, an OpenSSH key). :comment is nil without one."
  [line contexts]
  (parse-checked line (check-contexts! contexts)))

(defn read-signers
  "The composite key grants of the text `text` under the context set
   `contexts`: {:signers [grant …] :errors [{:line :error :reason} …]},
   each carrying its 1-based :line, both in file order. A key named on
   more than one line is an error on each of them, and none of those
   lines counts. Lines that name no composite key appear in neither."
  [text contexts]
  (let [contexts (check-contexts! contexts)
        parsed (keep-indexed (fn [i l] (some-> (parse-checked l contexts) (assoc :line (inc i))))
                             (str/split-lines (str text)))
        {good false bad true} (group-by #(contains? % :error) parsed)
        lines-by-key (group-by :fingerprint good)
        duplicate? #(< 1 (count (lines-by-key (:fingerprint %))))]
    {:signers (vec (remove duplicate? good))
     :errors (vec (sort-by :line
                           (concat (map #(select-keys % [:line :error :reason]) bad)
                                   (for [r good :when (duplicate? r)]
                                     {:line (:line r)
                                      :reason ::duplicate
                                      :error (str "the key " (subs (:fingerprint r) 0 16)
                                                  " is named on lines "
                                                  (str/join ", " (map :line (lines-by-key (:fingerprint r))))
                                                  "; a key is granted on one line only")}))))}))

(defn signers-for
  "The grants of `signers`, the result of `read-signers`, that give a key
   to `principal` for the context string `ctx`, in file order."
  [signers principal ctx]
  (filterv #(and (= principal (:principal %)) (contains? (:namespaces %) ctx))
           (:signers signers)))

(defn keys-for
  "The composite public keys `signers`, the result of `read-signers`,
   grants to `principal` for the context string `ctx`, in file order;
   empty for a principal or context no line grants."
  [signers principal ctx]
  (mapv :public-key (signers-for signers principal ctx)))

(defn signers-line
  "The signers line granting the composite public key `public-key` to
   `principal` for the namespaces `namespaces`, written sorted, followed
   by `comment` when one is given. Refuses with ::invalid-input what
   `parse-line` under `contexts` would not read back as exactly this
   grant: an empty or repeated namespace list, a namespace outside
   `contexts`, a principal that is not one plain name, a key that is not
   one, or a comment the line cannot carry."
  (^String [principal namespaces public-key contexts]
   (signers-line principal namespaces public-key contexts nil))
  (^String [principal namespaces public-key contexts comment]
   (let [contexts (check-contexts! contexts)
         listed (when (and (coll? namespaces) (not (map? namespaces))) (vec namespaces))
         nss (vec (sort (set listed)))]
     (when-not (and (seq nss) (= (count nss) (count listed)) (every? string? nss))
       (refuse! (str "list each namespace once, one or more of " (str/join ", " (sort contexts)))
                {:argument :namespaces}))
     (when-not (principal? principal)
       (refuse! (str "the principal " (pr-str principal) " is not one plain name: letters, digits and ._@+- only")
                {:argument :principal}))
     (check-public-key! public-key)
     (check-comment! comment)
     (let [line (str principal " namespaces=\"" (str/join "," nss) "\" " (public-key-line public-key comment))
           parsed (parse-checked line contexts)]
       (when (:error parsed)
         (refuse! (:error parsed) {:argument :namespaces :reason (:reason parsed)}))
       line))))

;; Keys shared between files

(defn- named-key
  "The fingerprint of the composite key the line `line` names, whatever
   its principal and namespaces, or nil when it names none that decodes:
   the first canonical base64 token right after a `key-type` token. A
   principal may itself be spelled `key-type`, so a `key-type` token that
   no key follows is passed over. On a line `parse-line` grants, this is
   the granted key."
  [line]
  (when (composite-line? line)
    (some->> (str/split (str/trim (str line)) #"\s+")
             (partition 2 1)
             (some (fn [[t b64]] (when (= key-type t) (decode-public-key b64))))
             fingerprint)))

(defn named-keys
  "Every composite key the text `text` names, as a map from fingerprint
   to the 1-based lines naming it, in file order. A line counts whatever
   its principal and namespaces, under no context set, so a key that a
   reader with other contexts would refuse still shows up. A line names
   the first key that decodes right after a `key-type` token, and none
   when no such key does."
  [text]
  (reduce (fn [m [i l]]
            (if-let [key-id (named-key l)]
              (update m key-id (fnil conj []) (inc i))
              m))
          {}
          (map-indexed vector (str/split-lines (str text)))))

(defn shared-keys
  "The composite keys named in more than one of `texts`, a map from a
   name the caller chooses for each file to its text. Each is
   {:fingerprint fingerprint :lines {name [line …]}}, holding every file that
   names the key with its 1-based lines, sorted by fingerprint; empty
   when every key belongs to one file.

   Each application reads its own signers file under its own contexts,
   where a key of another application's file is invisible, so the rule
   that every application has a dedicated key needs this check across
   the files: an application refuses to grant, or to generate, a key
   that another application's file names."
  [texts]
  (when-not (and (map? texts) (every? string? (vals texts)))
    (refuse! "the texts must be a map from a name to the text of a signers file"
             {:argument :texts}))
  (let [by-key (reduce-kv (fn [m nm text]
                            (reduce-kv (fn [m key-id lines] (assoc-in m [key-id nm] lines))
                                       m (named-keys text)))
                          {} texts)]
    (vec (for [[key-id lines] (sort-by key by-key)
               :when (< 1 (count lines))]
           {:fingerprint key-id :lines lines}))))

(defn names-key?
  "Whether the text `text` names the composite public key `public-key` on
   any line, whatever its principal and namespaces: the check a key
   generator makes against another application's signers file before
   granting a key of its own."
  [text public-key]
  (check-public-key! public-key)
  (contains? (named-keys text) (fingerprint public-key)))

;; Verification

(defn find-signer
  "The first grant of `signers`, the result of `read-signers`, whose key
   is granted to `principal` for the context string `ctx` and verifies
   `signature` over `message` (bytes) under `ctx`; nil when none does.
   `opts` goes to briko.composite/verify, which may name its ML-DSA
   :backend. Every malformed input answers nil, as briko.composite/verify
   answers false."
  ([signers principal ctx message signature]
   (find-signer signers principal ctx message signature nil))
  ([signers principal ctx message signature opts]
   (when (and (string? ctx) (<= (alength (.getBytes ^String ctx StandardCharsets/UTF_8)) 255))
     (some #(when (composite/verify scheme (:public-key %) ctx message signature opts) %)
           (signers-for signers principal ctx)))))

(defn verify
  "Whether a key `signers`, the result of `read-signers`, grants to
   `principal` for the context string `ctx` verifies `signature` over
   `message` under `ctx`. See `find-signer`."
  ([signers principal ctx message signature]
   (verify signers principal ctx message signature nil))
  ([signers principal ctx message signature opts]
   (some? (find-signer signers principal ctx message signature opts))))
