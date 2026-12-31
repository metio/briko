;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-signers-test
  "Signers lines and public key lines of composite keys, and composite
   signatures verified against them, in briko.composite.signers."
  (:require [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [briko.composite.signers :as signers]
            [briko.sshsig :as sshsig]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util Arrays Base64 Random)))

(def ^:private contexts
  #{"app-event" "app-process" "app-witness" "app-anchor"})

(defn- fake-key
  "A byte string shaped as a composite public key, seeded by `seed`: 2689
   bytes whose P-384 half starts with the uncompressed point tag. The
   parser judges the shape only, so it needs no real key."
  ^bytes [seed]
  (let [b (byte-array 2689)]
    (.nextBytes (Random. (long seed)) b)
    (aset b 2592 (byte 4))
    b))

(def ^:private ^"[B" pk-a (fake-key 1))
(def ^:private ^"[B" pk-b (fake-key 2))

(defn- b64 ^String [^bytes b] (.encodeToString (Base64/getEncoder) b))

(defn- line
  ([principal nss] (line principal nss pk-a))
  ([principal nss pk] (str principal " namespaces=\"" nss "\" mldsa87-p384 " (b64 pk))))

(defn- read-text [text] (signers/read-signers text contexts))

(defn- refusal
  "The ex-data of the refusal (f) throws, or nil."
  [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e (assoc (ex-data e) :message (ex-message e)))))

;; Names

(deftest principals-are-plain-names
  (doseq [s ["alice" "a" "alice@example.org" "ci.bot+1" "A_b-9"]]
    (is (signers/principal? s) s))
  (doseq [s [nil "" "alice,bob" "*" "al?ce" "!bob" "\"alice\"" "a b" "alice\n" :alice]]
    (is (not (signers/principal? s)) (pr-str s))))

(deftest namespaces-are-exact-names-of-at-most-255-characters
  (is (signers/namespace? "app-event"))
  (is (signers/namespace? (str/join (repeat 255 "a"))) "255 characters are one context string")
  (is (not (signers/namespace? (str/join (repeat 256 "a")))) "256 are more than RFC 10073 allows")
  (doseq [s [nil "" "app-*" "app?" "!app" "a,b" "a\"b" "a b" "[a]" "ä" :app-event]]
    (is (not (signers/namespace? s)) (pr-str s))))

(deftest the-context-set-is-checked
  (doseq [bad [nil #{} [] "app-event" {"app-event" true} #{"app-*"} #{""} #{"ok" 1}
               #{(str/join (repeat 256 "a"))}]]
    (testing (pr-str bad)
      (is (= ::signers/invalid-input (:type (refusal #(signers/read-signers "" bad)))))
      (is (= ::signers/invalid-input (:type (refusal #(signers/parse-line (line "alice" "app-event") bad)))))
      (is (= ::signers/invalid-input (:type (refusal #(signers/signers-line "alice" ["app-event"] pk-a bad)))))))
  (testing "any non-empty collection of namespaces will do"
    (is (= 1 (count (:signers (signers/read-signers (line "alice" "app-event") ["app-event"])))))
    (is (= 1 (count (:signers (signers/read-signers (line "alice" "app-event") '("app-event"))))))))

(deftest refusals-are-recognised
  (is (signers/refusal? (ex-info "x" {:type ::signers/invalid-input})))
  (is (not (signers/refusal? (ex-info "x" {:type ::composite/invalid-input}))))
  (is (not (signers/refusal? (Exception. "x")))))

;; Public key lines

(deftest a-public-key-line-round-trips
  (let [l (signers/public-key-line pk-a)]
    (is (str/starts-with? l "mldsa87-p384 "))
    (is (= 3601 (count l)) "the type, a space and 3588 base64 characters")
    (is (Arrays/equals pk-a (signers/parse-public-key-line l)))
    (is (Arrays/equals pk-a (signers/parse-public-key-line (str l " laptop 2026"))) "a comment is allowed")
    (is (= (str l " laptop") (signers/public-key-line pk-a "laptop")))))

(deftest public-key-line-refuses-what-is-not-a-key
  (doseq [pk [nil "key" (byte-array 2688) (byte-array 2690)
              (doto (aclone pk-a) (aset-byte 2592 (byte 2)))]]
    (is (= ::signers/invalid-input (:type (refusal #(signers/public-key-line pk)))) (pr-str (type pk))))
  (doseq [c ["" " " " laptop" "laptop " "lap\ntop" "lap\u0000top" :laptop]]
    (is (= ::signers/invalid-input (:type (refusal #(signers/public-key-line pk-a c)))) (pr-str c))))

(deftest malformed-public-key-lines-are-not-keys
  (let [good (b64 pk-a)
        compressed (b64 (doto (aclone pk-a) (aset-byte 2592 (byte 2))))]
    (doseq [s [nil "" "mldsa87-p384" (str "mldsa87-ed448 " good) (str "ssh-ed25519 " good)
               (str "mldsa87-p384 " (b64 (byte-array 2688))) (str "mldsa87-p384 " compressed)
               (str "mldsa87-p384 " (subs good 0 (dec (count good))) "B")
               (str "mldsa87-p384 " (subs good 0 (- (count good) 2)))
               (str "mldsa87-p384 " good "=")
               (str "mldsa87-p384 " (str/replace good #"\+" "-"))
               (str "mldsa87-p384 " good "\nalice ssh-ed25519 AAAA")
               (str "mldsa87-p384 " good "\u0000")
               (str "mldsa87-p384  " good)
               (str "MLDSA87-P384 " good)]]
      (is (nil? (signers/parse-public-key-line s)) (pr-str (some-> s (subs 0 (min 30 (count s)))))))))

(deftest decode-public-key-takes-the-boundary-sizes
  (is (Arrays/equals pk-a (signers/decode-public-key (b64 pk-a))))
  (doseq [n [0 1 96 97 2592 2593 2688 2690 4096]]
    (let [b (byte-array n)]
      (when (< 2592 n) (aset b 2592 (byte 4)))
      (is (nil? (signers/decode-public-key (b64 b))) n)))
  (is (nil? (signers/decode-public-key nil)))
  (is (nil? (signers/decode-public-key (.getBytes (b64 pk-a))))))

(deftest a-fingerprint-is-the-hex-sha256-of-the-raw-key
  (is (= (composite/fingerprint composite/mldsa87-ecdsa-p384-sha512 pk-a) (signers/fingerprint pk-a)))
  (is (re-matches #"[0-9a-f]{64}" (signers/fingerprint pk-a)))
  (is (not= (signers/fingerprint pk-a) (signers/fingerprint pk-b))))

;; Signers lines

(deftest a-signers-line-grants-exactly-its-namespaces
  (let [text (str (line "alice" "app-event,app-process") " alice@laptop\n")
        s (read-text text)
        [r] (:signers s)]
    (is (= {:principal "alice" :namespaces #{"app-event" "app-process"} :comment "alice@laptop" :line 1}
           (dissoc r :public-key :fingerprint)))
    (is (= (signers/fingerprint pk-a) (:fingerprint r)))
    (is (= [(seq pk-a)] (map seq (signers/keys-for s "alice" "app-event"))))
    (is (= [(seq pk-a)] (map seq (signers/keys-for s "alice" "app-process"))))
    (is (empty? (signers/keys-for s "alice" "app-witness")) "a namespace not listed is not granted")
    (is (empty? (signers/keys-for s "alice" "app-anchor")))
    (is (empty? (signers/keys-for s "alice" "other")) "a context outside the set is not granted")
    (is (empty? (signers/keys-for s "bob" "app-event")) "an unknown principal has no key")
    (is (empty? (signers/keys-for s "alic" "app-event")))
    (is (empty? (signers/keys-for (read-text "") "alice" "app-event")))
    (is (empty? (signers/keys-for (read-text nil) "alice" "app-event")))
    (is (= [r] (signers/signers-for s "alice" "app-event")))))

(deftest a-line-without-a-comment-has-a-nil-comment
  (is (nil? (:comment (signers/parse-line (line "alice" "app-event") contexts))))
  (is (nil? (:comment (signers/parse-line (str (line "alice" "app-event") "   ") contexts)))))

(deftest every-context-of-the-set-can-be-granted
  (doseq [c contexts]
    (is (= 1 (count (signers/keys-for (read-text (line "w" c)) "w" c))) c)))

(deftest the-context-set-decides-what-a-line-may-grant
  (let [l (line "alice" "app-event,other-event")]
    (testing "a namespace outside the caller's set breaks the whole line"
      (is (= ::signers/namespaces (:reason (signers/parse-line l contexts))))
      (is (str/includes? (:error (signers/parse-line l contexts)) "unknown namespace other-event")))
    (testing "the same line under a set holding both grants both"
      (is (= #{"app-event" "other-event"}
             (:namespaces (signers/parse-line l #{"app-event" "other-event"})))))
    (testing "two applications sharing one file each read their own lines"
      (let [text (str (line "alice" "app-event") "\n" (line "alice" "other-event" pk-b) "\n")
            app (signers/read-signers text #{"app-event"})
            other (signers/read-signers text #{"other-event"})]
        (is (= [1] (map :line (:signers app))))
        (is (= [2] (map :line (:errors app))))
        (is (= [2] (map :line (:signers other))))
        (is (= [1] (map :line (:errors other))))))))

(deftest namespace-patterns-are-refused
  (doseq [nss ["app-*" "*" "app-event,app-*" "app-even?" "!app-witness" "app-event,!app-witness"
               "app-[ew]vent" "app-event,*"]]
    (let [{:keys [errors] :as s} (read-text (line "alice" nss))]
      (is (empty? (:signers s)) nss)
      (is (= ::signers/namespaces (:reason (first errors))) nss)
      (is (str/includes? (:error (first errors)) "pattern") nss)
      (is (empty? (signers/keys-for s "alice" "app-event")) nss))))

(deftest malformed-namespace-lists-are-refused
  (doseq [[nss phrase] [["" "empty"]
                        ["app-event," "empty entry"]
                        [",app-event" "empty entry"]
                        ["app-event,,app-process" "empty entry"]
                        ["app-event,app-event" "twice"]
                        ["app-evnt" "unknown namespace app-evnt"]
                        ["git,file" "unknown namespaces git, file"]
                        ["app-event, app-process" "unknown namespace"]
                        ["APP-EVENT" "unknown namespace"]]]
    (let [{:keys [errors] :as s} (read-text (line "alice" nss))]
      (is (empty? (:signers s)) nss)
      (is (= ::signers/namespaces (:reason (first errors))) nss)
      (is (str/includes? (:error (first errors)) phrase) (str nss " -> " (:error (first errors)))))))

(deftest a-signers-line-takes-namespaces-and-no-other-option
  (let [k (b64 pk-a)]
    (doseq [l [(str "alice mldsa87-p384 " k)
               (str "alice namespaces=app-event mldsa87-p384 " k)
               (str "alice cert-authority,namespaces=\"app-event\" mldsa87-p384 " k)
               (str "alice namespaces=\"app-event\",valid-before=\"29990101\" mldsa87-p384 " k)
               (str "alice NAMESPACES=\"app-event\" mldsa87-p384 " k)
               "alice namespaces=\"app-event\" mldsa87-p384"]]
      (let [{:keys [errors] :as s} (read-text l)]
        (is (empty? (:signers s)) l)
        (is (= [::signers/malformed] (map :reason errors)) l)))))

(deftest a-signers-line-names-one-plain-principal
  (doseq [principal ["alice,bob" "*" "al?ce" "!bob" "\"alice\""]]
    (let [{:keys [errors] :as s} (read-text (line principal "app-event"))]
      (is (empty? (:signers s)) principal)
      (is (= ::signers/principal (:reason (first errors))) principal)
      (is (str/includes? (:error (first errors)) "principal") principal))))

(deftest a-signers-line-carries-one-valid-key
  (doseq [[l reason phrase]
          [[(str "alice namespaces=\"app-event\" mldsa87-ed448 " (b64 pk-a)) ::signers/key-type "unknown composite key type"]
           [(str "alice namespaces=\"app-event\" mldsa65-p256 " (b64 pk-a)) ::signers/key-type "unknown composite key type"]
           [(line "alice" "app-event" (byte-array 100)) ::signers/public-key "canonical base64"]
           [(line "alice" "app-event" (byte-array 2688)) ::signers/public-key "canonical base64"]
           [(line "alice" "app-event" (doto (aclone pk-a) (aset-byte 2592 (byte 3)))) ::signers/public-key "canonical base64"]
           [(str (line "alice" "app-event") "=") ::signers/public-key "canonical base64"]
           [(str (line "alice" "app-event") "\u0007") ::signers/control-character "control character"]
           [(str (line "alice" "app-event") " a\tcomment") ::signers/control-character "control character"]]]
    (let [{:keys [errors] :as s} (read-text l)]
      (is (empty? (:signers s)) phrase)
      (is (= reason (:reason (first errors))) phrase)
      (is (str/includes? (:error (first errors)) phrase) (:error (first errors))))))

(deftest a-key-named-twice-grants-nothing
  (testing "for two principals, so a second line cannot hand a key to somebody else"
    (let [text (str (line "alice" "app-event") "\n" (line "mallory" "app-event") "\n")
          {:keys [errors] :as s} (read-text text)]
      (is (empty? (:signers s)))
      (is (= [1 2] (map :line errors)))
      (is (= [::signers/duplicate ::signers/duplicate] (map :reason errors)))
      (is (str/includes? (:error (first errors)) "lines 1, 2"))
      (is (empty? (signers/keys-for s "alice" "app-event")))))
  (testing "for one principal, so a second line cannot widen the first"
    (let [s (read-text (str (line "alice" "app-event") "\n" (line "alice" "app-witness,app-anchor") "\n"))]
      (is (empty? (signers/keys-for s "alice" "app-event")))
      (is (empty? (signers/keys-for s "alice" "app-witness")))))
  (testing "a broken line naming the key does not void a good one"
    (let [s (read-text (str (line "alice" "app-event") "\n" (line "alice" "app-*") "\n"))]
      (is (= 1 (count (signers/keys-for s "alice" "app-event"))))))
  (testing "two keys for one principal both count"
    (let [s (read-text (str (line "alice" "app-event") "\n" (line "alice" "app-event" pk-b) "\n"))]
      (is (= 2 (count (signers/keys-for s "alice" "app-event")))))))

(deftest a-broken-line-leaves-the-others-standing
  (let [text (str "# the registry\n\n"
                  "seb namespaces=\"app-*\" ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIExample\n"
                  (line "alice" "app-*") "\n"
                  (line "bob" "app-event" pk-b) "\r\n")
        {:keys [errors] :as s} (read-text text)]
    (is (= ["bob"] (map :principal (:signers s))))
    (is (= [5] (map :line (:signers s))) "a CRLF line ending counts as a line ending")
    (is (= [4] (map :line errors)) "the OpenSSH line and the comment are not judged here")))

(deftest openssh-lines-are-not-signers-lines
  (doseq [l ["# mldsa87-p384 in a comment"
             "  # alice namespaces=\"app-event\" mldsa87-p384 AAAA"
             "seb namespaces=\"app-*\" ssh-ed25519 AAAAC3Nza mldsa87-p384 in the comment"
             "seb ssh-ed25519 AAAAC3Nza mldsa"
             "seb namespaces=\"mldsa\" ecdsa-sha2-nistp384 AAAAE2Vj"
             "seb sk-ssh-ed25519@openssh.com AAAA mldsa87-p384"
             "seb"
             ""
             nil]]
    (is (not (signers/composite-line? l)) (pr-str l))
    (is (nil? (signers/parse-line l contexts)) (pr-str l))))

(deftest signers-lines-are-skipped-by-the-sshsig-reader
  (is (nil? (sshsig/parse-signer-line (line "alice" "app-event"))))
  (is (= [] (sshsig/principals (line "alice" "app-event")))))

;; Printing

(deftest signers-line-writes-what-read-signers-reads-back
  (let [l (signers/signers-line "alice" ["app-process" "app-event"] pk-a contexts)
        [r] (:signers (read-text l))]
    (is (= (line "alice" "app-event,app-process") l) "namespaces are written sorted")
    (is (= #{"app-event" "app-process"} (:namespaces r)))
    (is (nil? (:comment r))))
  (let [l (signers/signers-line "alice" #{"app-event"} pk-a contexts "alice@laptop")]
    (is (= (str (line "alice" "app-event") " alice@laptop") l))
    (is (= "alice@laptop" (:comment (signers/parse-line l contexts))))))

(deftest signers-line-refuses-what-it-could-not-read-back
  (doseq [[principal nss pk comment argument]
          [["alice" [] pk-a nil :namespaces]
           ["alice" nil pk-a nil :namespaces]
           ["alice" "app-event" pk-a nil :namespaces]
           ["alice" {"app-event" 1} pk-a nil :namespaces]
           ["alice" ["app-*"] pk-a nil :namespaces]
           ["alice" ["app-event" "app-event"] pk-a nil :namespaces]
           ["alice" ["app-evnt"] pk-a nil :namespaces]
           ["alice" ["other-event"] pk-a nil :namespaces]
           ["alice" [""] pk-a nil :namespaces]
           ["alice" [:app-event] pk-a nil :namespaces]
           ["a b" ["app-event"] pk-a nil :principal]
           ["*" ["app-event"] pk-a nil :principal]
           [nil ["app-event"] pk-a nil :principal]
           ["alice" ["app-event"] (byte-array 2688) nil :public-key]
           ["alice" ["app-event"] nil nil :public-key]
           ["alice" ["app-event"] pk-a "two\nlines" :comment]
           ["alice" ["app-event"] pk-a "" :comment]]]
    (let [r (refusal #(signers/signers-line principal nss pk contexts comment))]
      (is (= ::signers/invalid-input (:type r)) (pr-str principal nss comment))
      (is (= argument (:argument r)) (pr-str principal nss comment)))))

;; Verification

(deftest a-granted-key-verifies-its-signatures-only-in-its-contexts
  (fx/each-backend
   (fn [backend]
     (testing (name backend)
       (let [o (fx/opts backend)
             {:keys [private-key public-key]} (composite/generate-key fx/scheme o)
             other (composite/generate-key fx/scheme o)
             m (.getBytes "an event" "UTF-8")
             sig (composite/sign fx/scheme private-key "app-event" m o)
             text (str (signers/signers-line "alice" ["app-event" "app-process"] (:public-key other) contexts) "\n"
                       (signers/signers-line "alice" ["app-event"] public-key contexts) "\n"
                       (signers/signers-line "bob" ["app-event"] (fake-key 3) contexts) "\n")
             s (read-text text)]
         (is (true? (signers/verify s "alice" "app-event" m sig o)))
         (is (= 2 (:line (signers/find-signer s "alice" "app-event" m sig o)))
             "the grant that verified is the one holding the signing key")
         (is (= (signers/fingerprint public-key) (:fingerprint (signers/find-signer s "alice" "app-event" m sig o))))
         (testing "the wrong context"
           (is (false? (signers/verify s "alice" "app-process" m sig o)) "signed under another context")
           (let [sig-p (composite/sign fx/scheme private-key "app-process" m o)]
             (is (false? (signers/verify s "alice" "app-process" m sig-p o))
                 "a valid signature under a context the line does not grant"))
           (is (false? (signers/verify s "alice" "other" m sig o)))
           (is (false? (signers/verify s "alice" nil m sig o)))
           (is (false? (signers/verify s "alice" (str/join (repeat 256 "a")) m sig o))))
         (testing "the wrong principal, message or signature"
           (is (false? (signers/verify s "bob" "app-event" m sig o)))
           (is (false? (signers/verify s "mallory" "app-event" m sig o)))
           (is (false? (signers/verify s "alice" "app-event" (.getBytes "another event" "UTF-8") sig o)))
           (is (false? (signers/verify s "alice" "app-event" m (fx/flip sig 10) o)))
           (is (false? (signers/verify s "alice" "app-event" m (fx/flip sig 4700) o)))
           (is (false? (signers/verify s "alice" "app-event" m nil o)))
           (is (false? (signers/verify s "alice" "app-event" nil sig o))))
         (testing "a key named twice verifies nothing"
           (let [dup (read-text (str text (signers/signers-line "mallory" ["app-event"] public-key contexts) "\n"))]
             (is (false? (signers/verify dup "alice" "app-event" m sig o)))
             (is (nil? (signers/find-signer dup "mallory" "app-event" m sig o))))))))))

;; Keys shared between files

(deftest a-key-in-two-applications-files-is-found-whatever-their-contexts
  (let [tik-text (str "# tik actors\n"
                      (line "claude" "tik-event" pk-a) "\n"
                      (line "seb" "tik-event" pk-b) "\n")
        kajero-text (str (line "claude" "kajero-revision,kajero-link" pk-a) "\n"
                         "alice ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl\n"
                         (line "other" "kajero-revision" (fake-key 3)) "\n")
        kajero-contexts #{"kajero-revision" "kajero-link"}]
    (testing "each reader alone grants the shared key, so it cannot see the reuse"
      (is (= 1 (count (filter #(= (signers/fingerprint pk-a) (:fingerprint %))
                              (:signers (signers/read-signers kajero-text kajero-contexts)))))))
    (testing "named-keys reads lines under no context set"
      (is (= {(signers/fingerprint pk-a) [2] (signers/fingerprint pk-b) [3]}
             (signers/named-keys tik-text))))
    (is (= [{:fingerprint (signers/fingerprint pk-a) :lines {:tik [2] :kajero [1]}}]
           (signers/shared-keys {:tik tik-text :kajero kajero-text})))
    (is (true? (signers/names-key? tik-text pk-a)))
    (is (false? (signers/names-key? tik-text (fake-key 3))))
    (is (= [] (signers/shared-keys {:tik tik-text :kajero (line "other" "kajero-revision" (fake-key 3))})))
    (is (= [] (signers/shared-keys {})))))

(deftest a-shared-key-counts-on-any-line-that-names-it
  (testing "a line another reader would refuse for its principal or namespaces"
    (is (= 1 (count (signers/shared-keys {:a (line "a*" "x-*" pk-a) :b (line "b" "" pk-a)})))))
  (testing "a key named twice in one file alone is that file's duplicate, not a shared key"
    (is (= [] (signers/shared-keys {:a (str (line "a" "x" pk-a) "\n" (line "b" "x" pk-a))}))))
  (testing "a key that does not decode is named nowhere"
    (let [bad (str "claude namespaces=\"x\" mldsa87-p384 " (subs (b64 pk-a) 1))]
      (is (= {} (signers/named-keys bad)))
      (is (= [] (signers/shared-keys {:a bad :b bad})))))
  (testing "comments and OpenSSH lines name no composite key"
    (is (= {} (signers/named-keys (str "# " (line "a" "x" pk-a) "\n\nalice ssh-ed25519 AAAA\n"))))))

(deftest a-principal-spelled-as-the-key-type-hides-no-key
  (let [text (line signers/key-type "app-event" pk-a)
        id (signers/fingerprint pk-a)]
    (is (= [id] (map :fingerprint (:signers (read-text text)))) "the reader grants the key")
    (is (= {id [1]} (signers/named-keys text)))
    (is (true? (signers/names-key? text pk-a)))
    (is (= [{:fingerprint id :lines {:a [1] :b [1]}}]
           (signers/shared-keys {:a text :b (line "bob" "other" pk-a)})))))

(deftest a-line-no-reader-grants-still-names-its-key
  (doseq [[what text] {"no namespaces option" (str "alice mldsa87-p384 " (b64 pk-a))
                       "another option" (str "alice valid-after=\"20260101\" namespaces=\"app-event\" mldsa87-p384 " (b64 pk-a))
                       "the key type inside a namespaces list with whitespace" (line "alice" "a mldsa87-p384 b" pk-a)
                       "no principal, and a comment that starts with mldsa" (str "mldsa87-p384 " (b64 pk-a) " mldsa-note")
                       "two keys, of which the first counts" (str "alice mldsa87-p384 " (b64 pk-a) " mldsa87-p384 " (b64 pk-b))}]
    (testing what
      (is (= [] (:signers (read-text text))))
      (is (= {(signers/fingerprint pk-a) [1]} (signers/named-keys text))))))

(deftest shared-keys-refuses-what-is-no-map-of-texts
  (doseq [bad [nil "text" ["a" "b"] {:a nil} {:a 1}]]
    (is (= ::signers/invalid-input (:type (refusal #(signers/shared-keys bad)))) (pr-str bad)))
  (is (= ::signers/invalid-input (:type (refusal #(signers/names-key? "" (byte-array 3)))))))
