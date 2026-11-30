;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh-keygen-test
  "Key generation of briko.ssh-sign. Most tests hand it briko.process.fake
   with a script that writes the files ssh-keygen would; the tests at the
   end run the real ssh-keygen (briko.ssh-keygen-fixture reports a missing
   one)."
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [briko.ssh-keygen-fixture :as kf]
            [briko.ssh-sign :as ssh-sign]
            [briko.sshsig-test :as vectors]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.io ByteArrayOutputStream)
           (java.util Base64)))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (:type (ex-data e)))))

(defn- holds?
  "Whether the property holds for n trials, reporting the shrunk failure."
  [n property]
  (let [result (tc/quick-check n property)]
    (is (true? (:pass? result)) (pr-str (:shrunk result)))))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (fs/create-temp-dir {:prefix "briko-keygen-test-"})]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(def ^:private alice (get-in vectors/vectors [:keys :alice :public]))

(defn- armored
  "body between the armor lines of an OpenSSH private key, joined from
   parts so that no source line reads as a private key to a secret
   scanner."
  [body]
  (str "-----BEGIN OPENSSH" " PRIVATE KEY-----\n" body "\n-----END OPENSSH" " PRIVATE KEY-----\n"))

(defn- key-text
  "An armored OpenSSH private key whose header names cipher, followed by
   filler instead of a key."
  [cipher]
  (let [out (ByteArrayOutputStream.)
        c (.getBytes ^String cipher "ISO-8859-1")
        n (alength c)]
    (.write out (.getBytes "openssh-key-v1\u0000" "ISO-8859-1"))
    (.write out (byte-array [0 0 (bit-shift-right n 8) (bit-and n 0xff)]))
    (.write out c)
    (.write out (byte-array 32))
    (armored (.encodeToString (Base64/getMimeEncoder) (.toByteArray out)))))

(defn- key-path
  "The path an ssh-keygen argv writes its private key at."
  [argv]
  (second (drop-while #(not= "-f" %) argv)))

(defn- writing
  "A fake ssh-keygen response that writes a private key of cipher with
   mode and the public key line pub, then calls (before-exit key-path)."
  ([] (writing {}))
  ([{:keys [cipher mode pub before-exit] :or {cipher "none" mode "rw-------" pub alice before-exit (fn [_])}}]
   (fn [argv _]
     (let [k (key-path argv)]
       (spit k (key-text cipher))
       (fs/set-posix-file-permissions k mode)
       (when pub (spit (str k ".pub") (str pub "\n")))
       (before-exit k))
     {})))

(defn- runner
  "A fake runner answering every ssh-keygen call with response."
  [response]
  (fake/runner [[#(= "ssh-keygen" (first %)) response]]))

(defn- leftovers
  "What generate-key! left in dir besides the key pair."
  [dir]
  (set (map (comp str fs/file-name) (fs/list-dir dir ".briko-ssh-keygen-*"))))

;; The cipher of a private key

(deftest the-cipher-is-read-from-the-header
  (is (= "none" (ssh-sign/private-key-cipher (key-text "none"))))
  (is (= "aes256-ctr" (ssh-sign/private-key-cipher (key-text "aes256-ctr"))))
  (doseq [bad [nil "" :key (armored "") (armored "AAAA")
               (str/replace (key-text "none") "OPENSSH" "RSA")
               (key-text "")
               (key-text (str/join (repeat 65 "x")))]]
    (is (nil? (ssh-sign/private-key-cipher bad)) (pr-str bad)))
  (testing "a length beyond the text"
    (let [text (key-text "none")
          b64 (second (re-find #"KEY-----\n(.*)\n" text))
          b (.decode (Base64/getMimeDecoder) ^String b64)]
      (aset-byte b 18 (byte 40))
      (is (nil? (ssh-sign/private-key-cipher
                 (armored (.encodeToString (Base64/getEncoder) (java.util.Arrays/copyOf b 30)))))))))

(deftest any-text-is-a-cipher-or-nil
  (holds? 500
          (prop/for-all [s (gen/one-of [gen/string
                                        (gen/fmap #(armored (.encodeToString (Base64/getEncoder) (byte-array %)))
                                                  (gen/vector gen/byte))])]
            (let [c (ssh-sign/private-key-cipher s)]
              (or (nil? c) (string? c))))))

;; Generating, with a fake ssh-keygen

(deftest a-key-pair-lands-owner-only-at-its-names
  (with-temp-dir [dir]
    (let [r (runner (writing))
          k (ssh-sign/generate-key! dir {:runner r})
          [call :as calls] (fake/calls r)]
      (is (= {:key-file (str (fs/path dir "id_ed25519"))
              :pubkey-file (str (fs/path dir "id_ed25519.pub"))
              :pubkey alice}
             k))
      (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions (:key-file k)))))
      (is (= alice (str/trim (slurp (:pubkey-file k)))))
      (is (= 1 (count calls)))
      (is (= ["ssh-keygen" "-q" "-t" "ed25519" "-C" "" "-f"] (take 7 (:argv call))))
      (is (= ["-N" ""] (drop 8 (:argv call))))
      (is (nil? (get-in call [:opts :in])))
      (is (str/includes? (key-path (:argv call)) ".briko-ssh-keygen-") "ssh-keygen writes into the staging directory")
      (is (empty? (leftovers dir)) "the staging directory is gone"))))

(deftest type-name-and-comment-are-options
  (with-temp-dir [dir]
    (let [r (runner (writing))
          k (ssh-sign/generate-key! (fs/path dir) {:runner r :type :rsa :comment "tik-batch"})]
      (is (= (str (fs/path dir "id_rsa")) (:key-file k)))
      (is (= ["-t" "rsa" "-C" "tik-batch"] (subvec (:argv (first (fake/calls r))) 2 6)))
      (is (= (str (fs/path dir "signer")) (:key-file (ssh-sign/generate-key! (fs/file dir) {:runner r :name "signer"})))))))

(deftest a-passphrase-goes-to-stdin-never-to-the-command-line
  (with-temp-dir [dir]
    (let [r (runner (writing {:cipher "aes256-ctr"}))
          _ (ssh-sign/generate-key! dir {:runner r :passphrase "correct horse"})
          {:keys [argv opts]} (first (fake/calls r))]
      (is (not-any? #(str/includes? % "correct horse") argv))
      (is (not-any? #{"-N"} argv))
      (is (= "correct horse\ncorrect horse\n" (:in opts)))
      (is (= ["DISPLAY" "WAYLAND_DISPLAY" "SSH_ASKPASS"] (:unset-env opts)))
      (is (= {"SSH_ASKPASS_REQUIRE" "never"} (:extra-env opts))))))

(deftest a-key-whose-encryption-does-not-match-the-passphrase-is-refused
  (with-temp-dir [dir]
    (testing "unencrypted although a passphrase was given"
      (is (= ::ssh-sign/invalid-output
             (refusal #(ssh-sign/generate-key! dir {:runner (runner (writing)) :passphrase "correct horse"})))))
    (testing "encrypted although none was given"
      (is (= ::ssh-sign/invalid-output
             (refusal #(ssh-sign/generate-key! dir {:runner (runner (writing {:cipher "aes256-ctr"}))})))))
    (is (empty? (fs/list-dir dir)) "nothing is left behind")))

(deftest an-existing-name-is-refused-before-ssh-keygen-runs
  (with-temp-dir [dir]
    (let [r (fake/runner [])]
      (spit (str (fs/path dir "id_ed25519")) "mine")
      (is (= ::ssh-sign/target-exists (refusal #(ssh-sign/generate-key! dir {:runner r}))))
      (fs/delete (fs/path dir "id_ed25519"))
      (spit (str (fs/path dir "id_ed25519.pub")) "mine")
      (is (= ::ssh-sign/target-exists (refusal #(ssh-sign/generate-key! dir {:runner r}))))
      (fs/delete (fs/path dir "id_ed25519.pub"))
      (fs/create-sym-link (fs/path dir "id_ed25519") (fs/path dir "nowhere"))
      (is (= ::ssh-sign/target-exists (refusal #(ssh-sign/generate-key! dir {:runner r})))
          "a dangling symbolic link is something")
      (is (not (fs/exists? (fs/path dir "nowhere"))))
      (is (empty? (fake/calls r))))))

(deftest a-name-taken-while-ssh-keygen-runs-is-not-replaced-or-written-through
  (with-temp-dir [dir]
    (let [victim (str (fs/path dir "victim"))
          key (str (fs/path dir "id_ed25519"))]
      (spit victim "untouched")
      (testing "a symbolic link planted at the private key's name"
        (let [plant (fn [_] (fs/create-sym-link key victim))]
          (is (= ::ssh-sign/target-exists
                 (refusal #(ssh-sign/generate-key! dir {:runner (runner (writing {:before-exit plant}))}))))
          (is (= "untouched" (slurp victim)))
          (is (fs/sym-link? key))
          (fs/delete key)))
      (testing "a file planted at the public key's name takes the private key back"
        (let [plant (fn [_] (spit (str key ".pub") "planted"))]
          (is (= ::ssh-sign/target-exists
                 (refusal #(ssh-sign/generate-key! dir {:runner (runner (writing {:before-exit plant}))}))))
          (is (= "planted" (slurp (str key ".pub"))))
          (is (not (fs/exists? key {:nofollow-links true})))))
      (is (empty? (leftovers dir))))))

(deftest a-directory-that-is-missing-a-file-or-a-link-is-refused
  (with-temp-dir [dir]
    (let [r (fake/runner [])
          file (str (fs/path dir "file"))
          link (str (fs/path dir "link"))]
      (spit file "")
      (fs/create-sym-link link (str dir))
      (doseq [d [(str (fs/path dir "missing")) file link nil "" 42]]
        (is (= ::ssh-sign/invalid-arguments (refusal #(ssh-sign/generate-key! d {:runner r}))) (pr-str d)))
      (is (empty? (fake/calls r))))))

(deftest invalid-key-options-are-refused
  (with-temp-dir [dir]
    (let [r (fake/runner [])]
      (doseq [opts [[] {:type :dsa} {:type "ed25519"} {:name "../x"} {:name ".hidden"} {:name "-x"} {:name "a/b"}
                    {:name ""} {:name (str/join (repeat 300 "k"))} {:comment "a\nb"} {:comment nil}
                    {:comment (str/join (repeat 1025 "c"))} {:passphrase "a\nb"} {:passphrase "a\u0000"}
                    {:passphrase nil} {:bogus 1} {:timeout-ms 0} {:ssh-keygen ""}]]
        (is (= ::ssh-sign/invalid-options (refusal #(ssh-sign/generate-key! dir (if (map? opts) (assoc opts :runner r) opts))))
            (pr-str opts)))
      (is (= ::process/invalid-options (refusal #(ssh-sign/generate-key! dir {:runner :not-a-runner}))))
      (is (empty? (fake/calls r))))))

(deftest a-failing-ssh-keygen-is-refused-and-leaves-nothing
  (with-temp-dir [dir]
    (doseq [[what response wanted] [["exit 1" {:exit 1 :err "unknown key type"} ::ssh-sign/command-failed]
                                    ["not launched" (fake/not-launched) ::ssh-sign/command-not-run]
                                    ["timed out" (fake/timed-out) ::ssh-sign/command-timed-out]
                                    ["no files" {} ::ssh-sign/invalid-output]
                                    ["a readable private key" (writing {:mode "rw-r--r--"}) ::ssh-sign/invalid-output]
                                    ["no public key" (writing {:pub nil}) ::ssh-sign/invalid-output]
                                    ["not a public key" (writing {:pub "hello"}) ::ssh-sign/invalid-output]
                                    ["two public keys" (writing {:pub (str alice "\n" alice)}) ::ssh-sign/invalid-output]
                                    ["not an OpenSSH key" (fn [argv opts]
                                                            ((writing) argv opts)
                                                            (spit (key-path argv) (str "-----BEGIN RSA" " PRIVATE KEY-----"))
                                                            {})
                                     ::ssh-sign/invalid-output]]]
      (testing what
        (is (= wanted (refusal #(ssh-sign/generate-key! dir {:runner (runner response)}))))
        (is (empty? (fs/list-dir dir)))))))

(deftest a-temporary-key-lives-for-the-call
  (let [seen (atom nil)
        r (runner (writing))]
    (is (= :done (ssh-sign/with-temporary-key {:runner r :comment "batch"}
                   (fn [k]
                     (reset! seen k)
                     (is (fs/exists? (:key-file k)))
                     (is (= "rwx------" (fs/posix->str (fs/posix-file-permissions (fs/parent (:key-file k))))))
                     :done))))
    (is (not (fs/exists? (fs/parent (:key-file @seen)))))
    (testing "also when the call throws"
      (is (thrown-with-msg? Exception #"signing failed"
                            (ssh-sign/with-temporary-key {:runner r}
                              (fn [k]
                                (reset! seen k)
                                (throw (ex-info "signing failed" {}))))))
      (is (not (fs/exists? (fs/parent (:key-file @seen))))))))

(deftest availability-is-asked-every-time-of-another-runner
  (is (false? (ssh-sign/ssh-keygen-available? {:runner (runner (fake/not-launched))})))
  (is (true? (ssh-sign/ssh-keygen-available? {:runner (runner {:exit 255})}))))

;; The real ssh-keygen

(deftest ssh-keygen-generates-keys-that-sign
  (when (kf/ssh-keygen? "ssh-keygen-generates-keys-that-sign")
    (with-temp-dir [dir]
      (let [k (ssh-sign/generate-key! dir {:comment "briko-test"})
            msg (.getBytes "the message" "UTF-8")]
        (is (= "rw-------" (fs/posix->str (fs/posix-file-permissions (:key-file k)))))
        (is (str/starts-with? (:pubkey k) "ssh-ed25519 AAAA"))
        (is (str/ends-with? (:pubkey k) " briko-test"))
        (is (= (:pubkey k) (ssh-sign/pubkey (:key-file k))))
        (is (true? (ssh-sign/verify-text (str "me " (:pubkey k)) msg
                                         (ssh-sign/sign-bytes (:key-file k) msg "briko-test")
                                         "me" "briko-test")))
        (is (empty? (leftovers dir)))
        (testing "a second key of the same name is refused"
          (is (= ::ssh-sign/target-exists (refusal #(ssh-sign/generate-key! dir)))))))))

(deftest ssh-keygen-encrypts-with-the-passphrase-and-makes-other-types
  (when (kf/ssh-keygen? "ssh-keygen-encrypts-with-the-passphrase-and-makes-other-types")
    (with-temp-dir [dir]
      (let [k (ssh-sign/generate-key! dir {:name "locked" :passphrase "correct horse"})]
        (is (not= "none" (ssh-sign/private-key-cipher (slurp (:key-file k)))))
        (is (= (:pubkey k)
               (str/trim (:out (process/run ["ssh-keygen" "-y" "-P" "correct horse" "-f" (:key-file k)])))))
        (is (not= 0 (:exit (process/run ["ssh-keygen" "-y" "-P" "" "-f" (:key-file k)])))))
      (doseq [[type prefix] [[:ecdsa "ecdsa-sha2-nistp256 "] [:rsa "ssh-rsa "]]]
        (is (str/starts-with? (:pubkey (ssh-sign/generate-key! dir {:type type})) prefix) (pr-str type))))))

(deftest a-temporary-key-from-ssh-keygen-signs
  (when (kf/ssh-keygen? "a-temporary-key-from-ssh-keygen-signs")
    (let [msg (.getBytes "batch" "UTF-8")]
      (is (true? (ssh-sign/with-temporary-key
                   (fn [{:keys [key-file pubkey]}]
                     (ssh-sign/verify-text (str "batch " pubkey) msg (ssh-sign/sign-bytes key-file msg "tik") "batch" "tik"))))))))

;; Exit while a temporary key is in use

(defn- held
  "The directories the shutdown hook would delete now."
  []
  @@#'ssh-sign/key-directories)

(deftest the-shutdown-hook-deletes-a-temporary-key-in-use
  (let [seen (atom nil)]
    (is (= :done
           (ssh-sign/with-temporary-key {:runner (runner (writing))}
             (fn [k]
               (let [dir (fs/parent (:key-file k))]
                 (reset! seen k)
                 (is (contains? (set (map str (held))) (str dir)))
                 (is (fs/exists? (:key-file k)) "negative control: the key is there before the hook")
                 ;; The JVM starts the hook Thread on exit; this one runs
                 ;; the same function, started by hand.
                 (let [hook (Thread. ^Runnable (fn [] (#'ssh-sign/delete-key-directories!)))]
                   (.start hook)
                   (.join hook 10000)
                   (is (false? (.isAlive hook))))
                 (is (not (fs/exists? dir)) "the hook deleted the directory with the key")
                 (is (not (contains? (set (map str (held))) (str dir))))
                 :done)))))
    (is (not (fs/exists? (fs/parent (:key-file @seen)))) "the call still returns normally")))

(deftest the-shutdown-hook-is-registered-once-and-holds-nothing-after-the-calls
  (let [r (runner (writing))
        before (held)]
    (ssh-sign/with-temporary-key {:runner r} (fn [_]))
    (let [hook @@#'ssh-sign/key-shutdown-hook]
      (dotimes [_ 5]
        (ssh-sign/with-temporary-key {:runner r} (fn [_]))
        (try (ssh-sign/with-temporary-key {:runner r} (fn [_] (throw (ex-info "failed" {}))))
             (catch clojure.lang.ExceptionInfo _)))
      (is (= :refused (try (ssh-sign/with-temporary-key {:runner (runner {:exit 1})} (fn [_]))
                           (catch clojure.lang.ExceptionInfo _ :refused)))
          "a key ssh-keygen did not make leaves nothing held either")
      (is (= before (held)))
      (is (identical? hook @@#'ssh-sign/key-shutdown-hook))
      (is (= "NEW" (str (.getState ^Thread hook))))
      (is (true? (.removeShutdownHook (Runtime/getRuntime) hook)) "the hook is registered")
      (.addShutdownHook (Runtime/getRuntime) hook))))

(def ^:private this-runtime
  "The argv prefix that runs a Clojure expression on the runtime running
   these tests, with the same class path."
  (let [cp (System/getProperty "java.class.path")]
    (if (System/getProperty "babashka.version")
      [(.get (.command (.info (java.lang.ProcessHandle/current)))) "-cp" cp "-e"]
      [(str (fs/path (System/getProperty "java.home") "bin" "java")) "-cp" cp "clojure.main" "-e"])))

(defn- probe
  "An expression that prints the key file of a temporary key and whether
   it exists, then runs then-form inside the call."
  [then-form]
  (str "(require 'briko.ssh-sign)"
       "(briko.ssh-sign/with-temporary-key"
       "  (fn [k] (println (:key-file k)) (println (.exists (java.io.File. ^String (:key-file k)))) (flush)"
       "    " then-form "))"))

(deftest a-temporary-key-is-deleted-when-the-jvm-exits-inside-the-call
  (when (kf/ssh-keygen? "a-temporary-key-is-deleted-when-the-jvm-exits-inside-the-call")
    (let [r (process/run (conj this-runtime (probe "(System/exit 7)")) {:timeout-ms 180000})
          [key-file existed] (str/split-lines (str (:out r)))]
      (is (= 7 (:exit r)) (:err r))
      (is (= "true" existed) "negative control: the key existed inside the call")
      (is (string? key-file))
      (when key-file
        (is (not (fs/exists? key-file)))
        (is (not (fs/exists? (fs/parent key-file))))))))

(deftest a-temporary-key-is-deleted-when-sigterm-ends-the-process-inside-the-call
  (when (kf/ssh-keygen? "a-temporary-key-is-deleted-when-sigterm-ends-the-process-inside-the-call")
    (let [h (process/start (conj this-runtime (probe "(Thread/sleep 120000)")))]
      (try
        (process/wait-ready h {:pattern #"^(true|false)$" :timeout-ms 180000 :settle-ms 0})
        (let [[key-file existed] (str/split-lines (str (:out (process/output h))))]
          (is (= "true" existed) "negative control: the key existed inside the call")
          (is (zero? (long (:exit (process/run ["kill" "-TERM" (str (:pid h))])))))
          (let [deadline (+ (System/currentTimeMillis) 30000)]
            (while (and (process/alive? h) (< (System/currentTimeMillis) deadline))
              (Thread/sleep 50)))
          (is (= 143 (process/close h)) "the process ended through SIGTERM, not a kill by close")
          (is (not (fs/exists? key-file)))
          (is (not (fs/exists? (fs/parent key-file)))))
        (finally (process/close h))))))
