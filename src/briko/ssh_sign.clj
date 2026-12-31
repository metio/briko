;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh-sign
  "Signs bytes with an SSH key and verifies OpenSSH detached signatures
   (SSHSIG), the format `ssh-keygen -Y` reads and writes.

   Signing always runs `ssh-keygen -Y sign`: a private key, a security key
   or an agent is ssh-keygen's business, so no private key is ever read
   here. The message goes to ssh-keygen on stdin and the signature comes
   back on stdout, so signing writes no file.

   Verifying is done in process by `briko.sshsig` for the key types it
   implements (`ssh-ed25519`, and `sk-ssh-ed25519@openssh.com` with the
   user-presence flag set), so a host without OpenSSH can still judge
   them. Only where briko.sshsig answers unsupported (RSA and ECDSA keys,
   an unknown hash, an allowed-signers line with `valid-before` or
   `valid-after` when no :verify-time is given or a bound is not in UTC)
   does verification fall back to `ssh-keygen -Y verify`, when ssh-keygen
   is there. A verdict is true, false, or nil when neither
   reader could judge: ssh-keygen is missing, cannot be started or overran
   its deadline. nil is falsy, so a caller treating the verdict as a
   boolean fails closed, and a caller that tells \"unchecked\" from
   \"forged\" can.

   The verifying functions take :verify-time, a java.time.Instant, and
   judge an allowed-signers line's `valid-after`/`valid-before` window at
   that time, floored to the second, in both readers: ssh-keygen gets it
   as `-Overify-time`, in UTC. Without it ssh-keygen judges a window at
   the current time. An ssh-keygen too old to know the option fails, which
   reads as false. The window is only as trustworthy as the :verify-time:
   a time the signer chose lets whoever still holds a retired key date a
   signature back into its window.

   The signing namespace (`-n`) is an explicit argument of every function,
   so a signature made for one purpose never verifies for another by a
   shared default.

   Every ssh-keygen run goes through `briko.process`, within :timeout-ms
   (60 s by default, long enough for a security key waiting on a touch).
   The files ssh-keygen must read (a signature to verify, allowed signers
   given as text) are written to a fresh directory only its owner can
   enter, created with those permissions, and the directory is removed
   when the call returns, also when it throws.

   `generate-key!` makes a key pair through `ssh-keygen` into a directory
   the caller names, and `with-temporary-key` hands a throwaway one to a
   function and removes it afterwards.

   ssh-keygen runs on the `briko.process/Runner` given as :runner, so a
   test can hand every function here briko.process.fake.

   Failures to sign, read a public key or generate a key throw an ex-info
   whose :type is in `refusal-types`. Invalid arguments and unknown options are refused
   the same way, so a misspelt option never falls back unnoticed."
  (:require [babashka.fs :as fs]
            [briko.exit :as exit]
            [briko.fs :as bfs]
            [briko.process :as process]
            [briko.sshsig :as sshsig]
            [clojure.string :as str])
  (:import (java.io File FileInputStream IOException)
           (java.nio.file FileAlreadyExistsException Files LinkOption OpenOption Path StandardOpenOption)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)
           (java.security MessageDigest)
           (java.time Instant ZoneOffset)
           (java.time.format DateTimeFormatter)
           (java.time.temporal ChronoUnit)
           (java.util Base64)))

(set! *warn-on-reflection* true)

(def defaults
  "The options a call uses where the caller gives none.

   - :timeout-ms, the deadline of each ssh-keygen run in milliseconds:
     60000.
   - :ssh-keygen, the program to run: \"ssh-keygen\", looked up on PATH.
   - :runner, the `briko.process/Runner` that runs it, or nil for
     `briko.process/local-runner`: nil. briko.process refuses a value
     that is not a Runner with :briko.process/invalid-options."
  {:timeout-ms 60000
   :ssh-keygen "ssh-keygen"
   :runner nil})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::invalid-options ::command-not-run ::command-timed-out
    ::command-failed ::invalid-output ::io-failed ::target-exists})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type and
   the given cause."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def ^:private max-output-bytes
  "The most stdout a run may return: a signature or public key line is
   well under a kilobyte, even for an RSA key."
  65536)

;; Arguments

(defn- non-blank?
  "Whether x is a string holding more than whitespace."
  [x] (and (string? x) (not (str/blank? x))))

(def ^:private option-checks
  {:timeout-ms [(fn [x] (and (int? x) (< 0 (long x) Integer/MAX_VALUE)))
                "a positive int below Integer/MAX_VALUE milliseconds"]
   :ssh-keygen [non-blank? "a non-blank string"]})

(defn- options
  "opts merged over `defaults`; refuses with ::invalid-options what is not
   a map, an unknown option, or a value out of range."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [[k [valid? wanted]] option-checks]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    opts))

(defn- verify-options
  "The options of a verifying function as [opts verify-time]: opts as
   `options` answers them, without :verify-time, and the verify time
   floored to the second, nil when none is given. Refuses with
   ::invalid-options a value briko.sshsig would refuse. :verify-time is
   not in `defaults`, so signing and key functions refuse it."
  [opts]
  (if (and (map? opts) (contains? opts :verify-time))
    (let [t (:verify-time opts)]
      (when-not (sshsig/verify-time? t)
        (refuse! ::invalid-options
                 ":verify-time must be an Instant from 1970-01-01T00:00:01Z to 9999-12-31T23:59:59Z"
                 {:option :verify-time}))
      [(options (dissoc opts :verify-time)) (.truncatedTo ^Instant t ChronoUnit/SECONDS)])
    [(options opts) nil]))

(defn- path-string
  "A file argument as a string: a non-blank string, a File or a Path."
  [argument x]
  (let [s (cond (string? x) x
                (or (instance? File x) (instance? Path x)) (str x))]
    (when-not (non-blank? s)
      (refuse! ::invalid-arguments (str (name argument) " must be a non-blank string, a File or a Path")
               {:argument argument}))
    s))

(defn- check-bytes!
  "Refuses with ::invalid-arguments unless x, the argument named argument,
   is a byte array."
  [argument x]
  (when-not (bytes? x)
    (refuse! ::invalid-arguments (str (name argument) " must be a byte array") {:argument argument})))

(defn- check-namespace!
  "Refuses with ::invalid-arguments unless namespace is a non-blank
   string."
  [namespace]
  (when-not (non-blank? namespace)
    (refuse! ::invalid-arguments "the namespace must be a non-blank string" {:argument :namespace})))

(defn- check-signature!
  "Refuses with ::invalid-arguments unless signature is a byte array or a
   string."
  [signature]
  (when-not (or (bytes? signature) (string? signature))
    (refuse! ::invalid-arguments "the signature must be a byte array or a string" {:argument :signature})))

(defn- signature-bytes
  "The signature as bytes, a string encoded as UTF-8."
  ^bytes [signature]
  (if (bytes? signature) signature (.getBytes ^String signature "UTF-8")))

;; Temporary files

(def ^:private owner-only-directory
  (PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rwx------")))

(def ^:private owner-only-file
  (PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString "rw-------")))

(defn- with-private-directory
  "Calls f with a fresh directory only its owner can enter, created with
   those permissions in the same call, and removes it with everything in
   it when f returns or throws."
  [f]
  (let [^Path dir (try
                    (Files/createTempDirectory "briko-ssh-sign" (into-array FileAttribute [owner-only-directory]))
                    (catch Exception e
                      (refuse! ::io-failed "could not create a private temporary directory" {} e)))]
    (try
      (f dir)
      (finally
        (bfs/delete-tree! dir)))))

(def ^:private write-options
  (into-array OpenOption [StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS]))

(defn- write-private!
  "Writes bytes to a new file n in dir, readable by its owner only. The
   file must not exist yet, so nothing planted there is written through."
  ^Path [^Path dir ^String n ^bytes content]
  (let [p (.resolve dir n)]
    (try
      (Files/createFile p (into-array FileAttribute [owner-only-file]))
      (Files/write p content ^"[Ljava.nio.file.OpenOption;" write-options)
      (catch Exception e
        (refuse! ::io-failed (str "could not write the temporary file " n) {} e)))))

;; ssh-keygen

(defn- ssh-keygen
  "Runs ssh-keygen with args and the given stdin within the deadline, on
   the :runner of opts, with the extra run options in run-opts."
  ([opts args in] (ssh-keygen opts args in nil))
  ([{:keys [timeout-ms runner] :as opts} args in run-opts]
   (process/run (into [(:ssh-keygen opts)] args)
                (merge {:timeout-ms timeout-ms
                        :in in
                        :max-out-bytes max-output-bytes
                        :runner runner}
                       run-opts))))

(defn- judged?
  "Whether a run of ssh-keygen got as far as answering."
  [{:keys [launched? timed-out?]}]
  (and launched? (not timed-out?)))

(defn- checked-output
  "The stdout of a run that succeeded; refuses one that did not."
  ^String [opts what {:keys [exit out err launched? timed-out? out-truncated?] :as _result}]
  (cond
    (not launched?)
    (refuse! ::command-not-run (str "could not run " (:ssh-keygen opts) " to " what)
             {:program (:ssh-keygen opts) :err err})
    timed-out?
    (refuse! ::command-timed-out (str (:ssh-keygen opts) " did not " what " within " (:timeout-ms opts) " ms")
             {:program (:ssh-keygen opts) :timeout-ms (:timeout-ms opts)})
    (not (zero? (long exit)))
    (refuse! ::command-failed (str (:ssh-keygen opts) " could not " what ", exit " exit)
             {:program (:ssh-keygen opts) :exit exit :err (str/trim (str err))})
    out-truncated?
    (refuse! ::invalid-output (str (:ssh-keygen opts) " wrote more than " max-output-bytes " bytes")
             {:program (:ssh-keygen opts) :limit max-output-bytes})
    :else out))

(def ^:private availability
  "Whether each program was found startable on this host, by name."
  (atom {}))

(defn ssh-keygen-available?
  "Whether the ssh-keygen of `opts` can be started. On this host
   (:runner nil) it is asked once per program and remembered, since the
   answer does not change during a run and a service checking many
   signatures should not fork per question; another runner is asked every
   time. The exit code does not matter: ssh-keygen refusing bogus
   arguments still proves it ran."
  ([] (ssh-keygen-available? nil))
  ([opts]
   (let [{program :ssh-keygen runner :runner :as opts} (options opts)
         ask #(boolean (:launched? (ssh-keygen opts ["-Y" "check-novalidate" "-n" "x" "-s" "/nonexistent"] "")))]
     (cond
       (some? runner) (ask)
       (contains? @availability program) (get @availability program)
       :else (let [answer (ask)]
               (swap! availability assoc program answer)
               answer)))))

;; Keys

(defn pubkey
  "The OpenSSH public key line (`ssh-ed25519 AAAA… comment`) of the
   private key file `key-file`, read by `ssh-keygen -y`."
  ([key-file] (pubkey key-file nil))
  ([key-file opts]
   (let [key-file (path-string :key-file key-file)
         opts (options opts)
         line (str/trim (checked-output opts "read the public key"
                                        (ssh-keygen opts ["-y" "-f" key-file] nil)))]
     (when-not (and (not (str/includes? line "\n")) (sshsig/key-blob line))
       (refuse! ::invalid-output (str (:ssh-keygen opts) " did not print one public key line")
                {:program (:ssh-keygen opts)}))
     line)))

(defn fingerprint
  "The SHA-256 fingerprint of an OpenSSH public key line, as
   `ssh-keygen -l` prints it: `SHA256:` and the unpadded base64 of the
   SHA-256 over the key blob. Computed in process; refuses a line that
   carries no key."
  [pubkey-line]
  (let [blob (when (string? pubkey-line) (sshsig/key-blob pubkey-line))]
    (when-not blob
      (refuse! ::invalid-arguments "not an OpenSSH public key line" {:argument :pubkey-line}))
    (str "SHA256:" (.encodeToString (.withoutPadding (Base64/getEncoder))
                                    (.digest (MessageDigest/getInstance "SHA-256") ^bytes blob)))))

;; Generating keys

(def key-defaults
  "The options `generate-key!` and `with-temporary-key` use where the
   caller gives none, beside those in `defaults`.

   - :type, the key type, :ed25519, :ecdsa (P-256) or :rsa (3072 bits):
     :ed25519.
   - :name, the private key's file name in the directory; the public key
     is the same name with `.pub`: \"id_\" and the type, as ssh-keygen
     names keys.
   - :comment, the comment at the end of the public key line: \"\".
     ssh-keygen's own default, user@host, would publish the account and
     host name with the key.
   - :passphrase, the passphrase that encrypts the private key: \"\", no
     encryption, because the callers sign unattended. A passphrase
     reaches ssh-keygen on stdin, never on its command line, where other
     users of the host could read it.
   - :registry, the briko.exit registry that removes the directory of
     `with-temporary-key` when the JVM exits inside the call, or nil for
     `briko.exit/default-registry`: nil. `generate-key!` ignores it."
  {:type :ed25519
   :name nil
   :comment ""
   :passphrase ""
   :registry nil})

(def ^:private key-file-name
  "A key file name: no path separator, no leading `-` or `.`."
  #"[A-Za-z0-9_][A-Za-z0-9._-]{0,250}")

(def ^:private key-option-checks
  {:type [#{:ed25519 :ecdsa :rsa} ":ed25519, :ecdsa or :rsa"]
   :name [(fn [x] (or (nil? x) (and (string? x) (boolean (re-matches key-file-name x)))))
          "nil or a file name of letters, digits, ., _ and -, not starting with . or -"]
   :comment [(fn [x] (and (string? x) (<= (count x) 1024) (not (re-find #"\p{Cc}" x))))
             "a string of at most 1024 characters without control characters"]
   :passphrase [(fn [x] (and (string? x) (<= (count x) 1024) (not (re-find #"[\x00\r\n]" x))))
                "a string of at most 1024 characters without NUL, CR or LF"]
   :registry [(fn [x] (or (nil? x) (instance? briko.exit.Registry x)))
              "nil or a registry made by briko.exit/registry"]})

(defn- key-options
  "opts merged over `defaults` and `key-defaults`, with :name filled in
   from :type; refuses with ::invalid-options what is not a map, an
   unknown option, or a value out of range."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (let [all (merge defaults key-defaults)]
    (when-let [unknown (seq (remove (set (keys all)) (keys opts)))]
      (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
    (let [opts (merge all opts)]
      (doseq [[k [valid? wanted]] (merge option-checks key-option-checks)]
        (when-not (valid? (get opts k))
          (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
      (update opts :name #(or % (str "id_" (name (:type opts))))))))

(defn- existing-directory
  "dir as a Path when it names a directory that is not a symbolic link;
   refuses anything else with ::invalid-arguments."
  ^Path [dir]
  (let [p (.toPath (File. ^String (path-string :dir dir)))]
    (when-not (Files/isDirectory p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (refuse! ::invalid-arguments "dir must be an existing directory, not a symbolic link" {:argument :dir}))
    p))

(defn- present?
  "Whether anything is at p, a dangling symbolic link included."
  [^Path p]
  (Files/exists p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS])))

(defn- owner-only?
  "Whether the regular file p, not a symbolic link, grants nothing to its
   group or others."
  [^Path p]
  (and (Files/isRegularFile p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
       (let [perms (str (PosixFilePermissions/toString (Files/getPosixFilePermissions p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))]
         (= "------" (subs perms 3)))))

(def ^:private armored-private-key
  "An armored OpenSSH private key, its base64 body as group 1. The armor
   lines are joined from parts, so the source holds no line a secret
   scanner reads as the start of a private key."
  (re-pattern (str "-----BEGIN OPENSSH" " PRIVATE KEY-----([A-Za-z0-9+/=\\s]+)-----END OPENSSH" " PRIVATE KEY-----")))

(defn private-key-cipher
  "The cipher an armored OpenSSH private key text (the format ssh-keygen
   writes) encrypts the key with, \"none\" for an unencrypted one, or nil
   when text is no such key. Reads only the header that names the
   cipher; decrypts nothing."
  [text]
  (when-let [[_ body] (and (string? text) (re-find armored-private-key text))]
    (try
      (let [^bytes b (.decode (Base64/getMimeDecoder) ^String body)
            magic "openssh-key-v1\u0000"
            m (count magic)]
        (when (and (> (alength b) (+ m 4))
                   (= magic (String. b 0 (int m) "ISO-8859-1")))
          (let [n (reduce (fn [acc i] (bit-or (bit-shift-left acc 8) (bit-and (aget b (+ m i)) 0xff)))
                          0 (range 4))]
            (when (and (<= 1 n 64) (<= n (- (alength b) m 4)))
              (String. b (int (+ m 4)) (int n) "ISO-8859-1")))))
      (catch IllegalArgumentException _ nil))))

(defn- keygen-run
  "Runs ssh-keygen to write a key pair of the options' :type and :comment
   at key, a path in a directory only this user can enter. An empty
   passphrase is given as `-N \"\"`; any other is written twice to stdin,
   as ssh-keygen asks for it and its confirmation, with the variables
   that would send it to a graphical askpass program removed."
  [{:keys [type comment passphrase] :as opts} ^Path key]
  (let [args ["-q" "-t" (name type) "-C" comment "-f" (str key)]]
    (if (= "" passphrase)
      (ssh-keygen opts (into args ["-N" ""]) nil)
      (ssh-keygen opts args (str passphrase "\n" passphrase "\n")
                  {:unset-env ["DISPLAY" "WAYLAND_DISPLAY" "SSH_ASKPASS"]
                   :extra-env {"SSH_ASKPASS_REQUIRE" "never"}}))))

(defn- generated
  "The public key line of the pair ssh-keygen wrote at key and key.pub in
   the staging directory, after checking the private key is an owner-only
   regular file whose encryption matches passphrase; refuses with
   ::invalid-output otherwise."
  [{:keys [passphrase] :as opts} ^Path key ^Path pub]
  (let [program (:ssh-keygen opts)
        bad! (fn [why] (refuse! ::invalid-output (str program " " why) {:program program}))]
    (when-not (owner-only? key)
      (bad! "did not write an owner-only private key file"))
    (when-not (Files/isRegularFile pub (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (bad! "did not write a public key file"))
    (let [cipher (private-key-cipher (slurp (.toFile key) :encoding "UTF-8"))]
      (when-not (and cipher (= (= "" passphrase) (= "none" cipher)))
        (bad! (if (= "" passphrase)
                "did not write an unencrypted OpenSSH private key"
                "did not write an OpenSSH private key encrypted with the passphrase"))))
    (let [line (str/trim (slurp (.toFile pub) :encoding "UTF-8"))]
      (when-not (and (not (str/includes? line "\n")) (sshsig/key-blob line))
        (bad! "did not write one public key line"))
      line)))

(defn- link-new!
  "Links the new name target to the file staged, refusing with
   ::target-exists when anything is at target already and with
   ::io-failed when the link cannot be made. A hard link never replaces
   what is at its name and never writes through a symbolic link there."
  [^Path target ^Path staged]
  (try
    (Files/createLink target staged)
    (catch FileAlreadyExistsException _
      (refuse! ::target-exists (str target " exists") {:path (str target)}))
    (catch Exception e
      (refuse! ::io-failed (str "could not create " target) {:path (str target)} e))))

(defn generate-key!
  "Generates a key pair through `ssh-keygen` with the options in
   `key-defaults` and `defaults`, and returns {:key-file :pubkey-file
   :pubkey}: the paths of the private and public key files in `dir` (a
   string, File or Path) and the public key line.

   dir must be an existing directory that is not a symbolic link.
   ssh-keygen writes the pair into a fresh directory inside dir that only
   this user can enter, and each file is then hard-linked to its name, so
   nothing that appears at the name in the meantime is replaced or
   written through, and the private key is never readable by anybody
   else. The staging directory is removed when the call returns, also
   when it throws.

   Refuses an invalid dir or argument with ::invalid-arguments, invalid
   options with ::invalid-options, a name at which anything already
   exists, a symbolic link included, with ::target-exists, an ssh-keygen
   that cannot run, overruns :timeout-ms or fails with ::command-not-run,
   ::command-timed-out or ::command-failed, files that are not an
   owner-only private key matching the passphrase and one public key
   line with ::invalid-output, and a file system step that fails with
   ::io-failed."
  ([dir] (generate-key! dir nil))
  ([dir opts]
   (let [^Path dir (existing-directory dir)
         {key-name :name :as opts} (key-options opts)
         key (.resolve dir ^String key-name)
         pub (.resolve dir (str key-name ".pub"))]
     (doseq [^Path p [key pub]]
       (when (present? p)
         (refuse! ::target-exists (str p " exists") {:path (str p)})))
     (let [^Path staging (try
                           (Files/createTempDirectory dir ".briko-ssh-keygen-" (into-array FileAttribute [owner-only-directory]))
                           (catch Exception e
                             (refuse! ::io-failed (str "could not create a private directory in " dir) {} e)))]
       (try
         (let [staged-key (.resolve staging "key")
               staged-pub (.resolve staging "key.pub")
               _ (checked-output opts "generate a key" (keygen-run opts staged-key))
               line (generated opts staged-key staged-pub)]
           (link-new! key staged-key)
           (try
             (link-new! pub staged-pub)
             (catch Exception e
               (Files/deleteIfExists key)
               (throw e)))
           {:key-file (str key) :pubkey-file (str pub) :pubkey line})
         (finally
           (fs/delete-tree staging)))))))

(defn with-temporary-key
  "Calls `f` with a key pair `generate-key!` made with `opts` in a fresh
   temporary directory only this user can enter, and removes the
   directory with the keys when f returns or throws. Returns what f
   returns. For a key that signs one batch and is thrown away, and for
   tests. Refuses as `generate-key!` does.

   The directory is also removed when the JVM exits while f runs: on
   `System/exit` from any thread, when the last non-daemon thread ends,
   and on SIGTERM, SIGINT or SIGHUP, through the briko.exit registry
   given as :registry (see `key-defaults`), whose one shutdown hook
   serves every call. Nothing removes it when the process dies without
   running shutdown hooks: SIGKILL, `Runtime/halt`, a crash of the JVM
   or of the machine leave the unencrypted private key in the temporary
   directory, readable by its owner only, until something deletes it. A
   passphrase in opts keeps such a leftover encrypted."
  ([f] (with-temporary-key nil f))
  ([opts f]
   (let [{:keys [registry]} (key-options opts)]
     (with-private-directory
       (fn [dir]
         (exit/call-with-cleanup (fn [] (bfs/delete-tree! dir))
                                 (cond-> {:name "briko.ssh-sign: remove a temporary key"}
                                   registry (assoc :registry registry))
                                 (fn [] (f (generate-key! dir opts)))))))))

;; Signing

(defn sign-bytes
  "The armored SSHSIG signature (as bytes) over the byte array `message`
   for `namespace`, made by `ssh-keygen -Y sign -f key-file`. key-file is
   a private key, or a public key whose private half an agent or a
   security key holds."
  (^bytes [key-file message namespace] (sign-bytes key-file message namespace nil))
  (^bytes [key-file message namespace opts]
   (let [key-file (path-string :key-file key-file)]
     (check-bytes! :message message)
     (check-namespace! namespace)
     (let [opts (options opts)
           out (checked-output opts "sign"
                               (ssh-keygen opts ["-Y" "sign" "-f" key-file "-n" namespace] message))]
       (when-not (str/starts-with? out "-----BEGIN SSH SIGNATURE-----")
         (refuse! ::invalid-output (str (:ssh-keygen opts) " did not print a signature")
                  {:program (:ssh-keygen opts)}))
       (.getBytes out "UTF-8")))))

;; Verifying

(def ^:private ^DateTimeFormatter verify-time-stamp
  "The form of ssh-keygen's `-Overify-time`, in UTC whatever the local
   time zone."
  (.withZone (DateTimeFormatter/ofPattern "uuuuMMddHHmmss'Z'") ZoneOffset/UTC))

(defn- verify-time-args
  "The ssh-keygen arguments that set the verify time, none for nil."
  [verify-time]
  (when verify-time
    [(str "-Overify-time=" (.format verify-time-stamp verify-time))]))

(defn- in-process-options
  "The briko.sshsig options for a verify time, nil for none."
  [verify-time]
  (when verify-time {:verify-time verify-time}))

(defn- ssh-keygen-verify
  "ssh-keygen's verdict at verify-time (nil for the current time), or nil
   when it did not get to answer."
  [opts verify-time allowed-signers ^bytes message ^bytes signature principal namespace]
  (with-private-directory
    (fn [dir]
      (let [sig (write-private! dir "signature" signature)
            result (ssh-keygen opts (into ["-Y" "verify" "-f" allowed-signers "-I" principal
                                           "-n" namespace "-s" (str sig)]
                                          (verify-time-args verify-time))
                               message)]
        (when (judged? result)
          (zero? (long (:exit result))))))))

(defn- ssh-keygen-principals
  "The principals ssh-keygen's `-Y find-principals` names for signature at
   verify-time (nil for the current time), [] when it finds none, or nil
   when it did not get to answer."
  [opts verify-time allowed-signers ^bytes message ^bytes signature namespace]
  (with-private-directory
    (fn [dir]
      (let [sig (write-private! dir "signature" signature)
            result (ssh-keygen opts (into ["-Y" "find-principals" "-f" allowed-signers
                                           "-n" namespace "-s" (str sig)]
                                          (verify-time-args verify-time))
                               message)]
        (when (judged? result)
          (if (zero? (long (:exit result)))
            (vec (remove str/blank? (str/split-lines (:out result))))
            []))))))

(def ^:private max-registry-bytes
  "The largest allowed-signers file read: far above any real registry,
   low enough that a stream that never ends cannot exhaust memory."
  (* 16 1024 1024))

(defn- registry-text
  "The allowed-signers file as text, or nil when nothing exists at path.
   Any file type is read, a FIFO or /dev/fd/N included, so that every
   registry goes through the in-process reader, which checks the
   security-key touch before ssh-keygen sees the signature. An unreadable
   or oversized file is refused with ::io-failed."
  [^String path]
  (let [f (File. path)]
    (when (and (.exists f) (not (.isDirectory f)))
      (let [^bytes content
            (try
              (with-open [in (FileInputStream. f)]
                (.readNBytes in (inc (long max-registry-bytes))))
              (catch IOException e
                (refuse! ::io-failed (str "could not read the allowed signers " path) {:path path} e)))]
        (when (> (alength content) (long max-registry-bytes))
          (refuse! ::io-failed (str "the allowed signers " path " exceed " max-registry-bytes " bytes")
                   {:path path :limit max-registry-bytes}))
        (String. content "UTF-8")))))

(defn- with-registry-copy
  "Calls f with the path of a private copy of the allowed-signers text,
   or with path itself when there is no text, so ssh-keygen reads exactly
   what the in-process reader judged."
  [text ^String path f]
  (if text
    (with-private-directory
      (fn [dir] (f (str (write-private! dir "allowed-signers" (.getBytes ^String text "UTF-8"))))))
    (f path)))

(defn- judged
  "The in-process verdict when briko.sshsig could judge, else nil."
  [verdict]
  (when-not (or (nil? verdict) (sshsig/unsupported? verdict)) verdict))

(defn verify-text
  "Whether `signature` (armored, bytes or string) endorses the byte array
   `message` for `namespace` under a key that `allowed-signers-text` (the
   allowed-signers file as text) grants to `principal`: true, false, or
   nil when neither reader could judge. briko.sshsig judges in process;
   only a signature it cannot judge is handed to ssh-keygen, which reads
   the text from a private temporary copy. Beside `defaults`, opts takes
   :verify-time, the java.time.Instant at which a line's validity window
   is judged, passed to ssh-keygen as `-Overify-time`."
  ([allowed-signers-text message signature principal namespace]
   (verify-text allowed-signers-text message signature principal namespace nil))
  ([allowed-signers-text message signature principal namespace opts]
   (when-not (string? allowed-signers-text)
     (refuse! ::invalid-arguments "the allowed signers must be a string" {:argument :allowed-signers-text}))
   (check-bytes! :message message)
   (check-signature! signature)
   (check-namespace! namespace)
   (let [[opts verify-time] (verify-options opts)
         in-process (sshsig/verify allowed-signers-text message signature principal namespace
                                   (in-process-options verify-time))]
     (cond
       (boolean? in-process) in-process
       (not (ssh-keygen-available? opts)) nil
       :else (with-private-directory
               (fn [dir]
                 (let [signers (write-private! dir "allowed-signers" (.getBytes ^String allowed-signers-text "UTF-8"))]
                   (ssh-keygen-verify opts verify-time (str signers) message (signature-bytes signature)
                                      principal namespace))))))))

(defn verify-bytes
  "Whether `signature` (armored, bytes or string) endorses the byte array
   `message` for `namespace` under a key the allowed-signers file at
   `allowed-signers` (a string, File or Path) grants to `principal`: true,
   false, or nil when neither reader could judge. briko.sshsig judges in
   process; a signature it cannot judge, or a path where nothing
   exists, is handed to ssh-keygen. An unreadable registry is refused
   with ::io-failed. Beside `defaults`, opts takes :verify-time, the
   java.time.Instant at which a line's validity window is judged, passed
   to ssh-keygen as `-Overify-time`."
  ([allowed-signers message signature principal namespace]
   (verify-bytes allowed-signers message signature principal namespace nil))
  ([allowed-signers message signature principal namespace opts]
   (let [allowed-signers (path-string :allowed-signers allowed-signers)]
     (check-bytes! :message message)
     (check-signature! signature)
     (check-namespace! namespace)
     (let [[opts verify-time] (verify-options opts)
           text (registry-text allowed-signers)
           in-process (when text (sshsig/verify text message signature principal namespace
                                                (in-process-options verify-time)))]
       (cond
         (boolean? in-process) in-process
         ;; a missing principal never stands for any principal
         (not (non-blank? principal)) false
         (not (ssh-keygen-available? opts)) nil
         :else (with-registry-copy text allowed-signers
                 #(ssh-keygen-verify opts verify-time % message (signature-bytes signature) principal namespace)))))))

(defn find-principals
  "The principals the allowed-signers file at `allowed-signers` names on
   the lines granting the key that produced `signature` over `message` for
   `namespace`: a vector, empty when none, or nil when neither reader
   could judge. In process the signature is verified first. The
   ssh-keygen fallback (`-Y find-principals`) matches the signature's key
   against the registry without checking the signature over the message;
   use `verify-bytes` for a verdict on the message. Beside `defaults`,
   opts takes :verify-time, the java.time.Instant at which a line's
   validity window is judged, passed to ssh-keygen as `-Overify-time`."
  ([allowed-signers message signature namespace]
   (find-principals allowed-signers message signature namespace nil))
  ([allowed-signers message signature namespace opts]
   (let [allowed-signers (path-string :allowed-signers allowed-signers)]
     (check-bytes! :message message)
     (check-signature! signature)
     (check-namespace! namespace)
     (let [[opts verify-time] (verify-options opts)
           text (registry-text allowed-signers)
           in-process (judged (when text (sshsig/find-principals text message signature namespace
                                                                 (in-process-options verify-time))))]
       (cond
         (some? in-process) in-process
         (not (ssh-keygen-available? opts)) nil
         :else (with-registry-copy text allowed-signers
                 #(ssh-keygen-principals opts verify-time % message (signature-bytes signature) namespace)))))))
