;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.trust
  "An allow list in the style of direnv: a file that makes a program run
   code or change its environment, such as a project file a shell hook
   reads on entering a directory, takes effect only once the user has
   allowed exactly its current content.

   A decision is about a subject file and the files it pulls in, such
   as a local override beside it or a group file it names. Its key is
   the real path of the subject, so one file reached through two
   spellings is one decision, and the decision holds the `fingerprint`
   of every file's path and content. Editing, adding or removing any of
   them changes the fingerprint, and the subject reads as :changed until
   the user decides again.

   `status` answers :allowed, :denied, :changed or :unknown; `allowed?`
   is true for :allowed only. `allow!` and `deny!` record a decision for
   the content as it is now, and `revoke!` forgets it. A denial keeps a
   caller quiet about that content; once the content changes the user is
   asked again.

   Decisions live in a Store, given as the first argument. `file-store`
   keeps one EDN file per subject in a directory only the user can
   enter, written atomically and owner-only; `default-dir` places it
   under XDG_STATE_HOME. A store whose directory or entry another user
   owns, or that others may write, is refused, since whoever can write
   there could allow anything. `briko.trust.fake/store` keeps decisions
   in memory for tests.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [babashka.fs :as fs]
            [briko.digest :as digest]
            [briko.edn :as edn]
            [briko.fs :as bfs]
            [briko.paths :as paths]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream IOException InputStream)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption OpenOption Path)))

(set! *warn-on-reflection* true)

(defprotocol Store
  "Where decisions are kept, each under a key of 64 hex digits."
  (-read [store key] "The decision stored under key, a map, or nil when there is none.")
  (-write! [store key decision] "Stores the map decision under key, replacing any.")
  (-remove! [store key] "Forgets the decision under key; true when there was one."))

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-input ::unreadable ::too-large ::untrusted-store ::failed})

(defn- refuse!
  "Throws an ex-info with message and data, its :type set to type."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def defaults
  "The bounds of `fingerprint` where the caller gives none.

   - :max-bytes, the largest file read: 1 MiB.
   - :max-files, the most files one decision covers: 256."
  {:max-bytes (* 1024 1024)
   :max-files 256})

(def ^:private follow (make-array LinkOption 0))

(defn- options
  "opts merged over `defaults`, refused unless every key is in allowed and
   the bounds are positive integers."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [k [:max-bytes :max-files]]
      (when-not (and (pos-int? (get opts k)) (< (long (get opts k)) Integer/MAX_VALUE))
        (refuse! ::invalid-options (str k " must be a positive int") {:option k})))
    opts))

(defn- path-of
  "The absolute, normalised Path p names, or an ::invalid-input refusal."
  ^Path [p]
  (when-not (or (and (string? p) (not (str/blank? p)) (not (str/includes? p "\u0000")))
                (instance? Path p) (instance? java.io.File p))
    (refuse! ::invalid-input "a file must be a non-blank string, a Path or a File" {}))
  (.normalize (.toAbsolutePath ^Path (fs/path p))))

(defn- files-of
  "files, a path or a non-empty sequence of paths with the subject first,
   as a vector of Paths without repeats, within max-files."
  [files max-files]
  (let [files (if (sequential? files) (vec files) [files])]
    (when (empty? files)
      (refuse! ::invalid-input "a decision needs at least its subject file" {}))
    (when (< (long max-files) (count files))
      (refuse! ::too-large (str "a decision covers at most " max-files " files, not " (count files))
               {:limit max-files}))
    (into [] (distinct) (map path-of files))))

(defn- canonical
  "p as its real path when it exists, else as the real path of its
   directory and its name, else as given, so two spellings of one file
   fingerprint alike."
  ^Path [^Path p]
  (try
    (.toRealPath p follow)
    (catch IOException _
      (try
        (.resolve (.toRealPath (.getParent p) follow) (.getFileName p))
        (catch Exception _ p)))))

(defn- subject-of
  "The real path of the subject file p as a string, or a refusal when it
   is missing or no regular file."
  ^String [^Path p]
  (let [real (try
               (.toRealPath p follow)
               (catch IOException e
                 (refuse! ::unreadable (str p " does not exist") {:file (str p)} e)))]
    (when-not (Files/isRegularFile real follow)
      (refuse! ::unreadable (str p " is not a regular file") {:file (str p)}))
    (str real)))

(defn- read-bounded
  "The bytes of the regular file at p, followed through links, or nil
   when nothing is there. Refuses anything else but a regular file, so a
   FIFO cannot block the read, and a file of more than max-bytes."
  [^Path p max-bytes]
  (cond
    (not (Files/exists p follow)) nil
    (not (Files/isRegularFile p follow))
    (refuse! ::unreadable (str p " is not a regular file") {:file (str p)})
    :else
    (try
      (with-open [^InputStream in (Files/newInputStream p (make-array OpenOption 0))]
        (let [bs (.readNBytes in (int (inc (long max-bytes))))]
          (when (< (long max-bytes) (alength bs))
            (refuse! ::too-large (str p " holds more than " max-bytes " bytes") {:file (str p) :limit max-bytes}))
          bs))
      (catch java.nio.file.NoSuchFileException _ nil)
      (catch IOException e
        (refuse! ::unreadable (str p " cannot be read: " (or (ex-message e) (.getName (class e))))
                 {:file (str p)} e)))))

(defn- frame!
  "Writes bs to out preceded by its length in decimal and a colon, so no
   two different sequences of parts frame to the same bytes."
  [^ByteArrayOutputStream out ^bytes bs]
  (let [len (.getBytes (str (alength bs) ":") StandardCharsets/US_ASCII)]
    (.write out len 0 (alength len))
    (.write out bs 0 (alength bs))))

(defn- utf8
  "The UTF-8 bytes of s."
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn fingerprint
  "The SHA-256 fingerprint of files as 64 lowercase hex digits: of each
   file's real path (its directory's, for a file that is absent) and its
   content, or the mark that it is absent, in the order given. files is a path or a sequence of paths, the
   subject first; a path given twice counts once. A file is followed
   through links, so its content is what a reader of the path gets.
   Each path and content is framed by its length, so no two different
   sets of files share a fingerprint short of a SHA-256 collision.

   Options :max-bytes and :max-files (see `defaults`). Refuses with
   ::too-large past either, ::unreadable a path that is something other
   than a regular file or cannot be read, and ::invalid-input a path that
   is none."
  ([files] (fingerprint files nil))
  ([files opts]
   (let [{:keys [max-bytes max-files]} (options opts #{:max-bytes :max-files})
         out (ByteArrayOutputStream.)]
     (frame! out (utf8 "briko.trust/fingerprint-v1"))
     (doseq [^Path p (into [] (distinct) (map canonical (files-of files max-files)))]
       (frame! out (utf8 (str p)))
       (if-let [bs (read-bounded p max-bytes)]
         (do (frame! out (utf8 "present")) (frame! out bs))
         (frame! out (utf8 "absent"))))
     (digest/sha256-hex (.toByteArray out)))))

(defn- key-of
  "The store key of the subject path s."
  [^String s]
  (digest/sha256-hex s))

(defn- decision?
  "Whether d is a well-formed decision about subject."
  [d subject]
  (and (map? d)
       (= subject (:path d))
       (contains? #{:allow :deny} (:verdict d))
       (string? (:fingerprint d))
       (some? (re-matches #"[0-9a-f]{64}" (:fingerprint d)))))

(defn- store!
  "The store s, after refusing anything that is no Store."
  [s]
  (when-not (satisfies? Store s)
    (refuse! ::invalid-input "the store must implement briko.trust/Store" {}))
  s)

(defn status
  "What the user decided about files (see `fingerprint`) as they are now:
     :allowed  allowed, and nothing changed since
     :denied   denied, and nothing changed since
     :changed  decided about other content: a file was edited, added or
               removed since
     :unknown  never decided, revoked, or a stored decision that is not
               well formed (read as no decision rather than guessed at)

   Options :max-bytes and :max-files. Refuses as `fingerprint` does, and
   with ::unreadable when the subject is missing; a store refuses with
   ::untrusted-store when another user could have written it."
  ([store files] (status store files nil))
  ([store files opts]
   (store! store)
   (let [{:keys [max-files]} (options opts #{:max-bytes :max-files})
         subject (subject-of (first (files-of files max-files)))
         d (-read store (key-of subject))]
     (cond
       (not (decision? d subject)) :unknown
       (not= (:fingerprint d) (fingerprint files opts)) :changed
       (= :allow (:verdict d)) :allowed
       :else :denied))))

(defn allowed?
  "Whether files are allowed as they are now: `status` is :allowed."
  ([store files] (allowed? store files nil))
  ([store files opts] (= :allowed (status store files opts))))

(defn- decide!
  "Records verdict for files as they are now and returns the subject's
   real path."
  [store files opts verdict]
  (store! store)
  (let [{:keys [max-files]} (options opts #{:max-bytes :max-files})
        subject (subject-of (first (files-of files max-files)))]
    (-write! store (key-of subject) {:path subject :verdict verdict :fingerprint (fingerprint files opts)})
    subject))

(defn allow!
  "Allows files (see `fingerprint`) with the content they hold now, so
   `status` answers :allowed until one of them changes, and returns the
   subject's real path. Options and refusals as `status`."
  ([store files] (allow! store files nil))
  ([store files opts] (decide! store files opts :allow)))

(defn deny!
  "Denies files with the content they hold now, replacing an allowance,
   so `status` answers :denied until one of them changes, and returns the
   subject's real path. Options and refusals as `status`."
  ([store files] (deny! store files nil))
  ([store files opts] (decide! store files opts :deny)))

(defn revoke!
  "Forgets the decision about the subject file at path, which must still
   exist, and returns true when there was one. `status` then answers
   :unknown."
  [store path]
  (store! store)
  (boolean (-remove! store (key-of (subject-of (path-of path))))))

;; The file store

(def ^:private max-entry-bytes 16384)

(defn- check-owned!
  "Refuses with ::untrusted-store unless p is of type, owned by the
   current user and writable by nobody else. Returns false when nothing
   is at p, else true."
  [^Path p type inspect]
  (let [problem (bfs/ownership-problem p {:type type :inspect inspect})]
    (cond
      (nil? problem) true
      (= :missing problem) false
      :else (refuse! ::untrusted-store
                     (str p " cannot hold trust decisions: " (name problem))
                     {:file (str p) :problem problem}))))

(defn- entry-path
  "The file the decision under key lives in."
  ^Path [^Path dir key]
  (.resolve dir (str key ".edn")))

;; A record rather than a reify: babashka answers false to satisfies? for
;; a reify made before another type extends the protocol.
(defrecord FileStore [^Path dir ops inspect]
  Store
  (-read [_ key]
    (when (check-owned! dir :directory inspect)
      (let [f (entry-path dir key)]
        (when (check-owned! f :file inspect)
          (try
            (edn/read-file (str f) {:max-bytes max-entry-bytes :expect map?})
            (catch clojure.lang.ExceptionInfo e
              (when-not (edn/refusal? e)
                (throw e))))))))
  (-write! [_ key decision]
    (bfs/ensure-private-directory! dir {:inspect inspect})
    (bfs/atomic-write! (entry-path dir key) (edn/write-string decision) {:private? true :ops ops}))
  (-remove! [_ key]
    (if (check-owned! dir :directory inspect)
      (bfs/delete-tree! (entry-path dir key) {:ops ops})
      false)))

(defn file-store
  "A Store that keeps each decision as an EDN file in the directory dir,
   which it creates rwx------ on the first decision. Every read checks
   that dir and the entry are owned by the current user and writable by
   nobody else, and refuses with ::untrusted-store otherwise, since
   whoever can write there could allow anything. Entries are written
   atomically and rw-------, so a reader never sees half a decision.

   Options:
     :ops      the briko.fs/FileOps the writes go through
     :inspect  the briko.fs/Inspect the ownership checks ask"
  ([dir] (file-store dir nil))
  ([dir opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:ops :inspect} (keys opts)))]
     (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (let [ops (get opts :ops bfs/real-ops)
         inspect (get opts :inspect bfs/real-inspect)]
     (when-not (satisfies? bfs/FileOps ops)
       (refuse! ::invalid-options ":ops must implement briko.fs/FileOps" {:option :ops}))
     (when-not (satisfies? bfs/Inspect inspect)
       (refuse! ::invalid-options ":inspect must implement briko.fs/Inspect" {:option :inspect}))
     (->FileStore (path-of dir) ops inspect))))

(defn default-dir
  "Where `file-store` keeps the decisions of the program app: trust/ in
   app's directory under XDG_STATE_HOME, as a string. app is a plain
   name such as \"breto\". Options :getenv and :getprop, as in
   briko.paths."
  ([app] (default-dir app nil))
  ([app opts]
   (when-not (and (string? app) (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*" app))
     (refuse! ::invalid-input "app must be a plain name of letters, digits, ., _ and -" {}))
   (str (fs/path (paths/state-home opts) app "trust"))))
