;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.fs
  "Writes files so that no reader sees them half-written and no other
   user can read what is private.

   `atomic-write!` replaces a file in one step: the content goes into a
   new temporary file in the same directory, created under a random name
   that no other writer can share, and is renamed over the target only
   once it is complete. A reader sees the old content or the new, never a
   mix, and two writers racing on one path each install a whole file.
   When the file system cannot rename atomically, the write is refused;
   it never falls back to a copy that a reader could see half done. With
   :mode the staged file carries its final permissions before the rename,
   so the path never shows the file with the umask's mode; where those
   need a chmod by name (no /proc/self/fd, as on macOS) and the directory
   is open to other users, the file is staged in the nearest directory
   above it that is not, and renamed from there. With
   `:symlink :follow` a symbolic link at the path is followed and the file
   it ends at is replaced, so the link stays.

   `atomic-create!` creates a file exactly once: staged beside the path
   and hard-linked into place, so it appears whole or not at all, and a
   second writer, or anything already at the path, is refused rather than
   replaced.

   `replace-symlink!` points a symbolic link somewhere else in one rename,
   so a reader of the path finds the old link or the new one and never
   nothing.

   `relative-parts` and `relative-path` check a name taken from untrusted
   input, such as an archive entry, before it is joined to a root: no
   absolute path, no `..` and no NUL. `resolve-within` and
   `create-parents-within!` add the file system's side: no directory on
   the way from the root to the file may be a symbolic link, so a write
   cannot be led outside the root.

   Each writing step (write, force, link, rename, delete) goes through
   the FileOps protocol, given as the :ops option, so a test can fail
   any one of them with `briko.fs.fake`.

   `attributes` and `ownership-problem` read what is at a path without
   following a link: its type, its owner and its permissions, through
   the Inspect protocol given as the :inspect option, so a test can
   show a file owned by somebody else with `briko.fs.fake/inspect`.
   `ensure-private-directory!` creates a directory rwx------ or checks
   that an existing one is a real directory of this user, narrowing its
   permissions through an open descriptor when asked to, never through a
   link. `delete-tree!` removes a tree without following any symbolic
   link in it.

   `write-private!` and `create-private-directory!` create a file
   rw------- or a directory rwx------ with the permissions given in the
   same system call that creates it, so no other user can open it in
   between, whatever the umask. Neither replaces anything that exists, a
   symbolic link included, so a planted file or link is refused rather
   than written through.

   A file system without POSIX permissions, or one that ignores the mode
   it is given (such as vfat on Linux), cannot keep a file private. Every
   private creation reads the permissions back before writing anything
   and refuses with ::not-posix, removing what it created, when they are
   wider than asked for.

   Content is a string, written as UTF-8, or a byte array. Every refusal
   is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and the :file it concerns."
  (:require [briko.protocol :as protocol]
            [babashka.fs :as fs]
            [briko.exit :as exit]
            [clojure.set :as set]
            [clojure.string :as str])
  (:import (java.io IOException)
           (java.nio ByteBuffer)
           (java.nio.channels FileChannel)
           (java.nio.charset StandardCharsets)
           (java.nio.file CopyOption FileAlreadyExistsException Files LinkOption OpenOption Path
                          StandardCopyOption StandardOpenOption)
           (java.nio.file.attribute BasicFileAttributes FileAttribute PosixFilePermission PosixFilePermissions)
           (java.util Arrays HashSet Set UUID)))

(set! *warn-on-reflection* true)

(defprotocol FileOps
  "The steps by which this namespace writes a file, so a test can make any
   one of them fail, or stage a race between two of them. `real-ops`
   performs them; `briko.fs.fake` scripts them over `real-ops`. Every
   write takes its implementation as the :ops option."
  (-write! [ops channel bs] "Writes the whole byte array bs to the FileChannel channel.")
  (-force! [ops channel] "Forces the content and metadata of the FileChannel channel to disk.")
  (-force-directory! [ops dir] "Forces the directory at the Path dir to disk, so a rename or link in it survives a crash.")
  (-link! [ops link existing]
    "Creates a hard link at the Path link to the file at the Path existing, throwing
     FileAlreadyExistsException when anything is at link and UnsupportedOperationException
     where the file system has no hard links.")
  (-move! [ops from to]
    "Renames the Path from over the Path to in one atomic step, throwing
     AtomicMoveNotSupportedException where the file system cannot.")
  (-delete! [ops p]
    "Deletes the file, symbolic link or empty directory at the Path p, not
     following a link, and does nothing when nothing is there."))

(defn- write-all!
  "Writes the whole byte array bs to channel."
  [^FileChannel channel ^bytes bs]
  (let [buffer (ByteBuffer/wrap bs)]
    (while (.hasRemaining buffer)
      (.write channel buffer))))

(defrecord RealOps []
  FileOps
  (-write! [_ channel bs] (write-all! channel bs))
  (-force! [_ channel] (.force ^FileChannel channel true))
  (-force-directory! [_ dir]
    (with-open [channel (FileChannel/open ^Path dir (into-array OpenOption [StandardOpenOption/READ]))]
      (.force channel true)))
  (-link! [_ link existing] (Files/createLink ^Path link ^Path existing))
  (-move! [_ from to]
    (Files/move ^Path from ^Path to (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE])))
  (-delete! [_ p] (Files/deleteIfExists ^Path p)))

(def real-ops
  "The FileOps that act on the file system itself."
  (->RealOps))

(def defaults
  "The options a write uses where the caller gives none.

   - :fsync?, whether the data reaches the disk before the call returns:
     true. `atomic-write!` forces the temporary file before the rename and
     the directory after it, so the new content survives a crash once the
     call has returned; `atomic-create!` the same around the link;
     `write-private!` forces the file. A caller writing
     a cache or other content it can rebuild passes false.
   - :private?, for `atomic-write!` only, whether the file is created
     rw-------: false, which creates it with the mode a new file gets
     under the umask.
   - :mode, for `atomic-write!` and `atomic-create!`, the permissions of
     the new file: nil, the umask's mode for `atomic-write!` and rw------- for
     `atomic-create!`. A string such as \"rwxr-xr-x\" or a set of
     java.nio.file.attribute.PosixFilePermission sets exactly those
     permissions, whatever the umask; :keep takes the permissions of the
     regular file the write replaces (`atomic-write!` only).
   - :symlink, for `atomic-write!` only, what a symbolic link at the path
     means: :replace, the link is replaced by the file. :follow writes the
     file the link chain ends at instead.
   - :root, for `atomic-write!` with `:symlink :follow` only, a directory
     the followed file must lie in: nil, anywhere.
   - :replace-file?, for `replace-symlink!` only, whether a regular file
     at the path may be replaced by the link: false.
   - :on-narrowed, for `atomic-write!`, `atomic-create!` and
     `write-if-changed!`, what happens
     when :mode holds permissions the umask removed and they cannot be
     added back safely: nil, the write is refused with ::not-posix. A
     function keeps the narrower mode the umask allowed and is called
     once the file is in place with {:file path :requested mode :granted
     mode}, both modes as strings such as \"rw-rw-r--\". Where
     /proc/self/fd exists the permissions are added through the open
     file. Without it, as on macOS, the file is staged in a directory no
     other user can change, beside the path or in a directory above it,
     and its mode set there by name, where no planted link can redirect
     the chmod; only when every directory on the way is open to other
     users is the function called.
   - :ops, the FileOps that perform the writing steps: `real-ops`. A test
     passes a fake from `briko.fs.fake` to make a step fail."
  {:fsync? true
   :private? false
   :mode nil
   :symlink :replace
   :root nil
   :replace-file? false
   :on-narrowed nil
   :ops real-ops})

(def max-links
  "How many symbolic links `atomic-write!` follows in one chain with
   `:symlink :follow` before it refuses with ::too-many-links; the bound
   Linux puts on resolving one path."
  40)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-input ::no-directory ::exists ::is-directory ::not-posix ::not-atomic
    ::too-many-links ::outside-root ::escapes ::through-symlink ::failed ::not-private})

(defn- refuse!
  "Throws an ex-info with message and data, its :type set to type and its
   cause to cause, if given."
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- options
  "opts merged over `defaults`, refused unless every key is in allowed
   and every key in flags is true or false."
  [opts allowed flags]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [k flags]
      (when-not (boolean? (get opts k))
        (refuse! ::invalid-options (str k " must be true or false") {:option k})))
    (when-not (protocol/implements? FileOps (:ops opts))
      (refuse! ::invalid-options ":ops must implement briko.fs/FileOps" {:option :ops}))
    (when-not (or (nil? (:on-narrowed opts)) (fn? (:on-narrowed opts)))
      (refuse! ::invalid-options ":on-narrowed must be nil or a function" {:option :on-narrowed}))
    opts))

(defn- path-of
  "The absolute path p names, a non-blank string, a Path or a File, or a
   refusal of type (default ::invalid-input) naming it what, with data.
   A name holding NUL or one the platform cannot encode is refused too;
   the refusal never quotes it."
  (^Path [p] (path-of p ::invalid-input "the path" {}))
  (^Path [p type what data]
   (when-not (or (and (string? p) (not (str/blank? p))) (instance? Path p) (instance? java.io.File p))
     (refuse! type (str what " must be a non-blank string, a Path or a File") data))
   (try
     (.toAbsolutePath (fs/path p))
     ;; InvalidPathException, which babashka does not expose
     (catch IllegalArgumentException e
       (refuse! type (str what " is not a valid path name") data e)))))

(defn- bytes-of
  "The bytes of content, a string written as UTF-8 or a byte array, or an
   ::invalid-input refusal."
  ^bytes [content]
  (cond
    (string? content) (.getBytes ^String content StandardCharsets/UTF_8)
    (bytes? content) content
    :else (refuse! ::invalid-input "the content must be a string or a byte array" {})))

(defn- io-message
  "The message of e for a refusal, or its class name when it has none."
  [^Throwable e]
  (or (ex-message e) (.getName (class e))))

;; Permissions

(def ^:private private-file "rw-------")
(def ^:private private-dir "rwx------")

(defn- attrs
  "The FileAttribute array that creates a file with the permission set
   perms."
  ^"[Ljava.nio.file.attribute.FileAttribute;" [^Set perms]
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute perms)]))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private follow (make-array LinkOption 0))

(defn- permissions-of
  "The POSIX permissions of p, not following a link, or nil when the
   file system has none."
  [^Path p]
  (try
    (Files/getPosixFilePermissions p no-follow)
    (catch UnsupportedOperationException _ nil)))

(defn- check-within!
  "Refuses, after deleting p, when p carries a permission granted does
   not hold. Runs before anything is written to p."
  [^Path p ^Set granted]
  (let [actual (permissions-of p)]
    (when-not (and actual (every? #(contains? granted %) actual))
      (Files/deleteIfExists p)
      (refuse! ::not-posix
               (str p " cannot be given its permissions: the file system "
                    (if actual
                      (str "gave it " (PosixFilePermissions/toString actual) " instead of "
                           (PosixFilePermissions/toString granted))
                      "has no POSIX permissions"))
               {:file (str p)}))))

(defn- unsupported-attrs!
  "Refuses with ::not-posix, caused by e, because the file system of p
   has no POSIX permissions."
  [^Path p ^Throwable e]
  (refuse! ::not-posix (str p " cannot be given its permissions: the file system has no POSIX permissions")
           {:file (str p)} e))

(defn- mode-of
  "The permission set a :mode option names, or nil for nil and :keep."
  ^Set [mode]
  (cond
    (or (nil? mode) (= :keep mode)) nil

    (string? mode)
    (try
      (PosixFilePermissions/fromString mode)
      (catch IllegalArgumentException e
        (refuse! ::invalid-options (str ":mode " (pr-str mode) " is not a permission string such as \"rwxr-xr-x\"")
                 {:option :mode} e)))

    (and (instance? Set mode) (every? #(instance? PosixFilePermission %) mode))
    (HashSet. ^java.util.Collection mode)

    :else
    (refuse! ::invalid-options ":mode must be nil, :keep, a permission string or a set of PosixFilePermission"
             {:option :mode})))

(def ^:private descriptor-dir
  "The directory that lists this process's open descriptors as entries a
   chmod follows to the open file itself. Linux has it; macOS has no
   /proc."
  "/proc/self/fd")

(defn- descriptors?
  "Whether this system lists open descriptors in `descriptor-dir`."
  []
  (Files/isDirectory (fs/path descriptor-dir) follow))

(defn- descriptor-path
  "The /proc/self/fd entry of an open channel on the file at p, found as
   the entry that is the same file as p, or nil when there is none: no
   /proc, or p no longer names the file the channel has open. A chmod of
   that entry changes the open file itself, whatever p names by then."
  [^Path p]
  (let [fds (fs/path descriptor-dir)]
    (when (descriptors?)
      (some (fn [entry]
              (try
                (when (Files/isSameFile entry p) entry)
                (catch IOException _ nil)))
            (fs/list-dir fds)))))

(defn- set-mode!
  "Gives the staged file at p, which this process has open, exactly the
   permissions perms. A chmod by name follows a symbolic link (NOFOLLOW is
   not honoured on Linux), so a link planted at p would hand the mode to
   whatever it points at; the chmod goes through the open descriptor
   instead and is refused where that cannot be found."
  [^Path p ^Set perms]
  (let [entry (or (descriptor-path p)
                  (refuse! ::not-posix (str p " cannot be given " (PosixFilePermissions/toString perms)
                                            ": the umask removed some of them and the open file cannot be"
                                            " reached through /proc/self/fd to add them")
                           {:file (str p)}))]
    (try
      (Files/setAttribute entry "posix:permissions" perms follow)
      (catch UnsupportedOperationException e (unsupported-attrs! p e)))
    (let [actual (Files/getPosixFilePermissions entry follow)]
      (when-not (= (set perms) (set actual))
        (refuse! ::not-posix (str p " cannot be given " (PosixFilePermissions/toString perms)
                                  ": the file system keeps " (PosixFilePermissions/toString actual))
                 {:file (str p)})))))

(declare real-user)

(defn- unix-attributes
  "The numeric owner, mode bits and device of p, not following a link, as
   {:uid :mode :dev}, or nil when nothing is there or the runtime reads no
   unix attributes."
  [^Path p]
  (try
    (let [^java.util.Map m (Files/readAttributes p "unix:uid,mode,dev" ^"[Ljava.nio.file.LinkOption;" no-follow)]
      {:uid (long (.get m "uid")) :mode (long (.get m "mode")) :dev (.get m "dev")})
    (catch UnsupportedOperationException _ nil)
    (catch IllegalArgumentException _ nil)
    (catch IOException _ nil)))

(defn- held-by?
  "Whether the file p, with the unix attributes attrs, belongs to root or
   to user: by uid where the user's is known, else by name."
  [^Path p attrs user]
  (or (zero? (long (:uid attrs)))
      (if (:uid user)
        (= (:uid attrs) (:uid user))
        (and (some? (:name user))
             (= (:name user) (try (str (Files/getOwner p no-follow)) (catch IOException _ nil)))))))

(defn- staging-dir
  "The directory to stage a file for dir in when its mode has to be set
   by name, or nil when there is none.

   It is the deepest directory on the real path of dir, on dir's device,
   that this process may write, such that no other user can change what a
   name below it leads to: every directory from the root down to it
   belongs to root or the current user and grants neither group nor
   others write, or carries the sticky bit, under which only the owner of
   an entry may rename or remove it. A chmod by name of a file this
   process created there reaches that file and no link or other file put
   in its place. Access control lists are not read."
  ^Path [^Path dir]
  (when-let [^Path real (try (.toRealPath dir follow) (catch IOException _ nil))]
    (let [user (real-user)
          dev (:dev (unix-attributes real))
          prefixes (reductions (fn [^Path p i] (.resolve p (.getName real (int i))))
                               (.getRoot real)
                               (range (.getNameCount real)))]
      (loop [[^Path p & more] prefixes
             best nil]
        (let [{:keys [mode] :as attrs} (when p (unix-attributes p))]
          (if-not (and attrs
                       (= 0040000 (bit-and (long mode) 0170000))
                       (held-by? p attrs user)
                       (or (zero? (bit-and (long mode) 0022)) (pos? (bit-and (long mode) 01000))))
            best
            (let [best (if (and (some? dev) (= dev (:dev attrs)) (Files/isWritable p)) p best)]
              (if more (recur more best) best))))))))

(defn- set-mode-by-name!
  "Gives the staged file at p, in a directory `staging-dir` chose,
   exactly the permissions perms by a chmod by name, which there reaches
   the file this process created."
  [^Path p ^Set perms]
  (when-not (Files/isRegularFile p no-follow)
    (refuse! ::failed (str p " is no longer the file staged there") {:file (str p)}))
  (try
    (Files/setPosixFilePermissions p perms)
    (catch UnsupportedOperationException e (unsupported-attrs! p e)))
  (let [actual (permissions-of p)]
    (when-not (= (set perms) (set actual))
      (refuse! ::not-posix (str p " cannot be given " (PosixFilePermissions/toString perms)
                                ": the file system keeps " (some-> actual PosixFilePermissions/toString))
               {:file (str p)}))))

(defn- restore-mode!
  "Gives the staged file at p exactly the permissions perms, the way
   `stage!` chose: :descriptor or :name."
  [how ^Path p ^Set perms]
  (case how
    :descriptor (set-mode! p perms)
    :name (set-mode-by-name! p perms)))

;; Writing through a channel

(defn- open-new
  "A channel on a new file at p, created with CREATE_NEW, so an existing
   file or symbolic link at p is refused with
   FileAlreadyExistsException. With perms the file is created with them,
   less what the umask removes; without, with the umask's mode."
  ^FileChannel [^Path p ^Set perms]
  (let [options (doto (HashSet.)
                  (.add StandardOpenOption/CREATE_NEW)
                  (.add StandardOpenOption/WRITE)
                  (.add LinkOption/NOFOLLOW_LINKS))]
    (if perms
      (try
        (FileChannel/open p ^Set options (attrs perms))
        (catch UnsupportedOperationException e (unsupported-attrs! p e)))
      (FileChannel/open p ^Set options (make-array FileAttribute 0)))))

(defn write-private!
  "Writes content to a new file at path, rw------- from the moment it
   exists, and returns the path as a string. Refuses with ::exists when
   anything is at path, a symbolic link included, and with ::not-posix
   on a file system that cannot keep the file private. Options :fsync?
   and :ops (see `defaults`). A write that fails removes the file it
   created."
  ([path content] (write-private! path content nil))
  ([path content opts]
   (let [{:keys [fsync? ops]} (options opts #{:fsync? :ops} #{:fsync?})
         p (path-of path)
         bs (bytes-of content)
         perms (PosixFilePermissions/fromString private-file)
         channel (try
                   (open-new p perms)
                   (catch FileAlreadyExistsException e
                     (refuse! ::exists (str p " already exists") {:file (str p)} e))
                   (catch IOException e
                     (refuse! ::failed (str p " cannot be created: " (io-message e)) {:file (str p)} e)))]
     (try
       (with-open [^FileChannel channel channel]
         (check-within! p perms)
         (-write! ops channel bs)
         (when fsync? (-force! ops channel)))
       (catch IOException e
         (Files/deleteIfExists p)
         (refuse! ::failed (str p " cannot be written: " (io-message e)) {:file (str p)} e))
       ;; Whatever was thrown, the file this call created is removed first.
       #_{:splint/disable [lint/catch-throwable]}
       (catch Throwable e
         (Files/deleteIfExists p)
         (throw e)))
     (str p))))

(defn create-private-directory!
  "Creates the directory dir rwx------, and every missing parent the same
   way, and returns its path as a string. Refuses with ::exists when
   anything is at dir: an existing directory may belong to somebody else
   or grant more. Refuses with ::not-posix, removing dir, on a file system
   that cannot keep it private."
  [dir]
  (let [p (path-of dir)
        parent (.getParent p)
        perms (PosixFilePermissions/fromString private-dir)]
    (try
      (when (and parent (not (Files/isDirectory parent follow)))
        (Files/createDirectories parent (attrs perms)))
      (Files/createDirectory p (attrs perms))
      (catch FileAlreadyExistsException e
        (refuse! ::exists (str p " already exists") {:file (str p)} e))
      (catch UnsupportedOperationException e
        (unsupported-attrs! p e))
      (catch IOException e
        (refuse! ::failed (str p " cannot be created: " (io-message e)) {:file (str p)} e)))
    (check-within! p perms)
    (str p)))

;; Atomic replacement

(defn- temp-name
  "A name for the temporary file of target: hidden, marked as briko's,
   and unique by the 122 random bits of a random UUID, so no two writers
   pick the same one. UUID/randomUUID draws from a SecureRandom the JDK
   creates on first use, which keeps a seeded generator out of a native
   image's heap."
  [^String target-name]
  (str "." target-name ".briko-" (str/replace (str (UUID/randomUUID)) "-" "") ".tmp"))

(defn staged?
  "Whether path names a file or link `atomic-write!` or
   `replace-symlink!` is still preparing, or left behind when the process
   died before the rename. A caller that lists a directory it writes into
   skips these, and may delete those older than any write can take. A
   file whose mode is set by name (see :on-narrowed in `defaults`) can be
   staged in a directory above the one it is written to. Refuses with
   ::invalid-input when path is no path."
  [path]
  (boolean (re-matches #"\..+\.briko-[0-9a-f]{32}\.tmp" (str (.getFileName (path-of path))))))

(defn- atomic-move-unsupported?
  "Whether e is java.nio.file.AtomicMoveNotSupportedException, named by
   string because babashka does not expose the class."
  [e]
  (= "java.nio.file.AtomicMoveNotSupportedException" (.getName (class e))))

(defn- open-temp
  "A new temporary file for target in dir, created with perms less what
   the umask removes, as [path channel]. Retries a name that already
   exists, which only a planted file can cause."
  [^Path dir ^Path target ^Set perms]
  (loop [attempt 0]
    (let [temp (.resolve dir ^String (temp-name (str (.getFileName target))))
          channel (try
                    (open-new temp perms)
                    (catch FileAlreadyExistsException e
                      (when (>= attempt 3)
                        (refuse! ::failed (str "no free temporary name beside " target) {:file (str target)} e))
                      nil))]
      (if channel
        [temp channel]
        (recur (inc attempt))))))

(defn- stage!
  "Creates the temporary file for target and says how its mode is made
   exactly perms once the content is in: {:temp path :channel channel
   :restore how}. :restore is nil when the umask removed nothing from
   perms, :descriptor where `descriptor-dir` reaches the open file, and
   otherwise :name, with the file staged in the directory `staging-dir`
   names, beside target or in a directory above it. Without such a
   directory it is :narrow with narrow?, keeping the umask's mode, and
   refused without. A refusal removes the file."
  [^Path dir ^Path target ^Set perms narrow?]
  (let [[^Path temp ^FileChannel channel] (open-temp dir target perms)
        discard! (fn []
                   (.close channel)
                   (Files/deleteIfExists temp))]
    (try
      (when perms (check-within! temp perms))
      (cond
        (or (nil? perms) (= (set perms) (set (permissions-of temp))))
        {:temp temp :channel channel}

        (descriptors?)
        {:temp temp :channel channel :restore :descriptor}

        :else
        (let [stage (staging-dir dir)]
          (cond
            (and stage (= stage (try (.toRealPath dir follow) (catch IOException _ nil))))
            {:temp (.resolve stage (.getFileName temp)) :channel channel :restore :name}

            stage
            (do (discard!)
                (let [[^Path temp ^FileChannel channel] (open-temp stage target perms)]
                  (try
                    (check-within! temp perms)
                    {:temp temp :channel channel :restore :name}
                    #_{:splint/disable [lint/catch-throwable]}
                    (catch Throwable e
                      (.close channel)
                      (Files/deleteIfExists temp)
                      (throw e)))))

            narrow?
            {:temp temp :channel channel :restore :narrow}

            :else
            (refuse! ::not-posix (str temp " cannot be given " (PosixFilePermissions/toString perms)
                                      ": the umask removed some of them, the open file cannot be reached"
                                      " through /proc/self/fd to add them, and no directory on the way to "
                                      dir " is closed to other users, where a chmod by name would be safe")
                     {:file (str temp)}))))
      ;; Whatever was thrown, the file this call created is removed first.
      #_{:splint/disable [lint/catch-throwable]}
      (catch Throwable e
        (discard!)
        (throw e)))))

(defn- write-temp!
  "Creates the temporary file for target and writes content to it.

   With perms the file is created with them less what the umask removes,
   so it never grants more than perms while it is written; the umask's
   removals are added back once the content is in and before the force,
   so the mode is on disk with the data (see `stage!` for where and how).

   Returns {:temp path}, which may lie in a directory above target's,
   with :narrowed {:requested mode :granted mode} when the file kept a
   narrower mode than perms."
  [ops ^Path dir ^Path target content ^Set perms fsync? narrow?]
  (let [{:keys [^Path temp ^FileChannel channel restore]} (stage! dir target perms narrow?)]
    (try
      (with-open [channel channel]
        (if (fn? content)
          (content channel)
          (-write! ops channel (bytes-of content)))
        (let [narrowed (when (= :narrow restore)
                         {:requested (PosixFilePermissions/toString perms)
                          :granted (PosixFilePermissions/toString (permissions-of temp))})]
          (when (#{:descriptor :name} restore)
            (restore-mode! restore temp perms))
          (when fsync? (-force! ops channel))
          (cond-> {:temp temp}
            narrowed (assoc :narrowed narrowed))))
      ;; Whatever was thrown, the file this call created is removed first.
      #_{:splint/disable [lint/catch-throwable]}
      (catch Throwable e
        (Files/deleteIfExists temp)
        (throw e)))))

(defn- follow-links
  "The path of the file the chain of symbolic links at p ends at: its
   real directory and its name. Refuses past `max-links` links, a chain
   that ends in a directory or in a directory that does not exist, and
   with root, a file outside root."
  ^Path [^Path p root]
  (let [^Path end (loop [p p
                         n 0]
                    (if (Files/isSymbolicLink p)
                      (if (>= n (long max-links))
                        (refuse! ::too-many-links (str p " is reached through more than " max-links
                                                       " symbolic links, or through a loop")
                                 {:file (str p)})
                        (recur (.resolve (.getParent p) (Files/readSymbolicLink p)) (inc n)))
                      p))
        name (some-> (.getFileName end) str)]
    (when (or (nil? name) (= "." name) (= ".." name) (Files/isDirectory end no-follow))
      (refuse! ::is-directory (str p " leads to the directory " end) {:file (str p)}))
    (let [^Path dir (try
                      (.toRealPath (.getParent end) follow)
                      (catch IOException e
                        (refuse! ::no-directory (str "the directory of " end ", which " p " leads to, does not exist")
                                 {:file (str p)} e)))
          file (.resolve dir ^String name)]
      (when root
        (let [^Path real-root (try
                                (.toRealPath (path-of root) follow)
                                (catch IOException e
                                  (refuse! ::invalid-options (str ":root " root " does not exist") {:option :root} e)))]
          ;; Path.startsWith compares whole names, so /a/bc is not inside /a/b
          (when-not (and #_{:splint/disable [style/prefer-clj-string]} (.startsWith file ^Path real-root)
                         (not= file real-root))
            (refuse! ::outside-root (str p " leads to " file ", outside " real-root)
                     {:file (str p) :root (str real-root)}))))
      file)))

(defn- check-write-options!
  "The permission set :mode names, after refusing with ::invalid-options
   an unknown :symlink, :root without :symlink :follow, a :root that is
   no path, and :private? together with :mode."
  [{:keys [private? mode symlink root]}]
  (when-not (#{:replace :follow} symlink)
    (refuse! ::invalid-options ":symlink must be :replace or :follow" {:option :symlink}))
  (when (and root (not= :follow symlink))
    (refuse! ::invalid-options ":root needs :symlink :follow" {:option :root}))
  (when (and root (not (or (string? root) (instance? Path root) (instance? java.io.File root))))
    (refuse! ::invalid-options ":root must be a string, a Path or a File" {:option :root}))
  (when (and private? (some? mode))
    (refuse! ::invalid-options ":private? and :mode exclude each other; :private? is :mode \"rw-------\""
             {:option :mode}))
  (mode-of mode))

(defn atomic-write!
  "Replaces the file at path with content in one atomic rename and
   returns the path of the file written as a string. content is a string
   (UTF-8), a byte array, or a function of a java.nio.channels.FileChannel
   that writes the content itself, for content too large to hold in
   memory.

   The directory of path must exist. What is at path is replaced, a
   symbolic link included: the link is replaced by the file, its target
   is left alone. With `:symlink :follow` the link chain at path is
   followed instead, up to `max-links` links, and the file it ends at is
   replaced, staged beside that file; the links stay as they are, the
   returned path is the file written, and a chain ending at a name that
   does not exist yet creates the file there, as writing through the link
   would. :root confines where that file may lie.

   The new file gets the mode a new file gets under the umask, or
   rw------- with :private?, or exactly :mode, set on the staged file
   before the rename, so the path never shows the file with another mode.
   `:mode :keep` copies the permissions of the regular file being
   replaced, or uses the umask's mode when there is none (nothing at the
   path, or a link being replaced). Owner and group are always the
   writer's; setuid, setgid and sticky bits never carry over.

   Refuses with ::not-atomic when the file system cannot rename
   atomically, ::no-directory when the directory is missing, ::not-posix
   when :private? or :mode is asked of a file system that cannot keep the
   permissions, ::too-many-links, ::is-directory and ::outside-root when
   a followed chain is too long, ends at a directory or leaves :root, and
   ::failed when writing or renaming fails. In every case, and when a
   content function throws, the temporary file is removed and the file at
   path is untouched. A content function's own exception is rethrown as
   it is. With :on-narrowed, a :mode the umask narrowed is kept narrower
   instead of refused where it cannot be restored safely (see
   `defaults`). Options
   :fsync?, :private?, :mode, :symlink, :root, :on-narrowed and :ops (see
   `defaults`)."
  ([path content] (atomic-write! path content nil))
  ([path content opts]
   (let [{:keys [fsync? private? mode symlink root on-narrowed ops] :as opts}
         (options opts #{:fsync? :private? :mode :symlink :root :on-narrowed :ops} #{:fsync? :private?})
         perms (check-write-options! opts)
         given (path-of path)]
     (when-not (or (fn? content) (string? content) (bytes? content))
       (refuse! ::invalid-input "the content must be a string, a byte array or a function of a FileChannel" {}))
     (when-not (and (.getParent given) (Files/isDirectory (.getParent given) follow))
       (refuse! ::no-directory (str "the directory of " given " does not exist") {:file (str given)}))
     (let [target (if (= :follow symlink) (follow-links given root) given)
           dir (.getParent target)
           perms (cond
                   private? (PosixFilePermissions/fromString private-file)
                   (= :keep mode) (when (Files/isRegularFile target no-follow) (permissions-of target))
                   :else perms)
           {:keys [temp narrowed]}
           (try
             (write-temp! ops dir target content perms fsync? (some? on-narrowed))
             (catch IOException e
               (refuse! ::failed (str target " cannot be written: " (io-message e)) {:file (str target)} e)))]
       (try
         (-move! ops temp target)
         ;; Whatever was thrown, the file this call created is removed first.
         #_{:splint/disable [lint/catch-throwable]}
         (catch Throwable e
           (Files/deleteIfExists temp)
           (cond
             (atomic-move-unsupported? e)
             (refuse! ::not-atomic (str target " cannot be replaced atomically on this file system")
                      {:file (str target)} e)

             (instance? IOException e)
             (refuse! ::failed (str target " cannot be replaced: " (io-message e)) {:file (str target)} e)

             :else (throw e))))
       (when fsync?
         (try
           (-force-directory! ops dir)
           (catch IOException e
             (refuse! ::failed (str "the directory of " target " cannot be forced to disk, so the new file"
                                    " is in place but may not survive a crash: " (io-message e))
                      {:file (str target)} e))))
       (when narrowed (on-narrowed (assoc narrowed :file (str target))))
       (str target)))))

;; Creating once

(defn atomic-create!
  "Creates the file at path holding content, whole and exactly once, and
   returns its path as a string. content is a string (UTF-8), a byte
   array, or a function of a java.nio.channels.FileChannel that writes the
   content itself.

   The content is staged in a uniquely named file beside path, forced to
   disk, and hard-linked to path; the link fails when anything is at path,
   so of two writers racing on one path exactly one creates the file and
   the other is refused, and a reader finds no file or the whole of it,
   never a part. Nothing at path is ever replaced, a symbolic link
   included.

   The file is rw------- unless :mode names other permissions (a string
   such as \"rw-r--r--\" or a set of PosixFilePermission), set on the
   staged file before the link, so the path never shows another mode.

   Refuses with ::exists when anything is at path, ::no-directory when its
   directory is missing, ::not-atomic when the file system has no hard
   links (the content is never written in place instead), ::not-posix
   when the file system cannot keep the mode, and ::failed when writing or
   linking fails, an IOException of a content function included. In every
   case the staged file is removed. Any other exception of a content
   function is rethrown as it is. Options :fsync?, :mode, :on-narrowed
   and :ops (see `defaults`); :mode :keep is refused, there being nothing
   to keep."
  ([path content] (atomic-create! path content nil))
  ([path content opts]
   (let [{:keys [fsync? mode on-narrowed ops]} (options opts #{:fsync? :mode :on-narrowed :ops} #{:fsync?})
         _ (when (= :keep mode)
             (refuse! ::invalid-options ":mode :keep needs a file to keep the mode of" {:option :mode}))
         perms (or (mode-of mode) (PosixFilePermissions/fromString private-file))
         target (path-of path)
         dir (.getParent target)]
     (when-not (or (fn? content) (string? content) (bytes? content))
       (refuse! ::invalid-input "the content must be a string, a byte array or a function of a FileChannel" {}))
     (when-not (and dir (Files/isDirectory dir follow))
       (refuse! ::no-directory (str "the directory of " target " does not exist") {:file (str target)}))
     ;; The link below decides; this check only spares staging content
     ;; that cannot be installed.
     (when (Files/exists target no-follow)
       (refuse! ::exists (str target " already exists") {:file (str target)}))
     (let [{:keys [temp narrowed]}
           (try
             (write-temp! ops dir target content perms fsync? (some? on-narrowed))
             (catch IOException e
               (refuse! ::failed (str target " cannot be written: " (io-message e)) {:file (str target)} e)))]
       (try
         (-link! ops target temp)
         (catch FileAlreadyExistsException e
           (refuse! ::exists (str target " already exists") {:file (str target)} e))
         (catch UnsupportedOperationException e
           (refuse! ::not-atomic (str target " cannot be created whole: the file system has no hard links")
                    {:file (str target)} e))
         (catch IOException e
           (refuse! ::failed (str target " cannot be created: " (io-message e)) {:file (str target)} e))
         (finally
           (Files/deleteIfExists temp)))
       (when fsync?
         (try
           (-force-directory! ops dir)
           (catch IOException e
             (refuse! ::failed (str "the directory of " target " cannot be forced to disk, so the new file"
                                    " is in place but may not survive a crash: " (io-message e))
                      {:file (str target)} e))))
       (when narrowed (on-narrowed (assoc narrowed :file (str target))))
       (str target)))))

;; Containment below a root

(defn relative-parts
  "The components of name, a path relative to some root, as a vector of
   strings without empty and `.` components: \"./a//b/\" gives [\"a\"
   \"b\"] and \"./\" gives []. Refuses with ::escapes a name that is
   absolute, holds a `..` component or holds a NUL character, and with
   ::invalid-input anything but a string. Reads no file system."
  [name]
  (when-not (string? name)
    (refuse! ::invalid-input "the name must be a string" {}))
  (when (or (str/starts-with? name "/") (str/includes? name "\u0000"))
    (refuse! ::escapes (str (pr-str name) " is absolute or holds a NUL character") {:name name}))
  (let [parts (into [] (remove #(or (= "" %) (= "." %))) (str/split name #"/"))]
    (when (some #(= ".." %) parts)
      (refuse! ::escapes (str (pr-str name) " climbs out with ..") {:name name}))
    parts))

(defn relative-path
  "name as a normalised relative path, its `relative-parts` joined by /,
   such as \"a/b\" for \"./a//b/\". Refuses as `relative-parts` does,
   and with ::invalid-input a name that leaves no component, since it
   names the root itself."
  [name]
  (let [parts (relative-parts name)]
    (when (empty? parts)
      (refuse! ::invalid-input (str (pr-str name) " names the root itself") {:name name}))
    (str/join "/" parts)))

(defn link-within?
  "Whether a symbolic link at path, a relative path below some root such
   as \"a/b/l\", whose target is the string target, resolves inside that
   root. Reads no file system, so the answer holds for every root.

   The target must be relative, non-empty and free of NUL, and every
   `..` component must come before every other one and climb no higher
   than the link's directory is deep: \"../x\" from \"a/l\" stays inside,
   \"../..\" from \"a/l\" and \"b/../x\" anywhere do not. With every `..`
   first, the climb passes only through the directories above the link,
   so when those are real directories, as an unpacker that creates
   parents with `create-parents-within!` makes sure, the lexical answer
   is the physical one. A target that then descends through another link
   stays inside for the same reason: that link passed this check from its
   own directory. Anything but two strings is answered false."
  [path target]
  (let [parts (fn [s] (remove #(or (= "" %) (= "." %)) (str/split s #"/")))]
    (boolean
     (when (and (string? path) (string? target) (not= "" target)
                (not (str/starts-with? target "/")) (not (str/includes? target "\u0000")))
       (let [target-parts (parts target)
             ups (count (take-while #{".."} target-parts))
             depth (dec (count (parts path)))]
         (and (not-any? #{".."} (drop ups target-parts))
              (<= ups depth)))))))

(defn- real-root
  "The real path of the existing directory root, or a ::no-directory
   refusal."
  ^Path [root]
  (let [^Path real (try
                     (.toRealPath (path-of root) follow)
                     (catch IOException e
                       (refuse! ::no-directory (str "the root " root " does not exist") {:file (str root)} e)))]
    (when-not (Files/isDirectory real follow)
      (refuse! ::no-directory (str "the root " root " is not a directory") {:file (str root)}))
    real))

(defn- walk-within
  "The path name names below root, after checking each directory on the
   way from root to it that exists: a symbolic link is refused with
   ::through-symlink, anything else that is no directory with
   ::no-directory. A missing directory ends the walk, or with create? is
   created and the walk goes on."
  ^Path [root name create?]
  (let [parts (relative-parts name)
        ^Path base (real-root root)]
    (when (empty? parts)
      (refuse! ::invalid-input (str (pr-str name) " names the root itself") {:name name}))
    (loop [^Path dir base
           [part & more] (pop parts)]
      (if-not part
        (.resolve base ^String (str/join "/" parts))
        (let [next-dir (.resolve dir ^String part)
              check! (fn []
                       (cond
                         (Files/isSymbolicLink next-dir)
                         (refuse! ::through-symlink (str (pr-str name) " passes through the symbolic link " next-dir)
                                  {:name name :file (str next-dir)})

                         (not (Files/isDirectory next-dir no-follow))
                         (refuse! ::no-directory (str (pr-str name) " passes through " next-dir ", which is no directory")
                                  {:name name :file (str next-dir)})))]
          (cond
            (Files/exists next-dir no-follow)
            (do (check!) (recur next-dir more))

            (not create?)
            (.resolve base ^String (str/join "/" parts))

            :else
            (do (try
                  (Files/createDirectory next-dir (make-array FileAttribute 0))
                  (catch FileAlreadyExistsException _ (check!))
                  (catch IOException e
                    (refuse! ::failed (str next-dir " cannot be created: " (io-message e)) {:file (str next-dir)} e)))
                (recur next-dir more))))))))

(defn resolve-within
  "The absolute path name names below the directory root, as a string,
   once it is safe to write there: name passes `relative-path`, and every
   directory between root and the file that exists is a real directory,
   no symbolic link, so a write cannot be led outside root. root itself is
   resolved to its real path first and may be reached through links. The
   file at the end is not checked: it may be missing, or anything a
   writer replaces without following, as `atomic-write!` does.

   Refuses with ::escapes and ::invalid-input as `relative-path` does,
   ::no-directory when root is missing or a component on the way is no
   directory, and ::through-symlink when one is a symbolic link. The
   check sees the file system at one moment: whoever can swap a checked
   directory for a link before the write can still redirect it, so root
   must not be writable by anybody the check guards against."
  [root name]
  (str (walk-within root name false)))

(defn create-parents-within!
  "Creates the missing directories between root and the file name names
   below it, one at a time with the umask's mode, and returns the file's
   absolute path as a string. Each directory on the way is checked as
   `resolve-within` checks it, including one that another process
   created at the same moment, so none of them is created or entered
   through a symbolic link. Refuses as `resolve-within` does, and with
   ::failed when a directory cannot be created."
  [root name]
  (str (walk-within root name true)))

;; Symbolic links

(defn- link-target-of
  "The link target target as a Path, stored as given, or an
   ::invalid-input refusal when it is blank, of another type or no path."
  ^Path [target]
  (when-not (or (and (string? target) (not (str/blank? target))) (instance? Path target)
                (instance? java.io.File target))
    (refuse! ::invalid-input "the link target must be a non-blank string, a Path or a File" {}))
  (try
    (fs/path target)
    ;; InvalidPathException, which babashka does not expose
    (catch IllegalArgumentException e
      (refuse! ::invalid-input (str "the link target is not a path: " (ex-message e)) {} e))))

(defn replace-symlink!
  "Points the symbolic link at path to target in one atomic rename and
   returns path as a string: a reader of path finds the old link or the
   new one, never nothing. target is stored as given, so a relative
   target stays relative to the link's directory, and it need not exist:
   a dangling link is created as `ln -s` would, and a dangling link at
   path is replaced like any other.

   The new link is created beside path under a unique name and renamed
   over it. What is at path is replaced when it is a symbolic link,
   whatever it points at, a directory included; a regular file is
   replaced only with :replace-file?, and refused with ::exists
   otherwise. A directory at path (not a link to one) is refused with
   ::is-directory; the rename would fail on it in any case, so a
   directory that appears after the check is refused as ::failed.

   Refuses with ::no-directory when the directory of path is missing,
   ::not-atomic when the file system cannot rename atomically and
   ::failed when creating or renaming fails, removing the staged link.
   Options :fsync?, which forces the directory after the rename,
   :replace-file? and :ops (see `defaults`)."
  ([path target] (replace-symlink! path target nil))
  ([path target opts]
   (let [{:keys [fsync? replace-file? ops]}
         (options opts #{:fsync? :replace-file? :ops} #{:fsync? :replace-file?})
         p (path-of path)
         dir (.getParent p)
         link-target (link-target-of target)]
     (when-not (and dir (Files/isDirectory dir follow))
       (refuse! ::no-directory (str "the directory of " p " does not exist") {:file (str p)}))
     (cond
       (Files/isDirectory p no-follow)
       (refuse! ::is-directory (str p " is a directory") {:file (str p)})

       (and (Files/isRegularFile p no-follow) (not replace-file?))
       (refuse! ::exists (str p " is a regular file; pass :replace-file? to replace it") {:file (str p)}))
     (let [staged (loop [attempt 0]
                    (let [staged (.resolve dir ^String (temp-name (str (.getFileName p))))
                          created (try
                                    (Files/createSymbolicLink staged link-target (make-array FileAttribute 0))
                                    (catch FileAlreadyExistsException e
                                      (when (>= attempt 3)
                                        (refuse! ::failed (str "no free temporary name beside " p) {:file (str p)} e))
                                      nil)
                                    (catch IOException e
                                      (refuse! ::failed (str p " cannot be created: " (io-message e))
                                               {:file (str p)} e)))]
                      (if created staged (recur (inc attempt)))))]
       (try
         (-move! ops staged p)
         #_{:splint/disable [lint/catch-throwable]}
         (catch Throwable e
           (Files/deleteIfExists staged)
           (cond
             (atomic-move-unsupported? e)
             (refuse! ::not-atomic (str p " cannot be replaced atomically on this file system") {:file (str p)} e)

             (instance? IOException e)
             (refuse! ::failed (str p " cannot be replaced: " (io-message e)) {:file (str p)} e)

             :else (throw e))))
       (when fsync?
         (try
           (-force-directory! ops dir)
           (catch IOException e
             (refuse! ::failed (str "the directory of " p " cannot be forced to disk, so the new link"
                                    " is in place but may not survive a crash: " (io-message e))
                      {:file (str p)} e))))
       (str p)))))

(defn permissions
  "The POSIX permissions of path as a string such as \"rw-------\", not
   following a symbolic link, or nil on a file system without them."
  [path]
  (some-> (permissions-of (path-of path)) PosixFilePermissions/toString))

;; Inspection

(defprotocol Inspect
  "Reads what is at a path, never following a symbolic link, and who
   the current user is. `real-inspect` asks the file system;
   `briko.fs.fake/inspect` answers from a map, so a test can show a file
   another user owns."
  (-attributes [inspect p]
    "The attributes of what is at the Path p, not following a link, as
     {:type :uid :owner :permissions}, or nil when nothing is there.
     :type is :directory, :file, :symlink or :other; :uid the owner's
     numeric id or nil where the file system has none; :owner the
     owner's name; :permissions a string such as \"rwxr-xr-x\", or nil
     on a file system without POSIX permissions.")
  (-user [inspect]
    "The current user as {:uid :name}, :uid nil where it cannot be
     read."))

(defn- read-uid
  "The numeric owner of p by the unix attribute view, or nil where the
   file system or runtime has none."
  [^Path p ^"[Ljava.nio.file.LinkOption;" options]
  (try
    (let [uid (Files/getAttribute p "unix:uid" options)]
      (when (number? uid) (long uid)))
    (catch UnsupportedOperationException _ nil)
    (catch IllegalArgumentException _ nil)))

(defn- real-attributes
  "What `-attributes` answers for the real file system."
  [^Path p]
  (when-let [type (cond
                    (Files/isSymbolicLink p) :symlink
                    (Files/isDirectory p no-follow) :directory
                    (Files/isRegularFile p no-follow) :file
                    (Files/exists p no-follow) :other
                    :else nil)]
    (try
      {:type type
       :uid (read-uid p no-follow)
       :owner (str (Files/getOwner p no-follow))
       :permissions (some-> (permissions-of p) PosixFilePermissions/toString)}
      (catch java.nio.file.NoSuchFileException _ nil))))

(defn- real-user
  "The current user: the uid that owns /proc/self, which the kernel
   gives the reading process, and the user.name property."
  []
  {:uid (let [self (fs/path "/proc/self")]
          (when (Files/exists self follow)
            (read-uid self follow)))
   :name (System/getProperty "user.name")})

(defrecord RealInspect []
  Inspect
  (-attributes [_ p] (real-attributes p))
  (-user [_] (real-user)))

(def real-inspect
  "The Inspect that asks the file system."
  (->RealInspect))

(defn- inspect-of
  "The :inspect option of opts, `real-inspect` by default, after
   refusing unknown options and an :inspect that is no Inspect."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [inspect (get opts :inspect real-inspect)]
    (when-not (protocol/implements? Inspect inspect)
      (refuse! ::invalid-options ":inspect must implement briko.fs/Inspect" {:option :inspect}))
    inspect))

(defn attributes
  "The attributes of what is at path, not following a symbolic link, as
   {:type :uid :owner :permissions} (see `Inspect`), or nil when nothing
   is there. Option :inspect, the Inspect to ask: `real-inspect`."
  ([path] (attributes path nil))
  ([path opts]
   (-attributes (inspect-of opts #{:inspect}) (path-of path))))

(defn current-user
  "The current user as {:uid :name}. Option :inspect (see `attributes`)."
  ([] (current-user nil))
  ([opts] (-user (inspect-of opts #{:inspect}))))

(def ownership-problems
  "Every problem `ownership-problem` names."
  #{:missing :symlink :wrong-type :foreign-owner :group-writable :world-writable})

(defn- owned?
  "Whether attrs name user as their owner: by uid where both are known,
   else by name."
  [attrs user]
  (if (and (:uid attrs) (:uid user))
    (= (:uid attrs) (:uid user))
    (and (some? (:name user)) (= (:owner attrs) (:name user)))))

(defn- attributes-problem
  "The ownership problem of attrs for the expected type and user, or nil."
  [attrs type user]
  (let [perms (:permissions attrs)]
    (cond
      (nil? attrs) :missing
      (= :symlink (:type attrs)) :symlink
      (and type (not= type (:type attrs))) :wrong-type
      (not (owned? attrs user)) :foreign-owner
      (and perms (= \w (nth perms 4))) :group-writable
      (and perms (= \w (nth perms 7))) :world-writable)))

(defn ownership-problem
  "Why what is at path cannot be trusted to hold only what the current
   user put there, or nil when it can: it exists, is no symbolic link, is
   of :type when given (:directory or :file), is owned by the current
   user, and neither its group nor others may write it. The answer is one
   of `ownership-problems`. Nothing is followed, so a link is
   :symlink whatever it points at.

   Options :type and :inspect (see `attributes`). A file system without
   POSIX permissions passes the write checks: nothing there says who may
   write, so the owner check is all that holds."
  ([path] (ownership-problem path nil))
  ([path opts]
   (let [inspect (inspect-of opts #{:inspect :type})
         type (:type opts)]
     (when-not (contains? #{nil :directory :file} type)
       (refuse! ::invalid-options ":type must be :directory or :file" {:option :type}))
     (attributes-problem (-attributes inspect (path-of path)) type (-user inspect)))))

(defn- file-key
  "The file key of p, not following a link, or nil when there is none."
  [^Path p]
  (try
    (.fileKey (Files/readAttributes p BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" no-follow))
    (catch IOException _ nil)))

(defn- closed-name
  "The name of the directory p below its real parent when no other user
   can change what that name leads to (the parent is the directory
   `staging-dir` chooses for itself), else nil."
  ^Path [^Path p]
  (let [p (.toAbsolutePath p)]
    (when-let [^Path parent (when-let [^Path d (.getParent p)] (try (.toRealPath d follow) (catch IOException _ nil)))]
      (when (and (.getFileName p) (= parent (staging-dir parent)))
        (.resolve parent (.getFileName p))))))

(defn- narrow-directory-by-name!
  "Gives the directory p, which this process has open as the file with
   key, exactly perms by a chmod by name, where its parent is closed to
   other users so the name still leads to the opened directory."
  [^Path p key ^Set perms]
  (let [named (or (closed-name p)
                  (refuse! ::not-posix (str p " cannot be narrowed to rwx------: the open directory cannot be"
                                            " reached through /proc/self/fd, and its parent is open to other"
                                            " users, where a chmod by name is not safe")
                           {:file (str p)}))
        same? #(and (some? key) (Files/isDirectory named no-follow) (= key (file-key named)))]
    (when-not (same?)
      (refuse! ::failed (str p " is no longer the directory that was opened") {:file (str p)}))
    (Files/setPosixFilePermissions named perms)
    (when-not (same?)
      (refuse! ::failed (str p " is no longer the directory that was opened") {:file (str p)}))))

(defn- narrow-directory!
  "Gives the directory p exactly rwx------ through an open descriptor,
   so a link swapped in after the check cannot pass the mode on. Opening
   with NOFOLLOW_LINKS fails on a link. Without /proc/self/fd, as on
   macOS, the mode is set by name, and only where no other user can
   change what the name leads to."
  [^Path p]
  (let [perms (PosixFilePermissions/fromString private-dir)
        options (doto (HashSet.) (.add StandardOpenOption/READ) (.add LinkOption/NOFOLLOW_LINKS))]
    (try
      (with-open [_ (FileChannel/open p ^Set options (make-array FileAttribute 0))]
        (let [key (file-key p)]
          (if-let [entry (and (descriptors?) (descriptor-path p))]
            (Files/setAttribute entry "posix:permissions" perms follow)
            (if (descriptors?)
              (refuse! ::not-posix (str p " cannot be narrowed to rwx------: the open directory cannot be"
                                        " reached through /proc/self/fd")
                       {:file (str p)})
              (narrow-directory-by-name! p key perms)))))
      (catch UnsupportedOperationException e (unsupported-attrs! p e))
      (catch IOException e
        (refuse! ::failed (str p " cannot be narrowed to rwx------: " (io-message e)) {:file (str p)} e)))))

(defn ensure-private-directory!
  "Makes sure dir is a directory only the current user can enter, and
   returns its path as a string. A missing dir is created rwx------ with
   its missing parents, as `create-private-directory!` does. An existing
   one must be a real directory, no symbolic link, owned by the current
   user; its permissions must be exactly rwx------, or with
   `:existing :narrow` they are narrowed to that through an open
   descriptor of the directory, never by name, so a link swapped in
   cannot pass the mode on.

   Options:
     :existing  :refuse (default) refuses an existing directory that
                grants more than rwx------; :narrow narrows it
     :inspect   the Inspect that reads ownership (see `attributes`)

   Refuses with ::not-private, its :problem naming why (one of
   `ownership-problems`, or :too-open), and with ::not-posix and
   ::failed as `create-private-directory!` does."
  ([dir] (ensure-private-directory! dir nil))
  ([dir opts]
   (let [inspect (inspect-of opts #{:inspect :existing})
         existing (get opts :existing :refuse)
         p (path-of dir)
         check (fn []
                 (let [attrs (-attributes inspect p)
                       problem (attributes-problem attrs :directory (-user inspect))]
                   (when (and problem (not (#{:group-writable :world-writable} problem)))
                     (refuse! ::not-private (str p " is not a directory of this user: " (name problem))
                              {:file (str p) :problem problem}))
                   attrs))]
     (when-not (#{:refuse :narrow} existing)
       (refuse! ::invalid-options ":existing must be :refuse or :narrow" {:option :existing}))
     (when-not (-attributes inspect p)
       (try
         (create-private-directory! p)
         (catch clojure.lang.ExceptionInfo e
           ;; created by another process in between; checked below like any other
           (when-not (= ::exists (:type (ex-data e)))
             (throw e)))))
     (let [attrs (check)]
       (when-not (= private-dir (:permissions attrs))
         (when (= :refuse existing)
           (refuse! ::not-private (str p " grants " (or (:permissions attrs) "unknown permissions")
                                       ", more than rwx------")
                    {:file (str p) :problem :too-open}))
         (when-not (:permissions attrs)
           (unsupported-attrs! p (UnsupportedOperationException. "no POSIX permissions")))
         (narrow-directory! p)
         (let [narrowed (check)]
           (when-not (= private-dir (:permissions narrowed))
             (refuse! ::not-posix (str p " cannot be narrowed to rwx------: the file system keeps "
                                       (:permissions narrowed))
                      {:file (str p)})))))
     (str p))))

;; Removing a tree

(defn delete-tree!
  "Removes what is at path and, for a directory, everything below it,
   and returns true, or false when nothing was there. A symbolic link
   anywhere in the tree, path itself included, is removed as a link: its
   target, and whatever lies below a linked directory, stays untouched.
   The walk keeps its own stack, so a deep tree cannot exhaust the
   thread's.

   Every removal goes through the :ops FileOps (see `defaults`), so a
   test can fail one. Refuses with ::failed, naming the :file, when a
   directory cannot be listed or an entry cannot be removed; what was
   removed before stays removed. Whoever can write inside the tree while
   it is removed can swap a checked directory for a link before it is
   listed, so the tree must not be writable by anybody the walk guards
   against."
  ([path] (delete-tree! path nil))
  ([path opts]
   (let [{:keys [ops]} (options opts #{:ops} #{})
         root (path-of path)]
     (if-not (Files/exists root no-follow)
       false
       (loop [stack (list [root false])]
         (if-let [[^Path p listed?] (first stack)]
           (if (and (not listed?) (Files/isDirectory p no-follow))
             (let [children (try
                              (with-open [entries (Files/newDirectoryStream p)]
                                (vec entries))
                              (catch IOException e
                                (refuse! ::failed (str p " cannot be listed: " (io-message e)) {:file (str p)} e)))]
               (recur (into (conj (rest stack) [p true]) (map (fn [c] [c false])) children)))
             (do (try
                   (-delete! ops p)
                   (catch IOException e
                     (refuse! ::failed (str p " cannot be removed: " (io-message e)) {:file (str p)} e)))
                 (recur (rest stack))))
           true))))))

;; Writing only what changed

(defn- holds?
  "Whether the regular file at target, not followed through a link, holds
   exactly bs, reading at most one byte more than bs is long."
  [^Path target ^bytes bs]
  (and (Files/isRegularFile target no-follow)
       (= (alength bs) (Files/size target))
       (let [read (with-open [in (Files/newInputStream target (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
                    (.readNBytes in (inc (alength bs))))]
         (Arrays/equals bs ^bytes read))))

(defn write-if-changed!
  "Writes content to path as `atomic-write!` does with opts, unless the
   file there already holds exactly content with the permissions opts
   ask for, and returns whether it wrote. content is a string (UTF-8) or
   a byte array; a content function cannot be compared and is refused.
   With :private? or a :mode other than :keep, a file holding the same
   bytes with other permissions is written again, so the mode asked for
   always holds afterwards. A symbolic link at path is compared and
   replaced as `atomic-write!` treats it: as a link, unless `:symlink
   :follow`. Takes and refuses what `atomic-write!` takes and refuses.
   With :on-narrowed, where `atomic-write!` would keep a mode the umask
   narrowed, a file holding the same bytes with no permission beyond the
   mode asked for counts as the same, and is not written again; the
   function is called only for a file this call writes.

   Reading the file and replacing it are two steps: a writer in between
   is overwritten when the content differs and kept when it is the same,
   as with any read-then-write."
  ([path content] (write-if-changed! path content nil))
  ([path content opts]
   (let [{:keys [private? mode symlink root on-narrowed] :as checked}
         (options opts #{:fsync? :private? :mode :symlink :root :on-narrowed :ops} #{:fsync? :private?})
         _ (check-write-options! checked)
         bs (bytes-of content)
         given (path-of path)
         target (if (and (= :follow symlink) (Files/isDirectory (.getParent given) follow))
                  (follow-links given root)
                  given)
         wanted (cond private? (PosixFilePermissions/fromString private-file)
                      (= :keep mode) nil
                      :else (mode-of mode))
         same? (try
                 (and (holds? target bs)
                      (or (nil? wanted)
                          (let [actual (set (permissions-of target))]
                            (or (= (set wanted) actual)
                                (and on-narrowed
                                     (set/subset? actual (set wanted))
                                     (not (descriptors?))
                                     (nil? (staging-dir (.getParent target))))))))
                 (catch IOException _ false))]
     (if same?
       false
       (do (atomic-write! path bs opts)
           true)))))

;; Temporary directories

(def ^:private temp-dir-keys #{:dir :prefix :ops :registry})

(defn- temp-dir-options
  "The options of `private-temp-dir!`, checked."
  [opts]
  (let [{:keys [dir prefix registry] :as opts} (options opts temp-dir-keys #{})]
    (when-not (or (nil? prefix) (and (string? prefix) (not (str/includes? prefix "/"))))
      (refuse! ::invalid-options ":prefix must be a string without a /" {:option :prefix}))
    (when-not (or (nil? dir) (and (string? dir) (not (str/blank? dir))) (instance? Path dir) (instance? java.io.File dir))
      (refuse! ::invalid-options ":dir must be a non-blank string, a Path or a File" {:option :dir}))
    (when-not (or (nil? registry) (instance? briko.exit.Registry registry))
      (refuse! ::invalid-options ":registry must be made by briko.exit/registry" {:option :registry}))
    opts))

(defn- create-temp-dir!
  "Creates a fresh directory rwx------ in dir (default java.io.tmpdir)
   whose name starts with prefix, and returns its Path."
  ^Path [dir prefix]
  (let [^Path parent (if dir (path-of dir ::invalid-options ":dir" {:option :dir}) (fs/path (System/getProperty "java.io.tmpdir")))
        ^String prefix (or prefix "briko-")
        perms (PosixFilePermissions/fromString private-dir)
        ^Path p (try
                  (Files/createTempDirectory parent prefix (attrs perms))
                  (catch UnsupportedOperationException e
                    (unsupported-attrs! parent e))
                  (catch IOException e
                    (refuse! ::failed (str "no temporary directory can be created in " parent ": " (io-message e))
                             {:file (str parent)} e)))]
    (check-within! p perms)
    p))

(defn private-temp-dir!
  "Creates a fresh directory rwx------ and returns its path as a string;
   it is removed with everything in it, through `delete-tree!`, when the
   JVM exits. For a directory that lives as long as the process; prefer
   `with-private-temp-dir` for one that serves a call. The removal stays
   registered until the exit, removing nothing when the directory is
   gone by then.

   Options :dir, the existing directory to create it in (default the
   java.io.tmpdir system property), :prefix of its name (default
   \"briko-\"), :ops for the removal, and :registry, the briko.exit
   registry of the removal (default `briko.exit/default-registry`).
   Refuses with ::not-posix, removing the directory, on a file system
   that cannot keep it private, and with ::failed when it cannot be
   created."
  ([] (private-temp-dir! nil))
  ([opts]
   (let [{:keys [dir prefix ops registry]} (temp-dir-options opts)
         p (create-temp-dir! dir prefix)]
     (exit/register! (fn [] (delete-tree! p {:ops ops}))
                     (cond-> {:name (str "remove " p)} registry (assoc :registry registry)))
     (str p))))

(defn with-private-temp-dir
  "Calls (f dir) with a fresh directory rwx------, dir its path as a
   string, and removes it with everything in it once f returns or
   throws, or when the JVM exits while f runs, whichever comes first.
   Returns what f returns. Takes the options of `private-temp-dir!`, and
   refuses as it does. A removal that fails after f returned is thrown;
   one that fails after f threw is added to f's exception as suppressed."
  ([f] (with-private-temp-dir nil f))
  ([opts f]
   (let [{:keys [dir prefix ops registry]} (temp-dir-options opts)
         p (create-temp-dir! dir prefix)]
     (exit/call-with-cleanup (fn [] (delete-tree! p {:ops ops}))
                             (cond-> {:name (str "remove " p)} registry (assoc :registry registry))
                             (fn [] (f (str p)))))))
