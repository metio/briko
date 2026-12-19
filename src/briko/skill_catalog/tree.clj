;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.skill-catalog.tree
  "The skills/ tree of a repository as the files a briko.skill-catalog
   catalog is built from: read from the directory in a checkout, or
   staged onto a class directory with an index for a jar or a native
   image, which cannot list a directory of resources.

   A skills directory holds one directory per skill, named as
   briko.skill-manifest/valid-skill-name? asks and holding a SKILL.md.
   Every file below a skill is listed by its path relative to the skill,
   with / separators. A listing refuses a symbolic link anywhere, the
   skill directory itself included, anything that is neither a regular
   file nor a directory, and a path briko.skill-manifest/valid-relative-path?
   refuses, so a skill accepted here is one a manifest can name, and a
   link cannot make a skill serve a file from outside the tree.

   `stage!` copies every skill below a resource root of a class directory
   and writes `index.edn` beside them:

       {:skills {\"<name>\" [\"SKILL.md\" \"references/a.md\" ...] ...}}

   with names and paths sorted. `read-index` reads that text back within
   bounds and checks every name and path again, so a tampered index
   cannot name a file outside its skill; `read-staged` reads the files it
   names through a function the caller passes, `classpath-reader` by
   default.

   A listing is bounded in entries (files and directories together), in
   depth and in skills, a file in bytes and the index in bytes; the
   limits are options of each call (see `defaults`). Directories are read
   with the JDK and files are written through briko.fs, whose :ops seam
   passes through `stage!`.

   The namespace loads neither briko.mcp nor JSON, so a build script that
   has briko on its classpath can require it to stage skills.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`, and the :path it concerns where there is one."
  (:require [babashka.fs :as fs]
            [briko.edn :as edn]
            [briko.fs :as bfs]
            [briko.skill-manifest :as sm]
            [briko.text :as text]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File InputStream IOException)
           (java.nio.file Files LinkOption OpenOption Path)
           (java.util Locale)))

(set! *warn-on-reflection* true)

(def skill-file sm/skill-file)

(def index-file
  "The name of the index below the resource root."
  "index.edn")

(def defaults
  "The bounds a call uses where the caller gives none.

   - :max-entries, the most files and directories one skill may hold: 1024.
   - :max-depth, the most path segments below a skill, the file's own
     included: 8.
   - :max-skills, the most skills a skills directory or an index may hold: 64.
   - :max-file-bytes, the largest file read or staged: 16 MiB, the Skills
     extension's ceiling for a whole skill.
   - :max-index-bytes, the longest index text read: 1 MiB."
  {:max-entries 1024
   :max-depth 8
   :max-skills 64
   :max-file-bytes (* 16 1024 1024)
   :max-index-bytes (* 1024 1024)})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::symbolic-link ::not-a-directory ::not-a-regular-file ::unsafe-name
    ::not-a-skill ::too-many ::too-deep ::too-large ::invalid-index ::missing ::unreadable})

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- shown
  "x as one short printable line for a message, so a file name holding a
   control character or an escape sequence cannot reach a terminal."
  [x]
  (text/cut (text/printable (str x)) 120))

(defn- refuse!
  "Throws the refusal `type` with `message` and `data`."
  ([type message] (refuse! type message {} nil))
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(def ^:private option-keys (set (keys defaults)))

(defn- options
  "`opts` over `defaults`, every bound a positive int; anything else is
   refused with ::invalid-arguments. `extra` names further keys the call
   takes."
  [opts extra]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-arguments "the options must be a map"))
  (when-let [unknown (seq (remove (into option-keys extra) (keys opts)))]
    (refuse! ::invalid-arguments (str "unknown options " (shown (vec unknown)))))
  (let [opts (merge defaults opts)]
    (doseq [k option-keys
            :let [v (get opts k)]]
      (when-not (and (int? v) (pos? (long v)))
        (refuse! ::invalid-arguments (str k " must be a positive int"))))
    opts))

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- path-of
  "`x`, a string, File or Path, as a Path."
  ^Path [x]
  (cond
    (instance? Path x) x
    (instance? File x) (.toPath ^File x)
    (and (string? x) (not (str/blank? x))) (.toPath (File. ^String x))
    :else (refuse! ::invalid-arguments "a directory is a non-blank string, a File or a Path")))

(defn- check-directory!
  "Refuses `dir` when it is a symbolic link or no directory."
  [^Path dir what]
  (when (Files/isSymbolicLink dir)
    (refuse! ::symbolic-link (str what " " (shown dir) " is a symbolic link") {:path (str dir)}))
  (when-not (Files/isDirectory dir no-follow)
    (refuse! ::not-a-directory (str what " " (shown dir) " is not a directory") {:path (str dir)})))

(defn- children
  "The entries of the directory `dir`, sorted by name. A directory that
   cannot be listed is refused with ::unreadable and `rel`, its path as
   the refusal shows it."
  [^Path dir rel]
  (let [entries (try
                  (fs/list-dir dir)
                  (catch IOException e
                    (refuse! ::unreadable (str "the directory " (shown rel) " cannot be read")
                             {:path rel} e)))]
    (vec (sort-by #(str (.getFileName ^Path %)) entries))))

(defn- folded
  "`s` lower-cased under the root locale, as a case-insensitive file
   system compares names."
  ^String [^String s]
  #_{:splint/disable [style/prefer-clj-string]}
  (.toLowerCase s Locale/ROOT))

(defn- collision
  "The first name of `names` that equals an earlier one but for case, or
   nil. A case-insensitive file system, the default on macOS, stores two
   such names as one file, so a skill holding both would lose one when
   staged."
  [names]
  (loop [seen {}
         ns (seq names)]
    (when ns
      (let [n (first ns)
            k (folded n)
            earlier (get seen k)]
        (if (and earlier (not= n earlier))
          n
          (recur (assoc seen k n) (next ns)))))))

(defn tree
  "Every file below the skill directory `dir` (a string, File or Path),
   as a sorted vector of paths relative to it with / separators.

   Refuses with ::symbolic-link a symbolic link anywhere below `dir` or
   `dir` being one, ::not-a-directory when `dir` is no directory,
   ::not-a-regular-file anything that is neither a regular file nor a
   directory, ::unsafe-name a path briko.skill-manifest/valid-relative-path?
   refuses, ::too-many more than :max-entries files and directories and
   ::too-deep a path of more than :max-depth segments (see `defaults`),
   ::unsafe-name two entries of one directory whose names differ only in
   case, and ::unreadable a directory that cannot be listed.
   The walk stops at the first refusal, so a huge tree is not read to its
   end. Empty directories add no path."
  ([dir] (tree dir nil))
  ([dir opts]
   (let [{:keys [max-entries max-depth]} (options opts #{})
         root (path-of dir)
         seen (volatile! 0)
         rel-of (fn [^Path p] (str/replace (str (.relativize root p)) File/separator "/"))]
     (check-directory! root "the skill directory")
     (letfn [(walk [^Path p ^long depth]
               (into []
                     (mapcat
                      (fn [^Path child]
                        (let [rel (str/replace (str (.relativize root child)) File/separator "/")]
                          (when (> (long (vswap! seen inc)) (long max-entries))
                            (refuse! ::too-many (str "the skill " (shown root) " holds more than "
                                                     max-entries " files and directories")
                                     {:path (str root)}))
                          (when (> depth (long max-depth))
                            (refuse! ::too-deep (str "the skill file " (shown rel) " lies deeper than "
                                                     max-depth " segments")
                                     {:path rel}))
                          (cond
                            (Files/isSymbolicLink child)
                            (refuse! ::symbolic-link (str "the skill file " (shown rel) " is a symbolic link")
                                     {:path rel})

                            (not (sm/valid-relative-path? rel))
                            (refuse! ::unsafe-name (str "the skill file " (shown rel)
                                                        " has a name a skill may not serve")
                                     {:path rel})

                            (Files/isDirectory child no-follow) (walk child (inc depth))
                            (Files/isRegularFile child no-follow) [rel]

                            :else (refuse! ::not-a-regular-file
                                           (str "the skill file " (shown rel) " is not a regular file")
                                           {:path rel})))))
                     (let [cs (children p (if (= p root) (str root) (rel-of p)))]
                       (when-let [n (collision (map #(str (.getFileName ^Path %)) cs))]
                         (refuse! ::unsafe-name
                                  (str "the skill " (shown root) " holds names that differ only in case, such as "
                                       (shown n))
                                  {:path (rel-of (.resolve p ^String n))}))
                       cs)))]
       (vec (sort (walk root 1)))))))

(defn skills
  "{name [relative path ...]} as a sorted map, for every skill directory
   below `skills-dir`, each listed by `tree` with the same `opts`.

   Every entry of `skills-dir` must be a skill: a directory whose name
   briko.skill-manifest/valid-skill-name? accepts (::unsafe-name
   otherwise) and that holds a SKILL.md (::not-a-skill otherwise). A
   regular file or a link among them is refused as `tree` refuses it,
   `skills-dir` being a link included. More than :max-skills skills are
   refused with ::too-many."
  ([skills-dir] (skills skills-dir nil))
  ([skills-dir opts]
   (let [{:keys [max-skills] :as opts} (options opts #{})
         root (path-of skills-dir)]
     (check-directory! root "the skills directory")
     (let [entries (children root (str root))]
       (when (> (count entries) (long max-skills))
         (refuse! ::too-many (str "the skills directory holds more than " max-skills " entries")
                  {:path (str root)}))
       (into (sorted-map)
             (for [^Path d entries
                   :let [n (str (.getFileName d))]]
               (do (when-not (sm/valid-skill-name? n)
                     (refuse! ::unsafe-name (str "the skills directory entry " (shown n) " is not a skill name")
                              {:path n}))
                   (let [files (tree d opts)]
                     (when-not (some #{skill-file} files)
                       (refuse! ::not-a-skill (str "the skill " n " has no " skill-file) {:path n}))
                     [n files]))))))))

(defn- read-bounded
  "The bytes of `in`, refusing with ::too-large more than `max-bytes`."
  ^bytes [^InputStream in ^long max-bytes what]
  (let [bs (.readNBytes in (int (min Integer/MAX_VALUE (inc max-bytes))))]
    (when (> (alength bs) max-bytes)
      (refuse! ::too-large (str what " is larger than " max-bytes " bytes") {:path what}))
    bs))

(defn- read-file
  "The bytes of the regular file `p`, opened without following a link,
   within `max-bytes`."
  ^bytes [^Path p max-bytes rel]
  (try
    (with-open [in (Files/newInputStream p (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
      (read-bounded in (long max-bytes) rel))
    (catch java.io.IOException e
      (refuse! ::unreadable (str "the skill file " (shown rel) " cannot be read") {:path rel} e))))

(defn read-tree
  "{name {relative path bytes}} for every skill below `skills-dir`, as
   `skills` lists them, ready for briko.skill-catalog/catalog. Each file
   is opened without following a link and refused with ::too-large over
   :max-file-bytes; ::unreadable when it cannot be read."
  ([skills-dir] (read-tree skills-dir nil))
  ([skills-dir opts]
   (let [{:keys [max-file-bytes] :as opts} (options opts #{})
         root (path-of skills-dir)]
     (into (sorted-map)
           (for [[n paths] (skills root opts)]
             [n (into (sorted-map)
                      (for [p paths]
                        [p (read-file (.resolve root (str n "/" p)) max-file-bytes (str n "/" p))]))])))))

(defn index-text
  "The text of `index` as `stage!` writes it: EDN with the skills and
   their paths sorted, the same whatever print vars the caller binds."
  [index]
  (edn/write-string {:skills (into (sorted-map) (for [[n paths] (:skills index)] [n (vec (sort paths))]))}))

(defn- check-resource-root!
  "Refuses a resource root that is not a relative path of safe segments."
  [resource-root]
  (when-not (sm/valid-relative-path? resource-root)
    (refuse! ::invalid-arguments
             "the resource root is a relative path of segments of A-Z a-z 0-9 . _ -, none . or ..")))

(defn stage!
  "Copies every skill below `skills-dir` into the class directory
   `classes-dir` as <resource-root>/<name>/<path>, and writes the index
   as <resource-root>/index.edn (see `index-text`). Returns the index,
   {:skills {name [path ...]}}.

   The skills are listed as `skills` lists them and each file is read as
   `read-tree` reads it, so every refusal of those applies. Directories
   are created through briko.fs/create-parents-within!, which refuses a
   symbolic link on the way below `classes-dir`, and each file is written
   by briko.fs/atomic-write!, which takes :ops from `opts`.
   `resource-root` is a relative path of safe segments (::invalid-arguments
   otherwise), such as \"kajero-skills\"."
  ([skills-dir classes-dir resource-root] (stage! skills-dir classes-dir resource-root nil))
  ([skills-dir classes-dir resource-root opts]
   (check-resource-root! resource-root)
   (let [{:keys [ops] :as opts} (options opts #{:ops})
         write-opts (cond-> {} ops (assoc :ops ops))
         classes (str (path-of classes-dir))
         listed (read-tree skills-dir (dissoc opts :ops))
         write! (fn [rel content]
                  (bfs/atomic-write! (bfs/create-parents-within! classes rel) content write-opts))
         index {:skills (into (sorted-map) (for [[n files] listed] [n (vec (keys files))]))}]
     (doseq [[n files] listed
             [p bs] files]
       (write! (str resource-root "/" n "/" p) bs))
     (write! (str resource-root "/" index-file) (index-text index))
     index)))

(defn- invalid-index!
  "Throws the ::invalid-index refusal with `message`."
  [message & [data]]
  (refuse! ::invalid-index (str "the skill index " message) (or data {})))

(defn- checked-index
  "`index` as `stage!` writes it, checked against the bounds of `opts`
   (see `read-index`), with names and paths sorted."
  [index {:keys [max-skills max-entries max-depth]}]
  (let [sks (:skills index)]
    (when-not (and (map? index) (= #{:skills} (set (keys index))) (map? sks))
      (invalid-index! "is not a map of :skills to a map"))
    (when (> (count sks) (long max-skills))
      (invalid-index! (str "names more than " max-skills " skills")))
    (doseq [[n paths] sks]
      (when-not (sm/valid-skill-name? n)
        (invalid-index! (str "names " (shown n) ", which is not a skill name") {:path (str n)}))
      (when-not (and (vector? paths) (<= (count paths) (long max-entries)))
        (invalid-index! (str "lists the files of " n " as something other than a vector of at most "
                             max-entries " paths")
                        {:path n}))
      (doseq [p paths]
        (when-not (sm/valid-relative-path? p)
          (invalid-index! (str "names " (shown p) " under " n ", which a skill may not serve") {:path n}))
        (when (> (count (str/split p #"/")) (long max-depth))
          (invalid-index! (str "names a path under " n " deeper than " max-depth " segments") {:path n})))
      (when-not (= (count paths) (count (distinct paths)))
        (invalid-index! (str "names a file of " n " twice") {:path n}))
      (when (collision (distinct (mapcat (fn [p]
                                           (let [segs (str/split p #"/")]
                                             (for [i (range 1 (inc (count segs)))]
                                               (str/join "/" (take i segs)))))
                                         paths)))
        (invalid-index! (str "names paths under " n " that differ only in case") {:path n}))
      (when-not (some #{skill-file} paths)
        (invalid-index! (str "names no " skill-file " for " n) {:path n})))
    {:skills (into (sorted-map) (for [[n paths] sks] [n (vec (sort paths))]))}))

(defn read-index
  "The index the text `s` holds (a string, or a byte array of UTF-8),
   {:skills {name [path ...]}} with names and paths sorted, read with
   briko.edn within :max-index-bytes and checked as `stage!` writes it:
   exactly the key :skills, a map of at most :max-skills skill names
   briko.skill-manifest/valid-skill-name? accepts, each to a vector of at
   most :max-entries distinct paths of at most :max-depth segments that
   briko.skill-manifest/valid-relative-path? accepts, SKILL.md among
   them, no two of which, nor two of their directories, differ only in
   case. Refuses with ::too-large a longer text, ::invalid-index anything
   else that does not fit (text that is no EDN or no UTF-8 included), and
   ::invalid-arguments anything but a string or bytes."
  ([s] (read-index s nil))
  ([s opts]
   (let [{:keys [max-index-bytes] :as opts} (options opts #{})
         read-opts {:max-bytes max-index-bytes :max-depth 4}
         index (try
                 (cond
                   (string? s) (edn/read-string s read-opts)
                   (bytes? s) (edn/read-bytes s read-opts)
                   :else (refuse! ::invalid-arguments "the index text must be a string or a byte array"))
                 (catch clojure.lang.ExceptionInfo e
                   (case (:type (ex-data e))
                     ::invalid-arguments (throw e)
                     :briko.edn/too-large
                     (refuse! ::too-large (str "the skill index is larger than " max-index-bytes " bytes") {} e)
                     (invalid-index! "is not EDN as this namespace writes it"))))]
     (checked-index index opts))))

(defn classpath-reader
  "A function of a resource path to its bytes from the class loader
   `loader` (the calling thread's context class loader by default), or
   nil when the loader holds no such resource. Bytes beyond
   :max-file-bytes are refused with ::too-large."
  ([] (classpath-reader (.getContextClassLoader (Thread/currentThread)) nil))
  ([loader] (classpath-reader loader nil))
  ([loader opts]
   (let [{:keys [max-file-bytes]} (options opts #{})]
     (fn [path]
       (when-let [u (io/resource path loader)]
         (try
           (with-open [in (.openStream ^java.net.URL u)]
             (read-bounded in (long max-file-bytes) path))
           (catch java.io.IOException e
             (refuse! ::unreadable (str "the resource " (shown path) " cannot be read") {:path path} e))))))))

(defn read-staged
  "{name {relative path bytes}} for every file `index` names below
   `resource-root`, each read through `read-resource`, a function of a
   resource path (\"<resource-root>/<name>/<path>\") to its bytes or nil,
   such as one from `classpath-reader`. A path the function finds nothing
   at is refused with ::missing. `index` is checked again as
   `read-index` checks it, so a hand-built index is held to the same
   rules."
  ([index resource-root] (read-staged index resource-root (classpath-reader)))
  ([index resource-root read-resource]
   (check-resource-root! resource-root)
   (when-not (fn? read-resource)
     (refuse! ::invalid-arguments "read-resource must be a function"))
   (let [index (checked-index index defaults)]
     (into (sorted-map)
           (for [[n paths] (:skills index)]
             [n (into (sorted-map)
                      (for [p paths
                            :let [rp (str resource-root "/" n "/" p)
                                  bs (read-resource rp)]]
                        (if (bytes? bs)
                          [p bs]
                          (refuse! ::missing (str "the skill index names " n "/" p
                                                  ", which the class path does not hold")
                                   {:path (str n "/" p)}))))])))))

(defn read-staged-index
  "The index below `resource-root` read through `read-resource` (see
   `read-staged`) and checked by `read-index` with `opts`, or nil when
   there is none, as in a checkout run without a build."
  ([resource-root read-resource] (read-staged-index resource-root read-resource nil))
  ([resource-root read-resource opts]
   (check-resource-root! resource-root)
   (when-let [bs (read-resource (str resource-root "/" index-file))]
     (read-index bs opts))))
