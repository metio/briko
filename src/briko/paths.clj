;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.paths
  "Where a program keeps its files: the XDG base directories, the home
   directory, `~` in configured paths and in paths shown to a person, and
   an EDN configuration file read over defaults.

   The base directories follow the XDG Base Directory Specification 0.8.
   A variable that is unset, empty, blank or relative counts as unset,
   because the specification calls a relative path invalid and tells
   implementations to ignore it; the specification's default under the
   home directory applies instead. A list variable (XDG_CONFIG_DIRS,
   XDG_DATA_DIRS) drops its empty and relative entries one by one and
   falls back to its default when none is left. Every path is returned
   as a string as java.nio.file.Path prints it, without a trailing or
   doubled slash; `.` and `..` segments are kept, because resolving them
   without the file system can change which directory a path names.

   The home directory is $HOME when that is an absolute path, else the
   user.home system property, which the JVM and babashka take from the
   password database, when that is absolute. With neither, a function
   that needs the home directory refuses with ::no-home rather than
   resolving paths against the working directory or the file system
   root. Functions that do not need it, such as `config-home` with an
   absolute XDG_CONFIG_HOME, never look it up.

   Every function takes an optional map of options:

     :getenv   a function from a variable name to its value or nil;
               System/getenv by default
     :getprop  a function from a system property name to its value or
               nil; System/getProperty by default

   A map from names to values serves as either function; a vector is
   refused, because calling one with a name throws.

   `find-up` finds the nearest directory at or above a start that holds
   what a caller looks for, such as a project file, without climbing
   past a ceiling (the home directory by default) or into a directory
   another user owns or others may write; `files-named` is the predicate
   for marker files.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`. `load-edn-config` also passes on briko.edn's
   refusals, which carry the :file."
  (:require [briko.protocol :as protocol]
            [babashka.fs :as fs]
            [briko.edn :as edn]
            [briko.fs :as bfs]
            [clojure.string :as str])
  (:import (java.io IOException)
           (java.nio.file Files LinkOption Path)))

(set! *warn-on-reflection* true)

(def defaults
  "The environment the functions read where the caller gives no options."
  {:getenv (fn [n] (System/getenv ^String n))
   :getprop (fn [n] (System/getProperty ^String n))})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options ::invalid-input ::no-home ::missing})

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

(defn- env-options
  "opts merged over `defaults`, refused unless every key is in allowed
   and :getenv and :getprop are functions other than vectors."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [k [:getenv :getprop]]
      (let [f (get opts k)]
        (when-not (and (ifn? f) (not (vector? f)))
          (refuse! ::invalid-options (str k " must be a function") {:option k}))))
    opts))

(def ^:private env-keys (set (keys defaults)))

(defn- absolute
  "s as a Path prints it when it is a non-blank absolute path, else nil."
  [s]
  (when (and (string? s) (not (str/blank? s)) (neg? (.indexOf ^String s (int 0))))
    (let [p (fs/path s)]
      (when (fs/absolute? p)
        (str p)))))

(defn- home*
  "The home directory by the :getenv and :getprop of opts, or a ::no-home
   refusal."
  [{:keys [getenv getprop]}]
  (or (absolute (getenv "HOME"))
      (absolute (getprop "user.home"))
      (refuse! ::no-home
               "no home directory: $HOME is not an absolute path and neither is the user.home property"
               {})))

(defn home
  "The home directory: $HOME when it is an absolute path, else the
   user.home property when that is. Refuses with ::no-home otherwise."
  ([] (home nil))
  ([opts] (home* (env-options opts env-keys))))

(defn- under-home
  "The path of segments below the home directory, as a string."
  [opts & segments]
  (str (apply fs/path (home* opts) segments)))

(defn- base-dir
  "The absolute value of variable, else default-segments below the home
   directory."
  [opts variable & default-segments]
  (let [opts (env-options opts env-keys)]
    (or (absolute ((:getenv opts) variable))
        (apply under-home opts default-segments))))

(defn config-home
  "$XDG_CONFIG_HOME, or ~/.config when it is unset, blank or relative."
  ([] (config-home nil))
  ([opts] (base-dir opts "XDG_CONFIG_HOME" ".config")))

(defn data-home
  "$XDG_DATA_HOME, or ~/.local/share when it is unset, blank or relative."
  ([] (data-home nil))
  ([opts] (base-dir opts "XDG_DATA_HOME" ".local" "share")))

(defn state-home
  "$XDG_STATE_HOME, or ~/.local/state when it is unset, blank or relative."
  ([] (state-home nil))
  ([opts] (base-dir opts "XDG_STATE_HOME" ".local" "state")))

(defn cache-home
  "$XDG_CACHE_HOME, or ~/.cache when it is unset, blank or relative."
  ([] (cache-home nil))
  ([opts] (base-dir opts "XDG_CACHE_HOME" ".cache")))

(defn runtime-dir
  "$XDG_RUNTIME_DIR, or nil when it is unset, blank or relative. The
   specification defines no default: a directory owned by the user, mode
   0700, removed at logout, has no equivalent under the home directory,
   so a caller without one picks its own replacement and should warn."
  ([] (runtime-dir nil))
  ([opts]
   (let [opts (env-options opts env-keys)]
     (absolute ((:getenv opts) "XDG_RUNTIME_DIR")))))

(defn- dir-list
  "The absolute entries of the colon-separated variable, each once, or
   default when it holds none."
  [opts variable default]
  (let [opts (env-options opts env-keys)
        value ((:getenv opts) variable)
        dirs (when (string? value)
               (into [] (keep absolute) (str/split value #":")))]
    (if (seq dirs) (vec (distinct dirs)) default)))

(defn config-dirs
  "The absolute entries of $XDG_CONFIG_DIRS in order of preference, or
   [\"/etc/xdg\"] when it is unset or holds none."
  ([] (config-dirs nil))
  ([opts] (dir-list opts "XDG_CONFIG_DIRS" ["/etc/xdg"])))

(defn data-dirs
  "The absolute entries of $XDG_DATA_DIRS in order of preference, or
   [\"/usr/local/share\" \"/usr/share\"] when it is unset or holds none."
  ([] (data-dirs nil))
  ([opts] (dir-list opts "XDG_DATA_DIRS" ["/usr/local/share" "/usr/share"])))

(defn- expand-home*
  "`expand-home` over options already checked."
  [s opts]
  (cond
    (nil? s) nil
    (not (string? s)) (refuse! ::invalid-input (str "the path must be a string, not a " (.getName (class s))) {})
    (= "~" s) (home* opts)
    (str/starts-with? s "~/") (str (home* opts) (subs s 1))
    :else s))

(defn expand-home
  "s with a leading `~` replaced by the home directory, when s is `~` or
   starts with `~/`. Any other string, `~user/x` included, is returned as
   it is: a `~user` form names another user's home, which only the
   password database knows. nil passes through."
  ([s] (expand-home s nil))
  ([s opts] (expand-home* s (env-options opts env-keys))))

(defn- abbreviate-home*
  "`abbreviate-home` over options already checked."
  [s opts]
  (cond
    (nil? s) nil
    (not (string? s)) (refuse! ::invalid-input (str "the path must be a string, not a " (.getName (class s))) {})
    :else (let [home (try (home* opts)
                          (catch clojure.lang.ExceptionInfo e
                            (when-not (= ::no-home (:type (ex-data e))) (throw e))))]
            (cond
              (nil? home) s
              (= home s) "~"
              (str/starts-with? s (str home "/")) (str "~" (subs s (count home)))
              :else s))))

(defn abbreviate-home
  "s with the home directory it starts with replaced by `~`: the home
   directory itself becomes `~`, a path below it `~/…`, and the rest of s
   is kept as it is. The home directory is resolved as `home` does and
   matched on a path boundary only, so /home/sebastian stays as it is
   when the home directory is /home/seb. Any other string, a relative
   path included, is returned as it is, and so is every string when
   there is no home directory, since a display needs no refusal. The
   result of an absolute s reads back through `expand-home` to s. nil
   passes through."
  ([s] (abbreviate-home s nil))
  ([s opts] (abbreviate-home* s (env-options opts env-keys))))

;; Configuration files

(def ^:private config-keys
  (into env-keys #{:edn :home-paths :missing :empty :dangling}))

(defn- expand-value
  "v with `expand-home` applied to it when a string, else to each string
   one level inside it."
  [opts v]
  (cond
    (string? v) (expand-home* v opts)
    (map? v) (update-vals v #(if (string? %) (expand-home* % opts) %))
    (vector? v) (mapv #(if (string? %) (expand-home* % opts) %) v)
    ;; into on an empty list conjes to the front, which would reverse a list.
    (seq? v) (apply list (map #(if (string? %) (expand-home* % opts) %) v))
    (set? v) (into (empty v) (map #(if (string? %) (expand-home* % opts) %)) v)
    :else v))

(defn- expand-paths
  "config with the values under each key vector of home-paths expanded."
  [config home-paths opts]
  (reduce (fn [m ks]
            (if (some? (get-in m ks))
              (update-in m ks (partial expand-value opts))
              m))
          config
          home-paths))

(defn- check-config-options!
  "Refuses the arguments and options of `load-edn-config` that are not of
   their documented shape."
  [path defaults-map {:keys [edn home-paths missing dangling] empty-file :empty}]
  (when-not (or (string? path) (instance? java.nio.file.Path path) (instance? java.io.File path))
    (refuse! ::invalid-input "the configuration path must be a string, Path or File" {}))
  (when-not (map? defaults-map)
    (refuse! ::invalid-input "the defaults must be a map" {}))
  (when-not (or (nil? edn) (map? edn))
    (refuse! ::invalid-options ":edn must be a map of briko.edn options" {:option :edn}))
  (when (contains? edn :one-form?)
    (refuse! ::invalid-options ":edn must not set :one-form?; a configuration file holds one map" {:option :edn}))
  ;; briko.edn checks :expect, but only sees it wrapped in a function, so
  ;; the same check runs here, with briko.edn's refusal, before the wrap.
  (let [expect (:expect edn)]
    (when-not (or (nil? expect) (and (ifn? expect) (not (vector? expect))))
      (refuse! ::edn/invalid-options ":expect must be nil or a predicate other than a vector"
               {:option :expect :value expect})))
  (when-not (and (or (nil? home-paths) (sequential? home-paths) (set? home-paths))
                 (every? #(and (vector? %) (seq %)) home-paths))
    (refuse! ::invalid-options ":home-paths must be a collection of non-empty key vectors" {:option :home-paths}))
  (when-not (contains? #{nil :defaults :refuse} missing)
    (refuse! ::invalid-options ":missing must be :defaults or :refuse" {:option :missing}))
  (when-not (contains? #{nil :defaults :refuse} empty-file)
    (refuse! ::invalid-options ":empty must be :defaults or :refuse" {:option :empty}))
  (when-not (contains? #{nil :missing :refuse} dangling)
    (refuse! ::invalid-options ":dangling must be :missing or :refuse" {:option :dangling})))

(defn load-edn-config
  "The configuration in the EDN file at path, a map, merged over the map
   defaults-map, with `~` expanded in the values :home-paths names.

   The file is read through briko.edn with the :edn options (briko.edn's
   defaults where absent) and must hold exactly one map; a caller's
   :expect must hold as well. Its keys replace those of defaults-map one
   for one, as `merge` does: a nested map in the file replaces the whole
   default map under that key.

   Options, besides :getenv and :getprop:

     :edn         briko.edn options for the read
     :home-paths  key vectors such as [[:store] [:completion-dirs]]; the
                  value under each, after the merge, has `expand-home`
                  applied when it is a string, and to each string inside
                  it when it is a vector, list, set or map (one level)
     :missing     :defaults (default) returns defaults-map, expanded,
                  when nothing exists at path; :refuse refuses with
                  ::missing
     :empty       :refuse (default) passes on briko.edn's
                  :briko.edn/no-form refusal for a file that holds no
                  form (empty, blank, or only comments and discarded
                  forms); :defaults reads such a file as an empty map,
                  so the result is defaults-map, expanded
     :dangling    :refuse (default) leaves a symbolic link at path whose
                  target does not exist to briko.edn, which refuses it
                  as not a regular file; :missing treats it as nothing
                  at path, so :missing decides

   Both :empty and :dangling refuse by default because an empty file or
   a broken link is as often a truncated write or a mistake as a
   deliberate choice of the defaults, and silently running on defaults
   can widen what a program does. A caller whose earlier releases read
   either as the defaults opts in."
  ([path defaults-map] (load-edn-config path defaults-map nil))
  ([path defaults-map opts]
   (let [opts (env-options opts config-keys)
         _ (check-config-options! path defaults-map opts)
         {:keys [edn home-paths missing dangling] empty-file :empty} opts
         present? (and (fs/exists? path {:nofollow-links true})
                       (not (and (= :missing dangling)
                                 (fs/sym-link? path)
                                 (not (fs/exists? path)))))]
     (when (and (not present?) (= :refuse missing))
       (refuse! ::missing (str "the configuration file " path " does not exist") {:file (str path)}))
     (let [expect (:expect edn)
           read-opts (assoc edn :expect (if expect
                                          (fn [x] (and (map? x) (expect x)))
                                          map?))
           user (when present?
                  (try
                    (edn/read-file path read-opts)
                    (catch clojure.lang.ExceptionInfo e
                      (when-not (and (= :defaults empty-file) (= ::edn/no-form (:type (ex-data e))))
                        (throw e)))))]
       (expand-paths (merge defaults-map user) home-paths opts)))))

;; Finding a directory upward

(def ^:private find-up-keys
  (into env-keys #{:ceiling :canonical? :owner-check? :inspect}))

(defn- start-path
  "start as an absolute, normalised Path: relative against the user.dir
   property, and resolved to its real path with canonical?."
  ^Path [start canonical? opts]
  (when-not (or (and (string? start) (not (str/blank? start))) (instance? Path start)
                (instance? java.io.File start))
    (refuse! ::invalid-input "the start must be a non-blank string, a Path or a File" {}))
  (let [p (fs/path start)
        cwd (absolute ((:getprop opts) "user.dir"))
        ^Path joined (cond
                       (fs/absolute? p) p
                       cwd (.resolve ^Path (fs/path cwd) ^Path p)
                       :else (refuse! ::invalid-input
                                      "the start is relative and the user.dir property is no absolute path"
                                      {}))
        p (.normalize joined)]
    (if canonical?
      (try (.toRealPath p (make-array LinkOption 0))
           (catch IOException _ p))
      p)))

(defn- ceiling-path
  "The ceiling of a walk as a Path, or nil for :root."
  [ceiling canonical? opts]
  (cond
    (= :root ceiling) nil
    (nil? ceiling) (start-path (home* opts) canonical? opts)
    :else (start-path ceiling canonical? opts)))

(defn- real-of
  "The real path of p, or nil when it cannot be resolved."
  ^Path [^Path p]
  (try (.toRealPath p (make-array LinkOption 0))
       (catch IOException _ nil)))

(defn- trusted-directory?
  "Whether real, the real path of a directory, is a real directory of the
   current user that neither its group nor others may write."
  [^Path real inspect]
  (and real (nil? (bfs/ownership-problem real {:type :directory :inspect inspect}))))

(defn find-up
  "The first truthy value of (pred dir) for dir from start upward, each
   directory as an absolute path string, or nil when no directory gives
   one. start itself is tried first; a start, or any directory on the
   way, that does not exist is passed over, since it holds nothing.

   The walk stops, answering nil:
     - after the ceiling, which is tried and never passed, whether it is
       reached as spelled or as the same directory under another
       spelling: the home directory by default, so a file planted high in the tree, such as
       in /tmp or /, cannot capture work below it. A start that is not at
       or below the ceiling is walked until the root of the file system
       or a directory the next rule stops at;
     - at a directory, reached through any links, that is not a real
       directory owned by the current user, or that its group or others
       may write, before pred sees it. /tmp, a shared checkout and
       another user's home are never searched.

   Options, besides :getenv and :getprop (home and user.dir):
     :ceiling       a directory, or :root to walk to the root of the file
                    system; the home directory by default. A caller that
                    passes :root owns the decision that a file anywhere
                    above start may speak for it
     :canonical?    resolve start (and the ceiling) to their real paths
                    first: false, which keeps the spelling start was given
                    in, so a project reached through a link keeps the name
                    the shell gives it
     :owner-check?  apply the ownership rule above: true. Only for a
                    caller that reads what it finds as plain data
     :inspect       the briko.fs/Inspect the ownership check asks

   Refuses with ::invalid-input a start that is no path, and ::no-home
   when the default ceiling needs a home directory there is none of."
  ([start pred] (find-up start pred nil))
  ([start pred opts]
   (let [opts (env-options opts find-up-keys)
         {:keys [ceiling canonical? owner-check? inspect]
          :or {owner-check? true}} opts
         inspect (or inspect bfs/real-inspect)]
     (when-not (ifn? pred)
       (refuse! ::invalid-input "pred must be a function of a directory" {}))
     (when-not (or (nil? ceiling) (= :root ceiling) (string? ceiling) (instance? Path ceiling)
                   (instance? java.io.File ceiling))
       (refuse! ::invalid-options ":ceiling must be a directory or :root" {:option :ceiling}))
     (when-not (boolean? owner-check?)
       (refuse! ::invalid-options ":owner-check? must be true or false" {:option :owner-check?}))
     (when-not (protocol/implements? bfs/Inspect inspect)
       (refuse! ::invalid-options ":inspect must implement briko.fs/Inspect" {:option :inspect}))
     (let [start (start-path start (boolean canonical?) opts)
           ceiling (ceiling-path ceiling (boolean canonical?) opts)
           real-ceiling (some-> ceiling real-of)]
       (loop [^Path dir start]
         (when dir
           (if-not (Files/exists dir (make-array LinkOption 0))
             ;; a directory that does not exist holds nothing; its parent
             ;; is checked like any other
             (when-not (= dir ceiling)
               (recur (.getParent dir)))
             (let [real (real-of dir)]
               (when (or (not owner-check?) (trusted-directory? real inspect))
                 (or (pred (str dir))
                     ;; the ceiling as spelled, or the same directory under
                     ;; another spelling, such as /home and /var/home
                     (when-not (or (= dir ceiling) (and real (= real real-ceiling)))
                       (recur (.getParent dir)))))))))))))

(defn files-named
  "A predicate for `find-up`: for a directory holding at least one of
   names (file names such as \".tool.edn\") as a regular file, reached
   through any links, {:dir dir :files [path …] :refused [{:file :problem}
   …]}, else nil. :files are the paths in the order of names whose file,
   followed through links, is owned by the current user and writable by
   neither its group nor others; :refused names every other one with its
   `briko.fs/ownership-problem`. A directory whose files are all refused
   still answers, so a caller can say why it ignored them instead of
   silently searching further up.

   Options :inspect (see `find-up`)."
  ([names] (files-named names nil))
  ([names opts]
   (when-not (and (sequential? names) (seq names)
                  (every? #(and (string? %) (not (str/blank? %)) (not (str/includes? % "/"))
                                (not (#{"." ".."} %)))
                          names))
     (refuse! ::invalid-input "names must be a non-empty list of plain file names" {}))
   (let [inspect (or (:inspect opts) bfs/real-inspect)]
     (fn [dir]
       (let [found (for [n names
                         :let [f (fs/path dir n)]
                         :when (fs/regular-file? f)]
                     (let [problem (try
                                     (bfs/ownership-problem (.toRealPath ^Path f (make-array LinkOption 0))
                                                            {:type :file :inspect inspect})
                                     (catch IOException _ :missing))]
                       {:file (str f) :problem problem}))]
         (when (seq found)
           {:dir dir
            :files (into [] (comp (remove :problem) (map :file)) found)
            :refused (into [] (filter :problem) found)}))))))
