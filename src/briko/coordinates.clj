;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.coordinates
  "Finds the git coordinates of a deps.edn or bb.edn that do not pin both
   a tag and a full commit id.

   A git dependency needs both fields. The sha pins the content. The tag
   must resolve to the same commit, which tools.deps checks on every
   resolution, so a coordinate without a tag skips that check. A SHA-256
   commit id (64 hex digits) resolves only beside a tag, because
   tools.deps takes a lone sha for a prefix unless it has 40 digits.

   Coordinates are read from :deps, from :extra-deps, :replace-deps,
   :override-deps, :default-deps and :deps of every alias that is a map,
   and from :extra-deps of every bb.edn task that is a map. A coordinate
   holding any of :git/url, :git/sha, :git/tag and the legacy :sha and
   :tag is a git coordinate, whether its url is given or inferred from the
   lib name. Coordinates without one, such as :mvn/version and
   :local/root, pass unchecked.

   A lib without tags, such as a fork, is exempted from the tag by the
   option :allow, which names the reason. Its sha must still be full.

   The check is offline and covers the form only: whether the tag resolves
   to the sha is for tools.deps to say.

   Every refusal of this namespace is an ex-info whose data carries a
   stable :type, one of `refusal-types`. A refusal of briko.edn, which
   reads the file for `file-problems`, reaches the caller as it is, with
   its own :type."
  (:require [briko.edn :as edn]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-input ::invalid-options})

(def problem-kinds
  "Every :kind a problem carries.

   - :missing-sha, a git coordinate without a sha.
   - :partial-sha, a sha that is not 40 or 64 lower-case hex digits.
   - :missing-tag, a full sha without a non-blank tag, of a lib that :allow
     does not name.
   - :not-a-coordinate, a coordinate, or a whole map of them, that is not
     a map."
  #{:missing-sha :partial-sha :missing-tag :not-a-coordinate})

(def ^:private git-keys [:git/url :git/sha :git/tag :sha :tag])

(def ^:private alias-keys [:extra-deps :replace-deps :override-deps :default-deps :deps])

(defn- refuse!
  "Throws an ex-info with message, whose data is data with :type set to
   type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- non-blank-string?
  "Whether x is a string holding something other than whitespace."
  [x]
  (and (string? x) (not (str/blank? x))))

(defn- check-options!
  "Refuses opts that are neither nil nor a map, and an :allow that is not a
   map from qualified symbol to a non-blank string."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (let [allow (get opts :allow {})]
    (when-not (and (map? allow)
                   (every? (fn [[lib reason]] (and (qualified-symbol? lib) (non-blank-string? reason))) allow))
      (refuse! ::invalid-options ":allow must be a map from qualified lib symbol to a non-blank reason"
               {:option :allow}))))

(defn- full-sha?
  "Whether x is a whole SHA-1 or SHA-256 commit id in lower-case hex."
  [x]
  (and (string? x) (some? (re-matches #"[0-9a-f]{40}|[0-9a-f]{64}" x))))

(defn- coordinate-problem
  "The kind of problem the coordinate of lib has, or nil. A :git/ key wins
   over its legacy form, as in tools.deps."
  [allow lib coordinate]
  (cond
    (not (map? coordinate)) :not-a-coordinate
    (not-any? #(contains? coordinate %) git-keys) nil
    :else (let [sha (or (:git/sha coordinate) (:sha coordinate))
                tag (or (:git/tag coordinate) (:tag coordinate))]
            (cond
              (nil? sha) :missing-sha
              (not (full-sha? sha)) :partial-sha
              (not (or (non-blank-string? tag) (contains? allow lib))) :missing-tag))))

(defn- dep-maps
  "Pairs of the path and the value of every map of coordinates in config:
   :deps, then the aliases, then the tasks. Absent and nil ones are left
   out."
  [config]
  (let [under (fn [section ks]
                (let [entries (get config section)]
                  (when (map? entries)
                    (for [[id entry] entries
                          :when (map? entry)
                          k ks]
                      [[section id k] (get entry k)]))))]
    (filter (comp some? second)
            (concat [[[:deps] (:deps config)]]
                    (under :aliases alias-keys)
                    (under :tasks [:extra-deps])))))

(defn problems
  "The coordinates of config, a parsed deps.edn or bb.edn, that break the
   rule of this namespace: a vector of maps of :path (where the coordinate
   is in config), :lib, :kind (one of `problem-kinds`) and :coordinate,
   empty when config complies. A map of coordinates that is not a map is
   one problem at its own path, with a nil :lib. Libs of one map are
   sorted by name.

   opts holds :allow, a map from qualified lib symbol to the reason that
   lib has no tag. Refuses a config that is not a map with ::invalid-input
   and other options with ::invalid-options."
  ([config] (problems config nil))
  ([config opts]
   (check-options! opts)
   (when-not (map? config)
     (refuse! ::invalid-input "the config must be a map" {}))
   (vec (for [[path deps] (dep-maps config)
              [path lib coordinate] (if (map? deps)
                                      (for [[lib coordinate] (sort-by (comp str key) deps)]
                                        [(conj path lib) lib coordinate])
                                      [[path nil deps]])
              :let [kind (coordinate-problem (:allow opts) lib coordinate)]
              :when kind]
          {:path path :lib lib :kind kind :coordinate coordinate}))))

(defn file-problems
  "The `problems` of the deps.edn or bb.edn at path, each with the path as
   its :file. The file is read by briko.edn, so one that is missing, does
   not hold a map or holds syntax beyond EDN, such as the regex or function
   literal of a bb.edn task, is refused with a :type of briko.edn rather
   than passed."
  ([path] (file-problems path nil))
  ([path opts]
   (check-options! opts)
   (mapv #(assoc % :file (str path))
         (problems (edn/read-file path {:expect map?}) opts))))
