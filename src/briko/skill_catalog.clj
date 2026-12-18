;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.skill-catalog
  "The agent skills a Model Context Protocol server serves through the
   Skills extension (`io.modelcontextprotocol/skills`): a catalog built
   from each skill's files, the entries of `skills/list` and `skills/get`
   with their manifests, the files for `resources/read`, and the same
   files as ordinary resources for clients without the extension.

   A catalog holds every file's bytes in memory, keyed by its exact
   `skill://` URI. A read looks the URI up and never touches a file
   system, so a URI with `..`, an absolute or escaped path, or anything
   the catalog was not built from names nothing. Where the files come
   from (a classpath tree, a staged index) stays with the caller, which
   hands `catalog` a map of skill name to relative path to bytes.

   A skill's SKILL.md opens with YAML frontmatter, which a client parses
   with a YAML library and compares with the entry field by field. Only
   a subset is read here (see `frontmatter`), and anything outside it is
   refused, so the frontmatter served is never a misreading of the file.

   The manifest signature is the caller's: `feature` takes a function
   from a manifest entry to its `_meta` value (see briko.skill-manifest)
   and remembers what it returned for the last 64 entries, so a server
   signs each entry once rather than on every listing.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`; a refusal of a skill also carries a :code."
  (:require [briko.lru :as lru]
            [briko.mcp :as mcp]
            [briko.skill-manifest :as sm]
            [briko.utf8 :as utf8]
            [clojure.string :as str])
  (:import (java.util Base64)))

(set! *warn-on-reflection* true)

(def extension-id "io.modelcontextprotocol/skills")

(def skill-file "SKILL.md")

(def refusal-types
  "Every :type a refusal carries. ::invalid-frontmatter and
   ::invalid-skill carry a :code naming what is wrong."
  #{::invalid-arguments ::invalid-frontmatter ::invalid-skill})

(def signature-cache-size
  "How many entries' signatures `feature` remembers."
  64)

;; Frontmatter

(defn- refuse-frontmatter!
  "Throws the ::invalid-frontmatter refusal with :code `code`, the
   message prefixed with where it was found, and `data` merged in."
  [code message & [data]]
  (throw (ex-info (str "SKILL.md frontmatter: " message) (merge {:type ::invalid-frontmatter :code code} data))))

(def ^:private typed-plain
  "Plain scalars a YAML reader might read as something other than a
   string: the booleans of YAML 1.1 and 1.2, null, infinity and NaN, and
   anything starting with a digit (after an optional sign, point or both) that
   holds only characters of integers, floats, hexadecimal, octal and
   binary numbers, sexagesimals and timestamps. Text such as `0BSD`
   holds other letters and stays a string."
  #"(?i)(true|false|yes|no|on|off|y|n|null|~|[-+]?\.(inf|nan)|[-+]?\.?[0-9][-+0-9._:a-fxotz ]*)")

(defn- check-value!
  "Refuses a frontmatter value outside the subset read: empty, quoted,
   starting with a YAML indicator, holding `: ` or ` #`, ending in `:`,
   holding a control character or space at either end, or a plain
   scalar YAML would type."
  [k v]
  (let [bad #(refuse-frontmatter! %1 (str k ": " %2) {:key k})]
    (cond
      (str/blank? v) (bad :empty-value "an empty or nested value is not read")
      (not= v (str/trim v)) (bad :padded-value "a value starts or ends with a space")
      (re-find #"[\x00-\x1F\x7F]" v) (bad :control-character "a value holds a control character")
      (re-find #"^[-?:,\[\]{}#&*!|>%@`\"']" v) (bad :indicator "a value starts with a YAML indicator or a quote")
      (or (str/includes? v ": ") (str/includes? v " #") (str/ends-with? v ":"))
      (bad :mapping-or-comment "a value holds ': ' or ' #' or ends in ':'")
      (re-matches typed-plain v) (bad :typed-value "YAML reads the value as something other than a string"))))

(defn frontmatter
  "The YAML frontmatter at the start of a SKILL.md, the String `text`, as
   a vector of [key value] string pairs in file order. The subset read is
   what every skill of tik, kajero and gumshoe uses: a `---` line, then
   one `key: value` line per field, then a closing `---` line. A key is
   a lowercase letter, then lowercase letters, digits, `_` or `-`; a
   value is a plain one-line scalar (see `check-value!`). CRLF line ends
   read as LF. Refused with ::invalid-frontmatter, its :code naming why:
   a byte order mark, no opening or closing line, a line of another
   shape, a key named twice and every value outside the subset."
  [text]
  (when-not (string? text)
    (throw (ex-info "frontmatter takes a String" {:type ::invalid-arguments})))
  (let [text (str/replace text "\r\n" "\n")]
    (when (str/starts-with? text "﻿")
      (refuse-frontmatter! :byte-order-mark "the file starts with a byte order mark"))
    (when-not (str/starts-with? text "---\n")
      (refuse-frontmatter! :no-opening-line "SKILL.md must start with a '---' line"))
    (let [body (subs text 4)
          end (cond
                (or (str/starts-with? body "---\n") (= body "---")) 0
                :else (or (str/index-of body "\n---\n")
                          (when (str/ends-with? body "\n---") (- (count body) 4))))
          _ (when-not end (refuse-frontmatter! :no-closing-line "no closing '---' line"))
          lines (if (zero? end) [] (str/split (subs body 0 end) #"\n" -1))
          pairs (vec (map-indexed
                      (fn [i line]
                        (if-let [[_ k _ v] (re-matches #"([a-z][a-z0-9_-]*):( (.*))?" line)]
                          (do (check-value! k (str v))
                              [k v])
                          (refuse-frontmatter! :unsupported-line (str "line " (+ 2 i) " is no 'key: value' line")
                                               {:line (+ 2 i)})))
                      lines))]
      (when-let [dupe (some (fn [[k n]] (when (< 1 n) k)) (frequencies (map first pairs)))]
        (refuse-frontmatter! :duplicate-key (str dupe " is named twice") {:key dupe}))
      pairs)))

;; Catalog

(defn mime-type
  "The MIME type a skill file at relative `path` is served with: by its
   extension for Markdown, text, EDN, JSON, YAML and shell scripts, else
   text/plain when `text?` (its bytes are valid UTF-8), else
   application/octet-stream."
  [path text?]
  (let [ext (some-> (re-find #"\.([^./]+)$" path) second str/lower-case)]
    (case ext
      ("md" "markdown") "text/markdown"
      "txt" "text/plain"
      "edn" "application/edn"
      "json" "application/json"
      ("yaml" "yml") "application/yaml"
      "sh" "text/x-shellscript"
      (if text? "text/plain" "application/octet-stream"))))

(defn- refuse-skill!
  "Throws the ::invalid-skill refusal of `skill` with :code `code`."
  [skill code message]
  (throw (ex-info (str "skill " (pr-str skill) ": " message) {:type ::invalid-skill :code code :skill skill})))

(defn- check-limits!
  "Refuses with ::invalid-arguments `limits` that are not exactly
   {:max-files :max-file-bytes :max-skill-bytes}, each a positive int."
  [limits]
  (when-not (and (map? limits)
                 (= #{:max-files :max-file-bytes :max-skill-bytes} (set (keys limits)))
                 (every? #(and (int? %) (pos? (long %))) (vals limits)))
    (throw (ex-info "limits are {:max-files :max-file-bytes :max-skill-bytes}, each a positive int"
                    {:type ::invalid-arguments}))))

(defn build
  "One skill from its name `skill` and `files`, a map of relative path
   (`/` separators) to byte array, under `limits`
   `{:max-files :max-file-bytes :max-skill-bytes}`:

     {:skill name :uri <SKILL.md URI> :frontmatter [[k v] …]
      :resources [{:uri :digest :size} …]   SKILL.md first, then by URI
      :files {uri {:path :bytes :text :mime}}}

   :text is the file as a String when it is valid UTF-8, else nil.
   Refused with ::invalid-skill and a :code: :bad-name (outside
   `[a-z0-9]+(-[a-z0-9]+)*`), :bad-path (empty, `.` or `..` segments,
   characters outside `A-Za-z0-9._-`), :bad-bytes, :no-skill-md,
   :not-utf8 (SKILL.md), :name-mismatch (frontmatter name other than
   `skill`), :no-description, :too-many-files, :file-too-large and
   :skill-too-large; a frontmatter outside the subset with
   ::invalid-frontmatter; malformed limits with ::invalid-arguments."
  [skill files limits]
  (check-limits! limits)
  (when-not (sm/valid-skill-name? skill)
    (refuse-skill! skill :bad-name "a skill name is lowercase letters and digits in hyphen-separated words"))
  (when-not (map? files)
    (throw (ex-info "files is a map of relative path to bytes" {:type ::invalid-arguments})))
  (doseq [[p b] files]
    (when-not (sm/valid-relative-path? p)
      (refuse-skill! skill :bad-path (str "a path outside the URI grammar: " (pr-str p))))
    (when-not (bytes? b)
      (refuse-skill! skill :bad-bytes (str p " is not a byte array"))))
  (let [{:keys [max-files max-file-bytes max-skill-bytes]} limits
        skill-md (or (get files skill-file) (refuse-skill! skill :no-skill-md "no SKILL.md"))
        fm (frontmatter (or (utf8/decode skill-md) (refuse-skill! skill :not-utf8 "SKILL.md is not UTF-8")))
        fields (into {} fm)]
    (when-not (= skill (get fields "name"))
      (refuse-skill! skill :name-mismatch (str "the frontmatter names " (pr-str (get fields "name")))))
    (when (str/blank? (get fields "description"))
      (refuse-skill! skill :no-description "the frontmatter has no description"))
    (when (< (long max-files) (count files))
      (refuse-skill! skill :too-many-files (str "more than " max-files " files")))
    (doseq [[p ^bytes b] files]
      (when (< (long max-file-bytes) (alength b))
        (refuse-skill! skill :file-too-large (str p " is larger than " max-file-bytes " bytes"))))
    (when (< (long max-skill-bytes) (reduce + (map count (vals files))))
      (refuse-skill! skill :skill-too-large (str "larger than " max-skill-bytes " bytes")))
    (let [paths (cons skill-file (sort-by #(sm/skill-uri skill %) (remove #{skill-file} (keys files))))]
      {:skill skill
       :uri (sm/skill-uri skill skill-file)
       :frontmatter fm
       :resources (mapv (fn [p] (let [^bytes b (get files p)]
                                  {:uri (sm/skill-uri skill p) :digest (sm/digest b) :size (alength b)}))
                        paths)
       :files (into {} (map (fn [p] (let [b (get files p)
                                          text (utf8/decode b)]
                                      [(sm/skill-uri skill p) {:path p :bytes b :text text :mime (mime-type p (some? text))}])))
                    paths)})))

(defn catalog
  "The catalog of `skills`, a map of skill name to its files as `build`
   takes them, under `limits`: `{:skills [skill …] :files {uri file}}`,
   the skills ordered by name. Refuses what `build` refuses."
  [skills limits]
  (when-not (map? skills)
    (throw (ex-info "skills is a map of skill name to files" {:type ::invalid-arguments})))
  (let [built (mapv (fn [[n fs]] (build n fs limits)) (sort-by key skills))]
    {:skills built
     :files (into {} (mapcat :files) built)}))

(defn entry
  "The manifest entry of a built skill, as skills/list puts it on the
   wire before its signature: :uri, :frontmatter as a map in file order
   and :resources."
  [{:keys [uri frontmatter resources]}]
  {:uri uri
   :frontmatter (apply array-map (mapcat identity frontmatter))
   :resources resources})

(defn resource-list
  "Every file of `catalog` as an ordinary resource, ordered by URI: :uri,
   :name (the URI without `skill://`, unique across skills), :title (the
   path inside the skill), :mimeType and :size; a SKILL.md also carries
   its skill's description."
  [{:keys [skills files]}]
  (let [descriptions (into {} (map (fn [s] [(:uri s) (get (into {} (:frontmatter s)) "description")])) skills)]
    (mapv (fn [[uri {:keys [path mime ^bytes bytes]}]]
            (cond-> {:uri uri :name (subs uri (count "skill://")) :title path :mimeType mime :size (alength bytes)}
              (descriptions uri) (assoc :description (descriptions uri))))
          (sort-by key files))))

(defn contents
  "The resources/read contents item of the file at `uri` in `catalog`,
   or nil: its text when the bytes are valid UTF-8, else the bytes in
   Base64, so the bytes a client decodes are the bytes the manifest
   digests."
  [{:keys [files]} uri]
  (when-let [{:keys [text mime ^bytes bytes]} (and (string? uri) (get files uri))]
    (if text
      {:uri uri :mimeType mime :text text}
      {:uri uri :mimeType mime :blob (.encodeToString (Base64/getEncoder) bytes)})))

(defn- uri-param
  "The `uri` param of a request to `method`, answering -32602 when it is
   no string."
  [params method]
  (let [uri (get params "uri")]
    (when-not (string? uri)
      (mcp/rpc-error! mcp/invalid-params (str method " needs a uri")))
    uri))

(defn feature
  "The briko.mcp feature that serves `catalog`: the `resources`
   capability and the Skills extension, `skills/list`, `skills/get`,
   `resources/list` and `resources/read`; an empty feature when the
   catalog holds no skill, so a server without skills announces and
   answers none of them.

   `opts`: :sign, required, a function from a manifest entry (see
   `entry`) to the `_meta` value carrying its signature, or an unsigned
   marker (briko.skill-manifest `sign` and `unsigned`); its results for
   the last `signature-cache-size` entries are remembered. An unknown
   skill or resource URI answers -32602 with data {:uri …}."
  [{:keys [skills] :as catalog} {:keys [sign]}]
  (when-not (fn? sign)
    (throw (ex-info "feature needs a :sign function" {:type ::invalid-arguments})))
  (if (empty? skills)
    {}
    (let [signatures (lru/cache signature-cache-size)
          wire (fn [skill]
                 (let [e (entry skill)]
                   (assoc e :_meta {sm/meta-key (lru/through signatures e #(sign e))})))
          by-uri (into {} (map (fn [s] [(:uri s) s])) skills)
          listed (resource-list catalog)]
      {:capabilities {:resources {} :extensions {extension-id {}}}
       :handlers
       {"skills/list" (fn [_ _] {:skills (mapv wire skills)})
        "skills/get" (fn [params _]
                       (let [uri (uri-param params "skills/get")]
                         (if-let [skill (by-uri uri)]
                           {:skill (wire skill)}
                           (mcp/rpc-error! mcp/invalid-params (str "no skill at " uri) {:data {:uri uri}}))))
        "resources/list" (fn [_ _] {:resources listed})
        "resources/read" (fn [params _]
                           (let [uri (uri-param params "resources/read")]
                             (if-let [c (contents catalog uri)]
                               {:contents [c]}
                               (mcp/rpc-error! mcp/invalid-params "Resource not found" {:data {:uri uri}}))))}})))
