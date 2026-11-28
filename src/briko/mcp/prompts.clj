;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.prompts
  "The prompts feature of a briko.mcp server: `prompts/list` and
   `prompts/get` over a registry of prompt definitions, as revisions
   2025-11-25 and 2026-07-28 define them (server/prompts).

   A definition is a map of :name, :get and any other key of a prompt
   (:title, :description, :icons, :arguments), which `prompts/list`
   lists as given. :arguments is a sequence of
   `{:name … :description … :required true|false}`. :get is
   `(fn [arguments request] {:description … :messages […]})`, where
   arguments maps argument names to strings, and runs only once the
   arguments fit the definition: an argument it does not declare, a
   required argument that is absent, and a value that is no string answer
   -32602, as does a name no definition carries. A result whose messages
   are not `{:role \"user\"|\"assistant\" :content {:type …}}` with a
   content type the specification defines answers -32603, so a client
   never receives a malformed prompt.

   Every refusal of this API is an ex-info whose data carries a stable
   :type, one of `refusal-types`."
  (:require [briko.mcp :as mcp]
            [clojure.string :as str]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def content-types
  "The content types a prompt message may carry."
  #{"text" "image" "audio" "resource_link" "resource"})

(defn- invalid!
  "Throws the ::invalid-arguments refusal of the definition named
   `prompt-name` with `message`."
  [prompt-name message]
  (throw (ex-info (str "prompt " (pr-str prompt-name) ": " message)
                  {:type ::invalid-arguments :prompt prompt-name})))

(defn- plain-name?
  "Whether `s` is a name a prompt or argument may carry: a non-blank
   string of visible characters, so it can stand in an Mcp-Name header
   once encoded and never hides in a listing."
  [s]
  (and (string? s) (not (str/blank? s)) (nil? (re-find #"[\p{Cntrl}\p{Z}&&[^ ]]" s))))

(defn- check-prompt!
  "Refuses a definition the feature cannot serve: a name or argument
   name that is no plain name, no :get function, :arguments that are no
   sequence of maps, an argument named twice, or a :required that is no
   boolean."
  [{prompt-name :name :keys [get arguments]}]
  (when-not (plain-name? prompt-name) (invalid! prompt-name "a prompt needs a :name of visible characters"))
  (when-not (fn? get) (invalid! prompt-name "needs a :get function"))
  (when-not (or (nil? arguments) (and (sequential? arguments) (every? map? arguments)))
    (invalid! prompt-name ":arguments is a sequence of maps"))
  (doseq [{arg :name required :required} arguments]
    (when-not (plain-name? arg) (invalid! prompt-name "every argument needs a :name of visible characters"))
    (when-not (or (nil? required) (boolean? required))
      (invalid! prompt-name (str "argument " arg ": :required is true or false"))))
  (when-let [twice (some (fn [[n c]] (when (< 1 c) n)) (frequencies (map :name arguments)))]
    (invalid! prompt-name (str "two arguments are named " twice))))

(defn- check-arguments!
  "Refuses `args` that do not fit prompt `p`, -32602 for each: no
   object, an argument it does not declare, a required one that is
   absent, a value that is no string. Checks in that order, each over the
   names in order, so the refusal is the same on every call."
  [{prompt-name :name :keys [arguments]} args]
  (let [declared (mapv :name arguments)
        takes (if (seq declared) (str "; it takes " (str/join ", " (sort declared))) "; it takes none")
        refuse #(mcp/rpc-error! mcp/invalid-params % {:data {:prompt prompt-name}})]
    (when-not (map? args) (refuse "prompt arguments must be an object"))
    (doseq [k (sort (keys args)) :when (not-any? #{k} declared)]
      (refuse (str prompt-name " has no argument " k takes)))
    (doseq [{k :name required :required} arguments :when (and required (nil? (get args k)))]
      (refuse (str prompt-name " needs the argument " k takes)))
    (doseq [k (sort (keys args)) :when (not (string? (get args k)))]
      (refuse (str prompt-name " takes " k " as a string")))))

(defn- content-type
  "The `type` of a content map, whose keys may be keywords or strings."
  [content]
  (when (map? content) (or (:type content) (get content "type"))))

(defn- well-formed?
  "Whether `r`, a :get result, is a map whose :messages is a sequence of
   messages with a role of user or assistant and content of a defined
   type, and whose :description, when present, is a string."
  [r]
  (and (map? r)
       (sequential? (:messages r))
       (or (nil? (:description r)) (string? (:description r)))
       (every? (fn [m]
                 (and (map? m)
                      (#{"user" "assistant"} (or (:role m) (get m "role")))
                      (contains? content-types (content-type (or (:content m) (get m "content"))))))
               (:messages r))))

(defn feature
  "The feature of a prompt registry over `defs` (see the namespace
   doc): the `prompts` capability and the `prompts/list` and
   `prompts/get` handlers. Refused with ::invalid-arguments: `defs` that
   is no sequence, a definition the namespace doc rules out, and two
   prompts with one name."
  [defs]
  (when-not (sequential? defs)
    (throw (ex-info "prompts takes a sequence of prompt definitions" {:type ::invalid-arguments})))
  (run! check-prompt! defs)
  (when-let [dupe (some (fn [[n c]] (when (< 1 c) n)) (frequencies (map :name defs)))]
    (throw (ex-info (str "two prompts are named " dupe) {:type ::invalid-arguments :prompt dupe})))
  (let [by-name (zipmap (map :name defs) defs)
        listed (mapv #(dissoc % :get) defs)]
    {:capabilities {:prompts {}}
     :handlers
     {"prompts/list" (fn [_ _] {:prompts listed})
      "prompts/get" (fn [params request]
                      (let [prompt-name (get params "name")
                            p (when (string? prompt-name) (get by-name prompt-name))
                            args (get params "arguments" {})]
                        (cond
                          (not (string? prompt-name)) (mcp/rpc-error! mcp/invalid-params "prompts/get needs a prompt name")
                          (nil? p) (mcp/rpc-error! mcp/invalid-params (str "unknown prompt " prompt-name)
                                                   {:data {:prompt prompt-name}})
                          :else (do (check-arguments! p args)
                                    (let [r ((:get p) args request)]
                                      (when-not (well-formed? r)
                                        (mcp/rpc-error! mcp/internal-error
                                                        (str "internal error: prompt " prompt-name
                                                             " returned no well-formed messages")))
                                      (select-keys r [:description :messages]))))))}}))
