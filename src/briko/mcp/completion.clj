;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.completion
  "The completion feature of a briko.mcp server: `completion/complete`
   for the arguments of prompts and resource templates, as revisions
   2025-11-25 and 2026-07-28 define it (server/utilities/completion).

   The application names a completer per argument:

     {:prompts   {\"code_review\" {\"language\" completer}}
      :templates {\"file:///{path}\" {\"path\" completer}}}

   A completer is `(fn [value context request] suggestions)`: value is
   what the user typed so far, context maps the arguments already
   resolved to their values (empty when the client sent none), and
   suggestions is a sequence of strings, or
   `{:values […] :total n :hasMore b}`. The answer carries at most
   `max-values` suggestions in the completer's order; a longer list is
   cut there and says `hasMore`, with `total` the full count unless the
   completer named one.

   A reference to a prompt or template the map does not name answers
   -32602, as does a request whose `ref`, `argument` or
   `context.arguments` is malformed. A named prompt or template whose
   argument has no completer answers no suggestions.

   Every refusal of this API is an ex-info whose data carries a stable
   :type, one of `refusal-types`."
  (:require [briko.mcp :as mcp]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def max-values
  "The most suggestions one answer carries, as the specification
   allows."
  100)

(defn- invalid!
  "Throws the ::invalid-arguments refusal with `message`."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(defn- check-completers!
  "Refuses a map of :prompts and :templates that is not each a map of
   names to maps of argument names to functions."
  [completers]
  (when-not (and (map? completers) (every? #{:prompts :templates} (keys completers)))
    (invalid! "completion takes a map of :prompts and :templates"))
  (doseq [k [:prompts :templates]
          :let [m (get completers k)]]
    (when-not (or (nil? m)
                  (and (map? m) (every? string? (keys m))
                       (every? #(and (map? %) (every? string? (keys %)) (every? fn? (vals %))) (vals m))))
      (invalid! (str (name k) " maps names to maps of argument names to completer functions")))))

(defn- strings?
  "Whether `m` maps strings to strings."
  [m]
  (and (map? m) (every? string? (keys m)) (every? string? (vals m))))

(defn- suggestions
  "The completion object of a completer's answer `r`: at most
   `max-values` values, hasMore when it was cut or the completer says
   so, and total when known. Answers -32603 for an answer that is
   neither strings nor a map of them."
  [r]
  (let [{:keys [values total hasMore]} (if (map? r) r {:values r})]
    (when-not (and (sequential? values) (every? string? values)
                   (or (nil? total) (nat-int? total))
                   (or (nil? hasMore) (boolean? hasMore)))
      (mcp/rpc-error! mcp/internal-error "internal error: a completer returned no list of strings"))
    (let [n (count values)
          cut? (< max-values n)]
      (cond-> {:values (vec (take max-values values))
               :hasMore (boolean (or hasMore cut?))}
        (or total cut?) (assoc :total (or total n))))))

(defn feature
  "The feature of `completers` (see the namespace doc): the
   `completions` capability and the `completion/complete` handler.
   Refused with ::invalid-arguments when `completers` is not shaped as
   the namespace doc describes."
  [completers]
  (check-completers! completers)
  (let [{:keys [prompts templates]} completers]
    {:capabilities {:completions {}}
     :handlers
     {"completion/complete"
      (fn [params request]
        (let [{:strs [ref argument context]} params
              refuse #(mcp/rpc-error! mcp/invalid-params %)
              ref-type (when (map? ref) (get ref "type"))
              table (case ref-type
                      "ref/prompt" (get prompts (get ref "name") ::unknown)
                      "ref/resource" (get templates (get ref "uri") ::unknown)
                      (refuse "ref must be a ref/prompt with a name or a ref/resource with a uri"))
              ctx (get context "arguments" {})]
          (when (= ::unknown table)
            (if (= "ref/prompt" ref-type)
              (refuse (str "unknown prompt " (get ref "name")))
              (refuse (str "unknown resource template " (get ref "uri")))))
          (when-not (and (map? argument) (string? (get argument "name")) (string? (get argument "value")))
            (refuse "argument must be an object with a string name and value"))
          (when-not (or (nil? context) (map? context))
            (refuse "context must be an object"))
          (when-not (strings? ctx)
            (refuse "context.arguments must map argument names to strings"))
          {:completion (if-let [f (get table (get argument "name"))]
                         (suggestions (f (get argument "value") ctx request))
                         {:values [] :hasMore false})}))}}))
