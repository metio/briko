;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.session
  "The sessions of the legacy revisions of a briko.mcp server: what a
   client set up after `initialize` that outlives one request, such as
   its log level and its resource subscriptions.

   Revision 2026-07-28 has no sessions; revision 2025-11-25 and earlier
   do. Over stdio one session spans the connection. Over Streamable HTTP
   the server mints a session id when it answers `initialize`, the
   client sends it back as Mcp-Session-Id, a request naming an id the
   server does not hold answers 404, and DELETE ends the session
   (basic/transports of 2025-11-25).

   A registry is a value the application creates with `registry` and
   hands to its transports and to the features that keep per-session
   state. It holds at most :max-sessions sessions; opening one more ends
   the session used least recently, which then answers 404 like any
   ended session. Ids come from :new-id, a function of no arguments,
   random UUIDs unless the caller passes another; an id must be visible
   ASCII, as the specification requires.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:import (java.util UUID)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(def defaults
  "The bounds of a registry where the caller gives none."
  {:max-sessions 64})

(defrecord Registry [state max-sessions new-id])

(defn random-id
  "A session id from a cryptographically strong random UUID."
  []
  (str (UUID/randomUUID)))

(defn registry
  "A registry without sessions. `opts`: :max-sessions (see `defaults`)
   and :new-id. Other options, a bound that is no positive int and a
   :new-id that is no function are refused with ::invalid-arguments."
  ([] (registry nil))
  ([opts]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:max-sessions :new-id} (keys opts))))
     (throw (ex-info "a registry takes :max-sessions and :new-id" {:type ::invalid-arguments})))
   (let [{:keys [max-sessions new-id]} (merge defaults opts)]
     (when-not (and (int? max-sessions) (pos? (long max-sessions)))
       (throw (ex-info ":max-sessions must be a positive int" {:type ::invalid-arguments})))
     (when-not (or (nil? new-id) (fn? new-id))
       (throw (ex-info ":new-id must be a function" {:type ::invalid-arguments})))
     (->Registry (atom {:tick 0 :sessions {}}) max-sessions (or new-id random-id)))))

(defn registry?
  "Whether `x` is a registry from `registry`."
  [x]
  (instance? Registry x))

(defn- check-registry!
  "Refuses `reg` when it did not come from `registry`."
  [reg]
  (when-not (registry? reg)
    (throw (ex-info "expected a registry from briko.mcp.session/registry" {:type ::invalid-arguments}))))

(defn open!
  "Opens a session and returns its id, ending the least recently used
   session when `reg` holds its :max-sessions already. Refuses with
   ::invalid-arguments an id from :new-id that is no non-empty string of
   visible ASCII or that a session holds already."
  [reg]
  (check-registry! reg)
  (let [id ((:new-id reg))]
    (when-not (and (string? id) (re-matches #"[\x21-\x7E]+" id))
      (throw (ex-info "a session id is visible ASCII" {:type ::invalid-arguments})))
    (swap! (:state reg)
           (fn [{:keys [tick sessions]}]
             (when (contains? sessions id)
               (throw (ex-info "the session id is taken" {:type ::invalid-arguments})))
             (let [sessions (if (<= (long (:max-sessions reg)) (count sessions))
                              (dissoc sessions (key (apply min-key (comp :used val) sessions)))
                              sessions)]
               {:tick (inc (long tick)) :sessions (assoc sessions id {:used tick :data {}})})))
    id))

(defn state
  "The data of session `id` (a map, empty when nothing was kept), or nil
   when `reg` holds no such session. Reading counts as a use."
  [reg id]
  (check-registry! reg)
  (let [found (volatile! nil)]
    (swap! (:state reg)
           (fn [{:keys [tick sessions] :as st}]
             (if-let [s (get sessions id)]
               (do (vreset! found (:data s))
                   {:tick (inc (long tick)) :sessions (assoc sessions id (assoc s :used tick))})
               st)))
    @found))

(defn update!
  "Applies `f` and `args` to the data of session `id`. Returns the new
   data, or nil when `reg` holds no such session."
  [reg id f & args]
  (check-registry! reg)
  (let [found (volatile! nil)]
    (swap! (:state reg)
           (fn [{:keys [tick sessions] :as st}]
             (if-let [s (get sessions id)]
               (let [d (apply f (:data s) args)]
                 (vreset! found d)
                 {:tick (inc (long tick)) :sessions (assoc sessions id {:used tick :data d})})
               st)))
    @found))

(defn close!
  "Ends session `id`. Returns whether `reg` held it."
  [reg id]
  (check-registry! reg)
  (let [held (volatile! false)]
    (swap! (:state reg) (fn [st] (vreset! held (contains? (:sessions st) id)) (update st :sessions dissoc id)))
    @held))

(defn ids
  "The ids of the sessions `reg` holds now."
  [reg]
  (check-registry! reg)
  (set (keys (:sessions @(:state reg)))))
