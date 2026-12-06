;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.layers
  "The verdict rows of layers A and B as the harness records them: the
   state models of briko.lru and briko.mcp.cancel, and the refusal sweep
   of the functions `sweep-filter` names. Timings, counts of tried
   inputs and other numbers that move with the source but not with a
   verdict stay out."
  (:require [briko.verify.cancel :as cancel]
            [briko.verify.lru :as lru]
            [briko.verify.sweep :as sweep]))

(def models
  "The state models by name."
  {:cancel cancel/rows
   :lru lru/rows})

(defn state-rows
  "The verdict rows of the state models named in ms (every model when
   nil) over the root labelled root."
  ([root] (state-rows root (sort (keys models))))
  ([root ms]
   (vec (for [m ms r ((models m) root)]
          (dissoc r :seconds)))))

(def sweep-filter
  "The functions whose sweep the harness records: the regex over ns/fn.
   The other targets of briko.verify.sweep report outcomes that need
   triage before their verdicts can be held to. Beside briko.backoff,
   briko.clock and their fakes it records the functions that walk deep
   data (json-schema compile, valid? and errors, text paint and
   printable-data) and notify/webhook-request, so a walk that runs out of
   stack again shows as :exception. Three recorded rows are violated by
   design: jittered with a junk Random and webhook-request with a body
   briko.json refuses pass another namespace's typed refusal through
   (:foreign-type), and printable-data passes on what a caller's width-of
   throws (:untyped-ex-info)."
  "^briko\\.(backoff|clock|json-schema/(compile|valid\\?|errors)$|text/(paint|printable-data)$|notify/webhook-request$)")

(defn sweep-rows
  "The verdict rows of the recorded sweep targets over source root src,
   labelled root."
  [root src]
  (mapv #(select-keys % [:layer :root :key :verdict :classes])
        (sweep/rows root src sweep-filter)))
