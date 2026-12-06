;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.layers
  "The verdict rows of layers A and B as the harness records them: the
   state models of briko.lru and briko.mcp.cancel, and the refusal sweep
   of briko.backoff, briko.clock and their fakes. Timings, counts of tried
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
   triage before their verdicts can be held to. Among the recorded ones,
   jittered with a junk Random is violated with :foreign-type: it passes
   briko.random's refusal through, typed in briko.random."
  "^briko\\.(backoff|clock)")

(defn sweep-rows
  "The verdict rows of the recorded sweep targets over source root src,
   labelled root."
  [root src]
  (mapv #(select-keys % [:layer :root :key :verdict :classes])
        (sweep/rows root src sweep-filter)))
