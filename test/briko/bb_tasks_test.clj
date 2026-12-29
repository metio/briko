;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.bb-tasks-test
  "Holds the coordinates bb.edn's tasks name to those of deps.edn.

   babashka resolves a task's :extra-deps when the task runs, outside the
   step in which CI fetches and caches the dependencies of deps.edn, and
   adds the Clojure version of its own binary unless the task names one.
   Renovate updates deps.edn but does not read the :extra-deps of tasks,
   so a coordinate only one of the two files changed is caught here."
  (:require [briko.edn :as edn]
            [clojure.test :refer [deftest is testing]]))

(def ^:private deps
  "deps.edn of the repository."
  (edn/read-file "deps.edn" {:expect map?}))

(def ^:private resolving
  "The :extra-deps of every bb task that has any, by task name."
  (into (sorted-map)
        (for [[task definition] (:tasks (edn/read-file "bb.edn" {:expect map?}))
              :when (and (map? definition) (seq (:extra-deps definition)))]
          [task (:extra-deps definition)])))

(defn- coordinates
  "The set of coordinates deps.edn gives lib, in :deps and in the
   :extra-deps of every alias."
  [lib]
  (into #{}
        (keep #(get % lib))
        (cons (:deps deps) (map :extra-deps (vals (:aliases deps))))))

(deftest the-harness-task-resolves-extra-deps
  (is (contains? resolving 'verify:bb)))

(deftest every-task-pins-clojure
  (doseq [[task extra-deps] resolving]
    (testing task
      (is (contains? extra-deps 'org.clojure/clojure)
          "without the pin babashka fetches the Clojure version of its own binary when the task runs"))))

(deftest every-task-dep-matches-deps-edn
  (doseq [[task extra-deps] resolving
          [lib coordinate] extra-deps]
    (testing (str task " " lib)
      (is (= #{coordinate} (coordinates lib))
          "bb.edn and deps.edn must name the same coordinate"))))
