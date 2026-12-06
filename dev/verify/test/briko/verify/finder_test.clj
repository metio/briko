;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.finder-test
  "Layer C over the finder targets: src keeps its recorded verdicts for
   every box assignment of the positions, and both mutants of the
   position check are found."
  (:require [briko.verify.test-support :as ts]
            [clojure.test :refer [deftest]]))

(deftest the-main-root-keeps-its-verdicts
  (ts/with-solver "finder main" #(ts/check-main-entries :finder)))

(deftest every-finder-mutant-is-found
  (ts/with-solver "finder mutants" #(ts/check-mutants :finder)))
