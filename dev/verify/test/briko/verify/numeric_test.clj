;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.numeric-test
  "Layer C over the numeric targets: src keeps its recorded verdicts, and
   every mutant of briko.backoff and briko.http.json is found."
  (:require [briko.verify.test-support :as ts]
            [clojure.test :refer [deftest]]))

(deftest the-main-root-keeps-its-verdicts
  (ts/with-solver "numeric main" #(ts/check-main-entries :numeric)))

(deftest every-numeric-mutant-is-found
  (ts/with-solver "numeric mutants" #(ts/check-mutants :numeric)))
