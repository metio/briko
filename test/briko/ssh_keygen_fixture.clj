;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh-keygen-fixture
  "Helpers for the tests that need the real ssh-keygen. Keys are made by
   briko.ssh-sign/generate-key!. `available?`, `keygen-verifies?` and
   `keygen-principals` run ssh-keygen directly: whether the oracle is
   there, and its verdict, must not depend on the code it judges. The
   tests fail when ssh-keygen is not on PATH, because a skipped oracle
   must never read as a passed one; BRIKO_SKIP_SSH_KEYGEN=true skips them
   instead, and each skip prints a line naming the test."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.ssh-sign :as ssh-sign]
            [clojure.string :as str]
            [clojure.test :refer [is]]))

(def available?
  (delay (try
           (process/shell {:continue true :out :string :err :string :in ""}
                          "ssh-keygen" "-Y" "check-novalidate" "-n" "x" "-s" "/nonexistent")
           true
           (catch Exception _ false))))

(defn ssh-keygen?
  "Whether the calling test may run ssh-keygen. Fails the test when
   ssh-keygen is missing, unless BRIKO_SKIP_SSH_KEYGEN=true asks to skip,
   in which case it prints the skip and answers false."
  [test-name]
  (cond
    @available? true
    (= "true" (System/getenv "BRIKO_SKIP_SSH_KEYGEN"))
    (do (println "SKIPPED" test-name "- ssh-keygen is not on PATH and BRIKO_SKIP_SSH_KEYGEN=true")
        false)
    :else
    (do (is false (str test-name " needs ssh-keygen on PATH; set BRIKO_SKIP_SSH_KEYGEN=true to skip it"))
        false)))

(defn keygen!
  "A fresh unencrypted key pair of `type` (\"ed25519\", \"ecdsa\" or
   \"rsa\") named and commented `who` in dir, made by
   `briko.ssh-sign/generate-key!`: {:key path :public line}."
  [dir who type]
  (let [{:keys [key-file pubkey]} (ssh-sign/generate-key! dir {:type (keyword type) :name who :comment who})]
    {:key key-file :public pubkey}))

(defn- keygen-reads
  "Runs ssh-keygen -Y with the action and its arguments over the allowed
   signers, the armored signature and message, at the verify time `stamp`,
   text as `-Overify-time` takes it, or nil for the current time."
  [dir action args allowed namespace ^bytes message armor stamp]
  (let [a (fs/create-temp-file {:dir dir :prefix "allowed"})
        s (fs/create-temp-file {:dir dir :prefix "sig"})]
    (spit (str a) (str allowed "\n"))
    (spit (str s) armor)
    (apply process/shell {:continue true :in (java.io.ByteArrayInputStream. message) :out :string :err :string}
           (concat ["ssh-keygen" "-Y" action "-f" (str a) "-n" namespace "-s" (str s)]
                   args
                   (when stamp [(str "-Overify-time=" stamp)])))))

(defn keygen-verifies?
  "ssh-keygen's own verdict on the armored signature over message, at the
   verify time `stamp` when one is given."
  ([dir allowed principal namespace message armor]
   (keygen-verifies? dir allowed principal namespace message armor nil))
  ([dir allowed principal namespace message armor stamp]
   (zero? (:exit (keygen-reads dir "verify" ["-I" principal] allowed namespace message armor stamp)))))

(defn keygen-principals
  "The principals ssh-keygen itself finds for the armored signature, at the
   verify time `stamp`, nil for the current time. It prints those of the
   first matching line only."
  [dir allowed namespace message armor stamp]
  (let [{:keys [exit out]} (keygen-reads dir "find-principals" [] allowed namespace message armor stamp)]
    (if (zero? exit)
      (vec (remove str/blank? (str/split-lines out)))
      [])))
