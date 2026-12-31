;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-backend-test
  "Which ML-DSA backend briko.composite picks, the verify-only pure
   backend, and the openssl backend's refusal of an openssl that cannot
   run pkeyutl -rawin."
  (:require [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [briko.composite.openssl :as openssl]
            [briko.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.nio.file Files Paths)
           (java.nio.file.attribute PosixFilePermissions)))

(def ^:private scheme fx/scheme)

(defn- refusal
  "The ex-data of what f throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (assoc (ex-data e) :message (ex-message e)))))

(deftest babashka-verifies-with-the-pure-backend-and-signs-with-openssl
  (if fx/babashka?
    (is (= [:pure :pure :openssl] [(composite/default-backend) (composite/default-backend :verify)
                                   (composite/default-backend :sign)]))
    (is (= [:bouncycastle :bouncycastle :bouncycastle]
           [(composite/default-backend) (composite/default-backend :verify) (composite/default-backend :sign)]))))

(deftest verify-without-a-backend-accepts-the-rfc-signature
  (let [{:keys [pk m ctx sWithContext]} @fx/p384]
    (is (true? (composite/verify scheme pk ctx m sWithContext)))
    (is (false? (composite/verify scheme pk ctx (fx/flip m 0) sWithContext)))))

(deftest the-pure-backend-only-verifies
  (let [{:keys [sk m ctx]} @fx/p384
        o {:backend :pure}]
    (doseq [[what f] [["sign" #(composite/sign scheme sk ctx m o)]
                      ["public-key" #(composite/public-key scheme sk o)]
                      ["generate-key" #(composite/generate-key scheme o)]]]
      (let [r (refusal f)]
        (is (= [::composite/backend :pure] [(:type r) (:backend r)]) what)
        (is (str/includes? (str (:message r)) "only verifies") what)))))

(deftest the-pure-backend-verifies-what-every-signing-backend-signs
  (let [{:keys [pk sk m ctx]} @fx/p384]
    (doseq [signer (fx/backends)]
      (let [sig (composite/sign scheme sk ctx m (fx/opts signer))]
        (is (true? (composite/verify scheme pk ctx m sig {:backend :pure})) (name signer))
        (is (false? (composite/verify scheme pk "another" m sig {:backend :pure})) (name signer))))))

(defn- fake-openssl
  "An executable script in dir that answers `version` with version and
   `pkeyutl -help` with help on stderr."
  [dir version help]
  (let [path (str dir "/openssl")]
    (spit path (str "#!/bin/sh\n"
                    "if [ \"$1\" = version ]; then echo '" version "'; exit 0; fi\n"
                    "cat >&2 <<'HELP'\n" help "\nHELP\nexit 1\n"))
    (Files/setPosixFilePermissions (Paths/get path (make-array String 0))
                                   (PosixFilePermissions/fromString "rwx------"))
    path))

(deftest an-openssl-without-rawin-is-refused-by-name
  (fs/with-private-temp-dir
    {:prefix "briko-openssl-"}
    (fn [dir]
      (let [probe #'openssl/probe
            check! #'openssl/check-rawin!
            libressl (fake-openssl dir "LibreSSL 3.3.6"
                                   (str "unknown option '-help'\nusage: pkeyutl [-asn1parse] [-sign] [-verify]\n"
                                        " -pubin             Input is a public key\n"
                                        " -sigfile file      Signature file (verify operation only)"))
            found (probe libressl)
            r (refusal #(check! found))]
        (is (= {:path libressl :version "LibreSSL 3.3.6" :rawin? false} found))
        (is (= [::composite/backend :openssl libressl "LibreSSL 3.3.6"]
               [(:type r) (:backend r) (:openssl r) (:version r)]))
        (is (str/includes? (:message r) libressl) "the refusal names the program")
        (is (str/includes? (:message r) "LibreSSL 3.3.6") "and its version")))))

(deftest an-openssl-with-rawin-passes-the-probe
  (fs/with-private-temp-dir
    {:prefix "briko-openssl-"}
    (fn [dir]
      (let [path (fake-openssl dir "OpenSSL 3.5.4 30 Sep 2025"
                               (str "Usage: pkeyutl [options]\n"
                                    "  -rawin                 Indicate that the input data is in raw form"))
            found (#'openssl/probe path)]
        (is (true? (:rawin? found)))
        (is (nil? (#'openssl/check-rawin! found)))))))

(deftest the-openssl-backend-never-answers-false-for-an-openssl-without-rawin
  (let [{:keys [pk m ctx sWithContext]} @fx/p384
        found (#'openssl/probe "openssl")]
    (testing (str "the openssl on the PATH: " (:version found))
      (if (:rawin? found)
        (is (not= ::composite/backend
                  (:type (refusal #(composite/verify scheme pk ctx m sWithContext {:backend :openssl})))))
        (is (= ::composite/backend
               (:type (refusal #(composite/verify scheme pk ctx m sWithContext {:backend :openssl})))))))))
