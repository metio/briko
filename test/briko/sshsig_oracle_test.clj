;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.sshsig-oracle-test
  "briko.sshsig checked against the tool whose answers it reproduces: for
   the same bytes, the same verdict as ssh-keygen, and where they could
   differ, this reader refuses. Needs ssh-keygen; see
   briko.ssh-keygen-fixture for how a missing one is reported."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.sk-fixture :as sk]
            [briko.ssh-keygen-fixture :as kf]
            [briko.sshsig :as sshsig]
            [briko.sshsig-test :as vectors]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.time Instant)))

(def ^:private v vectors/vectors)

(def ^:private msg (.getBytes ^String (:message v) "UTF-8"))

(defn- pub [k] (str/join " " (take 2 (str/split (get-in v [:keys k :public]) #"\s+"))))

(deftest the-recorded-verdicts-are-ssh-keygen-s
  (when (kf/ssh-keygen? "the-recorded-verdicts-are-ssh-keygen-s")
    (let [dir (fs/create-temp-dir {:prefix "briko-sshsig-"})]
      (try
        (doseq [{:keys [line ssh-keygen]} (:signer-lines v)]
          (is (= ssh-keygen (kf/keygen-verifies? dir line "alice" (:namespace v) msg (get-in v [:signatures :alice])))
              line))
        (testing "and every recorded signature is one ssh-keygen accepts from its key"
          (doseq [k [:alice :mallory :rsa :ecdsa]]
            (is (kf/keygen-verifies? dir (str "alice " (pub k)) "alice" (:namespace v) msg (get-in v [:signatures k]))
                (name k))))
        (finally (fs/delete-tree dir))))))

(deftest it-agrees-with-ssh-keygen-on-fresh-keys
  (when (kf/ssh-keygen? "it-agrees-with-ssh-keygen-on-fresh-keys")
    (let [dir (fs/create-temp-dir {:prefix "briko-sshsig-"})]
      (try
        (doseq [type ["ed25519" "rsa" "ecdsa"]]
          (let [{:keys [key public]} (kf/keygen! dir (str "alice-" type) type)
                line (str "alice namespaces=\"briko-*\" " public)
                armor (:out (process/shell {:in (:message v) :out :string :err :string}
                                           "ssh-keygen" "-Y" "sign" "-f" key "-n" "briko-test"))
                ours (sshsig/verify line msg armor "alice" "briko-test")]
            (is (kf/keygen-verifies? dir line "alice" "briko-test" msg armor) type)
            (if (= "ed25519" type)
              (is (true? ours))
              (is (sshsig/unsupported? ours) type))
            (testing "and both refuse a moved message"
              (let [moved (.getBytes "moved" "UTF-8")]
                (is (not (kf/keygen-verifies? dir line "alice" "briko-test" moved armor)))
                (is (not (true? (sshsig/verify line moved armor "alice" "briko-test"))))))))
        (finally (fs/delete-tree dir))))))

(defn- at [s] {:verify-time (Instant/parse s)})

(def ^:private windows
  "Options of a line, each with the verify times it is judged at: the stamp
   ssh-keygen gets and the instant briko.sshsig gets."
  (let [noon ["20260601120000Z" "2026-06-01T12:00:00Z"]
        past-noon ["20260601120001Z" "2026-06-01T12:00:01Z"]
        march ["20260301000000Z" "2026-03-01T00:00:00Z"]
        earliest ["19700101000001Z" "1970-01-01T00:00:01Z"]
        latest ["99991231235959Z" "9999-12-31T23:59:59Z"]]
    [["valid-before=\"20260601120000Z\"" [noon past-noon earliest latest]]
     ["valid-before=\"20260601120000z\"" [noon past-noon]]
     ["valid-before=\"202606011200Z\"" [noon past-noon]]
     ["VALID-BEFORE=\"20260601120000Z\"" [noon past-noon]]
     ["valid-after=\"20260601120001Z\"" [noon past-noon earliest latest]]
     ["valid-after=\"20260301Z\"" [["20260228235959Z" "2026-02-28T23:59:59Z"] march]]
     ["valid-after=\"19700101000001Z\"" [earliest march]]
     ["valid-after=\"20260101Z\",valid-before=\"20260601Z\"" [march noon]]
     ["valid-after=\"20260301Z\",valid-before=\"20260301Z\"" [march]]
     ["valid-after=\"20260401Z\",valid-before=\"20260201Z\"" [march]]
     ["valid-before=\"20260230Z\"" [["20260302000000Z" "2026-03-02T00:00:00Z"]
                                    ["20260302000001Z" "2026-03-02T00:00:01Z"]]]
     ["valid-before=\"20260601235960Z\"" [["20260602000000Z" "2026-06-02T00:00:00Z"]
                                          ["20260602000001Z" "2026-06-02T00:00:01Z"]]]
     ["valid-before=\"20270101Z\",valid-before=\"20270101Z\"" [march]]
     ["namespaces=\"briko-*\",valid-before=\"20270101Z\"" [march]]]))

(def ^:private unjudged-windows
  "Options with a bound briko.sshsig leaves to ssh-keygen."
  ["valid-before=\"garbage\"" "valid-before=\"20270101\"" "valid-before=\"2027010112Z\""
   "valid-before=\"19700101000000Z\"" "valid-after=\"19691231Z\"" "valid-before=\"20270632Z\""
   "valid-before=\"\""])

(deftest it-judges-windows-as-ssh-keygen-does
  (when (kf/ssh-keygen? "it-judges-windows-as-ssh-keygen-does")
    (let [dir (fs/create-temp-dir {:prefix "briko-sshsig-"})]
      (try
        (let [{:keys [key public]} (kf/keygen! dir "alice" "ed25519")
              armor (:out (process/shell {:in (:message v) :out :string :err :string}
                                         "ssh-keygen" "-Y" "sign" "-f" key "-n" "briko-test"))
              plain (str "alice " public)
              verify (fn [allowed instant]
                       (sshsig/verify allowed msg armor "alice" "briko-test" (at instant)))
              keygen (fn [allowed stamp]
                       (kf/keygen-verifies? dir allowed "alice" "briko-test" msg armor stamp))]
          (doseq [[options times] windows
                  :let [line (str "alice " options " " public)]
                  [stamp instant] times]
            (is (= (keygen line stamp) (verify line instant))
                (str options " at " stamp))
            (is (= (kf/keygen-principals dir line "briko-test" msg armor stamp)
                   (sshsig/find-principals line msg armor "briko-test" (at instant)))
                (str "principals of " options " at " stamp)))
          (testing "a namespace the line does not list is refused by both, but ssh-keygen's find-principals does not read it"
            (doseq [options ["namespaces=\"other\"" "namespaces=\"other\",valid-before=\"20270101Z\""]
                    :let [line (str "alice " options " " public)]]
              (is (false? (keygen line "20260301000000Z")) options)
              (is (false? (verify line "2026-03-01T00:00:00Z")) options)
              (is (= ["alice"] (kf/keygen-principals dir line "briko-test" msg armor "20260301000000Z")) options)
              (is (= [] (sshsig/find-principals line msg armor "briko-test" (at "2026-03-01T00:00:00Z"))) options)))
          (testing "a line that does not grant leaves a later one standing in both"
            (doseq [options (conj unjudged-windows "valid-before=\"20200101Z\""
                                  "valid-after=\"20260301Z\",valid-before=\"20260301Z\"")
                    :let [lines (str "alice " options " " public "\n" plain)]]
              (is (true? (keygen lines "20260301000000Z")) options)
              (is (true? (verify lines "2026-03-01T00:00:00Z")) options)))
          (testing "a bound outside the UTC forms is never answered here"
            (doseq [options unjudged-windows]
              (is (sshsig/unsupported? (verify (str "alice " options " " public) "2026-03-01T00:00:00Z"))
                  options))))
        (finally (fs/delete-tree dir))))))

(deftest security-key-signatures-made-in-software-are-ones-ssh-keygen-accepts
  (when (kf/ssh-keygen? "security-key-signatures-made-in-software-are-ones-ssh-keygen-accepts")
    (let [dir (fs/create-temp-dir {:prefix "briko-sshsig-"})]
      (try
        (doseq [s [(sk/signer) (sk/ecdsa-signer)]]
          (let [line (str "alice " (sk/public-line s))]
            (is (kf/keygen-verifies? dir line "alice" "briko-test" msg (sk/sign s "briko-test" msg))
                (:key-type s))
            (testing "ssh-keygen -Y verify does not look at the user-presence flag, briko.sshsig does"
              (let [untouched (sk/sign s "briko-test" msg :flags 0)]
                (is (kf/keygen-verifies? dir line "alice" "briko-test" msg untouched))
                (is (false? (sshsig/verify line msg untouched "alice" "briko-test")))))))
        (testing "a counter changed after signing is refused by both"
          (let [s (sk/signer)
                line (str "alice " (sk/public-line s))
                ^bytes blob (sshsig/unarmor (sk/sign s "briko-test" msg))
                n (alength blob)
                _ (aset-byte blob (dec n) (unchecked-byte (bit-xor 1 (aget blob (dec n)))))
                bent (str "-----BEGIN SSH SIGNATURE-----\n"
                          (.encodeToString (java.util.Base64/getMimeEncoder) blob)
                          "\n-----END SSH SIGNATURE-----\n")]
            (is (not (kf/keygen-verifies? dir line "alice" "briko-test" msg bent)))
            (is (false? (sshsig/verify line msg bent "alice" "briko-test")))))
        (finally (fs/delete-tree dir))))))
