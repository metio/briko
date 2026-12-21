;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ml-dsa-test
  "briko.ml-dsa against NIST's ACVP sigVer vectors of ML-DSA-87 in pure
   mode, the RFC 10073 vectors of id-ML-DSA-87, and, on the JVM,
   BouncyCastle's signatures."
  (:require [briko.acvp-fixture :as acvp]
            [briko.composite-fixture :as fx]
            [briko.digest :as digest]
            [briko.ml-dsa :as ml-dsa]
            [clojure.test :refer [deftest is testing]])
  (:import (java.security SecureRandom)
           (java.util Arrays)))

(def ^:private vectors "ml-dsa-87-sigver.json")

(deftest the-vectors-are-the-pinned-file
  (is (= (get-in acvp/source [:files vectors :sha256])
         (digest/sha256-hex-file (acvp/file vectors)))))

(deftest every-acvp-case-agrees
  (let [cases (acvp/cases vectors)]
    (is (= 15 (count cases)))
    (is (= 3 (count (filter :testPassed cases))) "the group holds valid signatures as well as invalid ones")
    (doseq [{:keys [tcId testPassed reason pk context message signature]} cases]
      (is (= testPassed (ml-dsa/verify-87 pk context message signature))
          (str "tcId " tcId ": " reason)))))

(deftest the-rfc-ml-dsa-87-vectors-verify
  (let [{:keys [pk m ctx s sWithContext]} (fx/row "id-ML-DSA-87")]
    (is (true? (ml-dsa/verify-87 pk (byte-array 0) m s)) "without a context")
    (is (true? (ml-dsa/verify-87 pk ctx m sWithContext)) "under the vectors' context")
    (is (false? (ml-dsa/verify-87 pk ctx m s)) "s under the vectors' context")
    (is (false? (ml-dsa/verify-87 pk (byte-array 0) m sWithContext)) "sWithContext without one")
    (is (false? (ml-dsa/verify-87 pk ctx (fx/flip m 0) sWithContext)) "a flipped message bit")
    (is (false? (ml-dsa/verify-87 (fx/flip pk 40) ctx m sWithContext)) "a flipped public-key bit")
    (is (false? (ml-dsa/verify-87 pk ctx m (fx/flip sWithContext 4000))) "a flipped signature bit")))

(deftest malformed-input-answers-false
  (let [{:keys [pk m ctx sWithContext]} (fx/row "id-ML-DSA-87")
        sig ^bytes sWithContext]
    (doseq [[what args] [["nil as public key" [nil ctx m sig]]
                         ["a public key one byte short" [(Arrays/copyOf ^bytes pk 2591) ctx m sig]]
                         ["a signature one byte short" [pk ctx m (Arrays/copyOf sig 4626)]]
                         ["a signature one byte long" [pk ctx m (Arrays/copyOf sig 4628)]]
                         ["a 256-byte context" [pk (byte-array 256) m sig]]
                         ["a string as context" [pk "ctx" m sig]]
                         ["a string as message" [pk ctx "m" sig]]
                         ["nil as signature" [pk ctx m nil]]]]
      (is (false? (apply ml-dsa/verify-87 args)) what))
    (testing "a hint whose positions are not strictly increasing is no encoding"
      (let [bad (Arrays/copyOf sig (alength sig))
            hint-start (+ 64 (* 7 640))]
        (aset bad (+ hint-start 75 7) (unchecked-byte 76))
        (is (false? (ml-dsa/verify-87 pk ctx m bad)))))))

(defn- bc
  "The function f of briko.composite.bc, on the JVM only."
  [f]
  @(requiring-resolve (symbol "briko.composite.bc" f)))

(deftest bouncycastle-signatures-verify-and-their-mutations-do-not
  (if fx/babashka?
    (is fx/babashka? "babashka cannot load BouncyCastle, so the JVM suite runs this cross-check")
    (let [random (SecureRandom.)]
      (dotimes [_ 8]
        (let [seed (acvp/random-bytes random 32)
              ctx (acvp/random-bytes random (.nextInt random 256))
              message (acvp/random-bytes random (.nextInt random 2048))
              ;; the backend wipes the seed it was given, so each call gets a copy
              pk ((bc "public-key") (aclone seed))
              ^bytes sig ((bc "sign") (aclone seed) ctx message random)
              at (.nextInt random (alength sig))
              mutated (fx/flip sig at)]
          (is (true? (ml-dsa/verify-87 pk ctx message sig)))
          (is (= ((bc "verify") pk ctx message mutated) (ml-dsa/verify-87 pk ctx message mutated))
              (str "a signature with bit 0 of byte " at " flipped")))))))
