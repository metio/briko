;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.slh-dsa-test
  "briko.slh-dsa against NIST's ACVP sigVer vectors of SLH-DSA-SHA2-256s
   in pure mode and, on the JVM, BouncyCastle's signatures."
  (:require [briko.acvp-fixture :as acvp]
            [briko.composite-fixture :as fx]
            [briko.digest :as digest]
            [briko.slh-dsa :as slh-dsa]
            [clojure.test :refer [deftest is]])
  (:import (java.security SecureRandom)
           (java.util Arrays)))

(def ^:private vectors "slh-dsa-sha2-256s-sigver.json")

(deftest the-vectors-are-the-pinned-file
  (is (= (get-in acvp/source [:files vectors :sha256])
         (digest/sha256-hex-file (acvp/file vectors)))))

(deftest the-sizes-are-those-of-fips-205-table-2
  (is (= [64 29792] [slh-dsa/public-key-bytes slh-dsa/signature-bytes])))

(deftest every-acvp-case-agrees
  (let [cases (acvp/cases vectors)]
    (is (= 14 (count cases)))
    (is (= 2 (count (filter :testPassed cases))) "the group holds valid signatures as well as invalid ones")
    (doseq [{:keys [tcId testPassed reason pk context message signature]} cases]
      (is (= testPassed (slh-dsa/verify-sha2-256s pk context message signature))
          (str "tcId " tcId ": " reason)))))

(deftest a-valid-case-fails-under-every-change
  (let [{:keys [pk context message signature]} (first (filter :testPassed (acvp/cases vectors)))
        sig ^bytes signature]
    (is (true? (slh-dsa/verify-sha2-256s pk context message sig)))
    (is (false? (slh-dsa/verify-sha2-256s pk (byte-array [1]) message sig)) "another context")
    (is (false? (slh-dsa/verify-sha2-256s pk context (fx/flip message 0) sig)) "a flipped message bit")
    (is (false? (slh-dsa/verify-sha2-256s (fx/flip pk 0) context message sig)) "a flipped PK.seed bit")
    (is (false? (slh-dsa/verify-sha2-256s (fx/flip pk 63) context message sig)) "a flipped PK.root bit")
    (doseq [at [0 32 10592 (dec (alength sig))]]
      (is (false? (slh-dsa/verify-sha2-256s pk context message (fx/flip sig at)))
          (str "bit 0 of signature byte " at " flipped")))
    (doseq [[what args] [["nil as public key" [nil context message sig]]
                         ["a signature one byte short" [pk context message (Arrays/copyOf sig 29791)]]
                         ["a 256-byte context" [pk (byte-array 256) message sig]]
                         ["a string as message" [pk context "m" sig]]]]
      (is (false? (apply slh-dsa/verify-sha2-256s args)) what))))

(deftest bouncycastle-signatures-verify-and-their-mutations-do-not
  (if fx/babashka?
    (is fx/babashka? "babashka cannot load BouncyCastle, so the JVM suite runs this cross-check")
    (let [random (SecureRandom.)
          key-pair @(requiring-resolve 'briko.slh-dsa-reference/key-pair)
          sign @(requiring-resolve 'briko.slh-dsa-reference/sign)
          verify @(requiring-resolve 'briko.slh-dsa-reference/verify)
          {:keys [private public-key]} (key-pair random)]
      (dotimes [_ 2]
        (let [ctx (acvp/random-bytes random (.nextInt random 256))
              message (acvp/random-bytes random (.nextInt random 2048))
              ^bytes sig (sign private ctx message random)
              at (.nextInt random (alength sig))
              mutated (fx/flip sig at)]
          (is (true? (slh-dsa/verify-sha2-256s public-key ctx message sig)))
          (is (= (verify public-key ctx message mutated)
                 (slh-dsa/verify-sha2-256s public-key ctx message mutated))
              (str "a signature with bit 0 of byte " at " flipped")))))))
