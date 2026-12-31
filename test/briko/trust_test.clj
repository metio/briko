;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.trust-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [briko.fs.fake :as fs-fake]
            [briko.trust :as trust]
            [briko.trust.fake :as fake]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- in-temp-dir
  "Calls (f dir) with a fresh private temporary directory, its real path,
   removed afterwards."
  [f]
  (let [dir (str (fs/real-path (fs/create-temp-dir {:prefix "briko-trust-"})))]
    (try (f dir)
         (finally
           (doseq [d (fs/glob dir "**" {:hidden true})]
             (when (and (fs/directory? d {:nofollow-links true}) (not (fs/sym-link? d)))
               (fs/set-posix-file-permissions d "rwx------")))
           (fs/delete-tree dir)))))

(defn- refusal-type
  [f]
  (try (f) :none
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- each-store
  "Calls (f store dir) with a file store and with the fake, each over a
   fresh directory."
  [f]
  (in-temp-dir (fn [dir] (f (trust/file-store (str dir "/state/trust")) dir)))
  (in-temp-dir (fn [dir] (f (fake/store) dir))))

(deftest a-decision-follows-the-content
  (each-store
   (fn [store dir]
     (let [subject (str dir "/.tool.edn")
           local (str dir "/.tool.local.edn")
           files [subject local]]
       (spit subject "{:env {}}")
       (is (= :unknown (trust/status store files)))
       (is (false? (trust/allowed? store files)))
       (is (= subject (trust/allow! store files)))
       (is (= :allowed (trust/status store files)))
       (is (true? (trust/allowed? store files)))
       (testing "editing the subject"
         (spit subject "{:env {\"X\" \"1\"}}")
         (is (= :changed (trust/status store files))))
       (trust/allow! store files)
       (testing "adding a file it pulls in"
         (spit local "{}")
         (is (= :changed (trust/status store files))))
       (trust/allow! store files)
       (testing "removing it again"
         (fs/delete local)
         (is (= :changed (trust/status store files))))
       (testing "a deny holds for this content only"
         (trust/deny! store files)
         (is (= :denied (trust/status store files)))
         (is (false? (trust/allowed? store files)))
         (spit subject "{}")
         (is (= :changed (trust/status store files))))
       (testing "revoke forgets"
         (is (true? (trust/revoke! store subject)))
         (is (= :unknown (trust/status store files)))
         (is (false? (trust/revoke! store subject))))))))

(deftest the-subject-is-keyed-by-its-real-path
  (each-store
   (fn [store dir]
     (let [real (str dir "/real")
           link (str dir "/link")]
       (fs/create-dirs real)
       (spit (str real "/.tool.edn") "{}")
       (fs/create-sym-link link real)
       (trust/allow! store [(str link "/.tool.edn")])
       (is (= :allowed (trust/status store [(str real "/.tool.edn")])))
       (testing "but the files list is part of the fingerprint"
         (is (= :changed (trust/status store [(str real "/.tool.edn") (str real "/other")]))))))))

(deftest a-decision-does-not-move-with-a-copy
  (each-store
   (fn [store dir]
     (let [a (str dir "/a/.tool.edn")
           b (str dir "/b/.tool.edn")]
       (fs/create-dirs (fs/parent a))
       (fs/create-dirs (fs/parent b))
       (spit a "{}")
       (spit b "{}")
       (trust/allow! store [a])
       (is (= :unknown (trust/status store [b])) "same content elsewhere is a different subject")))))

(deftest a-dot-dot-through-a-link-is-judged-where-a-reader-lands
  (each-store
   (fn [store dir]
     (let [a (str dir "/a")
           deep (str dir "/real/deep")
           through (str a "/link/../x")]
       (fs/create-dirs a)
       (fs/create-dirs deep)
       (spit (str a "/x") "good")
       (spit (str dir "/real/x") "evil")
       (fs/create-sym-link (str a "/link") "../real/deep")
       (trust/allow! store [(str a "/x")])
       (is (= "evil" (slurp through)) "the reader lands beside the link's target")
       (is (= :unknown (trust/status store [through])))
       (is (= (str dir "/real/x") (trust/allow! store [through])))
       (is (= :allowed (trust/status store [(str dir "/real/x")])))))))

(deftest fingerprints-frame-every-part
  (in-temp-dir
   (fn [dir]
     (let [a (str dir "/a")
           b (str dir "/b")]
       (spit a "xy")
       (spit b "z")
       (let [fp (trust/fingerprint [a b])]
         (is (re-matches #"[0-9a-f]{64}" fp))
         (is (= fp (trust/fingerprint [a b a])) "a repeat counts once")
         (is (not= fp (trust/fingerprint [b a])) "order counts")
         (spit a "x")
         (spit b "yz")
         (is (not= fp (trust/fingerprint [a b])) "moving bytes between files changes it")
         (is (not= (trust/fingerprint [a]) (trust/fingerprint [a (str dir "/absent")]))
             "an absent file still counts")
         (is (= (trust/fingerprint a) (trust/fingerprint [a])) "a single path"))))))

(deftest fingerprint-property-distinct-contents-distinct-fingerprints
  (is (:pass?
       (tc/quick-check
        60
        (prop/for-all [x (gen/vector (gen/one-of [gen/string-alphanumeric (gen/return nil)]) 1 4)
                       y (gen/vector (gen/one-of [gen/string-alphanumeric (gen/return nil)]) 1 4)]
          (in-temp-dir
           (fn [dir]
             (let [write! (fn [contents]
                            (vec (map-indexed (fn [i c]
                                                (let [f (str dir "/f" i)]
                                                  (fs/delete-if-exists f)
                                                  (when c (spit f c))
                                                  f))
                                              contents)))
                   fx (trust/fingerprint (write! x))
                   fy (trust/fingerprint (write! y))]
               (= (= x y) (= fx fy))))))))))

(deftest bounds-and-bad-input-are-refused
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")
           store (fake/store)]
       (spit f "0123456789")
       (is (= ::trust/too-large (refusal-type #(trust/fingerprint [f] {:max-bytes 9}))))
       (is (string? (trust/fingerprint [f] {:max-bytes 10})))
       (is (= ::trust/too-large (refusal-type #(trust/fingerprint [f f (str dir "/g")] {:max-files 2}))))
       (is (= ::trust/invalid-options (refusal-type #(trust/fingerprint [f] {:max-bytes 0}))))
       (is (= ::trust/invalid-options (refusal-type #(trust/fingerprint [f] {:other 1}))))
       (is (= ::trust/invalid-input (refusal-type #(trust/fingerprint []))))
       (is (= ::trust/invalid-input (refusal-type #(trust/fingerprint [""]))))
       (is (= ::trust/unreadable (refusal-type #(trust/fingerprint [dir]))) "a directory")
       (is (= ::trust/unreadable (refusal-type #(trust/status store [(str dir "/missing")]))) "a missing subject")
       (is (= ::trust/unreadable (refusal-type #(trust/allow! store [dir]))))
       (is (= ::trust/invalid-input (refusal-type #(trust/status {} [f]))))
       (is (empty? (fake/decisions store)) "nothing was recorded by a refused call")))))

(deftest a-fifo-cannot-block-the-fingerprint
  (in-temp-dir
   (fn [dir]
     (let [fifo (str dir "/fifo")
           made (try (zero? (.waitFor (.start (ProcessBuilder. ^java.util.List (vec ["mkfifo" fifo])))))
                     (catch Exception _ false))]
       (if made
         (is (= ::trust/unreadable (refusal-type #(trust/fingerprint [(str dir "/f") fifo]))))
         (do (println "SKIPPED a-fifo-cannot-block-the-fingerprint: no mkfifo")
             (is (false? made))))))))

(deftest the-file-store-is-owner-only
  (in-temp-dir
   (fn [dir]
     (let [store-dir (str dir "/state/app/trust")
           store (trust/file-store store-dir)
           f (str dir "/.tool.edn")]
       (spit f "{}")
       (trust/allow! store [f])
       (is (= "rwx------" (bfs/permissions store-dir)))
       (let [[entry & more] (fs/list-dir store-dir)]
         (is (empty? more))
         (is (= "rw-------" (bfs/permissions entry)))
         (is (re-matches #"[0-9a-f]{64}\.edn" (str (fs/file-name entry)))))))))

(deftest a-store-others-could-write-is-refused
  (in-temp-dir
   (fn [dir]
     (let [store-dir (str dir "/trust")
           f (str dir "/.tool.edn")]
       (spit f "{}")
       (trust/allow! (trust/file-store store-dir) [f])
       (testing "a group-writable directory"
         (fs/set-posix-file-permissions store-dir "rwxrwx---")
         (is (= ::trust/untrusted-store (refusal-type #(trust/status (trust/file-store store-dir) [f]))))
         (fs/set-posix-file-permissions store-dir "rwx------"))
       (testing "a directory owned by another user"
         (let [inspect (fs-fake/inspect {store-dir (fs-fake/owned-by-other :directory "rwx------")})]
           (is (= ::trust/untrusted-store
                  (refusal-type #(trust/status (trust/file-store store-dir {:inspect inspect}) [f]))))))
       (testing "an entry others may write"
         (let [entry (str (first (fs/list-dir store-dir)))]
           (fs/set-posix-file-permissions entry "rw-rw-rw-")
           (is (= ::trust/untrusted-store (refusal-type #(trust/status (trust/file-store store-dir) [f]))))
           (fs/set-posix-file-permissions entry "rw-------")))
       (testing "an entry that is a link"
         (let [entry (str (first (fs/list-dir store-dir)))
               elsewhere (str dir "/elsewhere.edn")]
           (fs/move entry elsewhere)
           (fs/create-sym-link entry elsewhere)
           (is (= ::trust/untrusted-store (refusal-type #(trust/status (trust/file-store store-dir) [f]))))))
       (testing "a store directory that is a link"
         (let [link (str dir "/trust-link")]
           (fs/create-sym-link link store-dir)
           (is (= ::trust/untrusted-store (refusal-type #(trust/status (trust/file-store link) [f]))))))))))

(deftest a-missing-store-knows-nothing
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/.tool.edn")
           store (trust/file-store (str dir "/never-written"))]
       (spit f "{}")
       (is (= :unknown (trust/status store [f])))
       (is (false? (trust/revoke! store f)))
       (is (not (fs/exists? (str dir "/never-written"))) "reading creates nothing")))))

(deftest a-malformed-or-foreign-entry-reads-as-no-decision
  (in-temp-dir
   (fn [dir]
     (let [store-dir (str dir "/trust")
           store (trust/file-store store-dir)
           f (str dir "/.tool.edn")]
       (spit f "{}")
       (trust/allow! store [f])
       (let [entry (str (first (fs/list-dir store-dir)))]
         (doseq [text ["{:path" "[]" "{:path \"/elsewhere\" :verdict :allow :fingerprint \"00\"}"
                       (str "{:path " (pr-str (str (fs/real-path f))) " :verdict :maybe :fingerprint "
                            (pr-str (trust/fingerprint [f])) "}")]]
           (spit entry text)
           (is (= :unknown (trust/status store [f])) text)))))))

(deftest a-failed-write-leaves-the-old-decision
  (in-temp-dir
   (fn [dir]
     (let [store-dir (str dir "/trust")
           f (str dir "/.tool.edn")]
       (spit f "{}")
       (trust/allow! (trust/file-store store-dir) [f])
       (spit f "{:changed true}")
       (is (= ::bfs/failed
              (refusal-type #(trust/allow! (trust/file-store store-dir {:ops (fs-fake/failing :move 1)}) [f]))))
       (is (= :changed (trust/status (trust/file-store store-dir) [f])))
       (is (= 1 (count (fs/list-dir store-dir))) "no staged file is left behind")))))

(deftest the-fake-scripts-failures
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/.tool.edn")
           store (fake/store {:fail (fn [step _] (when (= :write step) (throw (ex-info "boom" {}))))})]
       (spit f "{}")
       (is (thrown-with-msg? clojure.lang.ExceptionInfo #"boom" (trust/allow! store [f])))
       (is (= :unknown (trust/status store [f])))
       (is (thrown? IllegalArgumentException (fake/store {:fail 1})))))))

(deftest default-dir-lives-under-xdg-state
  (is (= "/state/breto/trust" (trust/default-dir "breto" {:getenv {"XDG_STATE_HOME" "/state"}})))
  (is (= "/h/.local/state/breto/trust" (trust/default-dir "breto" {:getenv {"HOME" "/h"}})))
  (doseq [app ["" "../x" "a/b" nil ".hidden"]]
    (is (= ::trust/invalid-input (refusal-type #(trust/default-dir app {:getenv {"HOME" "/h"}}))))))

(deftest file-store-checks-its-options
  (is (= ::trust/invalid-options (refusal-type #(trust/file-store "/x" {:ops 1}))))
  (is (= ::trust/invalid-options (refusal-type #(trust/file-store "/x" {:inspect 1}))))
  (is (= ::trust/invalid-options (refusal-type #(trust/file-store "/x" {:other 1}))))
  (is (= ::trust/invalid-input (refusal-type #(trust/file-store "")))))
