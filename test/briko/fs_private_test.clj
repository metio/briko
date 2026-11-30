;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.fs-private-test
  (:require [babashka.fs :as fs]
            [briko.exit :as exit]
            [briko.exit.fake :as exit-fake]
            [briko.fs :as bfs]
            [briko.fs.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- in-temp-dir
  "Calls (f dir) with a fresh temporary directory, removed afterwards."
  [f]
  (let [dir (str (fs/create-temp-dir {:prefix "briko-fs-private-"}))]
    (try (f dir)
         (finally
           ;; chmod back what a test narrowed away, so the cleanup can enter
           (doseq [d (fs/glob dir "**" {:hidden true})]
             (when (and (fs/directory? d {:nofollow-links true}) (not (fs/sym-link? d)))
               (fs/set-posix-file-permissions d "rwx------")))
           (fs/delete-tree dir)))))

(defn- refusal-type
  "The :type of the briko.fs refusal f throws, or :none."
  [f]
  (try (f) :none
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

;; attributes and ownership

(deftest attributes-read-type-owner-and-mode-without-following
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")
           link (str dir "/link")]
       (spit f "x")
       (fs/set-posix-file-permissions f "rw-r-----")
       (fs/create-sym-link link f)
       (is (= {:type :file :permissions "rw-r-----"} (select-keys (bfs/attributes f) [:type :permissions])))
       (is (= :symlink (:type (bfs/attributes link))))
       (is (= :directory (:type (bfs/attributes dir))))
       (is (nil? (bfs/attributes (str dir "/missing"))))
       (is (= (:uid (bfs/current-user)) (:uid (bfs/attributes f))))
       (is (string? (:owner (bfs/attributes f))))))))

(deftest ownership-problem-names-each-reason
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")
           sub (str dir "/sub")]
       (spit f "x")
       (fs/create-dir sub)
       (fs/set-posix-file-permissions f "rw-------")
       (is (nil? (bfs/ownership-problem f)))
       (is (nil? (bfs/ownership-problem f {:type :file})))
       (is (= :wrong-type (bfs/ownership-problem f {:type :directory})))
       (is (= :missing (bfs/ownership-problem (str dir "/none"))))
       (fs/create-sym-link (str dir "/l") sub)
       (is (= :symlink (bfs/ownership-problem (str dir "/l") {:type :directory})))
       (fs/set-posix-file-permissions sub "rwxrwxr-x")
       (is (= :group-writable (bfs/ownership-problem sub)))
       (fs/set-posix-file-permissions sub "rwxr-xrwx")
       (is (= :world-writable (bfs/ownership-problem sub)))
       (fs/set-posix-file-permissions sub "rwxr-xr-x")
       (is (nil? (bfs/ownership-problem sub {:type :directory})))
       (testing "another owner, through the fake"
         (let [inspect (fake/inspect {sub (fake/owned-by-other :directory)})]
           (is (= :foreign-owner (bfs/ownership-problem sub {:inspect inspect})))
           (is (nil? (bfs/ownership-problem f {:inspect inspect})) "other paths are read for real")))
       (testing "compared by name where no uid is known"
         (let [inspect (fake/inspect {sub {:type :directory :owner "alice" :permissions "rwx------"}}
                                     {:user {:uid nil :name "alice"}})]
           (is (nil? (bfs/ownership-problem sub {:inspect inspect})))
           (is (= :foreign-owner
                  (bfs/ownership-problem sub {:inspect (fake/inspect {sub {:type :directory :owner "bob"
                                                                           :permissions "rwx------"}}
                                                                     {:user {:uid nil :name "alice"}})})))))
       (testing "/tmp is shared"
         (is (contains? #{:foreign-owner :world-writable} (bfs/ownership-problem "/tmp"))))))))

(deftest ownership-problem-refuses-bad-options
  (is (= ::bfs/invalid-options (refusal-type #(bfs/ownership-problem "/" {:type :link}))))
  (is (= ::bfs/invalid-options (refusal-type #(bfs/ownership-problem "/" {:inspect :nope}))))
  (is (= ::bfs/invalid-options (refusal-type #(bfs/ownership-problem "/" {:unknown 1}))))
  (is (= ::bfs/invalid-input (refusal-type #(bfs/ownership-problem "" nil)))))

(deftest the-fake-inspect-checks-its-map
  (is (thrown? IllegalArgumentException (fake/inspect {:a 1})))
  (is (thrown? IllegalArgumentException (fake/inspect {"/a" "x"})))
  (is (nil? (bfs/attributes "/briko-absent-for-sure" {:inspect (fake/inspect {})})))
  (is (nil? (bfs/attributes "/" {:inspect (fake/inspect {"/" :absent})}))))

;; ensure-private-directory!

(deftest a-missing-directory-is-created-private-with-its-parents
  (in-temp-dir
   (fn [dir]
     (let [d (str dir "/a/b/c")]
       (is (= d (bfs/ensure-private-directory! d)))
       (is (= "rwx------" (bfs/permissions d)))
       (is (= "rwx------" (bfs/permissions (str dir "/a"))))
       (is (= d (bfs/ensure-private-directory! d)) "an existing private one passes again")))))

(deftest an-open-directory-is-refused-or-narrowed
  (in-temp-dir
   (fn [dir]
     (let [d (str dir "/d")]
       (fs/create-dir d)
       (fs/set-posix-file-permissions d "rwxr-xr-x")
       (is (= :too-open (try (bfs/ensure-private-directory! d) nil
                             (catch clojure.lang.ExceptionInfo e
                               (is (= ::bfs/not-private (:type (ex-data e))))
                               (:problem (ex-data e))))))
       (is (= "rwxr-xr-x" (bfs/permissions d)) "refusing changes nothing")
       (is (= d (bfs/ensure-private-directory! d {:existing :narrow})))
       (is (= "rwx------" (bfs/permissions d)))
       (fs/set-posix-file-permissions d "rwxrwxrwx")
       (bfs/ensure-private-directory! d {:existing :narrow})
       (is (= "rwx------" (bfs/permissions d)))))))

(deftest a-link-is-refused-and-its-target-keeps-its-mode
  (in-temp-dir
   (fn [dir]
     (let [target (str dir "/target")
           link (str dir "/link")]
       (fs/create-dir target)
       (fs/set-posix-file-permissions target "rwxr-xr-x")
       (fs/create-sym-link link target)
       (doseq [existing [:refuse :narrow]]
         (is (= [::bfs/not-private :symlink]
                (try (bfs/ensure-private-directory! link {:existing existing}) nil
                     (catch clojure.lang.ExceptionInfo e (let [d (ex-data e)] [(:type d) (:problem d)]))))))
       (is (= "rwxr-xr-x" (bfs/permissions target)))))))

(deftest a-file-or-a-foreign-directory-is-refused
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")
           d (str dir "/d")]
       (spit f "x")
       (fs/create-dir d)
       (is (= :wrong-type (try (bfs/ensure-private-directory! f) nil
                               (catch clojure.lang.ExceptionInfo e (:problem (ex-data e))))))
       (let [inspect (fake/inspect {d (fake/owned-by-other :directory "rwx------")})]
         (doseq [existing [:refuse :narrow]]
           (is (= :foreign-owner (try (bfs/ensure-private-directory! d {:inspect inspect :existing existing}) nil
                                      (catch clojure.lang.ExceptionInfo e (:problem (ex-data e))))))))
       (is (= ::bfs/invalid-options (refusal-type #(bfs/ensure-private-directory! d {:existing :chmod}))))))))

;; delete-tree!

(deftest delete-tree-removes-a-tree-and-answers-whether-anything-was-there
  (in-temp-dir
   (fn [dir]
     (let [root (str dir "/root")]
       (fs/create-dirs (str root "/a/b/c"))
       (spit (str root "/a/b/c/f") "x")
       (spit (str root "/top") "y")
       (is (true? (bfs/delete-tree! root)))
       (is (not (fs/exists? root)))
       (is (false? (bfs/delete-tree! root)))
       (spit (str dir "/file") "z")
       (is (true? (bfs/delete-tree! (str dir "/file"))))
       (is (not (fs/exists? (str dir "/file"))))))))

(deftest delete-tree-never-follows-a-link
  (in-temp-dir
   (fn [dir]
     (let [outside (str dir "/outside")
           root (str dir "/root")]
       (fs/create-dirs (str outside "/keep"))
       (spit (str outside "/keep/precious") "p")
       (fs/create-dirs (str root "/sub"))
       (fs/create-sym-link (str root "/sub/dir-link") outside)
       (fs/create-sym-link (str root "/file-link") (str outside "/keep/precious"))
       (fs/create-sym-link (str root "/dangling") (str dir "/nowhere"))
       (is (true? (bfs/delete-tree! root)))
       (is (not (fs/exists? root {:nofollow-links true})))
       (is (= "p" (slurp (str outside "/keep/precious"))))
       (testing "a link given as the path is removed, not its target"
         (fs/create-sym-link (str dir "/top-link") outside)
         (is (true? (bfs/delete-tree! (str dir "/top-link"))))
         (is (fs/exists? (str outside "/keep/precious"))))))))

(deftest delete-tree-takes-a-deep-tree
  (in-temp-dir
   (fn [dir]
     (let [root (str dir "/deep")
           ;; deeper than a recursive walk on a small stack would go, while
           ;; staying under PATH_MAX
           depth 1500
           leaf (reduce (fn [p _] (str p "/d")) root (range depth))]
       (fs/create-dirs leaf)
       (spit (str leaf "/f") "x")
       (is (true? (bfs/delete-tree! root)))
       (is (not (fs/exists? root)))))))

(deftest delete-tree-goes-through-the-file-ops
  (in-temp-dir
   (fn [dir]
     (let [root (str dir "/root")]
       (fs/create-dirs (str root "/a"))
       (spit (str root "/a/f") "x")
       (let [ops (fake/scripted (fn [_ _ _]))]
         (bfs/delete-tree! root {:ops ops})
         (is (= [[:delete (str root "/a/f")] [:delete (str root "/a")] [:delete root]] (fake/steps ops))))
       (fs/create-dirs (str root "/a"))
       (spit (str root "/a/f") "x")
       (is (= [::bfs/failed (str root "/a")]
              (try (bfs/delete-tree! root {:ops (fake/failing :delete 2)}) nil
                   (catch clojure.lang.ExceptionInfo e (let [d (ex-data e)] [(:type d) (:file d)])))))
       (is (not (fs/exists? (str root "/a/f"))) "what was removed before the failure stays removed")
       (is (fs/exists? (str root "/a")))))))

(deftest delete-tree-never-leaves-the-tree
  (let [names (gen/elements ["a" "b" "c"])
        entry (gen/tuple (gen/vector names 1 3) (gen/elements [:file :dir :link-out :link-in]))]
    (is (:pass? (tc/quick-check
                 40
                 (prop/for-all [entries (gen/vector entry 0 12)]
                   (in-temp-dir
                    (fn [dir]
                      (let [outside (str dir "/outside")
                            root (str dir "/root")]
                        (fs/create-dirs (str outside "/x"))
                        (spit (str outside "/x/f") "keep")
                        (fs/create-dir root)
                        (doseq [[parts kind] entries
                                :let [p (str root "/" (str/join "/" parts))]]
                          (try
                            (fs/create-dirs (fs/parent p))
                            (case kind
                              :file (spit p "x")
                              :dir (fs/create-dirs p)
                              :link-out (fs/create-sym-link p outside)
                              :link-in (fs/create-sym-link p root))
                            ;; a name already taken by another kind, or a
                            ;; parent that is a file or link: skipped
                            (catch Exception _ nil)))
                        (bfs/delete-tree! root)
                        (and (not (fs/exists? root {:nofollow-links true}))
                             (= "keep" (slurp (str outside "/x/f")))))))))))))

;; write-if-changed!

(deftest write-if-changed-writes-only-new-content
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")]
       (is (true? (bfs/write-if-changed! f "one")) "nothing there yet")
       (let [before (fs/last-modified-time f)
             ino (fs/get-attribute f "unix:ino")]
         (is (false? (bfs/write-if-changed! f "one")))
         (is (false? (bfs/write-if-changed! f (.getBytes "one" "UTF-8"))))
         (is (= ino (fs/get-attribute f "unix:ino")) "the file was not replaced")
         (is (= before (fs/last-modified-time f))))
       (is (true? (bfs/write-if-changed! f "one more")) "a longer content")
       (is (true? (bfs/write-if-changed! f "one")) "a shorter content")
       (is (true? (bfs/write-if-changed! f "two")) "the same length")
       (is (= "two" (slurp f)))
       (is (false? (bfs/write-if-changed! f "two" {:fsync? true})))))))

(deftest write-if-changed-holds-the-mode-asked-for
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")]
       (spit f "x")
       (fs/set-posix-file-permissions f "rw-r--r--")
       (is (false? (bfs/write-if-changed! f "x")) "no mode asked for")
       (is (false? (bfs/write-if-changed! f "x" {:mode :keep})))
       (is (true? (bfs/write-if-changed! f "x" {:private? true})))
       (is (= "rw-------" (bfs/permissions f)))
       (is (false? (bfs/write-if-changed! f "x" {:private? true})))
       (is (true? (bfs/write-if-changed! f "x" {:mode "rw-r-----"})))
       (is (= "rw-r-----" (bfs/permissions f)))))))

(deftest write-if-changed-treats-a-link-as-atomic-write-does
  (in-temp-dir
   (fn [dir]
     (let [target (str dir "/target")
           link (str dir "/link")]
       (spit target "same")
       (fs/create-sym-link link target)
       (is (true? (bfs/write-if-changed! link "same")) "a link is no file holding the content")
       (is (not (fs/sym-link? link)) "the link was replaced by a file")
       (is (= "same" (slurp target)))
       (fs/delete link)
       (fs/create-sym-link link target)
       (is (false? (bfs/write-if-changed! link "same" {:symlink :follow})) "followed, the target holds it")
       (is (fs/sym-link? link))
       (is (true? (bfs/write-if-changed! link "new" {:symlink :follow})))
       (is (fs/sym-link? link))
       (is (= "new" (slurp target)))))))

(deftest write-if-changed-refuses-as-atomic-write-does
  (in-temp-dir
   (fn [dir]
     (is (= ::bfs/invalid-input (refusal-type #(bfs/write-if-changed! (str dir "/f") (fn [_])))))
     (is (= ::bfs/invalid-input (refusal-type #(bfs/write-if-changed! (str dir "/f") 3))))
     (is (= ::bfs/invalid-options (refusal-type #(bfs/write-if-changed! (str dir "/f") "x" {:private? true :mode "rw-------"}))))
     (is (= ::bfs/invalid-options (refusal-type #(bfs/write-if-changed! (str dir "/f") "x" {:unknown 1}))))
     (is (= ::bfs/no-directory (refusal-type #(bfs/write-if-changed! (str dir "/no/f") "x")))))))

(deftest write-if-changed-leaves-the-file-holding-the-content
  (in-temp-dir
   (fn [dir]
     (let [f (str dir "/f")]
       (is (:pass? (tc/quick-check
                    100
                    (prop/for-all [old (gen/one-of [(gen/return nil) gen/string])
                                   new gen/string]
                      (fs/delete-if-exists f)
                      (when old (spit f old))
                      (let [wrote (bfs/write-if-changed! f new)]
                        (and (= new (slurp f))
                             (= wrote (not= old new))))))))))))

;; Private temporary directories

(deftest a-private-temp-dir-lives-until-exit
  (in-temp-dir
   (fn [dir]
     (let [hooks (exit-fake/hooks)
           registry (exit/registry {:hooks hooks})
           t (bfs/private-temp-dir! {:dir dir :prefix "tik-backend." :registry registry})]
       (is (str/starts-with? t (str dir "/tik-backend.")))
       (is (= "rwx------" (bfs/permissions t)))
       (spit (str t "/key") "secret")
       (fs/create-sym-link (str t "/out") dir)
       (is (= 1 (count (exit/registered registry))))
       (exit-fake/exit! hooks)
       (is (not (fs/exists? t {:nofollow-links true})))
       (is (fs/exists? dir) "a link inside is removed, not followed")
       (testing "a directory already gone is no problem at exit"
         (let [t (bfs/private-temp-dir! {:dir dir :registry registry})]
           (bfs/delete-tree! t)
           (is (zero? (exit/run! registry)))))))))

(deftest with-private-temp-dir-removes-it-after-the-call
  (in-temp-dir
   (fn [dir]
     (let [hooks (exit-fake/hooks)
           registry (exit/registry {:hooks hooks})
           seen (atom nil)]
       (is (= :v (bfs/with-private-temp-dir {:dir dir :registry registry}
                   (fn [t]
                     (reset! seen t)
                     (is (= "rwx------" (bfs/permissions t)))
                     (spit (str t "/f") "x")
                     :v))))
       (is (not (fs/exists? @seen)))
       (is (empty? (exit/registered registry)))
       (testing "when the call throws"
         (is (thrown-with-msg? clojure.lang.ExceptionInfo #"inside"
                               (bfs/with-private-temp-dir {:dir dir :registry registry}
                                 (fn [t] (reset! seen t) (throw (ex-info "inside" {}))))))
         (is (not (fs/exists? @seen))))
       (testing "when the JVM exits inside the call"
         (bfs/with-private-temp-dir {:dir dir :registry registry}
           (fn [t]
             (reset! seen t)
             (exit-fake/exit! hooks)
             (is (not (fs/exists? t)))))
         (is (empty? (exit/registered registry))))
       (testing "without options, in java.io.tmpdir and the JVM's registry"
         (let [before (exit/registered)]
           (bfs/with-private-temp-dir
             (fn [t]
               (is (str/starts-with? t (str (fs/path (System/getProperty "java.io.tmpdir")) "/briko-")))
               (is (= (inc (count before)) (count (exit/registered))))))
           (is (= before (exit/registered)))))))))

(deftest private-temp-dir-refusals
  (in-temp-dir
   (fn [dir]
     (is (= ::bfs/invalid-options (refusal-type #(bfs/private-temp-dir! {:prefix "a/b"}))))
     (is (= ::bfs/invalid-options (refusal-type #(bfs/private-temp-dir! {:dir ""}))))
     (is (= ::bfs/invalid-options (refusal-type #(bfs/private-temp-dir! {:registry {}}))))
     (is (= ::bfs/invalid-options (refusal-type #(bfs/private-temp-dir! {:mode "rwx------"}))))
     (is (= ::bfs/failed (refusal-type #(bfs/private-temp-dir! {:dir (str dir "/missing")}))))
     (is (= ::bfs/failed (refusal-type #(bfs/with-private-temp-dir {:dir (str dir "/missing")} (fn [_]))))))))
