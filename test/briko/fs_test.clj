;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.fs-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [briko.fs.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.io IOException)
           (java.nio ByteBuffer)
           (java.nio.file CopyOption Files LinkOption StandardCopyOption StandardOpenOption)
           (java.nio.file.attribute FileAttribute PosixFilePermission PosixFilePermissions)
           (java.nio.channels FileChannel)
           (java.util.concurrent CountDownLatch)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (bfs/refusal? e) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-fs-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- names
  "The names in dir, sorted."
  [dir]
  (sort (map (comp str fs/file-name) (fs/list-dir dir))))

(defn- write-channel
  [^FileChannel channel ^String s]
  (.write channel (ByteBuffer/wrap (.getBytes s "UTF-8"))))

;; atomic-write!

(deftest atomic-write-creates-and-replaces
  (with-temp-dir [dir]
    (let [f (str dir "/a.edn")]
      (is (= f (bfs/atomic-write! f "one")))
      (is (= "one" (slurp f)))
      (bfs/atomic-write! f (.getBytes "two" "UTF-8"))
      (is (= "two" (slurp f)))
      (bfs/atomic-write! f "drei ü" {:fsync? false})
      (is (= "drei ü" (slurp f)))
      (is (= ["a.edn"] (names dir))))))

(deftest atomic-write-takes-a-channel-function
  (with-temp-dir [dir]
    (let [f (str dir "/big")]
      (bfs/atomic-write! f (fn [channel] (dotimes [_ 1000] (write-channel channel "0123456789"))))
      (is (= 10000 (fs/size f))))))

(deftest atomic-write-gives-the-umask-mode-or-private
  (with-temp-dir [dir]
    (let [plain (str dir "/plain")
          private (str dir "/private")]
      (bfs/atomic-write! plain "x")
      (bfs/atomic-write! private "x" {:private? true})
      (is (= "rw-------" (bfs/permissions private)))
      ;; A new file under any umask grants its owner read and write and
      ;; never execute; the temp-file default of rw------- is not forced.
      (is (str/starts-with? (bfs/permissions plain) "rw-"))
      (is (= (bfs/permissions plain)
             (do (spit (str dir "/spit") "x") (bfs/permissions (str dir "/spit"))))))))

(deftest atomic-write-replaces-a-private-file-with-a-plain-one-only-when-asked
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (bfs/atomic-write! f "x" {:private? true})
      (bfs/atomic-write! f "y" {:private? true})
      (is (= "rw-------" (bfs/permissions f))))))

(deftest atomic-write-replaces-a-link-and-leaves-its-target
  (with-temp-dir [dir]
    (let [target (str dir "/target")
          link (str dir "/link")]
      (spit target "kept")
      (fs/create-sym-link link target)
      (bfs/atomic-write! link "new")
      (is (= "kept" (slurp target)))
      (is (not (fs/sym-link? link)))
      (is (= "new" (slurp link))))))

(deftest a-failing-content-function-leaves-the-target-and-no-temp-file
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          boom (ex-info "boom" {:boom true})]
      (spit f "old")
      (is (= boom (try
                    (bfs/atomic-write! f (fn [channel]
                                           (write-channel channel "half written")
                                           (throw boom)))
                    nil
                    (catch clojure.lang.ExceptionInfo e e))))
      (is (= "old" (slurp f)))
      (is (= ["f"] (names dir)))
      (testing "an IOException from the content function"
        (is (= ::bfs/failed (refusal #(bfs/atomic-write! f (fn [_] (throw (IOException. "disk full")))))))
        (is (= "old" (slurp f)))
        (is (= ["f"] (names dir)))))))

(defn- cross-device-move!
  "Moves from to a directory on another file system with ATOMIC_MOVE,
   which the JDK refuses with AtomicMoveNotSupportedException, or returns
   :same-device when /dev/shm is missing or on the same file system."
  [from]
  (let [other (str "/dev/shm/briko-fs-test-" (random-uuid))]
    (if-not (fs/directory? "/dev/shm")
      :same-device
      (try
        (Files/move (fs/path from) (fs/path other) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
        (fs/move other from)
        :same-device
        (finally (fs/delete-if-exists other))))))

(deftest a-real-cross-device-atomic-move-is-recognised
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (spit f "x")
      (let [outcome (try (cross-device-move! f) (catch Exception e e))]
        (when-not (= :same-device outcome)
          (is (#'briko.fs/atomic-move-unsupported? outcome) (str (class outcome))))
        (is (not (#'briko.fs/atomic-move-unsupported? (IOException. "x"))))))))

(deftest a-file-system-without-atomic-rename-is-refused-not-copied
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (spit f "old")
      (let [ops (fake/scripted (fn [step [from] _]
                                 (when (and (= :move step) (= :same-device (cross-device-move! (str from))))
                                   (throw (ex-info "no second file system" {})))))
            outcome (refusal #(bfs/atomic-write! f "new" {:ops ops}))]
        (when-not (= [:foreign "no second file system"] outcome)
          (is (= ::bfs/not-atomic outcome))))
      (is (= ::bfs/failed (refusal #(bfs/atomic-write! f "new" {:ops (fake/failing :move 1)}))))
      (is (= "old" (slurp f)))
      (is (= ["f"] (names dir))))))

(deftest atomic-write-refuses-a-missing-directory-and-a-directory-target
  (with-temp-dir [dir]
    (is (= ::bfs/no-directory (refusal #(bfs/atomic-write! (str dir "/no/f") "x"))))
    (fs/create-dirs (str dir "/sub/inner"))
    (is (= ::bfs/failed (refusal #(bfs/atomic-write! (str dir "/sub") "x"))))
    (is (= ["sub"] (names dir)))))

(deftest atomic-write-checks-its-arguments
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (is (= ::bfs/invalid-input (refusal #(bfs/atomic-write! nil "x"))))
      (is (= ::bfs/invalid-input (refusal #(bfs/atomic-write! "" "x"))))
      (is (= ::bfs/invalid-input (refusal #(bfs/atomic-write! f 42))))
      (is (= ::bfs/invalid-input (refusal #(bfs/atomic-write! f nil))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:fsync true}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:fsync? "yes"}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/write-private! f "x" {:private? true}))))
      (is (= [] (names dir))))))

(deftest fsync-forces-the-file-and-the-directory
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          forced (fn [ops] (keep (fn [[step & args]] (when (#{:force :force-directory} step) [step (first args)]))
                                 (fake/steps ops)))]
      (let [ops (fake/scripted (constantly nil))]
        (bfs/atomic-write! f "x" {:ops ops})
        (is (= [[:force :channel] [:force-directory dir]] (forced ops))))
      (let [ops (fake/scripted (constantly nil))]
        (bfs/atomic-write! f "y" {:fsync? false :ops ops})
        (is (= [] (forced ops))))
      (testing "the real directory force succeeds on this file system"
        (is (= f (bfs/atomic-write! f "z" {:fsync? true})))))))

(deftest a-failing-directory-force-is-reported
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (is (= ::bfs/failed (refusal #(bfs/atomic-write! f "x" {:ops (fake/failing :force-directory 1)})))))))

(deftest temp-names-do-not-repeat
  (let [ns (repeatedly 20000 #(#'briko.fs/temp-name "f"))]
    (is (= 20000 (count (set ns))))
    (is (every? #(re-matches #"\.f\.briko-[0-9a-f]{32}\.tmp" %) ns))))

(deftest a-planted-temp-name-is-skipped
  (with-temp-dir [dir]
    (let [planted (str dir "/.f.briko-planted.tmp")
          calls (atom 0)
          real @#'briko.fs/temp-name]
      (spit planted "planted")
      (with-redefs-fn {#'briko.fs/temp-name (fn [n] (if (= 1 (swap! calls inc)) ".f.briko-planted.tmp" (real n)))}
        (fn [] (bfs/atomic-write! (str dir "/f") "x")))
      (is (= "planted" (slurp planted)))
      (is (= "x" (slurp (str dir "/f"))))
      (is (= 2 @calls)))))

(deftest two-writers-to-one-path-never-interleave
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          a (str/join (repeat 200000 "a"))
          b (str/join (repeat 300000 "b"))
          start (CountDownLatch. 1)
          seen (atom #{})
          writer (fn [content]
                   (future
                     (.await start)
                     (dotimes [_ 40] (bfs/atomic-write! f content {:fsync? false}))))
          reader (future
                   (.await start)
                   (dotimes [_ 400]
                     (when (fs/exists? f)
                       (let [s (slurp f)]
                         (swap! seen conj (cond (= s a) :a (= s b) :b :else [:torn (count s)]))))))
          workers [(writer a) (writer b)]]
      (spit f a)
      (.countDown start)
      (run! deref workers)
      @reader
      (is (contains? #{a b} (slurp f)))
      (is (every? #{:a :b} @seen) (pr-str (remove #{:a :b} @seen)))
      (is (= ["f"] (names dir))))))

(deftest property-atomic-write-round-trips-bytes
  (with-temp-dir [dir]
    (holds? 100
            (prop/for-all [bs gen/bytes
                           private? gen/boolean]
              (let [f (str dir "/p")]
                (bfs/atomic-write! f bs {:private? private? :fsync? false})
                (and (= (seq bs) (seq (fs/read-all-bytes f)))
                     (= ["p"] (names dir))))))))

;; write-private!

(deftest write-private-creates-an-owner-only-file
  (with-temp-dir [dir]
    (let [f (str dir "/secret")]
      (is (= f (bfs/write-private! f "dummy")))
      (is (= "dummy" (slurp f)))
      (is (= "rw-------" (bfs/permissions f)))
      (bfs/write-private! (str dir "/bytes") (.getBytes "b" "UTF-8") {:fsync? false})
      (is (= "b" (slurp (str dir "/bytes")))))))

(deftest write-private-refuses-an-existing-file-and-a-link
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          target (str dir "/target")
          link (str dir "/link")
          dangling (str dir "/dangling")]
      (spit f "planted")
      (spit target "kept")
      (fs/create-sym-link link target)
      (fs/create-sym-link dangling (str dir "/nowhere"))
      (is (= ::bfs/exists (refusal #(bfs/write-private! f "x"))))
      (is (= ::bfs/exists (refusal #(bfs/write-private! link "x"))))
      (is (= ::bfs/exists (refusal #(bfs/write-private! dangling "x"))))
      (is (= "planted" (slurp f)))
      (is (= "kept" (slurp target)))
      (is (not (fs/exists? (str dir "/nowhere")))))))

(deftest write-private-refuses-a-missing-directory
  (with-temp-dir [dir]
    (is (= ::bfs/failed (refusal #(bfs/write-private! (str dir "/no/f") "x"))))))

(deftest a-file-system-that-ignores-the-mode-is-refused-and-cleaned-up
  (with-temp-dir [dir]
    (let [wide (java.nio.file.attribute.PosixFilePermissions/fromString "rw-r--r--")]
      (with-redefs-fn {#'briko.fs/permissions-of (constantly wide)}
        (fn []
          (is (= ::bfs/not-posix (refusal #(bfs/write-private! (str dir "/f") "dummy"))))
          (is (= ::bfs/not-posix (refusal #(bfs/atomic-write! (str dir "/g") "dummy" {:private? true}))))
          (is (= ::bfs/not-posix (refusal #(bfs/create-private-directory! (str dir "/d")))))
          (testing "a plain atomic write does not check"
            (is (string? (bfs/atomic-write! (str dir "/plain") "x"))))))
      (with-redefs-fn {#'briko.fs/permissions-of (constantly nil)}
        (fn [] (is (= ::bfs/not-posix (refusal #(bfs/write-private! (str dir "/f") "dummy"))))))
      (is (= ["plain"] (names dir))))))

;; create-private-directory!

(deftest create-private-directory-creates-it-and-its-parents-owner-only
  (with-temp-dir [dir]
    (let [d (str dir "/a/b/c")]
      (is (= d (bfs/create-private-directory! d)))
      (is (= "rwx------" (bfs/permissions d)))
      (is (= "rwx------" (bfs/permissions (str dir "/a"))))
      (is (= "rwx------" (bfs/permissions (str dir "/a/b")))))))

(deftest create-private-directory-refuses-anything-existing
  (with-temp-dir [dir]
    (let [existing (str dir "/d")
          file (str dir "/f")
          link (str dir "/link")]
      (fs/create-dir existing)
      (spit file "x")
      (fs/create-sym-link link existing)
      (is (= ::bfs/exists (refusal #(bfs/create-private-directory! existing))))
      (is (= ::bfs/exists (refusal #(bfs/create-private-directory! file))))
      (is (= ::bfs/exists (refusal #(bfs/create-private-directory! link))))
      (is (fs/sym-link? link)))))

(deftest permissions-of-a-missing-file-throws
  (is (thrown? IOException (bfs/permissions "/nonexistent/briko"))))

;; atomic-write! with :mode

(deftest atomic-write-sets-exactly-the-mode-it-is-given
  (with-temp-dir [dir]
    (doseq [mode ["rwxr-xr-x" "rw-rw-rw-" "rwxrwxrwx" "r--------" "rw-r-----"]]
      (let [f (str dir "/f")]
        (is (= f (bfs/atomic-write! f "x" {:mode mode})))
        (is (= mode (bfs/permissions f)))
        (is (= "x" (slurp f)))))
    (testing "a set of PosixFilePermission"
      (bfs/atomic-write! (str dir "/s") "x" {:mode (PosixFilePermissions/fromString "rwxr-x---")})
      (bfs/atomic-write! (str dir "/t") "x" {:mode #{PosixFilePermission/OWNER_READ}})
      (is (= "rwxr-x---" (bfs/permissions (str dir "/s"))))
      (is (= "r--------" (bfs/permissions (str dir "/t")))))
    (is (= ["f" "s" "t"] (names dir)))))

(deftest the-staged-file-has-its-mode-before-the-rename
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          at-rename (atom [])
          ops (fake/scripted (fn [step [from] _]
                               (when (= :move step)
                                 (swap! at-rename conj [(bfs/permissions from) (slurp (str from))]))))]
      ;; rw-rw-rw- is wider than the umask lets a new file be under 022
      ;; or 077, so the mode has to be added after creation
      (bfs/atomic-write! f "one" {:mode "rw-rw-rw-" :ops ops})
      (bfs/atomic-write! f "two" {:mode "rwxr-x---" :fsync? false :ops ops})
      (is (= [["rw-rw-rw-" "one"] ["rwxr-x---" "two"]] @at-rename)))))

(defn- watch-modes
  "Writes f n times with write!, while another thread reads the
   permissions of f only, and returns every mode it saw."
  [f n write!]
  (let [start (CountDownLatch. 1)
        done (atom false)
        seen (atom #{})
        watcher (future
                  (.await start)
                  (while (not @done)
                    (when-let [p (try (bfs/permissions f) (catch IOException _ nil))]
                      (swap! seen conj p)))
                  ;; one read after the last write, however the threads ran
                  (swap! seen conj (bfs/permissions f)))]
    (.countDown start)
    (try
      (dotimes [_ n] (write!))
      (finally (reset! done true)))
    @watcher
    @seen))

(deftest a-reader-of-the-target-never-sees-another-mode
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (bfs/atomic-write! f "x" {:mode "rw-rw-r--"})
      (is (= #{"rw-rw-r--"}
             (watch-modes f 300 #(bfs/atomic-write! f "x" {:mode "rw-rw-r--" :fsync? false})))))
    (testing "negative control: the watcher sees a mode that is wrong"
      (let [f (str dir "/control")]
        (bfs/atomic-write! f "x" {:mode "rw-rw-r--"})
        (with-redefs-fn {#'briko.fs/restore-mode! (fn [_ _ _] nil)}
          (fn []
            (is (contains? (watch-modes f 50 #(bfs/atomic-write! f "x" {:mode "rw-rw-r--" :fsync? false}))
                           "rw-r--r--"))))))))

(deftest mode-keep-copies-the-mode-of-the-file-it-replaces
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          fresh (str dir "/fresh")
          spat (str dir "/spat")]
      (bfs/atomic-write! f "old" {:mode "rwxr-x--x"})
      (bfs/atomic-write! f "new" {:mode :keep})
      (is (= "rwxr-x--x" (bfs/permissions f)))
      (is (= "new" (slurp f)))
      (testing "nothing to keep: the umask's mode"
        (spit spat "x")
        (bfs/atomic-write! fresh "x" {:mode :keep})
        (is (= (bfs/permissions spat) (bfs/permissions fresh))))
      (testing "a link being replaced has no mode to keep; its target keeps its own"
        (let [target (str dir "/target")
              link (str dir "/link")]
          (bfs/atomic-write! target "t" {:mode "rwx------"})
          (fs/create-sym-link link "target")
          (bfs/atomic-write! link "l" {:mode :keep})
          (is (not (fs/sym-link? link)))
          (is (= (bfs/permissions spat) (bfs/permissions link)))
          (is (= "rwx------" (bfs/permissions target)))
          (is (= "t" (slurp target))))))))

(deftest mode-options-are-checked
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (doseq [bad ["rwx" "rwxrwxrwz" "755" 0755 #{:owner-read} #{"OWNER_READ"} :preserve]]
        (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:mode bad}))) (pr-str bad)))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:mode "rw-------" :private? true}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:mode :keep :private? true}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:symlink :follows}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:root dir}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! f "x" {:symlink :follow :root 42}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/write-private! f "x" {:mode "rw-------"}))))
      (testing "positive control: :private? false beside a mode is fine"
        (is (= f (bfs/atomic-write! f "x" {:mode "rw-------" :private? false}))))
      (is (= ["f"] (names dir))))))

(deftest a-mode-on-a-file-system-without-posix-permissions-is-refused
  ;; Every file system a test can reach here keeps POSIX permissions
  ;; (/tmp and /dev/shm both do), so the file system's answers are
  ;; replaced: no permissions at all, and a mode it does not keep.
  (with-temp-dir [dir]
    (spit (str dir "/f") "old")
    (with-redefs-fn {#'briko.fs/permissions-of (constantly nil)}
      (fn [] (is (= ::bfs/not-posix (refusal #(bfs/atomic-write! (str dir "/f") "new" {:mode "rwxr-xr-x"}))))))
    (with-redefs-fn {#'briko.fs/attrs (fn [_] (throw (UnsupportedOperationException. "no posix")))}
      (fn [] (is (= ::bfs/not-posix (refusal #(bfs/atomic-write! (str dir "/f") "new" {:mode "rwxr-xr-x"}))))))
    ;; a file system that accepts the chmod and keeps another mode, as
    ;; restore-mode! reports it after reading the mode back
    (with-redefs-fn {#'briko.fs/restore-mode! (fn [_ p _] (throw (ex-info "kept" {:type ::bfs/not-posix :file (str p)})))}
      (fn [] (is (= ::bfs/not-posix (refusal #(bfs/atomic-write! (str dir "/f") "new" {:mode "rw-rw-rw-"}))))))
    (is (= "old" (slurp (str dir "/f"))))
    (is (= ["f"] (names dir)))))

(deftest a-staged-file-missing-among-the-descriptors-is-refused
  (with-temp-dir [dir]
    (with-redefs-fn {#'briko.fs/descriptors? (constantly true)
                     #'briko.fs/descriptor-path (constantly nil)}
      (fn []
        (is (= ::bfs/not-posix (refusal #(bfs/atomic-write! (str dir "/w") "x" {:mode "rw-rw-rw-"}))))
        (testing "a mode the umask leaves alone needs no chmod"
          (is (string? (bfs/atomic-write! (str dir "/p") "x" {:mode "rw-------"})))
          (is (= "rw-------" (bfs/permissions (str dir "/p")))))))
    (is (= ["p"] (names dir)))))

;; Without /proc/self/fd

(defn- umask-allows
  "The permissions the umask lets a new file in dir have, read from a
   file created rwxrwxrwx."
  [dir]
  (let [p (fs/path dir ".umask-probe")]
    (Files/createFile p (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                                                    (PosixFilePermissions/fromString "rwxrwxrwx"))]))
    (try
      (bfs/permissions (str p))
      (finally (Files/delete p)))))

(defn- narrowed
  "The permission string mode less what the permission string allowed
   leaves out."
  [mode allowed]
  (str/join (map (fn [m a] (if (= \- a) \- m)) mode allowed)))

(defmacro ^:private with-no-descriptors
  "Runs body as on a system without /proc/self/fd, such as macOS."
  [dir & body]
  `(with-redefs-fn {#'briko.fs/descriptor-dir (str ~dir "/no-proc/self/fd")}
     (fn [] ~@body)))

(defmacro ^:private with-no-safe-restore
  "Runs body as on a system without /proc/self/fd where every directory
   on the way to dir is open to other users."
  [dir & body]
  `(with-redefs-fn {#'briko.fs/descriptor-dir (str ~dir "/no-proc/self/fd")
                    #'briko.fs/staging-dir (constantly nil)}
     (fn [] ~@body)))

(deftest without-a-safe-restore-on-narrowed-keeps-the-mode-the-umask-allowed
  (with-temp-dir [dir]
    (let [allowed (umask-allows dir)
          told (atom [])
          on-narrowed #(swap! told conj %)
          f (str dir "/f")
          tool (str dir "/tool")
          created (str dir "/created")
          private (str dir "/private")]
      (is (not= "rw-rw-r--" (narrowed "rw-rw-r--" allowed)) "the umask removes group write, as 022 and 077 do")
      (with-no-safe-restore dir
        (is (= f (bfs/atomic-write! f "x" {:mode "rw-rw-r--" :on-narrowed on-narrowed})))
        (is (= tool (bfs/atomic-write! tool "#!/bin/sh\n" {:mode "rwxrwxr-x" :on-narrowed on-narrowed})))
        (is (= created (bfs/atomic-create! created "c" {:mode "rw-rw-r--" :on-narrowed on-narrowed})))
        (is (= private (bfs/atomic-write! private "p" {:mode "rw-------" :on-narrowed on-narrowed}))))
      (is (= (narrowed "rw-rw-r--" allowed) (bfs/permissions f)))
      (is (= "x" (slurp f)))
      (testing "the umask leaves the owner's execute bit, so a tool stays runnable"
        (is (= (narrowed "rwxrwxr-x" allowed) (bfs/permissions tool)))
        (is (= "rwx" (subs (bfs/permissions tool) 0 3)))
        (is (Files/isExecutable (fs/path tool))))
      (is (= (narrowed "rw-rw-r--" allowed) (bfs/permissions created)))
      (testing "each narrowed file is told once, with the mode asked for and the mode it got; a mode the umask leaves alone is not"
        (is (= [{:file f :requested "rw-rw-r--" :granted (narrowed "rw-rw-r--" allowed)}
                {:file tool :requested "rwxrwxr-x" :granted (narrowed "rwxrwxr-x" allowed)}
                {:file created :requested "rw-rw-r--" :granted (narrowed "rw-rw-r--" allowed)}]
               @told)))
      (is (= "rw-------" (bfs/permissions private)))
      (is (= ["created" "f" "private" "tool"] (names dir))))))

(deftest without-a-safe-restore-and-without-on-narrowed-a-narrowed-mode-is-refused
  (with-temp-dir [dir]
    (with-no-safe-restore dir
      (is (= ::bfs/not-posix (refusal #(bfs/atomic-write! (str dir "/w") "x" {:mode "rw-rw-rw-"}))))
      (is (= ::bfs/not-posix (refusal #(bfs/atomic-create! (str dir "/c") "x" {:mode "rw-rw-rw-"})))))
    (is (= [] (names dir)))))

(deftest with-descriptors-on-narrowed-is-never-called-and-the-mode-is-exact
  (with-temp-dir [dir]
    (let [told (atom [])
          f (str dir "/f")]
      (bfs/atomic-write! f "x" {:mode "rw-rw-rw-" :on-narrowed #(swap! told conj %)})
      (is (= "rw-rw-rw-" (bfs/permissions f)))
      (is (= [] @told))
      (testing "a staged file that cannot be found among the descriptors is refused, not narrowed"
        (with-redefs-fn {#'briko.fs/descriptors? (constantly true)
                         #'briko.fs/descriptor-path (constantly nil)}
          (fn []
            (is (= ::bfs/not-posix
                   (refusal #(bfs/atomic-write! (str dir "/g") "x" {:mode "rw-rw-rw-" :on-narrowed (fn [_] (swap! told conj :g))}))))))
        (is (= [] @told))
        (is (= ["f"] (names dir)))))))

(deftest on-narrowed-is-told-only-of-a-file-that-is-in-place
  (with-temp-dir [dir]
    (let [told (atom [])
          f (str dir "/f")]
      (spit f "old")
      (with-no-safe-restore dir
        (is (= ::bfs/failed (refusal #(bfs/atomic-write! f "new" {:mode "rw-rw-rw-" :ops (fake/failing :move 1)
                                                                  :on-narrowed (fn [m] (swap! told conj m))}))))
        (is (= ::bfs/failed (refusal #(bfs/atomic-create! (str dir "/c") "new"
                                                          {:mode "rw-rw-rw-" :ops (fake/failing :link 1)
                                                           :on-narrowed (fn [m] (swap! told conj m))})))))
      (is (= [] @told))
      (is (= "old" (slurp f)))
      (is (= ["f"] (names dir))))))

(deftest on-narrowed-must-be-a-function
  (with-temp-dir [dir]
    (doseq [bad ["warn" :warn 1 {}]]
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! (str dir "/f") "x" {:on-narrowed bad}))) (pr-str bad))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-create! (str dir "/f") "x" {:on-narrowed bad}))) (pr-str bad)))
    (is (= ::bfs/invalid-options (refusal #(bfs/write-private! (str dir "/f") "x" {:on-narrowed identity}))))
    (is (= [] (names dir)))))

;; Without /proc/self/fd: the mode set by name where no other user reaches

(defn- chmod!
  "Gives the file or directory p the mode bits mode, the sticky bit
   among them."
  [p mode]
  (Files/setAttribute (fs/path p) "unix:mode" (int mode) (make-array LinkOption 0)))

(deftest without-descriptors-the-mode-is-exact-in-a-directory-closed-to-others
  (with-temp-dir [dir]
    (let [told (atom [])
          on-narrowed #(swap! told conj %)
          f (str dir "/f")
          tool (str dir "/tool")
          created (str dir "/created")]
      (is (not= "rw-rw-r--" (narrowed "rw-rw-r--" (umask-allows dir))) "the umask removes group write, as 022 and 077 do")
      (with-no-descriptors dir
        (is (= f (bfs/atomic-write! f "x" {:mode "rw-rw-r--"})))
        (is (= tool (bfs/atomic-write! tool "#!/bin/sh\n" {:mode "rwxrwxr-x" :on-narrowed on-narrowed})))
        (is (= created (bfs/atomic-create! created "c" {:mode "rw-rw-r--" :on-narrowed on-narrowed}))))
      (is (= "rw-rw-r--" (bfs/permissions f)))
      (is (= "rwxrwxr-x" (bfs/permissions tool)))
      (is (= "rw-rw-r--" (bfs/permissions created)))
      (is (= "x" (slurp f)))
      (is (= "c" (slurp created)))
      (is (= [] @told) "nothing was narrowed")
      (is (= ["created" "f" "tool"] (names dir))))))

(deftest without-descriptors-a-file-in-a-shared-directory-is-staged-above-it
  ;; As in GraalVM's macOS archive: group-writable files in a
  ;; group-writable directory. Another member of the group could plant a
  ;; link at a staged name there, so the file is staged in the nearest
  ;; directory above that nobody else can change, and renamed down.
  (with-temp-dir [dir]
    (let [real (str (fs/real-path dir))
          shared (str dir "/shared")
          f (str shared "/f")
          created (str shared "/created")
          seen (atom [])
          from (atom [])
          ops (fake/scripted (fn [step [a b] _]
                               (case step
                                 :move (swap! from conj (str (fs/parent a)))
                                 :link (swap! from conj (str (fs/parent b)))
                                 nil)))
          content (fn [^FileChannel channel]
                    (swap! seen conj {:shared (filterv bfs/staged? (names shared))
                                      :above (count (filter bfs/staged? (names dir)))})
                    (.write channel (ByteBuffer/wrap (.getBytes "x"))))]
      (fs/create-dirs shared)
      (chmod! shared 0775)
      (with-no-descriptors dir
        (bfs/atomic-write! f content {:mode "rw-rw-r--" :ops ops})
        (bfs/atomic-create! created content {:mode "rw-rw-r--" :ops ops}))
      (is (= [{:shared [] :above 1} {:shared [] :above 1}] @seen) "staged above the shared directory, never in it")
      (is (= [real real] @from))
      (is (= "rw-rw-r--" (bfs/permissions f)))
      (is (= "rw-rw-r--" (bfs/permissions created)))
      (is (= "x" (slurp f)))
      (is (= ["created" "f"] (names shared)))
      (is (= ["shared"] (names dir)))
      (testing "negative control: taken for closed, the shared directory holds the staged file"
        (reset! seen [])
        (with-no-descriptors dir
          (with-redefs-fn {#'briko.fs/staging-dir (fn [_] (fs/real-path shared))}
            (fn [] (bfs/atomic-write! f content {:mode "rw-rw-r--"}))))
        (is (= 1 (count (:shared (first @seen)))))))))

(deftest a-link-planted-where-the-mode-is-set-by-name-is-refused
  (with-temp-dir [dir]
    (let [staged (str dir "/staged")
          victim (str dir "/victim")]
      (bfs/atomic-write! victim "secret" {:mode "rw-------"})
      (fs/create-sym-link staged victim)
      (is (= ::bfs/failed (refusal #(#'briko.fs/set-mode-by-name! (fs/path staged)
                                                                  (PosixFilePermissions/fromString "rw-rw-rw-")))))
      (is (= "rw-------" (bfs/permissions victim))))))

(deftest the-staging-directory-is-the-deepest-one-closed-to-others
  (with-temp-dir [dir]
    (let [real (str (fs/real-path dir))
          stage #(some-> (#'briko.fs/staging-dir (fs/path %)) str)]
      (doseq [d ["closed/deeper" "group/below" "open/below" "sticky/mine"]]
        (fs/create-dirs (str dir "/" d)))
      (chmod! (str dir "/group") 0775)
      (chmod! (str dir "/open") 0777)
      (chmod! (str dir "/sticky") 01777)
      (is (= real (stage dir)))
      (is (= (str real "/closed/deeper") (stage (str dir "/closed/deeper"))))
      (testing "a directory others may write is passed over, and so is everything below it"
        (is (= real (stage (str dir "/group"))))
        (is (= real (stage (str dir "/group/below"))))
        (is (= real (stage (str dir "/open/below")))))
      (testing "under the sticky bit only an entry's owner may rename or remove it"
        (is (= (str real "/sticky") (stage (str dir "/sticky"))))
        (is (= (str real "/sticky/mine") (stage (str dir "/sticky/mine")))))
      (testing "the directories of another user are passed over"
        (with-redefs-fn {#'briko.fs/real-user (constantly {:uid -1 :name "nobody-at-all"})}
          (fn [] (is (not (str/starts-with? (str (stage dir)) real))))))
      (is (nil? (stage (str dir "/missing")))))))

(deftest the-chmod-never-follows-a-link-planted-at-the-staged-name
  (with-temp-dir [dir]
    (let [staged (str dir "/staged")
          moved (str dir "/moved")
          victim (str dir "/victim")
          wide (PosixFilePermissions/fromString "rw-rw-rw-")]
      (bfs/atomic-write! victim "secret" {:mode "rw-------"})
      (with-open [_ (FileChannel/open (fs/path staged)
                                      (into-array StandardOpenOption [StandardOpenOption/CREATE_NEW
                                                                      StandardOpenOption/WRITE]))]
        (fs/move staged moved)
        (fs/create-sym-link staged victim)
        (is (= ::bfs/not-posix (refusal #(#'briko.fs/set-mode! (fs/path staged) wide))))
        (is (= "rw-------" (bfs/permissions victim))))
      (testing "negative control: a chmod by name with NOFOLLOW_LINKS follows the link"
        (Files/setAttribute (fs/path staged) "posix:permissions" wide
                            (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
        (is (= "rw-rw-rw-" (bfs/permissions victim)))))))

;; atomic-write! with :symlink :follow

(deftest following-a-link-writes-its-target-and-keeps-the-link
  (with-temp-dir [dir]
    (let [target (str dir "/target")
          link (str dir "/link")]
      (spit target "old")
      (fs/create-sym-link link "target")
      (is (= (str (fs/real-path target)) (bfs/atomic-write! link "new" {:symlink :follow})))
      (is (fs/sym-link? link))
      (is (= "target" (str (fs/read-link link))))
      (is (= "new" (slurp target)))
      (testing "with no link at the path it is a plain write"
        (is (= (str (fs/real-path dir) "/plain") (bfs/atomic-write! (str dir "/plain") "p" {:symlink :follow})))))))

(deftest following-a-chain-stages-beside-the-file-it-ends-at
  (with-temp-dir [dir]
    (let [home (str dir "/home")
          src (str dir "/src/dots")
          from-dirs (atom [])
          ops (fake/scripted (fn [step [from] _]
                               (when (= :move step) (swap! from-dirs conj (str (fs/parent from))))))]
      (fs/create-dirs home)
      (fs/create-dirs src)
      (spit (str src "/rc") "old")
      ;; home/.rc -> home/.rc2 (relative) -> src/dots/rc (absolute)
      (fs/create-sym-link (str src "/../dots/rc.link") "rc")
      (fs/create-sym-link (str home "/.rc2") (str src "/../dots/rc.link"))
      (fs/create-sym-link (str home "/.rc") ".rc2")
      (bfs/atomic-write! (str home "/.rc") "new" {:symlink :follow :mode :keep :ops ops})
      (is (= "new" (slurp (str src "/rc"))))
      (is (= [(str (fs/real-path src))] @from-dirs))
      (is (every? fs/sym-link? [(str home "/.rc") (str home "/.rc2") (str src "/rc.link")]))
      (is (= [".rc" ".rc2"] (names home))))))

(deftest following-keeps-the-mode-of-the-file-it-ends-at
  (with-temp-dir [dir]
    (let [target (str dir "/target")
          link (str dir "/link")]
      (bfs/atomic-write! target "old" {:mode "rwx--x--x"})
      (fs/create-sym-link link "target")
      (bfs/atomic-write! link "new" {:symlink :follow :mode :keep})
      (is (= "rwx--x--x" (bfs/permissions target))))))

(deftest following-a-dangling-link-creates-the-file-it-names
  (with-temp-dir [dir]
    (let [link (str dir "/link")]
      (fs/create-sym-link link "missing")
      (bfs/atomic-write! link "new" {:symlink :follow})
      (is (= "new" (slurp (str dir "/missing"))))
      (is (fs/sym-link? link))
      (testing "but not a missing directory"
        (fs/create-sym-link (str dir "/deep") "no/such/file")
        (is (= ::bfs/no-directory (refusal #(bfs/atomic-write! (str dir "/deep") "x" {:symlink :follow}))))
        (is (not (fs/exists? (str dir "/no"))))))))

(deftest following-refuses-loops-and-long-chains
  (with-temp-dir [dir]
    (fs/create-sym-link (str dir "/a") "b")
    (fs/create-sym-link (str dir "/b") "a")
    (is (= ::bfs/too-many-links (refusal #(bfs/atomic-write! (str dir "/a") "x" {:symlink :follow}))))
    (fs/create-sym-link (str dir "/self") "self")
    (is (= ::bfs/too-many-links (refusal #(bfs/atomic-write! (str dir "/self") "x" {:symlink :follow}))))
    (let [chain (fn [prefix n]
                  ;; prefix0 -> prefix1 -> ... -> prefix<n>, a regular file
                  (spit (str dir "/" prefix n) "end")
                  (doseq [i (range n)]
                    (fs/create-sym-link (str dir "/" prefix i) (str prefix (inc i))))
                  (str dir "/" prefix 0))]
      (testing "a chain of max-links links is followed"
        (bfs/atomic-write! (chain "ok" bfs/max-links) "x" {:symlink :follow})
        (is (= "x" (slurp (str dir "/ok" bfs/max-links)))))
      (testing "one more is refused"
        (let [start (chain "long" (inc bfs/max-links))]
          (is (= ::bfs/too-many-links (refusal #(bfs/atomic-write! start "x" {:symlink :follow}))))
          (is (= "end" (slurp (str dir "/long" (inc bfs/max-links))))))))
    (is (= "a" (str (fs/read-link (str dir "/b")))))))

(deftest following-to-a-directory-is-refused
  (with-temp-dir [dir]
    (fs/create-dir (str dir "/d"))
    (fs/create-sym-link (str dir "/link") "d")
    (fs/create-sym-link (str dir "/dots") "..")
    (is (= ::bfs/is-directory (refusal #(bfs/atomic-write! (str dir "/link") "x" {:symlink :follow}))))
    (is (= ::bfs/is-directory (refusal #(bfs/atomic-write! (str dir "/dots") "x" {:symlink :follow}))))
    (is (= [] (names (str dir "/d"))))))

(deftest following-stays-inside-the-root
  (with-temp-dir [dir]
    (let [root (str dir "/root")
          outside (str dir "/outside")]
      (fs/create-dirs (str root "/sub"))
      (spit outside "kept")
      (spit (str root "/sub/in") "old")
      (fs/create-sym-link (str root "/in") "sub/in")
      (fs/create-sym-link (str root "/out") "../outside")
      (fs/create-sym-link (str root "/abs") outside)
      (fs/create-sym-link (str root "/sub/up") "../../outside")
      (fs/create-sym-link (str root "/itself") ".")
      ;; a sibling whose name starts with the root's
      (fs/create-dirs (str dir "/rootx"))
      (fs/create-sym-link (str root "/sibling") "../rootx/f")
      (is (string? (bfs/atomic-write! (str root "/in") "new" {:symlink :follow :root root})))
      (is (= "new" (slurp (str root "/sub/in"))))
      (doseq [l ["out" "abs" "sub/up" "sibling"]]
        (is (= ::bfs/outside-root (refusal #(bfs/atomic-write! (str root "/" l) "x" {:symlink :follow :root root})))
            l))
      (is (= ::bfs/is-directory (refusal #(bfs/atomic-write! (str root "/itself") "x" {:symlink :follow :root root}))))
      (is (= "kept" (slurp outside)))
      (is (= [] (names (str dir "/rootx"))))
      (is (= ::bfs/invalid-options
             (refusal #(bfs/atomic-write! (str root "/in") "x" {:symlink :follow :root (str dir "/nope")}))))
      (testing "a root reached through a link is compared by its real path"
        (fs/create-sym-link (str dir "/alias") "root")
        (is (string? (bfs/atomic-write! (str root "/in") "again" {:symlink :follow :root (str dir "/alias")})))
        (is (= "again" (slurp (str root "/sub/in"))))))))

;; replace-symlink!

(deftest replace-symlink-creates-and-repoints-a-link
  (with-temp-dir [dir]
    (let [link (str dir "/current")]
      (fs/create-dirs (str dir "/v1"))
      (fs/create-dirs (str dir "/v2"))
      (is (= link (bfs/replace-symlink! link "v1")))
      (is (= "v1" (str (fs/read-link link))))
      (bfs/replace-symlink! link (fs/path dir "v2") {:fsync? false})
      (is (= (str dir "/v2") (str (fs/read-link link))))
      (testing "a link to a directory is replaced, the directory left alone"
        (bfs/replace-symlink! link "v1")
        (is (fs/directory? (str dir "/v2")))
        (is (= "v1" (str (fs/read-link link)))))
      (is (= ["current" "v1" "v2"] (names dir))))))

(deftest replace-symlink-creates-and-replaces-dangling-links
  (with-temp-dir [dir]
    (let [link (str dir "/l")]
      (bfs/replace-symlink! link "missing")
      (is (fs/sym-link? link))
      (is (not (fs/exists? link)))
      (bfs/replace-symlink! link "still-missing")
      (is (= "still-missing" (str (fs/read-link link))))
      (is (= ["l"] (names dir))))))

(deftest replace-symlink-refuses-a-directory-and-a-file
  (with-temp-dir [dir]
    (let [d (str dir "/d")
          f (str dir "/f")]
      (fs/create-dir d)
      (spit f "data")
      (is (= ::bfs/is-directory (refusal #(bfs/replace-symlink! d "elsewhere"))))
      (is (= ::bfs/exists (refusal #(bfs/replace-symlink! f "elsewhere"))))
      (is (= "data" (slurp f)))
      (is (fs/directory? d))
      (testing "a directory that appears after the check fails the rename"
        (let [late (str dir "/late")
              ops (fake/scripted (fn [step _ _] (when (= :move step) (fs/create-dir late))))]
          (is (= ::bfs/failed (refusal #(bfs/replace-symlink! late "x" {:ops ops}))))
          (is (fs/directory? late))))
      (testing ":replace-file? replaces a regular file"
        (bfs/replace-symlink! f "elsewhere" {:replace-file? true})
        (is (fs/sym-link? f)))
      (is (= ["d" "f" "late"] (names dir))))))

(deftest replace-symlink-checks-its-arguments
  (with-temp-dir [dir]
    (is (= ::bfs/no-directory (refusal #(bfs/replace-symlink! (str dir "/no/l") "x"))))
    (is (= ::bfs/invalid-input (refusal #(bfs/replace-symlink! (str dir "/l") ""))))
    (is (= ::bfs/invalid-input (refusal #(bfs/replace-symlink! (str dir "/l") nil))))
    (is (= ::bfs/invalid-input (refusal #(bfs/replace-symlink! (str dir "/l") "a\u0000b"))))
    (is (= ::bfs/invalid-input (refusal #(bfs/replace-symlink! nil "x"))))
    (is (= ::bfs/invalid-options (refusal #(bfs/replace-symlink! (str dir "/l") "x" {:mode "rwx------"}))))
    (is (= ::bfs/invalid-options (refusal #(bfs/replace-symlink! (str dir "/l") "x" {:replace-file? "yes"}))))
    (is (= [] (names dir)))))

(deftest a-failing-rename-removes-the-staged-link
  (with-temp-dir [dir]
    (let [link (str dir "/l")]
      (bfs/replace-symlink! link "old")
      (is (= ::bfs/failed (refusal #(bfs/replace-symlink! link "new" {:ops (fake/failing :move 1)}))))
      (is (= "old" (str (fs/read-link link))))
      (is (= ["l"] (names dir))))))

(defn- missing-reads
  "Repoints link between a and b n times with repoint!, while readers
   read the link, and returns how many reads found no link."
  [link n repoint!]
  (let [start (CountDownLatch. 1)
        done (atom false)
        missing (atom 0)
        reader (fn []
                 (future
                   (.await start)
                   (while (not @done)
                     (try
                       (Files/readSymbolicLink (fs/path link))
                       (catch java.nio.file.NoSuchFileException _ (swap! missing inc))))))
        readers [(reader) (reader)]]
    (.countDown start)
    (try
      (loop [i 0]
        (when (and (< i n) (zero? @missing))
          (repoint! (if (even? i) "a" "b"))
          (recur (inc i))))
      (finally (reset! done true)))
    (run! deref readers)
    @missing))

(deftest a-reader-never-finds-the-link-missing
  (with-temp-dir [dir]
    (let [link (str dir "/current")]
      (bfs/replace-symlink! link "a")
      (is (zero? (missing-reads link 3000 #(bfs/replace-symlink! link % {:fsync? false}))))
      (is (= ["current"] (names dir)))
      (testing "negative control: delete and create leaves a window the readers find"
        (is (pos? (missing-reads link 200000 #(do (fs/delete link) (fs/create-sym-link link %)))))))))

(deftest staged-names-are-recognised
  (is (bfs/staged? (str "/x/" (#'briko.fs/temp-name "f"))))
  (is (bfs/staged? (fs/path (#'briko.fs/temp-name "with.dots.edn"))))
  (is (not (bfs/staged? "/x/f")))
  (is (not (bfs/staged? "/x/.f.0b3c.breto")))
  (is (not (bfs/staged? "/x/.f.briko-xyz.tmp")))
  (with-temp-dir [dir]
    (let [seen (atom [])
          ops (fake/scripted (fn [step [from] _] (when (= :move step) (swap! seen conj (bfs/staged? from)))))]
      (bfs/atomic-write! (str dir "/f") "x" {:ops ops})
      (bfs/replace-symlink! (str dir "/l") "f" {:ops ops})
      (is (= [true true] @seen)))))

;; Without /proc/self/fd: narrowing a directory and comparing a narrowed file

(deftest without-descriptors-an-open-directory-is-narrowed-where-no-other-user-reaches
  (with-temp-dir [dir]
    (let [d (str dir "/d")]
      (fs/create-dir d)
      (fs/set-posix-file-permissions d "rwxr-xr-x")
      (with-no-descriptors dir
        (is (= d (bfs/ensure-private-directory! d {:existing :narrow}))))
      (is (= "rwx------" (bfs/permissions d))))))

(deftest without-a-safe-restore-an-open-directory-is-refused-and-keeps-its-mode
  (with-temp-dir [dir]
    (let [d (str dir "/d")]
      (fs/create-dir d)
      (fs/set-posix-file-permissions d "rwxr-xr-x")
      (with-no-safe-restore dir
        (is (= ::bfs/not-posix (refusal #(bfs/ensure-private-directory! d {:existing :narrow})))))
      (is (= "rwxr-xr-x" (bfs/permissions d))))))

(deftest write-if-changed-takes-on-narrowed-and-keeps-a-narrowed-file
  (with-temp-dir [dir]
    (let [allowed (umask-allows dir)
          told (atom [])
          f (str dir "/f")
          opts {:mode "rw-rw-r--" :on-narrowed #(swap! told conj %)}]
      (with-no-safe-restore dir
        (is (true? (bfs/write-if-changed! f "x" opts)))
        (is (false? (bfs/write-if-changed! f "x" opts)) "the narrowed mode is what this system can give")
        (is (true? (bfs/write-if-changed! f "y" opts))))
      (is (= "y" (slurp f)))
      (is (= (narrowed "rw-rw-r--" allowed) (bfs/permissions f)))
      (is (= 2 (count @told)))
      (testing "where the mode can be restored, a narrower file is written again"
        (is (true? (bfs/write-if-changed! f "y" opts)))
        (is (= "rw-rw-r--" (bfs/permissions f)))))))

(def ^:private nul-path "/tmp/briko-a\u0000b")

(defn- unencodable-path
  "A name holding a lone surrogate when the platform refuses to make a
   path of it, or nil where it accepts one."
  []
  (let [p "/tmp/briko-a\ud800b"]
    (try (fs/path p) nil (catch IllegalArgumentException _ p))))

(defn- quotes-nul?
  "Whether the refusal (f) throws holds a NUL in its message or :file."
  [f]
  (try
    (f)
    false
    (catch clojure.lang.ExceptionInfo e
      (boolean (or (str/includes? (str (ex-message e)) "\u0000")
                   (str/includes? (str (:file (ex-data e))) "\u0000"))))))

(deftest a-path-that-is-no-valid-name-is-refused-as-invalid-input
  (doseq [p (remove nil? [nul-path (java.io.File. ^String nul-path) (unencodable-path)])
          [label f] [["write-private!" #(bfs/write-private! p "x")]
                     ["create-private-directory!" #(bfs/create-private-directory! p)]
                     ["atomic-write!" #(bfs/atomic-write! p "x")]
                     ["atomic-create!" #(bfs/atomic-create! p "x")]
                     ["replace-symlink!" #(bfs/replace-symlink! p "target")]
                     ["permissions" #(bfs/permissions p)]
                     ["attributes" #(bfs/attributes p)]
                     ["ownership-problem" #(bfs/ownership-problem p)]
                     ["ensure-private-directory!" #(bfs/ensure-private-directory! p)]
                     ["delete-tree!" #(bfs/delete-tree! p)]
                     ["write-if-changed!" #(bfs/write-if-changed! p "x")]
                     ["staged?" #(bfs/staged? p)]]]
    (testing (str label " " (pr-str (str p)))
      (is (= ::bfs/invalid-input (refusal f)))
      (is (not (quotes-nul? f))))))

(deftest staged-refuses-what-is-no-path
  (is (= ::bfs/invalid-input (refusal #(bfs/staged? nil))))
  (is (= ::bfs/invalid-input (refusal #(bfs/staged? 42))))
  (is (true? (bfs/staged? (str "/tmp/.x.briko-" (str/join (repeat 32 "0")) ".tmp")))))

(deftest a-temp-dir-in-a-dir-that-is-no-valid-name-is-refused-as-invalid-options
  (is (= ::bfs/invalid-options (refusal #(bfs/private-temp-dir! {:dir "a\u0000b"}))))
  (is (= ::bfs/invalid-options (refusal #(bfs/with-private-temp-dir {:dir "a\u0000b"} identity))))
  (is (not (quotes-nul? #(bfs/private-temp-dir! {:dir "a\u0000b"}))))
  (testing ":dir nil is java.io.tmpdir"
    (is (true? (bfs/with-private-temp-dir {:dir nil} fs/directory?)))))
