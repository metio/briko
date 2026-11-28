;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.fs-create-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [briko.fs.fake :as fake]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io IOException)
           (java.nio ByteBuffer)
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

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-fs-create-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- names
  "The names in dir, sorted."
  [dir]
  (sort (map (comp str fs/file-name) (fs/list-dir dir))))

(deftest atomic-create-creates-a-private-file-once
  (with-temp-dir [dir]
    (let [f (str dir "/row.edn")]
      (is (= f (bfs/atomic-create! f "one")))
      (is (= "one" (slurp f)))
      (is (= "rw-------" (bfs/permissions f)))
      (is (= ::bfs/exists (refusal #(bfs/atomic-create! f "two"))))
      (is (= "one" (slurp f)))
      (is (= ["row.edn"] (names dir))))))

(deftest atomic-create-takes-bytes-a-channel-function-and-a-mode
  (with-temp-dir [dir]
    (bfs/atomic-create! (str dir "/b") (.getBytes "bytes ü" "UTF-8") {:fsync? false})
    (bfs/atomic-create! (str dir "/c") (fn [^FileChannel ch] (.write ch (ByteBuffer/wrap (.getBytes "chan" "UTF-8")))))
    (bfs/atomic-create! (str dir "/m") "m" {:mode "rw-rw-r--"})
    (is (= "bytes ü" (slurp (str dir "/b"))))
    (is (= "chan" (slurp (str dir "/c"))))
    (is (= "rw-rw-r--" (bfs/permissions (str dir "/m"))))
    (is (= ["b" "c" "m"] (names dir)))))

(deftest atomic-create-never-replaces-a-link-or-a-directory
  (with-temp-dir [dir]
    (let [target (str dir "/target")
          link (str dir "/link")
          dangling (str dir "/dangling")
          sub (str dir "/sub")]
      (spit target "kept")
      (fs/create-sym-link link "target")
      (fs/create-sym-link dangling "nowhere")
      (fs/create-dir sub)
      (is (= ::bfs/exists (refusal #(bfs/atomic-create! link "x"))))
      (is (= ::bfs/exists (refusal #(bfs/atomic-create! dangling "x"))))
      (is (= ::bfs/exists (refusal #(bfs/atomic-create! sub "x"))))
      (is (= "kept" (slurp target)))
      (is (not (fs/exists? (str dir "/nowhere"))))
      (is (= ["dangling" "link" "sub" "target"] (names dir))))))

(deftest a-file-that-appears-before-the-link-is-not-replaced
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          ops (fake/scripted (fn [step _ _] (when (= :link step) (spit f "first"))))]
      (is (= ::bfs/exists (refusal #(bfs/atomic-create! f "second" {:ops ops}))))
      (is (= "first" (slurp f)))
      (is (= ["f"] (names dir))))))

(deftest racing-creators-make-exactly-one-file
  (with-temp-dir [dir]
    (dotimes [round 20]
      (let [f (str dir "/r" round)
            start (CountDownLatch. 1)
            writers (mapv (fn [i]
                            (future
                              (.await start)
                              (refusal #(bfs/atomic-create! f (str "writer " i) {:fsync? false}))))
                          (range 8))
            _ (.countDown start)
            outcomes (map deref writers)]
        (is (= 1 (count (filter #{:no-refusal} outcomes))))
        (is (= 7 (count (filter #{::bfs/exists} outcomes))))
        (is (re-matches #"writer \d" (slurp f)))))
    (is (= 20 (count (names dir))))))

(deftest every-failing-step-leaves-nothing-behind
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (doseq [step [:write :force :link]]
        (testing step
          (is (= ::bfs/failed (refusal #(bfs/atomic-create! f "x" {:ops (fake/failing step 1)}))))
          (is (= [] (names dir)))))
      (testing "a failing directory force leaves the file in place, reported"
        (is (= ::bfs/failed (refusal #(bfs/atomic-create! f "x" {:ops (fake/failing :force-directory 1)}))))
        (is (= ["f"] (names dir)))))))

(deftest a-file-system-without-hard-links-is-refused-not-written-in-place
  (with-temp-dir [dir]
    (let [f (str dir "/f")
          ops (fake/failing :link 1 (UnsupportedOperationException. "no links"))]
      (is (= ::bfs/not-atomic (refusal #(bfs/atomic-create! f "x" {:ops ops}))))
      (is (= [] (names dir))))))

(deftest a-throwing-content-function-is-rethrown-and-cleaned-up
  (with-temp-dir [dir]
    (is (thrown-with-msg? IllegalStateException #"mine" (bfs/atomic-create! (str dir "/f") (fn [_] (throw (IllegalStateException. "mine"))))))
    (is (= ::bfs/failed (refusal #(bfs/atomic-create! (str dir "/f") (fn [_] (throw (IOException. "disk")))))))
    (is (= [] (names dir)))))

(deftest the-steps-are-write-force-link-and-directory-force
  (with-temp-dir [dir]
    (let [ops (fake/scripted (constantly nil))
          f (str dir "/f")]
      (bfs/atomic-create! f "xyz" {:ops ops})
      (is (= [:write :force :link :force-directory] (mapv first (fake/steps ops))))
      (is (= f (second (nth (fake/steps ops) 2))))
      (is (bfs/staged? (nth (nth (fake/steps ops) 2) 2))))
    (let [ops (fake/scripted (constantly nil))]
      (bfs/atomic-create! (str dir "/g") "xyz" {:ops ops :fsync? false})
      (is (= [:write :link] (mapv first (fake/steps ops)))))))

(deftest atomic-create-checks-its-arguments
  (with-temp-dir [dir]
    (let [f (str dir "/f")]
      (is (= ::bfs/no-directory (refusal #(bfs/atomic-create! (str dir "/no/f") "x"))))
      (is (= ::bfs/invalid-input (refusal #(bfs/atomic-create! nil "x"))))
      (is (= ::bfs/invalid-input (refusal #(bfs/atomic-create! f 42))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-create! f "x" {:mode :keep}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-create! f "x" {:mode "rwz"}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-create! f "x" {:private? true}))))
      (is (= ::bfs/invalid-options (refusal #(bfs/atomic-create! f "x" {:ops :real}))))
      (is (= [] (names dir))))))

(deftest every-writer-refuses-ops-that-are-no-file-ops
  (with-temp-dir [dir]
    (is (= ::bfs/invalid-options (refusal #(bfs/atomic-write! (str dir "/a") "x" {:ops {}}))))
    (is (= ::bfs/invalid-options (refusal #(bfs/write-private! (str dir "/b") "x" {:ops nil}))))
    (is (= ::bfs/invalid-options (refusal #(bfs/replace-symlink! (str dir "/c") "x" {:ops "real"}))))
    (is (= [] (names dir)))))

(deftest write-private-goes-through-the-ops
  (with-temp-dir [dir]
    (let [ops (fake/scripted (constantly nil))]
      (bfs/write-private! (str dir "/p") "secret" {:ops ops})
      (is (= [[:write :channel 6] [:force :channel]] (fake/steps ops))))
    (is (= ::bfs/failed (refusal #(bfs/write-private! (str dir "/q") "secret" {:ops (fake/failing :write 1)}))))
    (is (= ["p"] (names dir)))))

;; briko.fs.fake

(deftest the-fake-fails-only-the-step-it-names
  (with-temp-dir [dir]
    (let [ops (fake/failing :any 2)]
      (is (= ::bfs/failed (refusal #(bfs/atomic-write! (str dir "/f") "x" {:ops ops}))))
      (is (= [:write :force] (mapv first (fake/steps ops)))))
    (let [ops (fake/failing :move 2)]
      (bfs/atomic-write! (str dir "/f") "1" {:ops ops :fsync? false})
      (is (= ::bfs/failed (refusal #(bfs/atomic-write! (str dir "/f") "2" {:ops ops :fsync? false}))))
      (bfs/atomic-write! (str dir "/f") "3" {:ops ops :fsync? false})
      (is (= "3" (slurp (str dir "/f")))))
    (testing "the script sees the running count of steps"
      (let [seen (atom [])
            ops (fake/scripted (fn [step _ n] (swap! seen conj [step n])))]
        (bfs/atomic-write! (str dir "/g") "x" {:ops ops})
        (is (= [[:write 1] [:force 2] [:move 3] [:force-directory 4]] @seen))))))

(deftest the-fake-checks-its-arguments
  (is (thrown? IllegalArgumentException (fake/failing :rename 1)))
  (is (thrown? IllegalArgumentException (fake/failing :move 0)))
  (is (thrown? IllegalArgumentException (fake/scripted nil))))
