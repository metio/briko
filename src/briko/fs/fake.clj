;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.fs.fake
  "Scripted briko.fs/FileOps for tests: each step is done for real by
   briko.fs/real-ops, after a script function that sees it first. The
   script throws to make that step fail, or changes the file system to
   stage a race, such as a directory that appears just before a rename.
   Every step is recorded, so a test can assert which steps ran.

   Pass the fake as the :ops option of a briko.fs write:

       (let [ops (fake/failing :move 1)]
         (bfs/atomic-write! path \"x\" {:ops ops})  ; refused ::briko.fs/failed
         (fake/steps ops))                        ; => [[:write …] [:force …] [:move …]]"
  (:require [briko.fs :as bfs])
  (:import (java.io IOException)))

(set! *warn-on-reflection* true)

(def step-names
  "The name of each FileOps step as the script and `steps` see it."
  #{:write :force :force-directory :link :move})

(defn- describe
  "The arguments of a step as data a test can compare: paths as strings,
   a channel as :channel and bytes as their count."
  [args]
  (mapv (fn [a]
          (cond
            (instance? java.nio.file.Path a) (str a)
            (instance? java.nio.channels.FileChannel a) :channel
            (bytes? a) (alength ^bytes a)
            :else a))
        args))

(defrecord ScriptedOps [script recorded]
  bfs/FileOps
  (-write! [_ channel bs]
    (let [n (count (swap! recorded conj [:write channel bs]))]
      (script :write [channel bs] n))
    (bfs/-write! bfs/real-ops channel bs))
  (-force! [_ channel]
    (let [n (count (swap! recorded conj [:force channel]))]
      (script :force [channel] n))
    (bfs/-force! bfs/real-ops channel))
  (-force-directory! [_ dir]
    (let [n (count (swap! recorded conj [:force-directory dir]))]
      (script :force-directory [dir] n))
    (bfs/-force-directory! bfs/real-ops dir))
  (-link! [_ link existing]
    (let [n (count (swap! recorded conj [:link link existing]))]
      (script :link [link existing] n))
    (bfs/-link! bfs/real-ops link existing))
  (-move! [_ from to]
    (let [n (count (swap! recorded conj [:move from to]))]
      (script :move [from to] n))
    (bfs/-move! bfs/real-ops from to)))

(defn scripted
  "FileOps that call (script step args n) before every step and then do
   the step for real. step is one of `step-names`, args the step's
   arguments (java.nio.file.Path values and a FileChannel) and n the
   1-based count of steps this fake has taken, this one included. The
   script makes the step fail by throwing, and its return value is
   ignored."
  [script]
  (when-not (ifn? script)
    (throw (IllegalArgumentException. "the script must be a function of step, args and n")))
  (->ScriptedOps script (atom [])))

(defn failing
  "FileOps whose nth step named step throws, as an IOException with the
   message \"EIO\" unless exception is given; every other step is done
   for real. step is one of `step-names`, or :any to count every step."
  ([step n] (failing step n (IOException. "EIO")))
  ([step n ^Throwable exception]
   (when-not (or (= :any step) (contains? step-names step))
     (throw (IllegalArgumentException. (str "the step must be :any or one of " (sort step-names)))))
   (when-not (pos-int? n)
     (throw (IllegalArgumentException. "n must be a positive integer")))
   (let [seen (atom 0)]
     (scripted (fn [s _ _]
                 (when (and (or (= :any step) (= step s)) (= n (swap! seen inc)))
                   (throw exception)))))))

(defn steps
  "The steps the fake ops has taken, in order, failed ones included, each
   as [step & args] with paths as strings, a channel as :channel and
   bytes as their count."
  [^ScriptedOps ops]
  (mapv (fn [[step & args]] (into [step] (describe args))) @(:recorded ops)))
