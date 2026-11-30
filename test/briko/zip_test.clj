;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.zip-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [briko.fs.fake :as fake]
            [briko.tar :as tar]
            [briko.tar-fixture :as t]
            [briko.zip :as zip]
            [briko.zip-fixture :as z]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.util Arrays)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (or (zip/refusal? e) (bfs/refusal? e)) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defn- refusal-data
  "The ex-data of the refusal (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- summary
  "The entries of archive as [path type mode data-as-string]."
  ([archive] (summary archive nil))
  ([archive opts]
   (mapv (fn [{:keys [path type mode data]}]
           [path type mode (String. ^bytes data "UTF-8")])
         (zip/entries archive opts))))

(defn- written
  "The bytes the fake ops wrote, summed over its :write steps."
  [ops]
  (reduce + 0 (keep (fn [[step _ n]] (when (= :write step) n)) (fake/steps ops))))

(deftest reads-what-the-jdk-writes
  (let [bs (z/jdk-archive [{:name "dir/"} {:name "dir/a.txt" :data "alpha"} {:name "übersicht.txt" :data "ü"}
                           {:name "empty.txt" :data ""}])]
    (is (= [["dir" :dir nil ""] ["dir/a.txt" :file nil "alpha"] ["übersicht.txt" :file nil "ü"]
            ["empty.txt" :file nil ""]]
           (summary bs)))))

(deftest reads-unix-modes-and-stored-entries
  (let [bs (z/archive [{:name "bin/" :mode 040755}
                       {:name "bin/tool" :data "#!/bin/sh\n" :mode 0100755}
                       {:name "README" :data "read me" :mode 0100644 :method :stored}
                       {:name "suid" :data "s" :mode 0104755}])]
    (is (= [["bin" :dir 0755 ""] ["bin/tool" :file 0755 "#!/bin/sh\n"] ["README" :file 0644 "read me"]
            ["suid" :file 04755 "s"]]
           (summary bs)))))

(deftest entries-larger-than-a-read-buffer-read-whole
  (let [^bytes big (let [bs (byte-array 100000)] (.nextBytes (java.util.Random. 3) bs) bs)
        bs (z/archive [{:name "stored" :data big :method :stored} {:name "deflated" :data big}])]
    (is (= [true true] (map #(Arrays/equals big ^bytes (:data %)) (zip/entries bs))))
    (testing "a read of no bytes answers 0, as InputStream requires"
      (is (= [0 0] (zip/reduce-entries (fn [acc {:keys [^java.io.InputStream in]}] (conj acc (.read in (byte-array 1) 0 0)))
                                       [] bs {}))))))

(deftest unpacks-a-tree-with-its-permissions
  (z/in-temp-dir
   (fn [dir]
     (let [archive (str dir "/a.zip")
           out (str dir "/out")]
       (fs/create-dirs out)
       (fs/write-bytes archive (z/archive [{:name "pkg/" :mode 040750}
                                           {:name "pkg/bin/tool" :data "tool" :mode 0100755}
                                           {:name "pkg/README" :data "read me" :mode 0100444}
                                           {:name "pkg/plain" :data "no mode"}]))
       (is (= {:entries 4 :bytes 18} (zip/unpack! archive out)))
       (is (= {"pkg" :dir "pkg/README" "read me" "pkg/bin" :dir "pkg/bin/tool" "tool" "pkg/plain" "no mode"}
              (z/tree out)))
       (is (= "rwxr-x---" (bfs/permissions (str out "/pkg"))))
       (is (= "rwxr-xr-x" (bfs/permissions (str out "/pkg/bin/tool"))))
       (is (= "rw-r--r--" (bfs/permissions (str out "/pkg/README"))) "the owner can always write")))))

(deftest strip-drops-leading-components
  (let [bs (z/archive [{:name "top/" :mode 040755} {:name "top/a" :data "a"} {:name "top/sub/b" :data "b"}])]
    (is (= [["a" :file nil "a"] ["sub/b" :file nil "b"]] (summary bs {:strip 1})))
    (is (= [] (summary bs {:strip 3})))))

(deftest skip-prefixes-leave-entries-out-but-check-their-names
  (let [bs (z/archive [{:name "__MACOSX/" :mode 040755} {:name "__MACOSX/._a" :data "fork"}
                       {:name "a" :data "a"} {:name "__MACOSXy" :data "kept"}])]
    (is (= [["a" :file nil "a"] ["__MACOSXy" :file nil "kept"]] (summary bs {:skip-prefixes ["__MACOSX/"]})))
    (is (= ::zip/escapes (refusal #(zip/entries (z/archive [{:name "__MACOSX/../../x" :data "x"}])
                                                {:skip-prefixes ["__MACOSX/"]}))))))

(deftest names-that-leave-the-root-are-refused
  (doseq [name ["../x" "a/../../x" "/etc/passwd" "a/../b" "a\\..\\..\\x" "a\u0000b"]]
    (testing (pr-str name)
      (let [data (refusal-data #(zip/entries (z/archive [{:name name :data "x"}])))]
        (is (= ::zip/escapes (:type data)))
        (is (= name (:entry data)))))))

(deftest a-refusal-message-shows-a-name-printable
  (let [name (str "../" (char 27) "[31mred" (char 0x202e))
        e (try (zip/entries (z/archive [{:name name :data "x"}])) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (= name (:entry (ex-data e))) "the data keeps the name as the archive holds it")
    (is (not (str/includes? (ex-message e) (str (char 27)))))
    (is (not (str/includes? (ex-message e) (str (char 0x202e)))))
    (is (str/includes? (ex-message e) "\\u202E"))))

(deftest names-that-are-not-utf-8-are-refused
  (is (= ::zip/corrupt (refusal #(zip/entries (z/archive [{:name (byte-array [(unchecked-byte 0xc3) 0x28]) :data "x"}]))))))

(deftest two-entries-at-one-path-are-refused
  (doseq [[label entries opts] [["a file twice" [{:name "a" :data "1"} {:name "a" :data "2"}]]
                                ["a file and a directory" [{:name "a" :data "1"} {:name "a/" :mode 040755}]]
                                ["a directory and a file" [{:name "a/" :mode 040755} {:name "a" :data "1"}]]
                                ["a file where a directory is needed" [{:name "a" :data "1"} {:name "a/b" :data "2"}]]
                                ["a file needed later as a directory" [{:name "a/b" :data "2"} {:name "a" :data "1"}]]
                                ["names that meet after normalising" [{:name "a/b" :data "1"} {:name "./a//b" :data "2"}]]
                                ["names that meet after strip" [{:name "x/a" :data "1"} {:name "y/a" :data "2"}] {:strip 1}]]]
    (testing label
      (is (= ::zip/duplicate (refusal #(zip/entries (z/archive entries) opts))))))
  (testing "a directory listed twice is allowed"
    (is (= [["d" :dir 0755 ""] ["d" :dir 0755 ""] ["d/f" :file nil "f"]]
           (summary (z/archive [{:name "d/" :mode 040755} {:name "d/" :mode 040755} {:name "d/f" :data "f"}]))))))

(deftest links-devices-and-fifos-are-refused
  (doseq [[mode type] [[0120777 :symlink] [0020644 :char-device] [0060644 :block-device] [0010644 :fifo]
                       [0140755 :socket]]]
    (testing type
      (is (= {:type ::zip/unsupported-type :entry-type type :entry "x"}
             (select-keys (refusal-data #(zip/entries (z/archive [{:name "x" :data "/etc/passwd" :mode mode}])))
                          [:type :entry-type :entry]))))))

(deftest a-trailing-slash-on-a-file-is-corrupt
  (is (= ::zip/corrupt (refusal #(zip/entries (z/archive [{:name "a/" :mode 0100644}])))))
  (is (= ::zip/corrupt (refusal #(zip/entries (z/archive [{:name "a/" :data "x" :mode 040755}]))))
      "a directory holding data"))

(deftest the-ms-dos-directory-attribute-makes-a-directory
  (is (= [["d" :dir nil ""]] (summary (z/archive [{:name "d" :attributes 0x10}])))))

(deftest too-many-entries-are-refused-before-the-directory-is-read
  (let [bs (z/jdk-archive (for [i (range 100001)] {:name (str "e" i)}))]
    (is (= {:type ::zip/too-large :limit :max-entries}
           (select-keys (refusal-data #(zip/entries bs)) [:type :limit])))
    (testing "the ZIP64 end record carries the count past 65535"
      (is (= 100001 (count (zip/entries bs {:max-entries 100001}))))
      (is (= ::zip/too-large (refusal #(zip/entries bs {:max-entries 100000})))))))

(deftest a-count-that-disagrees-with-the-directory-is-corrupt
  (is (= ::zip/corrupt (refusal #(zip/entries (z/archive [{:name "a" :data "a"} {:name "b" :data "b"}] {:count 1}))))))

(deftest caps-are-checked-from-the-directory
  (let [bs (z/archive [{:name "a" :data (str/join (repeat 3000 "a"))} {:name "b" :data (str/join (repeat 3000 "b"))}])]
    (is (= {:type ::zip/too-large :limit :max-entry-bytes :entry "a"}
           (select-keys (refusal-data #(zip/entries bs {:max-entry-bytes 2999})) [:type :limit :entry])))
    (is (= {:type ::zip/too-large :limit :max-bytes}
           (select-keys (refusal-data #(zip/entries bs {:max-bytes 5999})) [:type :limit])))
    (is (= 2 (count (zip/entries bs {:max-bytes 6000 :max-entry-bytes 3000}))))
    (is (= {:type ::zip/too-large :limit :max-path-bytes}
           (select-keys (refusal-data #(zip/entries (z/archive [{:name (str/join (repeat 20 "n")) :data "x"}])
                                                    {:max-path-bytes 19}))
                        [:type :limit])))))

(deftest a-zip-bomb-is-refused-by-its-ratio-before-anything-is-written
  (z/in-temp-dir
   (fn [dir]
     (let [zeros (byte-array (* 4 1024 1024))
           bs (z/archive [{:name "bomb" :data zeros}])
           ops (fake/scripted (constantly nil))]
       (is (= {:type ::zip/too-large :limit :max-ratio :entry "bomb"}
              (select-keys (refusal-data #(zip/unpack! bs dir {:ops ops})) [:type :limit :entry])))
       (is (= [] (fake/steps ops)) "nothing was written")
       (is (= {} (z/tree dir)))
       (is (= 1 (count (zip/entries bs {:max-ratio nil}))) "with the ratio off it unpacks")))))

(deftest an-entry-decoding-past-its-declared-size-is-refused-at-that-size
  (z/in-temp-dir
   (fn [dir]
     (let [bs (z/archive [{:name "liar" :data (byte-array (* 2 1024 1024)) :usize 1000}])
           ops (fake/scripted (constantly nil))]
       (is (= {:type ::zip/corrupt :entry "liar"}
              (select-keys (refusal-data #(zip/unpack! bs dir {:ops ops :max-ratio nil})) [:type :entry])))
       (is (<= (written ops) 1000) "never more than the declared size reached the staged file")
       (is (= {} (z/tree dir)) "the staged file is removed")))))

(deftest data-that-does-not-match-the-directory-is-corrupt
  (doseq [[label entry] [["a CRC-32 that differs" {:name "a" :data "alpha" :crc 1}]
                         ["fewer bytes than declared" {:name "a" :data "alpha" :usize 6}]
                         ["more bytes than declared, stored" {:name "a" :data "alpha" :usize 4 :csize 4 :method :stored}]
                         ["a local name that differs" {:name "a" :local-name "b" :data "alpha"}]]]
    (testing label
      (is (= ::zip/corrupt (refusal #(zip/entries (z/archive [entry]))))))))

(deftest deflate-data-that-does-not-decode-is-corrupt
  (let [bs (z/archive [{:name "a" :data "alpha beta gamma delta"}])
        at (+ 30 1 3)]
    (aset-byte bs at (unchecked-byte 0xff))
    (aset-byte bs (inc at) (unchecked-byte 0xff))
    (is (contains? #{::zip/corrupt ::zip/truncated} (refusal #(zip/entries bs))))))

(deftest overlapping-entries-are-refused
  (testing "an entry whose valid local header lies inside another entry's data"
    (let [inner (z/local-entry "b" "beta")
          ;; a's local header takes 30 bytes and its name 1, so a's data starts at 31
          bs (z/archive [{:name "a" :method :stored :data inner}
                         {:name "b" :method :stored :data "beta" :offset 31}])]
      (is (= {:type ::zip/corrupt :entry "b"} (select-keys (refusal-data #(zip/entries bs)) [:type :entry])))
      (is (= [["b" :file nil "beta"]]
             (summary (z/archive [{:name "b" :method :stored :data "beta"}])))
          "control: the hidden entry reads on its own")))
  (testing "a second record on the first entry's header"
    (let [bs (z/archive [{:name "a" :data "alpha"} {:name "a2" :data "beta" :offset 0}])]
      (is (= ::zip/corrupt (refusal #(zip/entries bs)))))))

(deftest unsupported-entries-are-refused
  (is (= ::zip/unsupported (refusal #(zip/entries (z/archive [{:name "a" :data "x" :flags 0x801}]))))
      "encrypted")
  (let [bs (z/archive [{:name "a" :data "x" :method :stored}])]
    ;; method 12, bzip2, in the local and central headers
    (aset-byte bs 8 12)
    (aset-byte bs (+ 30 1 1 10) 12)
    (is (= {:type ::zip/unsupported :method 12} (select-keys (refusal-data #(zip/entries bs)) [:type :method])))))

(deftest damaged-and-cut-archives-are-refused
  (let [bs (z/archive [{:name "a" :data "alpha"}])]
    (is (= ::zip/corrupt (refusal #(zip/entries (Arrays/copyOf bs (dec (alength bs)))))))
    (is (= ::zip/corrupt (refusal #(zip/entries (byte-array 10)))))
    (is (= ::zip/corrupt (refusal #(zip/entries (.getBytes "no zip archive at all, but long enough" "UTF-8")))))))

(deftest prepended-data-and-a-comment-are-allowed
  (let [bs (z/archive [{:name "a" :data "alpha"}] {:prefix "#!/bin/sh\nexit 0\n" :comment "PK\u0005\u0006 in a comment"})]
    (is (= [["a" :file nil "alpha"]] (summary bs)))))

(deftest appended-bytes-are-read-past
  (let [bs (z/archive [{:name "a" :data "alpha"}] {:comment "a comment"})
        appended (byte-array (concat (seq bs) (seq (z/utf-8 "trailing bytes\n"))))]
    (is (= [["a" :file nil "alpha"]] (summary appended))))
  (testing "a comment longer than the bytes left is no end record"
    (let [^bytes bs (z/archive [{:name "a" :data "alpha"}] {:comment "a comment"})]
      (is (= ::zip/corrupt (refusal #(zip/entries (Arrays/copyOf bs (- (alength bs) 3))))))))
  (testing "an archive hidden before a last end record whose comment is cut is not read instead"
    (let [^bytes inner (z/archive [{:name "inner" :data "hidden"}])
          ^bytes outer (z/archive [{:name "outer" :data "shown"}] {:prefix inner :comment "cut"})]
      (is (= ::zip/corrupt (refusal #(zip/entries (Arrays/copyOf outer (- (alength outer) 2)))))))))

(deftest a-reduced-value-ends-the-reduction
  (let [bs (z/archive [{:name "a" :data "a"} {:name "b" :data "b"}])]
    (is (= "a" (zip/reduce-entries (fn [_ e] (reduced (:path e))) nil bs nil)))))

(deftest reads-an-archive-from-a-file
  (z/in-temp-dir
   (fn [dir]
     (let [archive (str dir "/a.zip")]
       (fs/write-bytes archive (z/archive [{:name "a" :data "alpha"}]))
       (is (= [["a" :file nil "alpha"]] (summary archive)))
       (is (= [["a" :file nil "alpha"]] (summary (fs/path archive))))
       (is (= ::zip/invalid-input (refusal #(zip/entries (str dir "/missing.zip")))))))))

(deftest unpacking-never-goes-through-a-link-in-dest
  (z/in-temp-dir
   (fn [dir]
     (let [out (str dir "/out")
           outside (str dir "/outside")]
       (fs/create-dirs out)
       (fs/create-dirs outside)
       (fs/create-sym-link (str out "/a") outside)
       (is (= ::bfs/through-symlink (refusal #(zip/unpack! (z/archive [{:name "a/b" :data "x"}]) out))))
       (is (= ::bfs/through-symlink (refusal #(zip/unpack! (z/archive [{:name "a/c/" :mode 040755}]) out))))
       (is (empty? (fs/list-dir outside)))))))

(deftest a-failed-write-leaves-no-part-of-the-file
  (z/in-temp-dir
   (fn [dir]
     (is (= ::bfs/failed (refusal #(zip/unpack! (z/archive [{:name "a" :data "alpha"}]) dir {:ops (fake/failing :write 1)}))))
     (is (= {} (z/tree dir))))))

(deftest a-refused-entry-leaves-the-entries-before-it
  (z/in-temp-dir
   (fn [dir]
     (is (= ::zip/corrupt (refusal #(zip/unpack! (z/archive [{:name "a" :data "alpha"} {:name "b" :data "beta" :crc 7}]) dir))))
     (is (= {"a" "alpha"} (z/tree dir))))))

(deftest one-limits-map-serves-tar-and-zip
  (z/in-temp-dir
   (fn [dir]
     (let [limits {:max-entries 10 :max-bytes 1000 :max-entry-bytes 100 :max-path-bytes 64 :max-ratio 50 :strip 0}]
       (fs/create-dirs (str dir "/t"))
       (fs/create-dirs (str dir "/z"))
       (fs/write-bytes (str dir "/a.tar.gz") (t/gzip (t/archive {:name "a" :data "alpha"})))
       (is (= {:entries 1 :bytes 5} (tar/unpack! (str dir "/a.tar.gz") (str dir "/t") limits)))
       (is (= {:entries 1 :bytes 5} (zip/unpack! (z/archive [{:name "a" :data "alpha"}]) (str dir "/z") limits)))
       (is (= (select-keys tar/defaults [:strip :max-entries :max-bytes :max-entry-bytes :max-path-bytes])
              (select-keys zip/defaults [:strip :max-entries :max-bytes :max-entry-bytes :max-path-bytes])))))))

(deftest options-and-inputs-are-checked
  (doseq [[label opts] [["an unknown option" {:types #{:file}}]
                        ["options that are no map" [:strip 1]]
                        ["a negative strip" {:strip -1}]
                        ["a cap of zero" {:max-bytes 0}]
                        ["a ratio that is no integer" {:max-ratio 1.5}]
                        ["skip prefixes that are no collection" {:skip-prefixes "__MACOSX/"}]
                        ["a blank skip prefix" {:skip-prefixes [""]}]
                        ["ops that are no FileOps" {:ops {}}]]]
    (testing label
      (is (= ::zip/invalid-options (refusal #(zip/entries (z/archive [{:name "a" :data "a"}]) opts))))))
  (is (= ::zip/invalid-input (refusal #(zip/entries 42))))
  (is (= ::zip/invalid-input (refusal #(zip/unpack! (z/archive [{:name "a" :data "a"}]) "/nonexistent/briko-zip")))))

(deftest refusal-types-name-every-refusal
  (is (every? #(= "briko.zip" (namespace %)) zip/refusal-types))
  (is (zip/refusal? (ex-info "x" {:type ::zip/corrupt})))
  (is (not (zip/refusal? (ex-info "x" {:type ::tar/corrupt}))))
  (is (str/includes? (str zip/entry-types) ":file")))
