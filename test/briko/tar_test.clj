;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.tar-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [briko.fs :as bfs]
            [briko.tar :as tar]
            [briko.tar-fixture :as t]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.io ByteArrayInputStream InputStream)
           (java.util Arrays)))

(defn- refusal
  "The :type of the refusal (f) throws, or :no-refusal when it returns."
  [f]
  (try
    (f)
    :no-refusal
    (catch clojure.lang.ExceptionInfo e
      (if (or (tar/refusal? e) (bfs/refusal? e)) (:type (ex-data e)) [:foreign (ex-message e)]))))

(defmacro ^:private with-temp-dir
  [[sym] & body]
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-tar-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

(defn- summary
  "The entries of archive bytes as [path type extra] with the data as a
   string."
  ([bs] (summary bs nil))
  ([bs opts]
   (mapv (fn [{:keys [path type link data]}]
           (cond-> [path type]
             link (conj link)
             (#{:file} type) (conj (String. ^bytes data "UTF-8"))))
         (tar/entries bs opts))))

(defn- unpack-bytes!
  "Writes bs to a file in dir and unpacks it into dir/out."
  ([dir bs] (unpack-bytes! dir bs nil))
  ([dir bs opts]
   (let [archive (str dir "/a.tar")
         out (str dir "/out")]
     (fs/write-bytes archive bs)
     (fs/create-dirs out)
     (tar/unpack! archive out opts))))

;; Reading

(deftest entries-reads-every-member-type
  (let [bs (t/archive {:name "r/" :flag \5 :mode 0755}
                      {:name "r/a.txt" :data "alpha" :mode 0640}
                      {:name "r/bin" :flag \5}
                      {:name "r/bin/tool" :data "#!/bin/sh\n" :mode 04755}
                      {:name "r/link" :flag \2 :link "bin/tool"}
                      {:name "r/hard" :flag \1 :link "r/a.txt"}
                      {:name "r/old" :flag \u0000 :data "nul flag" :format :v7}
                      {:name "r/contig" :flag \7 :data "seven"})
        es (tar/entries bs)]
    (is (= [["r" :dir] ["r/a.txt" :file "alpha"] ["r/bin" :dir] ["r/bin/tool" :file "#!/bin/sh\n"]
            ["r/link" :symlink "bin/tool"] ["r/hard" :hardlink "r/a.txt"] ["r/old" :file "nul flag"]
            ["r/contig" :file "seven"]]
           (summary bs)))
    (is (= [0755 0640 0644 04755] (map :mode (take 4 es))))
    (is (= "r/" (:name (first es))))
    (is (= [0 5 0 10 0 0 8 5] (map :size es)))))

(deftest a-gzip-archive-reads-like-a-plain-one
  (let [bs (t/archive {:name "x" :data "gz"})]
    (is (= [["x" :file "gz"]] (summary (t/gzip bs))))
    (is (= [["x" :file "gz"]] (summary (ByteArrayInputStream. (t/gzip bs)))))))

(deftest long-names-and-pax-headers-override-the-header
  (let [long-name (str "deep/" (str/join "/" (repeat 30 "über-lange-namen")) "/file.txt")
        long-link (str (str/join "/" (repeat 30 "ziel")) "/x")]
    (testing "GNU long name and long link"
      (is (= [[long-name :file "l"] ["s" :symlink long-link]]
             (summary (t/archive (t/gnu-long \L long-name) {:name "trunc" :data "l" :format :gnu}
                                 (t/gnu-long \K long-link) {:name "s" :flag \2 :link "x" :format :gnu})))))
    (testing "pax path, linkpath and size; other keys are ignored"
      (is (= [[long-name :file "pax"] ["s" :symlink long-link]]
             (summary (t/archive (t/pax {"path" long-name "mtime" "1.5" "SCHILY.xattr.user.x" "y"})
                                 {:name "trunc" :data "pax"}
                                 (t/pax {"linkpath" long-link})
                                 {:name "s" :flag \2 :link "x"}))))
      (is (= [["big" :file "abc"]]
             (summary (t/archive (t/pax {"size" "3"}) {:name "big" :data "abc" :size 0})))))
    (testing "pax overrides a GNU long name in either order"
      (is (= [["from-pax" :file "p"]]
             (summary (t/archive (t/gnu-long \L "from-gnu") (t/pax {"path" "from-pax"}) {:name "h" :data "p"}))))
      (is (= [["from-pax" :file "p"]]
             (summary (t/archive (t/pax {"path" "from-pax"}) (t/gnu-long \L "from-gnu") {:name "h" :data "p"})))))
    (testing "overrides apply to the next member only, and a global header to none"
      (is (= [["first" :file "1"] ["second" :file "2"]]
             (summary (t/archive (t/pax {"path" "ignored"} true) (t/pax {"path" "first"}) {:name "h" :data "1"}
                                 {:name "second" :data "2"})))))
    (testing "a POSIX header joins its prefix; a GNU header holds no prefix there"
      (is (= [["pre/fix/name" :file "u"] ["name" :file "g"]]
             (summary (t/archive {:name "name" :prefix "pre/fix" :data "u"}
                                 {:name "name" :format :gnu :data "g"
                                  :extra (fn [^bytes buf] (aset-byte buf 345 (byte 49)))})))))))

(deftest sparse-files-yield-their-map
  (let [chunks (map (fn [i] [(* i 1000) (str "chunk" i)]) (range 30))
        [e] (tar/entries (t/archive (t/sparse "holes" 40000 chunks)))]
    (is (= "holes" (:path e)))
    (is (= :file (:type e)))
    (is (= 40000 (:size e)))
    (is (= (map (fn [[o text]] [o (count text)]) chunks) (:sparse e)))
    (is (= (str/join (map second chunks)) (String. ^bytes (:data e) "UTF-8")))))

(deftest strip-counts-components-like-gnu-tar
  (is (= "release/bin/tool" (tar/strip-path "./release/bin/tool" 1)))
  (is (= "bin/tool" (tar/strip-path "./release/bin/tool" 2)))
  (is (= "bin/tool" (tar/strip-path "release//bin/tool" 1)))
  (is (= "a/b" (tar/strip-path "a/./b" 0)))
  (is (nil? (tar/strip-path "release/" 1)))
  (is (nil? (tar/strip-path "./" 0)))
  (doseq [name ["../evil" "release/../../evil" "/etc/passwd" "x\u0000y"]]
    (is (= ::tar/escapes (refusal #(tar/strip-path name 0)))))
  (testing "a .. in the stripped part is refused too"
    (is (= ::tar/escapes (refusal #(tar/strip-path "../evil" 1))))))

(deftest strip-skips-members-left-without-a-name
  (is (= [["bin/tool" :file "t"] ["l" :symlink "bin/tool"] ["h" :hardlink "bin/tool"]]
         (summary (t/archive {:name "release/" :flag \5}
                             {:name "release/bin/tool" :data "t"}
                             {:name "release/l" :flag \2 :link "bin/tool"}
                             {:name "release/h" :flag \1 :link "release/bin/tool"})
                  {:strip 1})))
  (testing "a hard link whose target strip leaves empty is refused"
    (is (= ::tar/escapes (refusal #(tar/entries (t/archive {:name "r/h" :flag \1 :link "r"}) {:strip 1}))))))

(deftest pax-records-parse-byte-lengths
  (let [text (str (t/pax-record "path" "docs/übersicht/a.txt") (t/pax-record "linkpath" "with space=and equals"))]
    (is (= {"path" "docs/übersicht/a.txt" "linkpath" "with space=and equals"} (tar/pax-records (t/utf-8 text)))))
  (is (= {} (tar/pax-records (byte-array 0))))
  (doseq [bad ["13 path=a/b\n" "5 x=y\n" "abc path=x\n" "9 path=x" "6 =xy\n" "99999999999999999999 a=b\n"]]
    (testing (pr-str bad)
      (is (= ::tar/corrupt (refusal #(tar/pax-records (t/utf-8 bad))))))))

(deftest permissions-keep-the-rwx-bits-and-the-owner
  (is (= "rwxr-xr-x" (tar/permissions 0755 false)))
  (is (= "rwxr-xr-x" (tar/permissions 04755 false)))
  (is (= "rw-------" (tar/permissions 0 false)))
  (is (= "rwx------" (tar/permissions 0 true)))
  (is (= "rwx---r--" (tar/permissions 0104 true))))

(deftest numeric-fields-take-octal-and-base-256
  (let [size-of (fn [field] (:size (first (tar/entries (t/archive {:name "f" :size-field field :data ""})))))]
    (is (zero? (size-of (byte-array 12))))
    (is (zero? (size-of "           ")))
    (testing "base-256"
      (let [field (doto (byte-array 12) (aset-byte 0 (unchecked-byte 0x80)))]
        (is (zero? (size-of field)))))
    (doseq [bad ["12x4" "-1" "9"]]
      (testing (pr-str bad)
        (is (= ::tar/corrupt (refusal #(size-of bad))))))
    (testing "negative and overflowing base-256"
      (is (= ::tar/corrupt (refusal #(size-of (doto (byte-array 12) (Arrays/fill (unchecked-byte 0xff)))))))
      (is (= ::tar/corrupt (refusal #(size-of (doto (byte-array 12) (Arrays/fill (unchecked-byte 0x8f))))))))))

(deftest reduce-entries-may-stop-early-and-leave-data-unread
  (let [bs (t/archive {:name "a" :data "aaaa"} {:name "b" :data "bbbb"} {:name "c" :data "cccc"})]
    (is (= ["a" "b" "c"] (tar/reduce-entries (fn [acc e] (conj acc (:path e))) [] bs nil)))
    (is (= ["a" "b"] (tar/reduce-entries (fn [acc e] (cond-> (conj acc (:path e)) (= "b" (:path e)) reduced)) [] bs nil)))
    (testing "a partly read entry"
      (is (= [97 98 99] (tar/reduce-entries (fn [acc {:keys [^InputStream in]}] (conj acc (.read in))) [] bs nil))))))

;; Refusals while reading

(deftest names-that-leave-the-root-are-refused
  (doseq [name ["../x" "a/../../x" "/etc/passwd" "a/../b" ".."]]
    (testing name
      (is (= ::tar/escapes (refusal #(tar/entries (t/archive {:name name :data "x"}))))))))

(deftest symbolic-links-must-point-inside-the-root
  (doseq [[at target ok?] [["l" "x" true]
                           ["l" "." true]
                           ["a/l" ".." true]
                           ["a/b/l" "../../x/y" true]
                           ["a/l" "./b/./c" true]
                           ["l" ".." false]
                           ["a/l" "../.." false]
                           ["l" "/etc/passwd" false]
                           ["l" "" false]
                           ["a/l" "b/../../x" false]
                           ["a/l" "s/.." false]
                           ["l" "a\u0000b" false]]]
    (testing (str at " -> " (pr-str target))
      ;; through pax, since a header field ends at its first NUL
      (let [outcome (refusal #(tar/entries (t/archive (t/pax {"linkpath" target}) {:name at :flag \2})))]
        (is (= (if ok? :no-refusal ::tar/escapes) outcome))))))

(deftest hard-links-must-name-a-path-inside-the-root
  (doseq [target ["../x" "/etc/passwd" "a/../../b"]]
    (is (= ::tar/escapes (refusal #(tar/entries (t/archive {:name "h" :flag \1 :link target})))))))

(deftest devices-fifos-and-unknown-types-are-refused
  (doseq [flag [\3 \4 \6 \V \D \M \N \A]]
    (testing flag
      (is (= ::tar/unsupported-type (refusal #(tar/entries (t/archive {:name "d" :flag flag})))))))
  (testing "a pax sparse file"
    (is (= ::tar/unsupported-type
           (refusal #(tar/entries (t/archive (t/pax {"GNU.sparse.major" "1"}) {:name "s" :data "x"})))))))

(deftest types-left-out-of-the-options-are-refused
  (let [opts {:types #{:file :dir}}]
    (is (= [["d" :dir] ["d/f" :file "x"]] (summary (t/archive {:name "d/" :flag \5} {:name "d/f" :data "x"}) opts)))
    (is (= ::tar/unsupported-type (refusal #(tar/entries (t/archive {:name "l" :flag \2 :link "x"}) opts))))
    (is (= ::tar/unsupported-type (refusal #(tar/entries (t/archive {:name "h" :flag \1 :link "x"}) opts))))))

(deftest caps-refuse-before-the-data-is-read
  (let [entries (fn [opts & members] (refusal #(tar/entries (apply t/archive members) opts)))
        limit (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (:limit (ex-data e)))))]
    (is (= ::tar/too-large (entries {:max-entries 2} {:name "a"} {:name "b"} {:name "c"})))
    (is (= :no-refusal (entries {:max-entries 3} {:name "a"} {:name "b"} {:name "c"})))
    (testing "metadata headers count as entries"
      (is (= ::tar/too-large (entries {:max-entries 2} (t/pax {"path" "a"}) {:name "x"} {:name "b"}))))
    (is (= ::tar/too-large (entries {:max-bytes 5} {:name "a" :data "abc"} {:name "b" :data "abc"})))
    (is (= ::tar/too-large (entries {:max-entry-bytes 2} {:name "a" :data "abc"})))
    (is (= :max-entry-bytes (limit #(tar/entries (t/archive {:name "a" :data "abc"}) {:max-entry-bytes 2}))))
    (testing "a declared size is refused without its data being present"
      (is (= ::tar/too-large (refusal #(tar/entries (t/header {:name "big" :size (* 1024 1024 1024)}))))))
    (is (= ::tar/too-large (entries {:max-path-bytes 10} {:name "abcdefghijk"})))
    (is (= ::tar/too-large (entries {:max-path-bytes 10} {:name "l" :flag \2 :link "abcdefghijk"})))
    (is (= ::tar/too-large (entries {:max-path-bytes 10} (t/gnu-long \L "abcdefghijkl") {:name "x"})))
    (testing "a sparse file counts at its full size"
      (is (= ::tar/too-large (entries {:max-entry-bytes 1000} (t/sparse "s" 5000 [[0 "a"]])))))
    (testing "a pax header beyond a mebibyte"
      (is (= :pax (limit #(tar/entries (t/header {:name "p" :flag \x :size (* 2 1024 1024)})
                                       {:max-bytes (* 8 1024 1024)})))))))

(deftest a-gzip-bomb-is-refused-within-the-caps
  (let [zeros (byte-array (* 4 1024 1024))
        members (for [i (range 20)] {:name (str "z" i) :data zeros})
        bomb (t/gzip (apply t/archive members))]
    (is (< (alength bomb) (* 200 1024)))
    (is (= ::tar/too-large (refusal #(tar/entries bomb))))
    (testing "the same archive within raised caps"
      (is (= 20 (tar/reduce-entries (fn [n _] (inc n)) 0 bomb {:max-bytes (* 100 1024 1024)}))))
    (testing "the same archive within raised caps and a ratio cap"
      (let [data (try (tar/reduce-entries (fn [n _] (inc n)) 0 bomb {:max-bytes (* 100 1024 1024) :max-ratio 100})
                      nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= {:type ::tar/too-large :limit :max-ratio} (select-keys data [:type :limit])))))))

(deftest a-ratio-cap-is-nil-or-a-positive-integer
  (let [bs (t/archive {:name "a" :data "a"})]
    (is (= 1 (count (tar/entries (t/gzip bs) {:max-ratio 1}))) "a tiny archive is within the grace")
    (is (= 1 (count (tar/entries bs {:max-ratio 2}))) "a plain archive has no ratio")
    (doseq [v [0 -1 1.5 "100"]]
      (is (= ::tar/invalid-options (refusal #(tar/entries bs {:max-ratio v}))) (pr-str v)))))

(deftest truncated-archives-are-refused
  (let [bs (t/archive {:name "a" :data (str/join (repeat 2000 "x"))} {:name "b" :data "b"})]
    (doseq [cut [100 512 700 1024 (- (alength bs) 1024)]]
      (testing cut
        (is (= ::tar/truncated (refusal #(tar/entries (Arrays/copyOf bs (int cut))))))))
    (is (= ::tar/truncated (refusal #(tar/entries (byte-array 0)))))
    (testing "a gzip stream that stops early"
      (let [gz (t/gzip bs)]
        (is (= ::tar/truncated (refusal #(tar/entries (Arrays/copyOf gz (int (quot (alength gz) 2)))))))))
    (testing "a sparse extension block missing"
      (let [sp (t/sparse "s" 100000 (map (fn [i] [(* i 100) "x"]) (range 10)))]
        (is (= ::tar/truncated (refusal #(tar/entries (Arrays/copyOf sp 600)))))))))

(deftest damaged-archives-are-refused
  (let [bs (t/archive {:name "a" :data "x"})]
    (testing "a bad checksum"
      (let [damaged (aclone ^bytes bs)]
        (aset-byte damaged 10 (byte 65))
        (is (= ::tar/corrupt (refusal #(tar/entries damaged))))))
    (testing "a gzip trailer whose checksum does not match"
      (let [gz (t/gzip bs)
            n (alength gz)]
        (aset-byte gz (- n 8) (unchecked-byte (bit-xor (aget gz (- n 8)) 0x55)))
        (is (= ::tar/corrupt (refusal #(tar/entries gz))))))
    (testing "random bytes"
      (is (= ::tar/corrupt (refusal #(tar/entries (t/utf-8 (str/join (repeat 600 "not a tar "))))))))
    (testing "a sparse map that overlaps or does not add up"
      (let [overlap (t/sparse "s" 1000 [[0 "abcdef"] [3 "x"]])
            beyond (t/sparse "s" 4 [[0 "abcdef"]])]
        (is (= ::tar/corrupt (refusal #(tar/entries (t/archive overlap)))))
        (is (= ::tar/corrupt (refusal #(tar/entries (t/archive beyond)))))))
    (is (= ::tar/corrupt (refusal #(tar/entries (t/archive (t/pax {"size" "-1"}) {:name "x"})))))))

(deftest options-and-input-are-checked
  (let [bs (t/archive {:name "a"})]
    (doseq [opts [{:strip -1} {:types #{:device}} {:types [:file]} {:max-bytes 0} {:max-entries "1"} {:limit 1} []]]
      (testing (pr-str opts)
        (is (= ::tar/invalid-options (refusal #(tar/entries bs opts))))))
    (is (= ::tar/invalid-input (refusal #(tar/entries "a.tar"))))))

;; Unpacking

(deftest unpack-writes-files-directories-and-links
  (with-temp-dir [dir]
    (let [result (unpack-bytes! dir (t/archive {:name "r/" :flag \5 :mode 0750}
                                               {:name "r/bin/tool" :data "#!/bin/sh\n" :mode 04755}
                                               {:name "r/a.txt" :data "alpha" :mode 0444}
                                               {:name "r/link" :flag \2 :link "bin/tool"}
                                               {:name "r/hard" :flag \1 :link "r/a.txt"}
                                               {:name "r/empty" :flag \5 :mode 0700}))
          out (str dir "/out/r")]
      (is (= {:entries 6 :bytes 15} result))
      (is (= "rwxr-x---" (bfs/permissions out)))
      (is (= "rwxr-xr-x" (bfs/permissions (str out "/bin/tool"))))
      (is (= "rw-r--r--" (bfs/permissions (str out "/a.txt"))))
      (is (= "bin/tool" (str (fs/read-link (str out "/link")))))
      (is (= "#!/bin/sh\n" (slurp (str out "/link"))))
      (is (= "alpha" (slurp (str out "/hard"))))
      (is (= "rw-r--r--" (bfs/permissions (str out "/hard"))))
      (is (fs/directory? (str out "/empty")))
      (is (not-any? bfs/staged? (map str (fs/glob out "**" {:hidden true})))))))

(deftest unpack-strips-components
  (with-temp-dir [dir]
    (unpack-bytes! dir (t/archive {:name "./release/" :flag \5} {:name "./release/bin/x" :data "x"}) {:strip 2})
    (is (= "x" (slurp (str dir "/out/bin/x"))))
    (is (= ["bin"] (map (comp str fs/file-name) (fs/list-dir (str dir "/out")))))))

(deftest unpack-writes-sparse-files-with-their-holes
  (with-temp-dir [dir]
    (unpack-bytes! dir (t/archive (t/sparse "holes" 20000 [[0 "start"] [10000 "middle"]])))
    (let [^bytes bs (fs/read-all-bytes (str dir "/out/holes"))]
      (is (= 20000 (alength bs)))
      (is (= "start" (String. bs 0 5 "UTF-8")))
      (is (= "middle" (String. bs 10000 6 "UTF-8")))
      (is (every? zero? (concat (take 9995 (drop 5 bs)) (drop 10006 bs)))))))

(deftest a-regular-file-through-a-symlinked-parent-is-refused
  (with-temp-dir [dir]
    (let [outside (str dir "/outside")]
      (fs/create-dirs outside)
      (is (= ::bfs/through-symlink
             (refusal #(unpack-bytes! dir (t/archive {:name "link" :flag \2 :link "."}
                                                     {:name "link/planted" :data "x"})))))
      (testing "and through a link to a directory outside, made relative"
        (is (= ::tar/escapes
               (refusal #(unpack-bytes! dir (t/archive {:name "up" :flag \2 :link "../outside"}))))))
      (is (empty? (fs/list-dir outside)))
      (is (not (fs/exists? (str dir "/out/planted")))))))

(deftest a-hard-link-through-a-symlinked-parent-or-to-no-file-is-refused
  (with-temp-dir [dir]
    ;; l/secret is no path the archive held a file at, so the reader
    ;; refuses the link before unpack! would meet the symbolic link l
    (is (= ::tar/corrupt
           (refusal #(unpack-bytes! dir (t/archive {:name "d" :flag \5} {:name "d/secret" :data "s"}
                                                   {:name "l" :flag \2 :link "d"}
                                                   {:name "leak" :flag \1 :link "l/secret"})))))
    (fs/delete-tree (str dir "/out"))
    (is (= ::tar/corrupt (refusal #(unpack-bytes! dir (t/archive {:name "h" :flag \1 :link "missing"})))))
    (fs/delete-tree (str dir "/out"))
    (is (= ::tar/corrupt (refusal #(unpack-bytes! dir (t/archive {:name "s" :flag \2 :link "x"}
                                                                 {:name "h" :flag \1 :link "s"})))))))

(deftest hard-links-count-their-file-against-max-bytes
  (let [limit (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (select-keys (ex-data e) [:type :limit]))))
        too-large {:type ::tar/too-large :limit :max-bytes}]
    (is (= too-large (limit #(tar/entries (t/archive {:name "a" :data "abcd"}
                                                     {:name "h1" :flag \1 :link "a"}
                                                     {:name "h2" :flag \1 :link "a"})
                                          {:max-bytes 10}))))
    (is (= 3 (count (tar/entries (t/archive {:name "a" :data "abcd"}
                                            {:name "h1" :flag \1 :link "a"}
                                            {:name "h2" :flag \1 :link "a"})
                                 {:max-bytes 12}))))
    (testing "a link to a link counts the file the first one copied"
      (is (= too-large (limit #(tar/entries (t/archive {:name "a" :data "abcd"}
                                                       {:name "h1" :flag \1 :link "a"}
                                                       {:name "h2" :flag \1 :link "h1"})
                                            {:max-bytes 10})))))
    (testing "a link counts the file at its path when the link is read, not an earlier one"
      (is (= too-large (limit #(tar/entries (t/archive {:name "a" :data "a"}
                                                       {:name "a" :data "abcdefgh"}
                                                       {:name "h" :flag \1 :link "a"})
                                            {:max-bytes 16})))))
    (testing "a small archive of one file and ten links to it is refused at the default cap"
      (with-temp-dir [dir]
        (let [bomb (t/gzip (apply t/archive {:name "big" :data (byte-array (:max-entry-bytes tar/defaults))}
                                  (for [i (range 10)] {:name (str "link" i) :flag \1 :link "big"})))]
          (is (< (alength bomb) (* 64 1024)))
          (is (= too-large (limit #(unpack-bytes! dir bomb))))
          (is (<= (reduce + (map fs/size (filter fs/regular-file? (fs/glob (str dir "/out") "**"))))
                  (:max-bytes tar/defaults))))))))

(deftest hard-links-name-only-files-read-before-them
  (doseq [members [[{:name "h" :flag \1 :link "missing"}]
                   [{:name "h" :flag \1 :link "h"}]
                   [{:name "d/" :flag \5} {:name "h" :flag \1 :link "d"}]
                   [{:name "s" :flag \2 :link "x"} {:name "h" :flag \1 :link "s"}]
                   [{:name "a" :data "a"} {:name "a" :flag \5} {:name "h" :flag \1 :link "a"}]
                   [{:name "a" :data "a"} {:name "a" :flag \2 :link "x"} {:name "h" :flag \1 :link "a"}]]]
    (testing (pr-str members)
      (is (= ::tar/corrupt (refusal #(tar/entries (apply t/archive members)))))))
  (testing "a file that was in dest before the unpack"
    (with-temp-dir [dir]
      (fs/create-dirs (str dir "/out"))
      (spit (str dir "/out/secret.txt") "pre-existing secret\n")
      (is (= ::tar/corrupt (refusal #(unpack-bytes! dir (t/archive {:name "public/copy.txt" :flag \1
                                                                    :link "secret.txt"})))))
      (is (not (fs/exists? (str dir "/out/public/copy.txt")))))))

(deftest a-hard-link-copies-no-more-than-its-file-was-counted-at
  (with-temp-dir [dir]
    (let [out (str dir "/out")
          archive (t/archive {:name "a" :data "a"} {:name "A" :data "abcdefgh"} {:name "h" :flag \1 :link "a"})]
      (fs/create-dirs out)
      (spit (str out "/probe") "")
      (if (fs/exists? (str out "/PROBE"))
        (testing "where the file system folds case, A replaces a, and the link to a is refused"
          (is (= ::tar/corrupt (refusal #(unpack-bytes! dir archive))))
          (is (not (fs/exists? (str out "/h")))))
        (testing "where it does not, a and A are two files"
          (is (= {:entries 3 :bytes 9} (unpack-bytes! dir archive)))
          (is (= "a" (slurp (str out "/h")))))))))

(deftest a-later-member-replaces-an-earlier-one-without-following-it
  (with-temp-dir [dir]
    (let [victim (str dir "/victim")]
      (spit victim "keep")
      (fs/create-dirs (str dir "/out"))
      (fs/create-sym-link (str dir "/out/f") victim)
      (fs/write-bytes (str dir "/a.tar") (t/archive {:name "f" :data "new"}
                                                    {:name "g" :flag \2 :link "f"}
                                                    {:name "g" :data "file over link"}
                                                    {:name "h" :data "file"}
                                                    {:name "h" :flag \5}))
      (tar/unpack! (str dir "/a.tar") (str dir "/out"))
      (is (= "keep" (slurp victim)))
      (is (= "new" (slurp (str dir "/out/f"))))
      (is (not (fs/sym-link? (str dir "/out/g"))))
      (is (= "file over link" (slurp (str dir "/out/g"))))
      (is (fs/directory? (str dir "/out/h"))))))

(deftest without-descriptors-the-members-get-exactly-their-mode
  ;; As GraalVM's macOS archive under umask 022: group-writable
  ;; directories holding group-writable files and tools, on a system
  ;; without /proc/self/fd.
  (with-temp-dir [dir]
    (let [archive (t/archive {:name "r/" :flag \5 :mode 0775}
                             {:name "r/lib/" :flag \5 :mode 0775}
                             {:name "r/lib/shared" :data "s" :mode 0664}
                             {:name "r/lib/bin/tool" :data "#!/bin/sh\n" :mode 0775}
                             {:name "r/own" :data "o" :mode 0600}
                             {:name "r/hard" :flag \1 :link "r/lib/shared"})
          told (atom [])
          out (str dir "/out/r")]
      (with-redefs-fn {#'briko.fs/descriptor-dir (str dir "/no-proc/self/fd")}
        (fn []
          (unpack-bytes! dir archive {:on-narrowed #(swap! told conj %)})))
      (is (= "rwxrwxr-x" (bfs/permissions (str out "/lib"))))
      (is (= "rw-rw-r--" (bfs/permissions (str out "/lib/shared"))))
      (is (= "rwxrwxr-x" (bfs/permissions (str out "/lib/bin/tool"))))
      (is (= "rw-------" (bfs/permissions (str out "/own"))))
      (is (= "rw-rw-r--" (bfs/permissions (str out "/hard"))))
      (is (= "s" (slurp (str out "/lib/shared"))))
      (is (= [] @told) "nothing was narrowed")
      (is (not-any? bfs/staged? (map str (fs/glob (str dir "/out") "**" {:hidden true})))))))

(deftest without-a-safe-restore-on-narrowed-keeps-the-umask-mode-of-members
  ;; As on macOS with every directory on the way open to other users:
  ;; nowhere to add back safely what the umask removed.
  (with-temp-dir [dir]
    (let [archive (t/archive {:name "r/shared" :data "s" :mode 0664}
                             {:name "r/bin/tool" :data "#!/bin/sh\n" :mode 0775}
                             {:name "r/own" :data "o" :mode 0600}
                             {:name "r/hard" :flag \1 :link "r/shared"})
          told (atom [])
          out (str (fs/real-path dir) "/out/r")]
      (with-redefs-fn {#'briko.fs/descriptor-dir (str dir "/no-proc/self/fd")
                       #'briko.fs/staging-dir (constantly nil)}
        (fn []
          (testing "without :on-narrowed the member is refused"
            (is (= ::bfs/not-posix (refusal #(unpack-bytes! dir archive)))))
          (fs/delete-tree (str dir "/out"))
          (is (= {:entries 4 :bytes 12} (unpack-bytes! dir archive {:on-narrowed #(swap! told conj %)})))))
      (let [shared (bfs/permissions (str out "/shared"))
            tool (bfs/permissions (str out "/bin/tool"))]
        (is (not= "rw-rw-r--" shared) "the umask removes group write, as 022 and 077 do")
        (is (= "rw-" (subs shared 0 3)))
        (is (= "rwx" (subs tool 0 3)) "the owner can still run the tool")
        (is (= "rw-------" (bfs/permissions (str out "/own"))))
        (is (= shared (bfs/permissions (str out "/hard"))) "the hard link copies the mode its file got")
        (is (= [{:file (str out "/shared") :requested "rw-rw-r--" :granted shared}
                {:file (str out "/bin/tool") :requested "rwxrwxr-x" :granted tool}]
               @told))
        (is (not-any? bfs/staged? (map str (fs/glob out "**" {:hidden true}))))))))

(deftest unpack-checks-its-arguments
  (with-temp-dir [dir]
    (fs/write-bytes (str dir "/a.tar") (t/archive {:name "x"}))
    (is (= ::tar/invalid-input (refusal #(tar/unpack! (str dir "/none.tar") dir))))
    (is (= ::tar/invalid-input (refusal #(tar/unpack! (str dir "/a.tar") (str dir "/none")))))
    (is (= ::tar/invalid-input (refusal #(tar/unpack! nil dir))))
    (is (= ::tar/invalid-options (refusal #(tar/unpack! (str dir "/a.tar") dir {:strip "1"}))))
    (is (= ::tar/invalid-options (refusal #(tar/unpack! (str dir "/a.tar") dir {:on-narrowed :warn}))))))

(deftest readable-recognises-tar-archives
  (with-temp-dir [dir]
    (let [plain (str dir "/a.tar")
          gz (str dir "/a.tar.gz")
          junk (str dir "/junk")
          empty-tar (str dir "/empty.tar")]
      (fs/write-bytes plain (t/archive {:name "x"}))
      (fs/write-bytes gz (t/gzip (t/archive {:name "x"})))
      (spit junk (str/join (repeat 100 "not an archive ")))
      (fs/write-bytes empty-tar t/end-marker)
      (is (tar/readable? plain))
      (is (tar/readable? gz))
      (is (not (tar/readable? junk)))
      (is (not (tar/readable? empty-tar)))
      (is (not (tar/readable? (str dir "/missing"))))
      (is (not (tar/readable? nil))))))

(defn- raw-pax
  "A pax extended header of one record whose value is the bytes v, its
   length written in two digits."
  [k ^bytes v]
  (let [body (t/concat-bytes [(t/utf-8 (str " " k "=")) v (t/utf-8 "\n")])]
    (t/member {:name "PaxHeaders/x" :flag \x
               :data (t/concat-bytes [(t/utf-8 (str (+ 2 (alength body)))) body])})))

(deftest a-name-that-is-not-utf-8-is-refused
  (let [bad (byte-array (map unchecked-byte [0x61 0xff]))]
    (testing "in the header's name, prefix and link fields"
      (is (= ::tar/corrupt (refusal #(summary (t/archive {:name bad :data "x"})))))
      (is (= ::tar/corrupt (refusal #(summary (t/archive {:name "n" :prefix bad :data "x"})))))
      (is (= ::tar/corrupt (refusal #(summary (t/archive {:name "s" :flag \2 :link bad}))))))
    (testing "in a GNU long name"
      (is (= ::tar/corrupt
             (refusal #(summary (t/archive (t/member {:name "././@LongLink" :flag \L :format :gnu
                                                      :data (t/concat-bytes [bad (byte-array 1)])})
                                           {:name "x" :data "y" :format :gnu}))))))
    (testing "in a pax path or linkpath"
      (is (= ::tar/corrupt (refusal #(summary (t/archive (raw-pax "path" bad) {:name "x" :data "y"})))))
      (is (= ::tar/corrupt (refusal #(summary (t/archive (raw-pax "linkpath" bad) {:name "s" :flag \2 :link "t"}))))))
    (testing "two names differing only in bytes that are not UTF-8 cannot arrive as one"
      (is (= ::tar/corrupt
             (refusal #(summary (t/archive {:name (byte-array (map unchecked-byte [0x61 0xfe])) :data "1"}
                                           {:name bad :data "2"}))))))))

(deftest a-field-a-record-replaces-may-hold-any-bytes
  ;; GNU tar cuts a long non-ASCII name into the 100-byte field wherever
  ;; the bytes end, here inside the two bytes of a u-umlaut
  (let [cut (byte-array (map unchecked-byte [0x61 0xc3]))
        name "a/\u00fcbersicht"]
    (testing "a pax path"
      (is (= [[name :file "y"]]
             (summary (t/archive (t/pax {"path" name}) {:name cut :data "y"})))))
    (testing "a pax linkpath"
      (is (= [["s" :symlink "t\u00fc"]]
             (summary (t/archive (t/pax {"linkpath" "t\u00fc"}) {:name "s" :flag \2 :link cut})))))
    (testing "a GNU long name"
      (is (= [[name :file "y"]]
             (summary (t/archive (t/member {:name "././@LongLink" :flag \L :format :gnu
                                            :data (t/concat-bytes [(t/utf-8 name) (byte-array 1)])})
                                 {:name cut :data "y" :format :gnu})))))
    (testing "a link field nothing reads"
      (is (= [["f" :file "y"]] (summary (t/archive {:name "f" :link cut :data "y"})))))))

(deftest a-pax-value-other-than-a-name-may-hold-any-bytes
  (is (= [["x" :file "y"]]
         (summary (t/archive (raw-pax "SCHILY.xattr.user.x" (byte-array (map unchecked-byte [0xff 0x00 0x80])))
                             {:name "x" :data "y"})))))

(deftest a-long-non-ascii-name-from-gnu-tar-unpacks
  (if-not (fs/which "tar")
    (println "SKIPPED a-long-non-ascii-name-from-gnu-tar-unpacks: no tar on PATH")
    (let [dir (str (fs/create-temp-dir {:prefix "briko-tar-gnu-"}))]
      (try
        (let [name (str "release/" (str/join "/" (repeat 8 "übersicht-über-alles")) "/datei.txt")
              file (str dir "/pax.tar")]
          (fs/create-dirs (fs/parent (fs/path dir "src" name)))
          (spit (str (fs/path dir "src" name)) "inhalt\n")
          (let [{:keys [exit err]} (process/shell {:out :string :err :string :continue true}
                                                  "tar" "--create" "--format=pax" "--file" file
                                                  "--directory" (str dir "/src") "release")]
            (is (zero? exit) err))
          (is (= [[name :file "inhalt\n"]]
                 (filterv #(= :file (second %)) (summary (fs/read-all-bytes file))))))
        (finally (fs/delete-tree dir))))))

(deftest sizes-that-overflow-the-running-total-are-too-large
  (let [big (doto (byte-array 12)
              (aset-byte 0 (unchecked-byte 0x80))
              (aset-byte 4 (byte 0x7f)))
        _ (doseq [i (range 5 12)] (aset-byte big i (unchecked-byte 0xff)))]
    (testing "a member's size after an earlier member"
      (is (= ::tar/too-large (refusal #(tar/entries (t/archive {:name "a" :data "x"}
                                                               (t/header {:name "b" :size-field big})))))))
    (testing "a sparse member's full size after an earlier member"
      (let [member (t/sparse "holes" 10 [[0 "x"]])
            head (java.util.Arrays/copyOf member 512)]
        (System/arraycopy big 0 head 483 12)
        (System/arraycopy (t/checksum! head) 0 member 0 512)
        (is (= ::tar/too-large (refusal #(tar/entries (t/archive {:name "a" :data "x"} member)))))))))

(deftest an-archive-that-is-no-valid-name-or-a-directory-is-refused-as-invalid-input
  (with-temp-dir [dir]
    (let [out (str dir "/out")]
      (fs/create-dir out)
      (doseq [archive ["/tmp/briko-a\u0000b" (java.io.File. "/tmp/briko-a\u0000b") dir]]
        (testing (pr-str (str archive))
          (is (= ::tar/invalid-input (refusal #(tar/unpack! archive out))))
          (is (not (str/includes? (str (try (tar/unpack! archive out) (catch Exception e (ex-message e)))) "\u0000")))
          (is (false? (tar/readable? archive)))))
      (is (empty? (fs/list-dir out)))
      (is (false? (tar/readable? nil)))
      (testing "a destination that is no valid name"
        (let [archive (str dir "/a.tar")]
          (fs/write-bytes archive (t/archive {:name "a" :data "x"}))
          (is (= ::tar/invalid-input (refusal #(tar/unpack! archive "/tmp/briko-a\u0000b")))))))))

(deftest unpack-reads-a-fifo
  (with-temp-dir [dir]
    (let [fifo (str dir "/a.tar")
          out (str dir "/out")]
      (fs/create-dir out)
      (if (try (zero? (.waitFor (.start (ProcessBuilder. ^java.util.List (vec ["mkfifo" fifo]))))) (catch Exception _ false))
        (let [writer (future (with-open [o (java.io.FileOutputStream. fifo)]
                               (.write o ^bytes (t/archive {:name "a" :data "through a fifo"}))))]
          (is (= 1 (:entries (tar/unpack! fifo out))))
          @writer
          (is (= "through a fifo" (slurp (str out "/a")))))
        (println "SKIPPED a FIFO archive: mkfifo is missing")))))
