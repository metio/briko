;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.fs-within-test
  (:require [babashka.fs :as fs]
            [briko.fs :as bfs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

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
  `(let [~sym (str (fs/create-temp-dir {:prefix "briko-fs-within-"}))]
     (try (let [res# (do ~@body)] res#) (finally (fs/delete-tree ~sym)))))

;; relative-parts and relative-path

(deftest relative-parts-drops-empty-and-dot-components
  (is (= ["a" "b"] (bfs/relative-parts "./a//b/")))
  (is (= ["a" "b.c" "..d" "e.."] (bfs/relative-parts "a/./b.c/..d/e..")))
  (is (= [] (bfs/relative-parts "./")))
  (is (= [] (bfs/relative-parts "")))
  (is (= ["über" "a b"] (bfs/relative-parts "über/a b")))
  (is (= "a/b" (bfs/relative-path "./a//b/"))))

(deftest relative-parts-refuses-what-leaves-the-root
  (doseq [name ["/etc/passwd" "//x" "../x" "a/../../x" "a/.." ".." "a/b\u0000c" "\u0000"]]
    (testing (pr-str name)
      (is (= ::bfs/escapes (refusal #(bfs/relative-parts name))))
      (is (= ::bfs/escapes (refusal #(bfs/relative-path name)))))))

(deftest relative-path-refuses-the-root-itself-and-non-strings
  (is (= ::bfs/invalid-input (refusal #(bfs/relative-path "./"))))
  (is (= ::bfs/invalid-input (refusal #(bfs/relative-path ""))))
  (doseq [not-a-string [nil 'a 42]]
    (is (= ::bfs/invalid-input (refusal #(bfs/relative-parts not-a-string))))))

(def ^:private component
  (gen/elements ["a" "b" "." ".." "" "über" "x.y" "..z" "/"]))

(deftest every-accepted-name-stays-below-the-root
  (holds? 2000
          (prop/for-all [parts (gen/vector component 0 8)
                         lead (gen/elements ["" "/" "./"])]
            (let [name (str lead (str/join "/" parts))
                  outcome (try (bfs/relative-parts name) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]
              (if (vector? outcome)
                (let [root (fs/path "/r")
                      joined (.normalize (.resolve root ^String (str/join "/" (cons "." outcome))))]
                  (and (not (str/starts-with? name "/"))
                       (not-any? #{".." "." ""} outcome)
                       #_{:splint/disable [style/prefer-clj-string]} (.startsWith joined root)))
                (and (= ::bfs/escapes outcome)
                     (or (str/starts-with? name "/") (some #{".."} (str/split name #"/")))))))))

;; resolve-within and create-parents-within!

(deftest resolve-within-names-the-file-below-the-real-root
  (with-temp-dir [dir]
    (let [real (str (fs/real-path dir))]
      (fs/create-dirs (str dir "/a/b"))
      (is (= (str real "/a/b/f") (bfs/resolve-within dir "./a//b/f")))
      (is (= (str real "/missing/deeper/f") (bfs/resolve-within dir "missing/deeper/f")))
      (testing "the root itself may be reached through a link"
        (fs/create-sym-link (str dir "/via") real)
        (is (= (str real "/a/b/f") (bfs/resolve-within (str dir "/via") "a/b/f"))))
      (testing "the file at the end is not checked"
        (fs/create-sym-link (str dir "/a/b/l") "/etc/passwd")
        (is (= (str real "/a/b/l") (bfs/resolve-within dir "a/b/l")))))))

(deftest resolve-within-refuses-a-symlinked-directory-on-the-way
  (with-temp-dir [dir]
    (let [outside (str dir "/outside")
          root (str dir "/root")]
      (fs/create-dirs outside)
      (fs/create-dirs (str root "/inner"))
      (fs/create-sym-link (str root "/out") outside)
      (fs/create-sym-link (str root "/in") "inner")
      (is (= ::bfs/through-symlink (refusal #(bfs/resolve-within root "out/f"))))
      (is (= ::bfs/through-symlink (refusal #(bfs/create-parents-within! root "out/new/f"))))
      (testing "a link to a directory inside the root is refused as well"
        (is (= ::bfs/through-symlink (refusal #(bfs/resolve-within root "in/f")))))
      (is (empty? (fs/list-dir outside))))))

(deftest resolve-within-refuses-a-file-on-the-way-and-a-missing-root
  (with-temp-dir [dir]
    (spit (str dir "/file") "x")
    (is (= ::bfs/no-directory (refusal #(bfs/resolve-within dir "file/f"))))
    (is (= ::bfs/no-directory (refusal #(bfs/resolve-within (str dir "/none") "f"))))
    (is (= ::bfs/no-directory (refusal #(bfs/resolve-within (str dir "/file") "f"))))
    (is (= ::bfs/escapes (refusal #(bfs/resolve-within dir "../f"))))
    (is (= ::bfs/invalid-input (refusal #(bfs/resolve-within dir "."))))
    (is (= ::bfs/invalid-input (refusal #(bfs/resolve-within nil "f"))))))

(deftest create-parents-within-creates-the-missing-directories
  (with-temp-dir [dir]
    (let [real (str (fs/real-path dir))]
      (is (= (str real "/a/b/c/f") (bfs/create-parents-within! dir "a/b/c/f")))
      (is (fs/directory? (str dir "/a/b/c")))
      (is (not (fs/exists? (str dir "/a/b/c/f"))))
      (testing "existing directories are entered"
        (is (= (str real "/a/b/g") (bfs/create-parents-within! dir "a/b/g"))))
      (testing "a file at the root level needs nothing created"
        (is (= (str real "/top") (bfs/create-parents-within! dir "top")))))))

(deftest create-parents-within-stops-at-the-first-link
  (with-temp-dir [dir]
    (let [outside (str dir "/outside")
          root (str dir "/root")]
      (fs/create-dirs outside)
      (fs/create-dirs (str root "/a"))
      (fs/create-sym-link (str root "/a/b") outside)
      (is (= ::bfs/through-symlink (refusal #(bfs/create-parents-within! root "a/b/c/d/f"))))
      (is (empty? (fs/list-dir outside))))))

(deftest create-parents-within-refuses-a-file-in-the-way
  (with-temp-dir [dir]
    (spit (str dir "/a") "x")
    (is (= ::bfs/no-directory (refusal #(bfs/create-parents-within! dir "a/b/f"))))
    (is (= "x" (slurp (str dir "/a"))))))

(deftest link-within-admits-targets-that-stay-below-the-root
  (doseq [[at target ok?] [["l" "x" true]
                           ["l" "." true]
                           ["l" "./x/./y" true]
                           ["a/l" ".." true]
                           ["a/l" "../b" true]
                           ["a/b/l" "../../x/y" true]
                           ["a/b/l" "x/" true]
                           ["./a//l" ".." true]
                           ["l" ".." false]
                           ["a/l" "../.." false]
                           ["a/b/l" "../../../x" false]
                           ["l" "/etc/passwd" false]
                           ["a/l" "/" false]
                           ["l" "" false]
                           ["a/l" "b/../../x" false]
                           ["a/l" "s/.." false]
                           ["a/l" "../b/../c" false]
                           ["l" "a\u0000b" false]]]
    (testing (str at " -> " target)
      (is (= ok? (bfs/link-within? at target)))))
  (testing "anything but two strings"
    (is (false? (bfs/link-within? nil "x")))
    (is (false? (bfs/link-within? "l" nil)))
    (is (false? (bfs/link-within? "l" (fs/path "x"))))))

(defn- lexical-depths
  "The depth below the root of every point the target passes through when
   resolved lexically from the directory of the link at path, the link's
   own directory first."
  [path target]
  (let [dir-depth (dec (count (remove #(or (= "" %) (= "." %)) (str/split path #"/"))))]
    (reductions (fn [depth part]
                  (case part
                    ("" ".") depth
                    ".." (dec depth)
                    (inc depth)))
                dir-depth (str/split target #"/"))))

(deftest a-link-within-never-climbs-above-the-root
  (holds? 500
          (prop/for-all [path (gen/fmap #(str/join "/" %) (gen/vector (gen/elements ["a" "b" "." ""]) 1 5))
                         target (gen/fmap #(str/join "/" %) (gen/vector (gen/elements [".." "." "a" "b" ""]) 1 6))]
            (or (not (bfs/link-within? path target))
                (every? #(>= (long %) 0) (lexical-depths path target))))))

(deftest a-link-within-holds-no-dotdot-after-a-name
  (holds? 300
          (prop/for-all [lead (gen/vector (gen/return "..") 0 3)
                         names (gen/vector (gen/elements ["a" "b"]) 1 3)
                         tail (gen/vector (gen/elements [".." "a"]) 0 3)]
            (let [target (str/join "/" (concat lead names [".."] tail))]
              (not (bfs/link-within? "d1/d2/d3/d4/l" target))))))
