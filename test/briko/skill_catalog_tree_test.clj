;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.skill-catalog-tree-test
  (:require [babashka.fs :as fs]
            [briko.edn :as edn]
            [briko.fs.fake :as fake]
            [briko.skill-catalog :as catalog]
            [briko.skill-catalog.tree :as tree]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.nio.file Files Path)
           (java.nio.file.attribute FileAttribute)))

(defn- in-temp-dir
  "Calls f with a fresh directory as a string and deletes it after."
  [f]
  (let [dir (str (fs/canonicalize (fs/create-temp-dir {:prefix "briko-skill-tree-test-"})))]
    (try (f dir) (finally (fs/delete-tree dir)))))

(defn- refusal
  "The :type of the ex-info (f) throws, or nil when it returns."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- write!
  "Writes text to the file rel below dir, creating its directories."
  [dir rel text]
  (let [p (fs/path dir rel)]
    (fs/create-dirs (fs/parent p))
    (spit (str p) text)
    (str p)))

(defn- link!
  "Creates a symbolic link at rel below dir pointing at target."
  [dir rel target]
  (Files/createSymbolicLink ^Path (fs/path dir rel) ^Path (fs/path target) (make-array FileAttribute 0)))

(defn- skill-md [n]
  (str "---\nname: " n "\ndescription: Does a thing. Use when asked.\n---\n\n# " n "\n"))

(defn- demo-skills!
  "A skills directory below dir with the skills demo and other."
  [dir]
  (let [skills (str (fs/path dir "skills"))]
    (write! skills "demo/SKILL.md" (skill-md "demo"))
    (write! skills "demo/references/b.md" "b")
    (write! skills "demo/references/a.md" "a")
    (write! skills "demo/bin/run" "#!/bin/sh\n")
    (fs/create-dirs (fs/path skills "demo" "empty"))
    (write! skills "other/SKILL.md" (skill-md "other"))
    skills))

(defn- utf8 [^bytes bs] (String. bs "UTF-8"))

;; Listing

(deftest tree-lists-every-file-sorted-with-slashes
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)]
       (is (= ["SKILL.md" "bin/run" "references/a.md" "references/b.md"]
              (tree/tree (str (fs/path skills "demo")))))
       (testing "a File and a Path name the same directory"
         (is (= (tree/tree (str (fs/path skills "demo")))
                (tree/tree (fs/file skills "demo"))
                (tree/tree (fs/path skills "demo")))))
       (is (= {"demo" ["SKILL.md" "bin/run" "references/a.md" "references/b.md"]
               "other" ["SKILL.md"]}
              (tree/skills skills)))
       (is (= ["demo" "other"] (keys (tree/skills skills))))))))

(deftest a-symbolic-link-anywhere-is-refused
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           outside (write! dir "outside/secret" "secret")]
       (testing "a link to a file outside the skill"
         (link! skills "demo/references/passwd" outside)
         (is (= ::tree/symbolic-link (refusal #(tree/tree (fs/path skills "demo")))))
         (is (= ::tree/symbolic-link (refusal #(tree/stage! skills (str (fs/path dir "classes")) "s"))))
         (fs/delete (fs/path skills "demo/references/passwd")))
       (testing "a link to a file inside the skill"
         (link! skills "demo/again.md" (fs/path skills "demo/SKILL.md"))
         (is (= ::tree/symbolic-link (refusal #(tree/skills skills))))
         (fs/delete (fs/path skills "demo/again.md")))
       (testing "a link to a directory"
         (link! skills "demo/linked" (fs/parent outside))
         (is (= ::tree/symbolic-link (refusal #(tree/skills skills))))
         (fs/delete (fs/path skills "demo/linked")))
       (testing "a dangling link"
         (link! skills "demo/dangling" (fs/path dir "nothing"))
         (is (= ::tree/symbolic-link (refusal #(tree/tree (fs/path skills "demo")))))
         (fs/delete (fs/path skills "demo/dangling")))
       (testing "a skill directory that is itself a link"
         (let [elsewhere (str (fs/path dir "elsewhere"))]
           (fs/create-dirs elsewhere)
           (link! elsewhere "demo" (fs/path skills "demo"))
           (is (= ::tree/symbolic-link (refusal #(tree/skills elsewhere))))
           (is (= ::tree/symbolic-link (refusal #(tree/tree (fs/path elsewhere "demo")))))))
       (testing "a skills directory that is itself a link"
         (link! dir "linked-skills" skills)
         (is (= ::tree/symbolic-link (refusal #(tree/skills (fs/path dir "linked-skills"))))))
       (is (= ["demo" "other"] (keys (tree/skills skills))) "the tree lists again once the links are gone")))))

(deftest a-name-a-skill-may-not-serve-is-refused
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)]
       (doseq [bad ["references/a b.md" "references/\u00e4.md" "x:y" "back\\slash" "tab\tname" "new\nline"]]
         (testing (pr-str bad)
           (let [f (write! skills (str "demo/" bad) "x")]
             (is (= ::tree/unsafe-name (refusal #(tree/tree (fs/path skills "demo")))))
             (fs/delete f))))
       (testing "the message shows a hidden code point escaped"
         (let [f (write! skills "demo/esc\u001b[31m" "x")]
           (try (tree/tree (fs/path skills "demo"))
                (catch clojure.lang.ExceptionInfo e
                  (is (not (str/includes? (ex-message e) "\u001b")))))
           (fs/delete f)))
       (is (= 4 (count (tree/tree (fs/path skills "demo")))))))))

(deftest anything-but-a-file-or-a-directory-is-refused
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           fifo (str (fs/path skills "demo" "pipe"))
           p (.start (ProcessBuilder. ^java.util.List (vec ["mkfifo" fifo])))]
       (is (zero? (.waitFor p)))
       (is (= ::tree/not-a-regular-file (refusal #(tree/tree (fs/path skills "demo")))))))))

(deftest the-skills-directory-holds-only-skills
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)]
       (testing "a directory without SKILL.md"
         (write! skills "third/README.md" "x")
         (is (= ::tree/not-a-skill (refusal #(tree/skills skills))))
         (fs/delete-tree (fs/path skills "third")))
       (testing "a directory whose name is no skill name"
         (doseq [n ["Demo" "a_b" "-a" "a--b" ".hidden"]]
           (write! skills (str n "/SKILL.md") (skill-md "x"))
           (is (= ::tree/unsafe-name (refusal #(tree/skills skills))) n)
           (fs/delete-tree (fs/path skills n))))
       (testing "a regular file"
         (write! skills "README.md" "x")
         (is (= ::tree/unsafe-name (refusal #(tree/skills skills))))
         (fs/delete (fs/path skills "README.md")))
       (testing "a file whose name is a skill name"
         (write! skills "readme" "x")
         (is (= ::tree/not-a-directory (refusal #(tree/skills skills))))
         (fs/delete (fs/path skills "readme")))
       (testing "missing directories"
         (is (= ::tree/not-a-directory (refusal #(tree/skills (fs/path dir "missing")))))
         (is (= ::tree/not-a-directory (refusal #(tree/tree (fs/path dir "missing"))))))
       (is (= 2 (count (tree/skills skills))))))))

(deftest the-bounds-hold
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)]
       (testing ":max-entries counts files and directories together"
         ;; demo holds SKILL.md, bin, bin/run, empty, references and two files: 7 entries
         (is (= 4 (count (tree/tree (fs/path skills "demo") {:max-entries 7}))))
         (is (= ::tree/too-many (refusal #(tree/tree (fs/path skills "demo") {:max-entries 6})))))
       (testing ":max-depth counts the segments of a path"
         (write! skills "demo/a/b/c.md" "c")
         (is (= 5 (count (tree/tree (fs/path skills "demo") {:max-depth 3}))))
         (is (= ::tree/too-deep (refusal #(tree/tree (fs/path skills "demo") {:max-depth 2}))))
         (fs/delete-tree (fs/path skills "demo/a")))
       (testing ":max-skills"
         (is (= 2 (count (tree/skills skills {:max-skills 2}))))
         (is (= ::tree/too-many (refusal #(tree/skills skills {:max-skills 1})))))
       (testing ":max-file-bytes"
         (is (= "a" (utf8 (get-in (tree/read-tree skills {:max-file-bytes 200}) ["demo" "references/a.md"])))))
       (is (= ::tree/too-large (refusal #(tree/read-tree skills {:max-file-bytes 3}))))
       (testing "an empty directory tree is still bounded"
         (fs/create-dirs (fs/path skills "demo" "d1" "d2" "d3" "d4" "d5" "d6" "d7" "d8" "d9"))
         (is (= ::tree/too-deep (refusal #(tree/tree (fs/path skills "demo"))))))))))

(deftest options-are-checked
  (doseq [opts [{:max-entries 0} {:max-depth -1} {:max-skills 1.5} {:max-file-bytes nil} {:max-files 3} [] "x"]]
    (is (= ::tree/invalid-arguments (refusal #(tree/tree "/nonexistent" opts))) (pr-str opts)))
  (doseq [d [nil "" "  " 7]]
    (is (= ::tree/invalid-arguments (refusal #(tree/tree d))) (pr-str d))))

;; Reading the tree

(deftest read-tree-builds-a-catalog
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           files (tree/read-tree skills)]
       (is (= {"demo" ["SKILL.md" "bin/run" "references/a.md" "references/b.md"] "other" ["SKILL.md"]}
              (update-vals files (comp vec keys))))
       (is (= "b" (utf8 (get-in files ["demo" "references/b.md"]))))
       (is (some? (catalog/catalog files {:max-files 16 :max-file-bytes 1000 :max-skill-bytes 4000})))))))

;; Staging

(deftest stage-copies-and-indexes-and-reads-back
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           classes (str (fs/path dir "classes"))
           _ (fs/create-dirs classes)
           index (tree/stage! skills classes "demo-skills")
           reader (fn [rp] (let [f (fs/file classes rp)] (when (fs/regular-file? f) (fs/read-all-bytes f))))]
       (is (= {:skills (tree/skills skills)} index))
       (is (= (tree/index-text index) (slurp (fs/file classes "demo-skills" "index.edn"))))
       (is (= "a" (slurp (fs/file classes "demo-skills" "demo" "references" "a.md"))))
       (is (= index (tree/read-staged-index "demo-skills" reader)))
       (is (= (update-vals (tree/read-tree skills) #(update-vals % utf8))
              (update-vals (tree/read-staged index "demo-skills" reader) #(update-vals % utf8))))
       (testing "a resource root without an index reads as nil"
         (is (nil? (tree/read-staged-index "other-skills" reader))))
       (testing "a file the index names but the class path lacks"
         (fs/delete (fs/path classes "demo-skills" "demo" "bin" "run"))
         (is (= ::tree/missing (refusal #(tree/read-staged index "demo-skills" reader)))))))))

(deftest the-index-text-is-the-same-whatever-the-caller-binds
  (let [index {:skills {"zeta" ["b" "SKILL.md" "a/c"] "alpha" ["SKILL.md"]}}
        plain (tree/index-text index)]
    (is (= "{:skills {\"alpha\" [\"SKILL.md\"], \"zeta\" [\"SKILL.md\" \"a/c\" \"b\"]}}" plain))
    (is (= plain (binding [*print-length* 1 *print-level* 1 *print-namespace-maps* true] (tree/index-text index))))))

(deftest stage-refuses-a-link-below-the-class-directory
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           classes (str (fs/path dir "classes"))
           outside (str (fs/path dir "outside"))]
       (fs/create-dirs classes)
       (fs/create-dirs outside)
       (link! classes "demo-skills" outside)
       (is (= :briko.fs/through-symlink (refusal #(tree/stage! skills classes "demo-skills"))))
       (is (empty? (fs/list-dir outside)))))))

(deftest stage-takes-the-file-ops-of-briko-fs
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           classes (str (fs/path dir "classes"))
           ops (fake/failing :move 2)]
       (fs/create-dirs classes)
       (is (= :briko.fs/failed (refusal #(tree/stage! skills classes "s" {:ops ops}))))
       (is (= 2 (count (filter #{:move} (map first (fake/steps ops))))))
       (is (not (fs/exists? (fs/path classes "s" "index.edn"))) "no index names a partial stage")))))

(deftest stage-checks-the-resource-root
  (doseq [root ["" "/abs" "../up" "a//b" "a b" nil]]
    (is (= ::tree/invalid-arguments (refusal #(tree/stage! "/nonexistent" "/nonexistent" root))) (pr-str root))
    (is (= ::tree/invalid-arguments (refusal #(tree/read-staged {:skills {}} root (constantly nil)))) (pr-str root))))

;; The index

(deftest read-index-refuses-what-stage-could-not-have-written
  (doseq [bad [{:skills {"demo" ["../etc/passwd" "SKILL.md"]}}
               {:skills {"demo" ["/etc/passwd" "SKILL.md"]}}
               {:skills {"demo" ["a//b" "SKILL.md"]}}
               {:skills {"demo" ["a/" "SKILL.md"]}}
               {:skills {"demo" ["./SKILL.md"]}}
               {:skills {"demo" ["a b.md" "SKILL.md"]}}
               {:skills {"../x" ["SKILL.md"]}}
               {:skills {"Demo" ["SKILL.md"]}}
               {:skills {:demo ["SKILL.md"]}}
               {:skills {"demo" ["README.md"]}}
               {:skills {"demo" ["SKILL.md" "SKILL.md"]}}
               {:skills {"demo" '("SKILL.md")}}
               {:skills {"demo" #{"SKILL.md"}}}
               {:skills {"demo" [:SKILL.md]}}
               {:skills ["demo"]}
               {:skills {} :extra 1}
               {}
               []]]
    (is (= ::tree/invalid-index (refusal #(tree/read-index (edn/write-string bad)))) (pr-str bad))
    (is (= ::tree/invalid-index (refusal #(tree/read-staged bad "s" (constantly (byte-array 0))))) (pr-str bad))))

(deftest read-index-refuses-text-that-is-no-index
  (doseq [text ["" "{:skills" "#=(eval 1)" "#inst \"2026-01-01\"" "{:skills {}} {:skills {}}"
                (str (str/join (repeat 10 "[")) (str/join (repeat 10 "]")))]]
    (is (= ::tree/invalid-index (refusal #(tree/read-index text))) (pr-str text)))
  (is (= ::tree/invalid-index (refusal #(tree/read-index (byte-array (map unchecked-byte [0x7b 0xff 0x7d]))))))
  (doseq [x [nil 1 {:skills {}}]]
    (is (= ::tree/invalid-arguments (refusal #(tree/read-index x))) (pr-str x))))

(deftest read-index-holds-its-bounds
  (let [big {:skills (into {} (for [i (range 3)] [(str "s" i) ["SKILL.md" "a/b/c"]]))}
        text (edn/write-string big)]
    (is (= {:skills (into (sorted-map) (:skills big))} (tree/read-index text)))
    (is (= ::tree/too-large (refusal #(tree/read-index text {:max-index-bytes 20}))))
    (is (= ::tree/too-large (refusal #(tree/read-index (.getBytes ^String text "UTF-8") {:max-index-bytes 20}))))
    (is (= ::tree/invalid-index (refusal #(tree/read-index text {:max-skills 2}))))
    (is (= ::tree/invalid-index (refusal #(tree/read-index text {:max-entries 1}))))
    (is (= ::tree/invalid-index (refusal #(tree/read-index text {:max-depth 2}))))))

(deftest read-index-sorts-what-it-reads
  (is (= {:skills {"a" ["SKILL.md" "z"] "b" ["SKILL.md"]}}
         (tree/read-index "{:skills {\"b\" [\"SKILL.md\"] \"a\" [\"z\" \"SKILL.md\"]}}")))
  (is (= ["a" "b"] (keys (:skills (tree/read-index "{:skills {\"b\" [\"SKILL.md\"] \"a\" [\"SKILL.md\"]}}"))))))

;; The class path

(deftest classpath-reader-reads-resources-or-nil
  (let [read-resource (tree/classpath-reader)]
    (is (str/includes? (utf8 (read-resource "briko/skill_catalog/tree.clj")) "briko.skill-catalog.tree"))
    (is (nil? (read-resource "briko/no-such-resource")))
    (is (= ::tree/too-large (refusal #((tree/classpath-reader (.getContextClassLoader (Thread/currentThread))
                                                              {:max-file-bytes 10})
                                       "briko/skill_catalog/tree.clj"))))))

;; Unreadable directories and paths equal but for case

(deftest an-unreadable-directory-is-refused-as-unreadable
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)
           refs (fs/path skills "demo" "references")]
       (fs/set-posix-file-permissions refs "---------")
       (try
         (when-not (fs/readable? refs)
           (doseq [f [#(tree/tree (fs/path skills "demo"))
                      #(tree/skills skills)
                      #(tree/read-tree skills)]]
             (let [data (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e)))]
               (is (= ::tree/unreadable (:type data)))
               (is (= "references" (:path data))))))
         (finally (fs/set-posix-file-permissions refs "rwx------")))))))

(defn- case-sensitive?
  "Whether the file system below dir tells a.md and A.md apart."
  [dir]
  (let [probe (fs/path dir "case-probe")]
    (write! (str probe) "a" "x")
    (try (not (fs/exists? (fs/path probe "A"))) (finally (fs/delete-tree probe)))))

(deftest paths-equal-but-for-case-are-refused
  (in-temp-dir
   (fn [dir]
     (let [skills (demo-skills! dir)]
       (when (case-sensitive? dir)
         (testing "two files"
           (let [f (write! skills "demo/references/A.md" "upper")]
             (is (= ::tree/unsafe-name (refusal #(tree/tree (fs/path skills "demo")))))
             (is (= ::tree/unsafe-name (refusal #(tree/stage! skills (str (fs/path dir "classes")) "s"))))
             (fs/delete f)))
         (testing "two directories"
           (let [f (write! skills "demo/References/c.md" "c")]
             (is (= ::tree/unsafe-name (refusal #(tree/tree (fs/path skills "demo")))))
             (fs/delete-tree (fs/parent f)))))
       (is (= 4 (count (tree/tree (fs/path skills "demo")))))))))

(deftest an-index-naming-paths-equal-but-for-case-is-refused
  (doseq [bad [{:skills {"demo" ["SKILL.md" "a.md" "A.md"]}}
               {:skills {"demo" ["SKILL.md" "skill.md"]}}
               {:skills {"demo" ["Refs/a.md" "SKILL.md" "refs/b.md"]}}
               {:skills {"demo" ["SKILL.md" "refs" "Refs/b.md"]}}]]
    (is (= ::tree/invalid-index (refusal #(tree/read-index (edn/write-string bad)))) (pr-str bad))
    (is (= ::tree/invalid-index (refusal #(tree/read-staged bad "s" (constantly (byte-array 0))))) (pr-str bad)))
  (is (= {:skills {"demo" ["SKILL.md" "a/a.md" "a/b.md" "ab.md"]}}
         (tree/read-index (edn/write-string {:skills {"demo" ["SKILL.md" "a/a.md" "a/b.md" "ab.md"]}})))))
