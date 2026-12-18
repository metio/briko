;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.skill-catalog-test
  (:require [briko.mcp :as mcp]
            [briko.skill-catalog :as catalog]
            [briko.skill-manifest :as sm]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private limits {:max-files 8 :max-file-bytes 1000 :max-skill-bytes 2000})

(defn- utf8 ^bytes [^String s] (.getBytes s "UTF-8"))

(defn- skill-md
  ([n] (skill-md n "Does a thing. Use when asked, or when a repository holds it."))
  ([n description] (str "---\nname: " n "\ndescription: " description "\n---\n\n# " n "\n")))

(def ^:private demo-files
  {"SKILL.md" (utf8 (skill-md "demo"))
   "references/a.edn" (utf8 "{:a 1}")
   "README.md" (utf8 "read me")
   "bin/x" (byte-array (map unchecked-byte [0 0xff 1]))
   "notes" (utf8 "plain")})

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (select-keys (ex-data e) [:type :code]))))

;; Frontmatter

(deftest frontmatter-reads-plain-one-line-fields-in-file-order
  (is (= [["name" "demo"] ["description" "Drive the CLI (has a tickets/ or .tik/ directory, or processes/*.edn) - when asked."]
          ["license" "0BSD"] ["x_y-z" "a:b c#d"]]
         (catalog/frontmatter (str "---\nname: demo\n"
                                   "description: Drive the CLI (has a tickets/ or .tik/ directory, or processes/*.edn) - when asked.\n"
                                   "license: 0BSD\nx_y-z: a:b c#d\n---\nbody"))))
  (testing "CRLF line ends, an empty frontmatter and a closing line at the end of the file"
    (is (= [["name" "a"]] (catalog/frontmatter "---\r\nname: a\r\n---\r\n")))
    (is (= [] (catalog/frontmatter "---\n---\n")))
    (is (= [["name" "a"]] (catalog/frontmatter "---\nname: a\n---")))))

(deftest frontmatter-refuses-what-a-yaml-reader-could-read-otherwise
  (doseq [[text code] [["name: a\n---\n" :no-opening-line]
                       ["\uFEFF---\nname: a\n---\n" :byte-order-mark]
                       ["---\nname: a\n" :no-closing-line]
                       ["---\nname: a\n--- \n" :no-closing-line]
                       ["---\nName: a\n---\n" :unsupported-line]
                       ["---\n1name: a\n---\n" :unsupported-line]
                       ["---\nname:a\n---\n" :unsupported-line]
                       ["---\n  name: a\n---\n" :unsupported-line]
                       ["---\nname: a\n\n---\n" :unsupported-line]
                       ["---\nname: a\n# comment\n---\n" :unsupported-line]
                       ["---\nmeta:\n  key: v\n---\n" :empty-value]
                       ["---\nname: \n---\n" :empty-value]
                       ["---\nname:  a\n---\n" :padded-value]
                       ["---\nname: a \n---\n" :padded-value]
                       ["---\nname: a\tb\n---\n" :control-character]
                       ["---\nname: a\rb\n---\n" :unsupported-line]
                       ["---\nname: \"a\"\n---\n" :indicator]
                       ["---\nname: 'a'\n---\n" :indicator]
                       ["---\nname: [a, b]\n---\n" :indicator]
                       ["---\nname: {a: b}\n---\n" :indicator]
                       ["---\nname: |\n---\n" :indicator]
                       ["---\nname: >\n---\n" :indicator]
                       ["---\nname: &anchor a\n---\n" :indicator]
                       ["---\nname: *alias\n---\n" :indicator]
                       ["---\nname: !tag a\n---\n" :indicator]
                       ["---\nname: - a\n---\n" :indicator]
                       ["---\nname: @a\n---\n" :indicator]
                       ["---\nname: `a`\n---\n" :indicator]
                       ["---\nname: a: b\n---\n" :mapping-or-comment]
                       ["---\nname: a #b\n---\n" :mapping-or-comment]
                       ["---\nname: a:\n---\n" :mapping-or-comment]
                       ["---\nname: true\n---\n" :typed-value]
                       ["---\nname: No\n---\n" :typed-value]
                       ["---\nname: null\n---\n" :typed-value]
                       ["---\nname: ~\n---\n" :typed-value]
                       ["---\nname: 1.5\n---\n" :typed-value]
                       ["---\nname: 2026-11-28\n---\n" :typed-value]
                       ["---\nname: .inf\n---\n" :typed-value]
                       ["---\nname: +.NaN\n---\n" :typed-value]
                       ["---\nname: 0x1F\n---\n" :typed-value]
                       ["---\nname: 1e3\n---\n" :typed-value]
                       ["---\nname: +.5\n---\n" :typed-value]
                       ["---\nname: +.5e3\n---\n" :typed-value]
                       ["---\nname: 1_000\n---\n" :typed-value]
                       ["---\nname: 12:30:00\n---\n" :typed-value]
                       ["---\nname: 2001-12-14 21:59:43.10 -5\n---\n" :typed-value]
                       ["---\nname: a\nname: b\n---\n" :duplicate-key]]]
    (is (= {:type ::catalog/invalid-frontmatter :code code} (refusal #(catalog/frontmatter text))) (pr-str text)))
  (is (= {:type ::catalog/invalid-arguments} (refusal #(apply catalog/frontmatter [nil]))))
  (testing "negative controls: near misses that are plain strings"
    (doseq [v ["true-ish" "a-b" "v1.5" "a,b" "a'b" "a\"b" "a:b" "a#b" "0BSD" "1st" "3 apples"]]
      (is (= [["name" v]] (catalog/frontmatter (str "---\nname: " v "\n---\n"))) v))))

(deftest a-refusal-quotes-no-value
  (let [marker (str "sec" "ret" (random-uuid))
        e (try (catalog/frontmatter (str "---\nname: \"" marker "\"\n---\n")) (catch clojure.lang.ExceptionInfo e e))]
    (is (some? e))
    (is (not (str/includes? (ex-message e) marker)))
    (is (not (str/includes? (pr-str (ex-data e)) marker)))))

;; Building

(deftest a-skill-is-built-with-skill-md-first
  (let [s (catalog/build "demo" demo-files limits)]
    (is (= "demo" (:skill s)))
    (is (= "skill://demo/SKILL.md" (:uri s)))
    (is (= "demo" (get (into {} (:frontmatter s)) "name")))
    (is (= ["skill://demo/SKILL.md" "skill://demo/README.md" "skill://demo/bin/x" "skill://demo/notes" "skill://demo/references/a.edn"]
           (mapv :uri (:resources s))))
    (is (= {:uri "skill://demo/bin/x" :digest (sm/digest (get demo-files "bin/x")) :size 3}
           (nth (:resources s) 2)))
    (is (= {"skill://demo/SKILL.md" "text/markdown" "skill://demo/README.md" "text/markdown"
            "skill://demo/bin/x" "application/octet-stream" "skill://demo/notes" "text/plain"
            "skill://demo/references/a.edn" "application/edn"}
           (update-vals (:files s) :mime)))
    (is (nil? (get-in s [:files "skill://demo/bin/x" :text])))
    (is (nil? (sm/problem (catalog/entry s) limits)) "the entry is one briko.skill-manifest can sign")))

(deftest a-skill-the-extension-would-call-invalid-is-refused
  (let [md (get demo-files "SKILL.md")]
    (doseq [[label n files code] [["upper-case name" "Demo" demo-files :bad-name]
                                  ["dotted name" "de.mo" demo-files :bad-name]
                                  ["traversal" "demo" (assoc demo-files "../x" md) :bad-path]
                                  ["dot segment" "demo" (assoc demo-files "a/./b" md) :bad-path]
                                  ["absolute" "demo" (assoc demo-files "/etc/x" md) :bad-path]
                                  ["percent" "demo" (assoc demo-files "a%2fb" md) :bad-path]
                                  ["no bytes" "demo" (assoc demo-files "a" "text") :bad-bytes]
                                  ["no SKILL.md" "demo" (dissoc demo-files "SKILL.md") :no-skill-md]
                                  ["SKILL.md not UTF-8" "demo" (assoc demo-files "SKILL.md" (byte-array (map unchecked-byte [0x2d 0xff]))) :not-utf8]
                                  ["other name" "other" demo-files :name-mismatch]
                                  ["no description" "demo" (assoc demo-files "SKILL.md" (utf8 "---\nname: demo\n---\n")) :no-description]
                                  ["too many files" "demo" (into demo-files (for [i (range 4)] [(str "f" i) (utf8 "x")])) :too-many-files]
                                  ["file too large" "demo" (assoc demo-files "big" (byte-array 1001)) :file-too-large]
                                  ["skill too large" "demo" (assoc demo-files "a1" (byte-array 1000) "a2" (byte-array 1000)) :skill-too-large]]]
      (is (= {:type ::catalog/invalid-skill :code code} (refusal #(catalog/build n files limits))) label)))
  (testing "a frontmatter outside the subset"
    (is (= ::catalog/invalid-frontmatter
           (:type (refusal #(catalog/build "demo" (assoc demo-files "SKILL.md" (utf8 "---\nname: \"demo\"\n---\n")) limits))))))
  (testing "limits are checked as an argument"
    (doseq [bad [nil {} {:max-files 1 :max-file-bytes 1} (assoc limits :max-files 0) (assoc limits :extra 1)]]
      (is (= {:type ::catalog/invalid-arguments} (refusal #(catalog/build "demo" demo-files bad))) (pr-str bad))))
  (testing "negative control: exactly at every limit"
    (let [files {"SKILL.md" (utf8 (skill-md "demo"))}
          md-size (alength ^bytes (get files "SKILL.md"))
          files (into files (for [i (range 7)] [(str "f" i) (byte-array (if (zero? i) (- 1000 md-size) 0))]))]
      (is (map? (catalog/build "demo" files {:max-files 8 :max-file-bytes 1000 :max-skill-bytes 1000}))))))

(deftest a-catalog-orders-its-skills-by-name
  (let [c (catalog/catalog {"zed" {"SKILL.md" (utf8 (skill-md "zed"))} "demo" demo-files} limits)]
    (is (= ["demo" "zed"] (mapv :skill (:skills c))))
    (is (= 6 (count (:files c))))
    (is (= {:skills [] :files {}} (catalog/catalog {} limits)))
    (is (= {:type ::catalog/invalid-arguments} (refusal #(catalog/catalog [] limits))))))

(deftest mime-types-follow-the-extension-then-the-text
  (doseq [[path text? mime] [["a.md" true "text/markdown"] ["a.MARKDOWN" true "text/markdown"] ["a.txt" true "text/plain"]
                             ["a.edn" true "application/edn"] ["a.json" true "application/json"]
                             ["a.yaml" true "application/yaml"] ["a.yml" true "application/yaml"]
                             ["a.sh" true "text/x-shellscript"] ["a.clj" true "text/plain"] ["Makefile" true "text/plain"]
                             ["a.png" false "application/octet-stream"] ["dir.d/file" false "application/octet-stream"]]]
    (is (= mime (catalog/mime-type path text?)) path)))

(deftest the-files-are-listed-as-ordinary-resources
  (let [c (catalog/catalog {"demo" demo-files} limits)
        listed (catalog/resource-list c)]
    (is (= (sort (map :uri listed)) (map :uri listed)))
    (is (= {:uri "skill://demo/SKILL.md" :name "demo/SKILL.md" :title "SKILL.md" :mimeType "text/markdown"
            :size (alength ^bytes (get demo-files "SKILL.md"))
            :description "Does a thing. Use when asked, or when a repository holds it."}
           (first (filter #(= "skill://demo/SKILL.md" (:uri %)) listed))))
    (is (not-any? :description (remove #(= "skill://demo/SKILL.md" (:uri %)) listed)))))

(deftest contents-are-text-or-base64
  (let [c (catalog/catalog {"demo" demo-files} limits)]
    (is (= {:uri "skill://demo/notes" :mimeType "text/plain" :text "plain"} (catalog/contents c "skill://demo/notes")))
    (is (= {:uri "skill://demo/bin/x" :mimeType "application/octet-stream" :blob "AP8B"} (catalog/contents c "skill://demo/bin/x")))
    (doseq [uri ["skill://demo/../demo/notes" "skill://demo//notes" "skill://DEMO/notes" "skill://demo/notes/" nil 7]]
      (is (nil? (catalog/contents c uri)) (pr-str uri)))))

;; Serving

(def ^:private modern-meta
  {"io.modelcontextprotocol/protocolVersion" "2026-07-28"
   "io.modelcontextprotocol/clientInfo" {"name" "test" "version" "1"}
   "io.modelcontextprotocol/clientCapabilities" {}})

(defn- server [feature]
  (mcp/server {:server-info {:name "t" :version "1"}
               :capabilities (:capabilities feature {})
               :handlers (:handlers feature {})}))

(defn- rpc [srv method params]
  (-> (mcp/handle-line srv (json/generate-string {"jsonrpc" "2.0" "id" 1 "method" method
                                                  "params" (assoc params "_meta" modern-meta)}))
      :response json/generate-string json/parse-string))

(deftest the-feature-serves-the-skills-extension-and-the-files
  (let [signed (atom [])
        sign (fn [e] (swap! signed conj (:uri e)) {"format" "skill-manifest-v1" "signed" false "reason" "test"})
        c (catalog/catalog {"zed" {"SKILL.md" (utf8 (skill-md "zed"))} "demo" demo-files} limits)
        f (catalog/feature c {:sign sign})
        srv (server f)]
    (is (= {:resources {} :extensions {catalog/extension-id {}}} (:capabilities f)))
    (let [skills (get-in (rpc srv "skills/list" {}) ["result" "skills"])]
      (is (= ["skill://demo/SKILL.md" "skill://zed/SKILL.md"] (mapv #(get % "uri") skills)))
      (is (= ["name" "description"] (keys (get-in skills [0 "frontmatter"]))) "file order")
      (is (= {"format" "skill-manifest-v1" "signed" false "reason" "test"} (get-in skills [0 "_meta" sm/meta-key]))))
    (is (= "skill://zed/SKILL.md" (get-in (rpc srv "skills/get" {"uri" "skill://zed/SKILL.md"}) ["result" "skill" "uri"])))
    (testing "each entry is signed once"
      (dotimes [_ 3] (rpc srv "skills/list" {}))
      (is (= ["skill://demo/SKILL.md" "skill://zed/SKILL.md"] @signed)))
    (is (= "plain" (get-in (rpc srv "resources/read" {"uri" "skill://demo/notes"}) ["result" "contents" 0 "text"])))
    (is (= 6 (count (get-in (rpc srv "resources/list" {}) ["result" "resources"]))))
    (testing "unknown URIs answer -32602 naming the URI"
      (doseq [[method uri] [["skills/get" "skill://demo/notes"] ["skills/get" "skill://nope/SKILL.md"]
                            ["resources/read" "skill://demo/../zed/SKILL.md"] ["resources/read" "file:///etc/passwd"]]]
        (let [e (get (rpc srv method {"uri" uri}) "error")]
          (is (= -32602 (get e "code")) uri)
          (is (= {"uri" uri} (get e "data")) uri)))
      (doseq [method ["skills/get" "resources/read"]]
        (is (= -32602 (get-in (rpc srv method {"uri" 7}) ["error" "code"])))
        (is (= -32602 (get-in (rpc srv method {}) ["error" "code"])))))))

(deftest signatures-are-remembered-for-a-bounded-number-of-entries
  (let [calls (atom 0)
        skills (into {} (for [i (range (inc catalog/signature-cache-size))
                              :let [n (str "s" i)]]
                          [n {"SKILL.md" (utf8 (skill-md n))}]))
        srv (server (catalog/feature (catalog/catalog skills {:max-files 1 :max-file-bytes 1000 :max-skill-bytes 1000})
                                     {:sign (fn [_] (swap! calls inc) {})}))]
    (rpc srv "skills/list" {})
    (is (= (inc catalog/signature-cache-size) @calls))
    (rpc srv "skills/list" {})
    (is (< (inc catalog/signature-cache-size) @calls) "more entries than the cache holds are signed again")))

(deftest a-catalog-without-skills-serves-nothing
  (let [f (catalog/feature (catalog/catalog {} limits) {:sign (constantly {})})]
    (is (= {} f))
    (is (= -32601 (get-in (rpc (server f) "skills/list" {}) ["error" "code"])))
    (is (= -32601 (get-in (rpc (server f) "resources/read" {"uri" "skill://x/SKILL.md"}) ["error" "code"])))))

(deftest the-feature-needs-a-sign-function
  (is (= {:type ::catalog/invalid-arguments}
         (refusal #(catalog/feature (catalog/catalog {"demo" demo-files} limits) {})))))
