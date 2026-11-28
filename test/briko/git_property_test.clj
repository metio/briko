;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.git-property-test
  (:require [briko.git :as git]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; babashka carries test.check without its clojure.test integration, so
;; each property runs through quick-check inside a deftest.
(defn- holds?
  "Asserts that property holds over num-tests generated inputs."
  [num-tests property]
  (let [result (tc/quick-check num-tests property)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- outcome
  "The parts (f) returns, or the :type of the refusal it throws. Any other
   exception escapes and fails the property."
  [f]
  (try
    (f)
    (catch clojure.lang.ExceptionInfo e
      (let [t (:type (ex-data e))]
        (if (git/refusal? e) t (throw e))))))

(def ^:private label
  (gen/fmap (fn [[c cs]] (str/join (cons c cs)))
            (gen/tuple (gen/elements (seq "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
                       (gen/vector (gen/elements (seq "abcdefghijklmnopqrstuvwxyz0123456789-_")) 0 10))))

(def ^:private host
  (gen/fmap #(str/join "." %) (gen/vector label 1 4)))

(def ^:private segment
  (gen/such-that #(not (#{"." ".."} %))
                 (gen/fmap str/join (gen/vector (gen/elements (seq "abcdefghijklmnopqrstuvwxyz0123456789-_.~")) 1 12))))

(def ^:private repo-path
  (gen/such-that #(not (str/ends-with? % ".git"))
                 (gen/fmap #(str/join "/" %) (gen/vector segment 1 4))))

(def ^:private user
  (gen/one-of [(gen/return nil) (gen/elements ["git" "oauth2" "ada.lovelace" "x-token"])]))

(def ^:private port
  (gen/one-of [(gen/return nil) (gen/choose 1 65535)]))

(defn- with-user
  "s with the user u in front, s alone when u is nil."
  [u s]
  (if u (str u "@" s) s))

(deftest scp-style-urls-read-back-their-parts
  (holds? 300
          (prop/for-all [u user h host p repo-path suffix (gen/elements ["" ".git" "/" ".git/"])]
            (= {:scheme "ssh" :user u :host (str/lower-case h) :port nil :path p}
               (git/parse-url (str (with-user u h) ":" p suffix))))))

(deftest scheme-urls-read-back-their-parts
  (holds? 300
          (prop/for-all [scheme (gen/elements ["ssh" "git+ssh" "ssh+git" "https"])
                         u user h host n port p repo-path suffix (gen/elements ["" ".git" "/"])]
            (= {:scheme (if (= "https" scheme) "https" "ssh") :user u :host (str/lower-case h) :port n :path p}
               (git/parse-url (str scheme "://" (with-user u h) (when n (str ":" n)) "/" p suffix))))))

(deftest clone-urls-of-host-and-path-read-back
  (holds? 300
          (prop/for-all [h host p (gen/such-that #(not (str/starts-with? % "-")) repo-path)]
            (let [url (git/clone-url {:host h :path p})]
              (and (= (str h ":" p) url)
                   (= {:host (str/lower-case h) :path p} (select-keys (git/parse-url url) [:host :path])))))))

(def ^:private url-ish
  "Strings shaped like URLs and local paths, with the characters that
   make the cases differ, plus arbitrary text."
  (gen/one-of [gen/string
               gen/string-ascii
               (gen/fmap str/join (gen/vector (gen/elements (concat (seq ":/@.-_[]%~ \u0000\n") ["::" "://" ".." "ext" "file" "ssh" "https" "http" "host" "git"])) 0 12))]))

(deftest any-text-parses-to-a-remote-or-a-refusal
  (holds? 1000
          (prop/for-all [s url-ish]
            (let [r (outcome #(git/parse-url s))]
              (or (contains? #{::git/invalid-url ::git/refused-url} r)
                  (and (map? r)
                       (contains? #{"ssh" "https"} (:scheme r))
                       (re-matches #"[a-z0-9][a-z0-9._-]*" (:host r))
                       (not-any? #{"" "." ".."} (str/split (:path r) #"/" -1))))))))

(deftest only-allow-local-reads-a-local-path
  (holds? 500
          (prop/for-all [s url-ish]
            (let [strict (outcome #(git/parse-url s))
                  local (outcome #(git/parse-url s {:allow-local? true}))]
              (cond
                (map? strict) (= strict local)
                (= "file" (:scheme local)) (= ::git/refused-url strict)
                :else (and (keyword? strict) (keyword? local)))))))

(deftest a-leading-dash-or-a-transport-prefix-is-always-refused
  (holds? 500
          (prop/for-all [s url-ish
                         prefix (gen/elements ["-" "--" "ext::" "fd::" "a+b.c-d::"])]
            (keyword? (outcome #(git/parse-url (str prefix s) {:allow-local? true}))))))

(deftest an-operand-is-accepted-exactly-when-git-cannot-read-it-as-an-option
  (holds? 500
          (prop/for-all [s gen/string]
            (= (boolean (and (seq s) (not (str/starts-with? s "-"))))
               (= s (outcome #(git/operand s)))))))

(deftest the-excerpt-is-bounded-and-free-of-control-characters
  (holds? 200
          (prop/for-all [s (gen/one-of [gen/string (gen/fmap str/join (gen/vector gen/string 0 400))])]
            (let [e (#'git/excerpt s)]
              ;; 2000 characters at most, each escaped to at most six.
              (and (<= (count e) (inc (* 6 2000)))
                   (not (re-find #"[\p{Cc}\p{Cf}\p{Zl}\p{Zp}]" e)))))))
