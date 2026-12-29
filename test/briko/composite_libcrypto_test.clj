;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.composite-libcrypto-test
  "Which implementation checks the ECDSA half of a composite, and how
   briko.composite.libcrypto reads what OpenSSL reports. The namespace
   needs the foreign function API, so it is loaded only on the JVM; the
   reading of results is tested there on stand-ins for the C functions,
   and on the library itself where the process selected it."
  (:require [babashka.fs :as fs]
            [briko.composite :as composite]
            [briko.composite-fixture :as fx]
            [briko.json :as json]
            [briko.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]])
  (:import (java.util Arrays)))

(def ^:private linux? (= "Linux" (System/getProperty "os.name")))

(defn- private-var
  "The var named f of briko.composite.libcrypto, loaded at run time."
  [f]
  (requiring-resolve (symbol "briko.composite.libcrypto" f)))

(defn- on-jvm
  "Calls f on the JVM. Under babashka it asserts that the process decided
   for the JDK without loading briko.composite.libcrypto."
  [f]
  (if fx/babashka?
    (do (is (= {:verifier :jdk :reason :babashka} (composite/classical-verifier)))
        (is (nil? (find-ns 'briko.composite.libcrypto))))
    (f)))

(defn- where-selected
  "Calls f where the process selected libcrypto, and elsewhere asserts
   that the JDK verifies, for a reason."
  [f]
  (let [{:keys [verifier reason]} (composite/classical-verifier {:backend :bouncycastle})]
    (if (= :libcrypto verifier)
      (f)
      (do (is (= :jdk verifier))
          (is (keyword? reason))))))

(defn- known-answer
  "The known answer named k, its hex decoded."
  [k]
  (-> (first (filter #(= k (:name %)) @(private-var "known-answers")))
      (update :q fx/unhex)
      (update :m' fx/unhex)
      (update :sig fx/unhex)))

(defn- outcome
  "The answer of f, or the :type and :function of what it refused with."
  [f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (select-keys (ex-data e) [:type :function]))))

(defn- refused
  "The outcome of a libcrypto failure in c-name."
  [c-name]
  {:type ::composite/backend :function c-name})

;; Stand-ins for the C functions

(def ^:private infinity-error 0x0800006A)

(defn- stand-ins
  "Stand-ins for the functions of libcrypto that decode any key and give
   the [result error] pairs of `replies`, one per EVP_DigestVerify, the
   error put in the queue after an unrelated older one. The names of the
   calls made go to the atom log; overrides replaces single functions. A
   null pointer is nil here."
  [log replies overrides]
  (let [queue (atom [0x1234])
        replies (atom replies)
        note (fn [k f] (fn [& args] (swap! log conj k) (apply f args)))]
    (into {}
          (map (fn [[k f]] [k (note k f)]))
          (merge {:version-num (constantly 0x30000140)
                  :peek-error (fn [] (or (first @queue) 0))
                  :clear-error (fn [] (reset! queue []) nil)
                  :decode-key (constantly :key)
                  :new-context (constantly :context)
                  :free-context (constantly nil)
                  :free-key (constantly nil)
                  :digest-verify-init (constantly (int 1))
                  :digest-verify (fn [& _]
                                   (let [[result error] (first @replies)]
                                     (swap! replies rest)
                                     (when error (swap! queue conj error))
                                     (int result)))}
                 overrides))))

(defn- with-stand-ins
  "Calls the private function f of briko.composite.libcrypto on stand-ins
   and args, and answers its outcome and the calls made."
  [f {:keys [replies overrides]} & args]
  (let [log (atom [])]
    (with-redefs-fn {(private-var "null?") nil?}
      #(let [answer (outcome (fn [] (apply @(private-var f) (stand-ins log replies overrides) args)))]
         {:answer answer :calls @log}))))

(defn- verify-reply
  "The outcome of a verification whose EVP_DigestVerify gives reply."
  [reply & [overrides]]
  (let [{:keys [q m' sig]} (known-answer :valid)]
    (with-stand-ins "verify-with" {:replies [reply] :overrides overrides} q m' sig)))

(deftest the-options-choose-the-classical-verifier
  (is (= {:verifier :jdk :reason :backend-openssl} (composite/classical-verifier {:backend :openssl})))
  (is (= {:verifier :jdk :reason :requested} (composite/classical-verifier {:classical :jdk})))
  (is (= (composite/classical-verifier) (composite/classical-verifier {:classical :auto})))
  (doseq [bad [:libcrypto nil "jdk"]]
    (is (= ::composite/invalid-input
           (:type (outcome #(composite/classical-verifier {:classical bad}))))
        (pr-str bad))))

(deftest every-operation-accepts-the-classical-option
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk sk m ctx sWithContext]} @fx/p384
           o (assoc (fx/opts backend) :classical :jdk)]
       (is (true? (composite/verify fx/scheme pk ctx m sWithContext o)))
       (is (true? (composite/verify fx/scheme pk ctx m (composite/sign fx/scheme sk ctx m o))))
       (is (Arrays/equals ^bytes pk (composite/public-key fx/scheme sk o)))
       (is (= 2689 (alength ^bytes (:public-key (composite/generate-key fx/scheme o)))))))))

(deftest verify-hands-the-selected-implementation-to-the-classical-half
  (fx/each-backend
   (fn [backend]
     (let [{:keys [pk m ctx sWithContext]} @fx/p384
           asked (atom [])
           verify (fn [selected o]
                    (reset! asked [])
                    (with-redefs-fn {#'composite/libcrypto-selection (delay selected)
                                     #'composite/p384-verify-libcrypto (fn [& _] (swap! asked conj :libcrypto) true)}
                      #(composite/verify fx/scheme pk ctx m sWithContext (merge (fx/opts backend) o)))
                    @asked)
           libcrypto {:verifier :libcrypto :version "3.0.20"}]
       (is (= (if (= :openssl backend) [] [:libcrypto]) (verify libcrypto {}))
           "never beside the openssl backend")
       (is (= [] (verify libcrypto {:classical :jdk})))
       (is (= [] (verify {:verifier :jdk :reason :no-library} {})))))))

(deftest outside-linux-no-library-is-looked-up
  (on-jvm
   (fn []
     (let [opened (atom 0)
           decided (with-redefs-fn {(private-var "open-library") (fn [] (swap! opened inc) nil)}
                     @(private-var "decide"))]
       (is (= {:selection {:verifier :jdk :reason (if linux? :no-library :not-linux)}} decided))
       (is (= (if linux? 1 0) @opened))
       (when-not linux?
         (is (= {:verifier :jdk :reason :not-linux} (composite/classical-verifier))))))))

(deftest a-failure-on-the-way-selects-the-jdk
  (on-jvm
   (fn []
     (let [os (System/getProperty "os.name")
           decided (fn [open]
                     (try
                       (System/setProperty "os.name" "Linux")
                       (get-in (with-redefs-fn {(private-var "open-library") open} @(private-var "decide"))
                               [:selection :reason])
                       (finally (System/setProperty "os.name" os))))]
       (is (= :no-library (decided (constantly nil))))
       (is (= :failed (decided #(throw (AssertionError. "x")))) "an Error is caught too")
       (is (= :missing-symbol
              ;; evaluated, because babashka cannot resolve the class
              (decided #(eval '(java.lang.foreign.SymbolLookup/loaderLookup))))
           "a lookup that knows none of the functions")))))

(deftest the-known-answers-are-right-on-the-jdk
  (on-jvm
   (fn []
     (is (= [:valid :tampered :infinity] (map :name @(private-var "known-answers"))))
     (doseq [k [:valid :tampered :infinity]
             :let [{:keys [q m' sig answer]} (known-answer k)]]
       (is (= answer (#'composite/p384-verify q m' sig :jdk)) (name k))))))

(deftest the-key-header-is-the-one-of-the-jdk-path
  (on-jvm
   (fn []
     (is (Arrays/equals ^bytes @#'composite/p384-spki-header (fx/unhex @(private-var "spki-header")))))))

(deftest the-native-image-metadata-registers-exactly-the-declared-downcalls
  (on-jvm
   (fn []
     (let [type-name {:int "jint" :long "jlong" :pointer "void*" :void "void"}
           file "src/META-INF/native-image/io.github.metio/briko/reachability-metadata.json"
           registered (get-in (json/parse-string (slurp file)) ["foreign" "downcalls"])
           declared (map (fn [[_ return-type parameter-types]]
                           {"returnType" (type-name return-type)
                            "parameterTypes" (mapv type-name parameter-types)})
                         (vals @(private-var "functions")))]
       (is (= (set declared) (set registered)))
       (is (apply distinct? registered))))))

(deftest only-one-is-true-and-only-verdicts-are-false
  (on-jvm
   (fn []
     (is (true? (:answer (verify-reply [1]))))
     (is (false? (:answer (verify-reply [0 0x0800009C]))))
     (is (false? (:answer (verify-reply [-1 infinity-error])))
         "infinity, with an unrelated error in the queue before the call")
     (doseq [reply [[2] [-1] [-1 0x08080010] [-2 0x1234]]]
       (is (= (refused "EVP_DigestVerify") (:answer (verify-reply reply))) (pr-str reply)))
     (is (false? (:answer (verify-reply [1] {:decode-key (constantly nil)}))) "a refused key")
     (is (= (refused "EVP_MD_CTX_new") (:answer (verify-reply [1] {:new-context (constantly nil)}))))
     (doseq [result [0 -1]]
       (is (= (refused "EVP_DigestVerifyInit_ex")
              (:answer (verify-reply [1] {:digest-verify-init (constantly (int result))}))))))))

(deftest every-path-frees-what-it-made-and-clears-the-queue
  (on-jvm
   (fn []
     (let [freed (fn [reply & [overrides]]
                   (filterv #{:free-context :free-key :clear-error}
                            (drop-while (complement #{:free-context :free-key :digest-verify :decode-key})
                                        (:calls (verify-reply reply overrides)))))]
       (is (= [:decode-key :new-context :digest-verify-init :clear-error :digest-verify :peek-error
               :free-context :free-key :clear-error]
              (:calls (verify-reply [-1 infinity-error]))))
       (is (= [:clear-error :free-context :free-key :clear-error] (freed [2])))
       (is (= [:free-context :free-key :clear-error] (freed [1] {:digest-verify-init (constantly (int 0))})))
       (is (= [:free-key :clear-error] (freed [1] {:new-context (constantly nil)})))
       (is (= [:clear-error] (freed [1] {:decode-key (constantly nil)})))))))

(deftest the-probe-judges-a-library-by-version-and-known-answers
  (on-jvm
   (fn []
     (let [judged (fn [replies & [overrides]]
                    (:selection (:answer (with-stand-ins "judge" {:replies replies :overrides overrides}))))
           right [[1] [0] [-1 infinity-error]]]
       (is (= {:verifier :libcrypto :version "3.0.20"} (judged right)))
       (is (= "3.5.4" (:version (judged right {:version-num (constantly 0x30500040)}))))
       (is (= {:verifier :jdk :reason :old-version} (judged right {:version-num (constantly 0x101010ef)})))
       (doseq [[what replies] [["everything valid" [[1] [1] [1]]]
                               ["everything invalid" [[0] [0] [0]]]
                               ["infinity reported in another way" [[1] [0] [-1 0x08080010]]]
                               ["the first verification fails" [[-1]]]]]
         (is (= {:verifier :jdk :reason :probe-failed} (judged replies)) what))
       (is (= {:verifier :jdk :reason :probe-failed}
              (judged right {:digest-verify-init (constantly (int 0))}))
           "a host whose policy refuses P-384")))))

(deftest the-library-answers-hostile-input-with-false
  (where-selected
   (fn []
     (let [verify @(private-var "verify")
           {:keys [m' sig]} (known-answer :valid)]
       (doseq [k [:valid :tampered :infinity]
               :let [{:keys [q m' sig answer]} (known-answer k)]]
         (is (= answer (verify q m' sig)) (name k)))
       (doseq [[what q] fx/bad-points]
         (is (false? (verify q m' sig)) what))))))

(deftest the-selection-is-made-once
  (on-jvm
   (fn []
     (let [decisions (atom 0)
           once (delay (swap! decisions inc) (@(private-var "decide")))]
       (with-redefs-fn {(private-var "state") once}
         #(let [selection @(private-var "selection")
                [a b] (mapv deref [(future (selection)) (future (selection))])]
            (is (identical? a b))
            (is (= 1 @decisions))))))))

(deftest without-native-access-the-jdk-verifies-and-java-prints-no-warning
  (on-jvm
   (fn []
     (let [java (str (fs/path (System/getProperty "java.home") "bin" "java"))
           {:keys [exit out err]} (process/run [java "-cp" (System/getProperty "java.class.path") "clojure.main" "-e"
                                                (str "(require 'briko.composite)"
                                                     "(prn (briko.composite/classical-verifier))")]
                                               {:timeout-ms 120000})]
       (is (zero? (long exit)) err)
       (is (= {:verifier :jdk :reason (if linux? :no-native-access :not-linux)}
              (read-string (str/trim out))))
       (is (not (str/includes? err "WARNING")) err)))))
