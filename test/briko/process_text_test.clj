;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process-text-test
  "The text callbacks of briko.process, :on-out-text and :on-err-text:
   the decoder in briko.process.output on byte chunks, real programs and
   the fake."
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [briko.process.output :as po]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop])
  (:import (java.nio.charset StandardCharsets)))

(defn- rethrow
  "Throws t, the failure handed to a text sink's failed! callback."
  [^Throwable t]
  (throw t))

(defn- refusal
  "The :type of the ex-info (f) throws, or :no-refusal when it returns."
  [f]
  (try (f) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- holds?
  [num-tests property]
  (let [result (tc/quick-check num-tests property :seed 7270)]
    (is (:pass? result) (pr-str (select-keys result [:seed :fail :shrunk])))))

(defn- utf8 ^bytes [^String s] (.getBytes s StandardCharsets/UTF_8))

(defn- fed
  "The pieces of text `po/texts` hands over for chunks, byte arrays
   consumed in turn, with the end of output, and whether the inner sink
   saw every byte."
  [chunks]
  (let [pieces (atom [])
        consumed (atom 0)
        sink {:consume (fn [_ n] (swap! consumed + n) true)}
        texts (po/texts sink #(swap! pieces conj %) rethrow)]
    (doseq [^bytes c chunks]
      ((:consume texts) c (alength c)))
    ((:eof texts))
    {:pieces @pieces
     :all-bytes? (= @consumed (reduce + (map count chunks)))}))

(defn- split-at-every
  "bs cut into byte arrays at the positions cuts, sorted and in range."
  [^bytes bs cuts]
  (let [n (alength bs)
        bounds (concat [0] (sort (distinct (map #(mod % (inc n)) cuts))) [n])]
    (vec (for [[a b] (partition 2 1 bounds) :when (< a b)]
           (java.util.Arrays/copyOfRange bs (int a) (int b))))))

;; --- the decoder ------------------------------------------------------------------------

(deftest a-character-split-between-reads-is-handed-over-whole
  (let [bs (utf8 "aé€😀")
        chunks (mapv #(byte-array [%]) bs)
        {:keys [pieces all-bytes?]} (fed chunks)]
    (is all-bytes?)
    (is (= ["a" "é" "€" "😀"] pieces) "no piece ends in half a character")))

(def ^:private unicode-string
  "Strings of code points of every UTF-8 length, surrogates left out."
  (gen/fmap (fn [cps] (str/join (map #(String. (Character/toChars (int %))) cps)))
            (gen/vector (gen/one-of [(gen/choose 0 0x7F) (gen/choose 0x80 0x7FF)
                                     (gen/choose 0x800 0xD7FF) (gen/choose 0xE000 0xFFFF)
                                     (gen/choose 0x10000 0x10FFFF)])
                        0 40)))

(deftest the-pieces-joined-are-the-whole-stream
  (holds? 200 (prop/for-all [s unicode-string
                             cuts (gen/vector gen/nat 0 12)]
                (= s (str/join (:pieces (fed (split-at-every (utf8 s) cuts))))))))

(deftest malformed-bytes-become-replacement-characters
  (is (= "a�b" (str/join (:pieces (fed [(byte-array [0x61 (unchecked-byte 0xFF) 0x62])]))))))

(deftest a-character-left-incomplete-at-the-end-becomes-one-replacement-character
  (is (= ["a" "�"] (:pieces (fed [(byte-array [0x61 (unchecked-byte 0xE2) (unchecked-byte 0x82)])])))))

(deftest a-chunk-that-completes-no-character-calls-nothing
  (is (= ["€"] (:pieces (fed [(byte-array [(unchecked-byte 0xE2)]) (byte-array [(unchecked-byte 0x82)])
                              (byte-array [(unchecked-byte 0xAC)])])))))

(deftest a-stream-of-broken-characters-keeps-flowing
  ;; every lead byte is followed by another lead byte, so none completes;
  ;; each is replaced as soon as the next one shows it is broken, so
  ;; nothing piles up behind a character that never ends
  (let [chunks (repeat 1000 (byte-array [(unchecked-byte 0xF0)]))
        {:keys [pieces]} (fed chunks)]
    (is (= 1000 (count (str/join pieces))))
    (is (<= 999 (count pieces)))))

(deftest a-throwing-callback-gets-nothing-more
  (let [calls (atom 0)
        failed (atom [])
        texts (po/texts {:consume (fn [_ _] true)} (fn [_] (swap! calls inc) (throw (ex-info "broke" {})))
                        #(swap! failed conj %))]
    ((:consume texts) (utf8 "a") 1)
    ((:consume texts) (utf8 "b") 1)
    ((:eof texts))
    (is (= 1 @calls))
    (is (= ["broke"] (map ex-message @failed)))))

(deftest a-chunk-the-sink-no-longer-takes-is-not-handed-over
  (let [pieces (atom [])
        open (atom true)
        texts (po/texts {:consume (fn [_ _] @open)} #(swap! pieces conj %) rethrow)]
    ((:consume texts) (utf8 "a") 1)
    (reset! open false)
    ((:consume texts) (utf8 "b") 1)
    (is (= ["a"] @pieces) "a run that returned hands nothing more to its caller")))

;; --- real programs ----------------------------------------------------------------------

(deftest text-without-a-line-end-arrives-while-the-program-runs
  (let [seen (promise)
        started (System/nanoTime)
        r (process/run ["sh" "-c" "printf 'Password: '; sleep 1; printf 'done\\n'"]
                       {:on-out-text (fn [piece] (when (str/starts-with? piece "Password") (deliver seen (System/nanoTime))))})]
    (is (zero? (:exit r)))
    (is (= "Password: done\n" (:out r)) "capture is unchanged")
    (is (< (- (deref seen 0 Long/MAX_VALUE) started) 900000000)
        "the prompt was handed over before the program wrote its line end")))

(deftest stderr-text-reaches-its-own-callback-beside-its-lines
  (let [text (atom [])
        lines (atom [])
        r (process/run ["sh" "-c" "printf 'warn\\npartial' >&2"]
                       {:on-err-text #(swap! text conj %) :on-err-line #(swap! lines conj %)})]
    (is (zero? (:exit r)))
    (is (= "warn\npartial" (str/join @text)))
    (is (= ["warn" "partial"] @lines))))

(deftest text-of-stdout-to-a-file-is-handed-over-too
  (let [dir (fs/create-temp-dir {:prefix "briko-process-text-"})
        file (str (fs/path dir "out"))]
    (try
      (let [seen (atom [])
            r (process/run ["printf" "x\\ny"] {:out {:file file} :on-out-text #(swap! seen conj %)})]
        (is (zero? (:exit r)))
        (is (= "x\ny" (str/join @seen)))
        (is (= "x\ny" (slurp file))))
      (finally
        (fs/delete-tree dir)))))

(deftest a-throwing-text-callback-stops-the-program-and-the-run-refuses
  (let [started (System/nanoTime)
        e (try (process/run ["sh" "-c" "echo boom; sleep 30"]
                            {:on-out-text (fn [_] (throw (ex-info "the callback broke" {})))})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= ::process/on-line-failed (:type (ex-data e))))
    (is (= "the callback broke" (ex-message (ex-cause e))))
    (is (< (- (System/nanoTime) started) 20000000000) "the program did not run out its sleep")))

(deftest a-started-program-hands-over-its-text
  (let [seen (promise)
        h (process/start ["sh" "-c" "printf 'ready> '; sleep 30"] {:on-out-text #(deliver seen %)})]
    (try
      (is (= "ready> " (deref seen 5000 ::none)))
      (finally (process/close h)))))

(deftest text-callbacks-on-a-stream-that-is-not-read-are-refused
  (doseq [opts [{:out :inherit :on-out-text identity}
                {:out :discard :on-out-text identity}
                {:err :inherit :on-err-text identity}
                {:err :discard :on-err-text identity}
                {:inherit-err? true :on-err-text identity}
                {:on-out-text "x"}]]
    (is (= ::process/invalid-options (refusal #(process/run ["true"] opts))) (pr-str opts))
    (when-not (= {:on-out-text "x"} opts)
      (is (= ::process/invalid-options (refusal #(process/start ["true"] opts))) (pr-str opts)))))

;; --- the fake ---------------------------------------------------------------------------

(deftest the-fake-hands-the-scripted-output-over-as-text
  (let [out (atom [])
        err (atom [])
        runner (fake/runner [[["tool"] {:out "a\nb" :err "w"}]])]
    (process/run ["tool"] {:runner runner :on-out-text #(swap! out conj %) :on-err-text #(swap! err conj %)})
    (is (= "a\nb" (str/join @out)))
    (is (= ["w"] @err))))

(deftest the-fake-refuses-a-run-whose-text-callback-throws
  (let [runner (fake/runner [[["tool"] {:out "a"}]])]
    (is (= ::process/on-line-failed
           (refusal #(process/run ["tool"] {:runner runner :on-out-text (fn [_] (throw (ex-info "x" {})))}))))))

(deftest a-started-fake-hands-over-its-text
  (let [seen (atom [])
        runner (fake/runner [[["tool"] {:out "ready> "}]])
        h (process/start ["tool"] {:runner runner :on-out-text #(swap! seen conj %)})]
    (is (= ["ready> "] @seen))
    (process/close h)))
