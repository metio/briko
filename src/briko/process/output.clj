;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process.output
  "What becomes of a program's output: the sinks a stream's bytes go
   into, the line logs a ready pattern is matched against, and the result
   maps `briko.process/run`, `briko.process/start` and `briko.process/output`
   answer with.

   briko.process and briko.process.fake both build their answers from
   these functions, so a scripted result has exactly the shape, bounds and
   decoding of a real one. Callers of briko.process have no need for this
   namespace."
  (:require [babashka.fs :as fs]
            [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream IOException OutputStream)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption OpenOption StandardOpenOption)
           (java.util Arrays)))

(set! *warn-on-reflection* true)

;; Sinks: where a stream's bytes go. Each is {:consume (fn [buf n]) and
;; :finish (fn [])}. consume answers whether to go on reading; finish
;; stops it accepting bytes and returns its part of the result. Both run
;; under the sink's lock, so a reader thread abandoned to a pipe that a
;; process out of reach still holds can neither change a result already
;; returned nor write into a file after `run` came back.

(defn- locked-sink
  "A sink of consume and finish under one lock. With so-far, the sink also
   answers :peek, so-far called under the lock: its part of the result
   so far, without finishing."
  ([consume finish] (locked-sink consume finish nil))
  ([consume finish so-far]
   (let [lock (Object.)
         open (volatile! true)]
     (cond-> {:consume (fn [buf n] (locking lock (and @open (consume buf n))))
              :finish (fn [] (locking lock (vreset! open false) (finish)))}
       so-far (assoc :peek (fn [] (locking lock (so-far))))))))

(defn- head-sink
  "Keeps the first limit bytes."
  [limit]
  (let [sink (ByteArrayOutputStream.)
        limit (long limit)
        dropped (volatile! false)]
    (locked-sink
     (fn [^bytes buf n]
       (let [n (long n)
             kept (min n (max 0 (- limit (.size sink))))]
         (when (pos? kept) (.write sink buf 0 (int kept)))
         (when (< kept n) (vreset! dropped true))
         true))
     (fn [] {:bytes (.toByteArray sink) :dropped? @dropped}))))

(defn- continuation-byte?
  "Whether the byte b continues a UTF-8 sequence (10xxxxxx)."
  [b]
  (= 0x80 (bit-and (long b) 0xC0)))

(defn- from-whole-character
  "bs without the UTF-8 continuation bytes it starts with, at most three,
   so a tail cut in the middle of a character starts at the next one."
  ^bytes [^bytes bs]
  (let [skip (count (take-while continuation-byte? (take 3 bs)))]
    (Arrays/copyOfRange bs (int skip) (alength bs))))

(defn- last-bytes
  "The last limit bytes of bs, or bs when it is not longer."
  ^bytes [^bytes bs limit]
  (let [len (alength bs)
        limit (long limit)]
    (if (> len limit)
      (Arrays/copyOfRange bs (int (- len limit)) len)
      bs)))

(defn tail-sink
  "Keeps the last limit bytes. The buffer grows to at most limit plus
   max(limit, 8192) bytes before it is cut back to the last limit, so
   memory stays bounded and each byte is copied a bounded number of times."
  [limit]
  (let [sink (ByteArrayOutputStream.)
        limit (long limit)
        slack (max limit 8192)
        total (volatile! 0)
        snapshot (fn []
                   (let [dropped? (> (long @total) limit)
                         kept (last-bytes (.toByteArray sink) limit)]
                     {:bytes (if dropped? (from-whole-character kept) kept)
                      :dropped? dropped?}))]
    (locked-sink
     (fn [^bytes buf n]
       (let [n (long n)]
         (vswap! total + n)
         (cond
           (zero? limit) nil

           (>= n limit)
           (do (.reset sink)
               (.write sink buf (int (- n limit)) (int limit)))

           :else
           (do (.write sink buf 0 (int n))
               (when (> (.size sink) (+ limit slack))
                 (let [kept (last-bytes (.toByteArray sink) limit)]
                   (.reset sink)
                   (.write sink kept 0 (alength kept))))))
         true))
     snapshot
     snapshot)))

(defn capture-sink
  "The sink of a captured stream: its first limit bytes with keep :head,
   its last ones with keep :tail. Its part of the result is {:bytes
   :dropped?}, :dropped? set when the stream was longer than limit."
  [keep limit]
  (if (= :tail keep) (tail-sink limit) (head-sink limit)))

(defn file-sink
  "Writes every byte to out. A failed write closes out, records the reason
   and stops reading, so the program's next write fails instead of being
   discarded."
  [^OutputStream out]
  (let [written (volatile! 0)
        error (volatile! nil)
        close! (fn []
                 (try (.close out)
                      (catch IOException e
                        (when-not @error (vreset! error (str "could not close the output file: " (ex-message e)))))))]
    (locked-sink
     (fn [^bytes buf n]
       (try
         (.write out buf 0 (int n))
         (vswap! written + (long n))
         true
         (catch IOException e
           (vreset! error (str "could not write the output file: " (ex-message e)))
           (close!)
           false)))
     (fn []
       (close!)
       {:written @written :error @error})
     (fn [] {:written @written :error @error}))))

(defn discard-sink
  "The sink of a stream that is not captured, such as an inherited
   stderr: it accepts every byte and its part of the result is always
   {:bytes <empty> :dropped? false}."
  []
  (let [nothing (fn [] {:bytes (byte-array 0) :dropped? false})]
    (locked-sink (fn [_ _] true) nothing nothing)))

(def ^:private output-file-options
  (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/TRUNCATE_EXISTING
                          StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS]))

(defn open-output-file
  "Opens the file at path for writing, created owner-only when it does not
   exist, truncated when it is a regular file. Throws an IOException when
   it is a symbolic link or exists and is not a regular file, since
   opening a named pipe for writing blocks until a reader arrives."
  ^OutputStream [path]
  (let [p (fs/path path)]
    (when (and (Files/exists p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
               (not (Files/isRegularFile p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))
      (throw (IOException. (str "the stdout file " p " is not a regular file"))))
    (when-not (Files/exists p (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
      (fs/create-file p {:posix-file-permissions "rw-------"}))
    (Files/newOutputStream p ^"[Ljava.nio.file.OpenOption;" output-file-options)))

(defn reason
  "The message of the exception e, or its class name when it has none."
  ^String [^Exception e]
  (or (ex-message e) (.getName (class e))))

(defn stdout-sink
  "The sink for stdout under the run or start options opts: a file sink
   writing to the file of :out {:file path}, or a capture sink keeping
   :max-out-bytes as :out-keep says. Returns {:failure reason} when the
   file cannot be opened."
  [{:keys [out out-keep max-out-bytes]}]
  (if out
    (try
      (file-sink (open-output-file (:file out)))
      (catch IOException e
        {:failure (str "could not open the stdout file: " (reason e))}))
    (capture-sink out-keep max-out-bytes)))

(defn- text
  "bs decoded as UTF-8, malformed bytes replaced."
  ^String [^bytes bs]
  (String. bs StandardCharsets/UTF_8))

(defn launch-failure
  "The result of a run that never started, for the run options opts: exit
   127, the reason in :err and :launched? false. With stdout to a file,
   :out is nil and :out-bytes 0 and :out-error nil are added."
  [^String reason opts]
  (cond-> {:exit 127
           :out ""
           :err reason
           :timed-out? false
           :launched? false
           :out-truncated? false
           :err-truncated? false}
    (:out opts) (assoc :out nil :out-bytes 0 :out-error nil)))

(defn result
  "The result of a run that started, for the run options opts, from its
   exit, whether it timed out and the finished parts of its stdout sink
   (out) and stderr sink (err): {:exit :out :err :timed-out? :launched?
   :out-truncated? :err-truncated?}, with :out nil and :out-bytes and
   :out-error added when stdout went to a file."
  [exit timed-out? opts out err]
  (merge {:exit exit
          :err (text (:bytes err))
          :timed-out? timed-out?
          :launched? true
          :err-truncated? (:dropped? err)}
         (if (:out opts)
           {:out nil :out-truncated? false :out-bytes (:written out) :out-error (:error out)}
           {:out (text (:bytes out)) :out-truncated? (:dropped? out)})))

;; Lines, for ready patterns

(def ^:private max-line-bytes
  "The bytes of a line a ready pattern is matched against; the rest of a
   longer line is not looked at."
  4096)

(def ^:private history-lines
  "How many of a stream's latest lines a ready pattern is matched against
   besides the lines that arrive while it waits."
  64)

(defn line-log
  "An empty log of a stream's lines: the partial line, the latest
   lines and the functions watching for new ones, under one lock."
  []
  {:lock (Object.)
   :partial (ByteArrayOutputStream.)
   :history (volatile! [])
   :watchers (volatile! #{})})

(defn- emit-line!
  "Ends the partial line: keeps it in the history and hands it to every
   watcher. Called under the log's lock."
  [{:keys [^ByteArrayOutputStream partial history watchers]}]
  (let [s (String. (.toByteArray partial) StandardCharsets/UTF_8)
        line (if (str/ends-with? s "\r") (subs s 0 (dec (count s))) s)]
    (.reset partial)
    (vswap! history (fn [h] (let [h (conj h line)] (if (> (count h) history-lines) (vec (rest h)) h))))
    (run! (fn [w] (w line)) @watchers)))

(defn- feed-lines!
  "Splits the n bytes of buf into lines. The bytes are searched for
   newlines through an ISO-8859-1 string, one char per byte, so the search
   is native on both runtimes; each line is decoded as UTF-8."
  [{:keys [lock ^ByteArrayOutputStream partial] :as log} ^bytes buf n]
  (let [n (long n)
        s (String. buf 0 (int n) StandardCharsets/ISO_8859_1)
        append! (fn [from to]
                  (let [k (min (- (long to) (long from)) (max 0 (- (long max-line-bytes) (.size partial))))]
                    (when (pos? k) (.write partial buf (int from) (int k)))))]
    (locking lock
      (loop [from 0]
        (let [i (.indexOf s "\n" (int from))]
          (if (neg? i)
            (append! from n)
            (do (append! from i)
                (emit-line! log)
                (recur (inc i)))))))))

(defn- flush-line!
  "Ends a last line without a newline at end of file."
  [{:keys [lock ^ByteArrayOutputStream partial] :as log}]
  (locking lock
    (when (pos? (.size partial))
      (emit-line! log))))

(defn watched
  "sink, with every chunk also split into lines on log."
  [sink log]
  (assoc sink
         :consume (fn [buf n] (feed-lines! log buf n) ((:consume sink) buf n))
         :eof (fn [] (flush-line! log))))

(defn watch!
  "Delivers matched once a line of log matches pattern, looking at the
   history first. Returns a function that stops watching."
  [{:keys [lock history watchers]} pattern matched]
  (let [w (fn [line] (when (re-find pattern line) (deliver matched true)))]
    (locking lock
      (if (some (fn [line] (re-find pattern line)) @history)
        (deliver matched true)
        (vswap! watchers conj w)))
    (fn [] (locking lock (vswap! watchers disj w)))))

(defn output-of
  "What `briko.process/output` answers for a started program, for its
   start options opts, from the parts its stdout sink (out) and stderr
   sink (err) hold so far: {:out :err :out-truncated? :err-truncated?},
   or :out nil with :out-bytes and :out-error for stdout in a file."
  [opts out err]
  (dissoc (result 0 false opts out err) :exit :timed-out? :launched?))
