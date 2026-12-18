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
           (java.nio ByteBuffer CharBuffer)
           (java.nio.charset CharsetDecoder CodingErrorAction StandardCharsets)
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
  "A sink of consume and finish under one lock, which answers :open?,
   whether it was not finished yet. With so-far, the sink also answers
   :peek, so-far called under the lock: its part of the result so far,
   without finishing."
  ([consume finish] (locked-sink consume finish nil))
  ([consume finish so-far]
   (let [lock (Object.)
         open (volatile! true)]
     (cond-> {:consume (fn [buf n] (locking lock (and @open (consume buf n))))
              :finish (fn [] (locking lock (vreset! open false) (finish)))
              :open? (fn [] (locking lock @open))}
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

(defn out-mode
  "Where stdout goes under the run or start options opts: :capture,
   :file, :inherit or :discard."
  [{:keys [out]}]
  (cond (nil? out) :capture
        (map? out) :file
        :else out))

(defn err-mode
  "Where stderr goes under the run or start options opts: :capture,
   :inherit or :discard."
  [{:keys [err inherit-err?]}]
  (or err (if inherit-err? :inherit :capture)))

(defn piped?
  "Whether a stream in mode travels through a pipe this process reads."
  [mode]
  (contains? #{:capture :file} mode))

(defn stdout-sink
  "The sink for stdout under the run or start options opts: a file sink
   writing to the file of :out {:file path}, a capture sink keeping
   :max-out-bytes as :out-keep says, or a discarding one when stdout is
   inherited or discarded. Returns {:failure reason} when the file cannot
   be opened."
  [{:keys [out out-keep max-out-bytes] :as opts}]
  (case (out-mode opts)
    :file (try
            (file-sink (open-output-file (:file out)))
            (catch IOException e
              {:failure (str "could not open the stdout file: " (reason e))}))
    :capture (capture-sink out-keep max-out-bytes)
    (discard-sink)))

(defn- text
  "bs decoded as UTF-8, malformed bytes replaced."
  ^String [^bytes bs]
  (String. bs StandardCharsets/UTF_8))

(defn launch-failure
  "The result of a run that never started, for the run options opts: exit
   127, the reason in :err and :launched? false. With stdout to a file,
   :out is nil and :out-bytes 0 and :out-error nil are added; with stdout
   inherited or discarded, :out is nil; with :out-raw?, :out is an empty byte array."
  [^String reason opts]
  (cond-> {:exit 127
           :out ""
           :err reason
           :timed-out? false
           :launched? false
           :out-truncated? false
           :err-truncated? false}
    (= :file (out-mode opts)) (assoc :out nil :out-bytes 0 :out-error nil)
    (#{:inherit :discard} (out-mode opts)) (assoc :out nil)
    (and (:out-raw? opts) (= :capture (out-mode opts))) (assoc :out (byte-array 0))))

(defn result
  "The result of a run that started, for the run options opts, from its
   exit, whether it timed out and the finished parts of its stdout sink
   (out) and stderr sink (err): {:exit :out :err :timed-out? :launched?
   :out-truncated? :err-truncated?}, with :out nil and :out-bytes and
   :out-error added when stdout went to a file, and :out nil when it was
   inherited or discarded. :out is a byte array with :out-raw?."
  [exit timed-out? opts out err]
  (merge {:exit exit
          :err (text (:bytes err))
          :timed-out? timed-out?
          :launched? true
          :err-truncated? (:dropped? err)}
         (case (out-mode opts)
           :file {:out nil :out-truncated? false :out-bytes (:written out) :out-error (:error out)}
           :capture {:out (if (:out-raw? opts) (:bytes out) (text (:bytes out))) :out-truncated? (:dropped? out)}
           {:out nil :out-truncated? false})))

;; Lines, for callbacks

(defn- whole-prefix
  "The length of the longest prefix of the first n bytes of bs that ends
   on a whole UTF-8 character, so a line cut at its byte limit does not
   end in half a character."
  ^long [^bytes bs n]
  (let [n (long n)
        lead (loop [i (dec n) seen 0]
               (cond
                 (or (neg? i) (= 3 seen)) -1
                 (continuation-byte? (aget bs i)) (recur (dec i) (inc seen))
                 :else i))]
    (if (neg? lead)
      n
      (let [b (bit-and (long (aget bs lead)) 0xFF)
            width (cond (< b 0x80) 1 (= 0xC0 (bit-and b 0xE0)) 2 (= 0xE0 (bit-and b 0xF0)) 3 (= 0xF0 (bit-and b 0xF8)) 4 :else 1)]
        (if (< (- n lead) width) lead n)))))

(defn- taking
  "sink's :consume, remembering a refusal, beside :taking?, which answers
   whether sink still takes chunks: it refused none and, if it answers
   :open?, was not finished. A callback wrapper hands nothing over once
   :taking? answers false, so a run that returned calls none of its
   callbacks again."
  [sink]
  (let [refused (volatile! false)
        open? (:open? sink)]
    {:consume (fn [buf n] (let [more? ((:consume sink) buf n)] (when-not more? (vreset! refused true)) more?))
     :taking? (fn [] (and (not @refused) (or (nil? open?) (boolean (open?)))))}))

(defn lines
  "sink, with every chunk also split into lines on \\n, each handed to
   on-line as a string without its line end (a \\r before the \\n is
   dropped too) on the thread reading the stream, after the sink took the
   chunk; a chunk the sink no longer takes, because the run it belongs
   to has returned, is not handed over. A last line without a newline is
   handed over at end of file, if the sink still takes chunks then. A
   line longer than max-line-bytes is cut to its first max-line-bytes
   bytes, at a whole UTF-8 character, and the rest of it is dropped, so a
   program cannot make this process hold a line without bound. A
   callback that throws gets no further line; failed! is called once
   with what it threw, and the sink still reads to the end."
  [sink on-line max-line-bytes failed!]
  (let [taken (taking sink)
        partial (ByteArrayOutputStream.)
        limit (long max-line-bytes)
        dead (volatile! false)
        emit! (fn []
                (let [bs (.toByteArray partial)
                      n (alength bs)
                      cr? (and (pos? n) (= 13 (aget bs (dec n))))
                      len (cond
                            (and cr? (<= n (inc limit))) (dec n)
                            (< limit n) (whole-prefix bs limit)
                            :else n)
                      line (String. bs 0 (int len) StandardCharsets/UTF_8)]
                  (.reset partial)
                  (when-not @dead
                    (try
                      (on-line line)
                      #_{:splint/disable [lint/catch-throwable]}
                      (catch Throwable t
                        (vreset! dead true)
                        (failed! t))))))
        feed! (fn [^bytes buf n]
                (let [n (long n)
                      s (String. buf 0 (int n) StandardCharsets/ISO_8859_1)
                      append! (fn [from to]
                                ;; one byte of room past the limit keeps the
                                ;; \r of a line end at the limit
                                (let [k (min (- (long to) (long from)) (max 0 (- (inc limit) (.size partial))))]
                                  (when (pos? k) (.write partial buf (int from) (int k)))))]
                  (loop [from 0]
                    (let [i (.indexOf s "\n" (int from))]
                      (if (neg? i)
                        (append! from n)
                        (do (append! from i)
                            (emit!)
                            (recur (inc i))))))))]
    (assoc sink
           :consume (fn [buf n] (let [more? ((:consume taken) buf n)] (when more? (feed! buf n)) more?))
           :eof (let [eof (:eof sink)]
                  (fn []
                    (when (and (pos? (.size partial)) ((:taking? taken))) (emit!))
                    (when eof (eof)))))))

;; Text, for callbacks

(defn- utf8-decoder
  "A UTF-8 decoder that replaces malformed input with U+FFFD."
  ^CharsetDecoder []
  (-> StandardCharsets/UTF_8
      (.newDecoder)
      (.onMalformedInput CodingErrorAction/REPLACE)
      (.onUnmappableCharacter CodingErrorAction/REPLACE)))

(defn texts
  "sink, with every chunk also decoded as UTF-8 and handed to on-text as a
   string as soon as it was read, on the thread reading the stream, after
   the sink took the chunk; a chunk the sink no longer takes, because the
   run it belongs to has returned, is not handed over. The bytes of a character split between two
   reads are held back until the rest of it arrives, so no string ends in
   half a character; malformed bytes become U+FFFD, and so does a
   character left incomplete at end of file while the sink still takes
   chunks. A chunk that completes no character calls nothing. At most
   three bytes are ever held back, so memory stays bounded whatever the
   program writes. A callback that throws gets no further text; failed!
   is called once with what it threw, and the sink still reads to the
   end."
  [sink on-text failed!]
  (let [taken (taking sink)
        decoder (utf8-decoder)
        ;; the bytes of an incomplete character, at most three
        held (volatile! (byte-array 0))
        dead (volatile! false)
        emit! (fn [^CharBuffer out]
                (.flip out)
                (when (and (.hasRemaining out) (not @dead))
                  (try
                    (on-text (str out))
                    #_{:splint/disable [lint/catch-throwable]}
                    (catch Throwable t
                      (vreset! dead true)
                      (failed! t)))))
        decode! (fn [^bytes bs n end?]
                  (let [^bytes before @held
                        k (alength before)
                        n (long n)
                        in (ByteBuffer/allocate (int (+ k n)))
                        out (CharBuffer/allocate (int (+ k n 1)))]
                    (.put in before)
                    (.put in bs 0 (int n))
                    (.flip in)
                    (.decode decoder in out (boolean end?))
                    (when end? (.flush decoder out))
                    (let [rest (byte-array (.remaining in))]
                      (.get in rest)
                      (vreset! held rest))
                    (emit! out)))]
    (assoc sink
           :consume (fn [buf n] (let [more? ((:consume taken) buf n)] (when more? (decode! buf n false)) more?))
           :eof (let [eof (:eof sink)]
                  (fn []
                    (when (and (pos? (alength ^bytes @held)) (not @dead) ((:taking? taken))) (decode! (byte-array 0) 0 true))
                    (when eof (eof)))))))

(defn with-callbacks
  "sink with the output callbacks opts names for stream, :out or :err:
   its lines handed to :on-out-line or :on-err-line under
   :max-line-bytes (`lines`), its text to :on-out-text or :on-err-text
   (`texts`). Either callback throwing calls failed! with what it threw."
  [sink stream opts failed!]
  (let [[on-line on-text] (case stream
                            :out [(:on-out-line opts) (:on-out-text opts)]
                            :err [(:on-err-line opts) (:on-err-text opts)])]
    (cond-> sink
      on-line (lines on-line (:max-line-bytes opts) failed!)
      on-text (texts on-text failed!))))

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
  "sink, with every chunk also split into lines on log. The chunk goes to
   sink first, so a watcher a line fires finds that line in the output
   already; consume answers what sink's consume answered."
  [sink log]
  (assoc sink
         :consume (fn [buf n]
                    (let [more? ((:consume sink) buf n)]
                      (feed-lines! log buf n)
                      more?))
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
