;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.clock
  "Time as one seam: a `Clock` tells the wall-clock time, reads a
   monotonic counter and sleeps, and a deadline is a value computed on
   that counter.

   `system` is this machine's clock. briko.clock.fake is a scripted one
   that moves only when told to or when something sleeps on it, so a test
   of a timeout or a retry neither waits nor races. A brick that reads
   time takes its clock as the :clock option, `system` when nil, and the
   caller hands a fake to the one call under test.

   Two readings, for two purposes:

     - `wall-ms`, milliseconds since the epoch, for timestamps and for
       dates a server sends, such as an HTTP Retry-After date. It jumps
       when the system time is set or stepped by NTP.
     - `mono-ns`, a monotonic count of nanoseconds from an arbitrary
       origin, for durations and deadlines. It never jumps, so a step of
       the wall clock neither extends a timeout nor fires it at once.

   A deadline (`deadline`) is a moment on the monotonic counter of one
   clock. `remaining-ms` rounds up, so a deadline with half a
   millisecond left still has 1 ms left and 0 means it has passed: code
   that refuses at zero never refuses early. Arithmetic on readings wraps
   instead of throwing, as System/nanoTime's contract requires, and a
   timeout is bounded (`max-timeout-ms`), so a deadline is always within
   half the counter's range of the reading it started from.

   Every refusal is an ex-info whose data carries a :type from
   `refusal-types`."
  (:require [briko.protocol :as protocol]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(defn- refuse!
  "Throws an ex-info with message whose data carries :type
   ::invalid-arguments."
  [message]
  (throw (ex-info message {:type ::invalid-arguments})))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; The seam

(defprotocol Clock
  "The time a brick reads and waits on: `system`, the fake of
   briko.clock.fake, or a caller's own. Call `wall-ms`, `mono-ns` and
   `sleep!`, not these methods."
  (-wall-ms [clock]
    "Milliseconds since the epoch.")
  (-mono-ns [clock]
    "A monotonic count of nanoseconds from an arbitrary origin; only the
     difference between two readings of the same clock means anything.")
  (-sleep-ms [clock ms]
    "Returns after ms milliseconds, ms an int from 0 to `max-sleep-ms`,
     or throws InterruptedException when the thread is interrupted."))

(def max-sleep-ms
  "The longest sleep `sleep!` takes, about 292 years: the most
   milliseconds whose nanoseconds fit a long, so a clock can move its
   monotonic counter by the whole sleep."
  (quot Long/MAX_VALUE 1000000))

(defrecord ^:private SystemClock []
  Clock
  (-wall-ms [_] (System/currentTimeMillis))
  (-mono-ns [_] (System/nanoTime))
  (-sleep-ms [_ ms] (Thread/sleep (long ms))))

(def system
  "The `Clock` of this machine: System/currentTimeMillis,
   System/nanoTime and Thread/sleep."
  (->SystemClock))

(defn clock?
  "Whether x implements `Clock`."
  [x]
  (protocol/implements? Clock x))

(defn- check-clock!
  "Refuses clock unless it implements `Clock`."
  [clock]
  (when-not (clock? clock)
    (refuse! "expected a briko.clock/Clock")))

(defn of
  "The clock an option names: clock itself, or `system` when it is nil.
   Refuses anything else, so a brick can resolve its :clock option in
   one call."
  [clock]
  (if (nil? clock)
    system
    (do (check-clock! clock) clock)))

(defn wall-ms
  "Milliseconds since the epoch on clock."
  ^long [clock]
  (check-clock! clock)
  (long (-wall-ms clock)))

(defn mono-ns
  "The monotonic reading of clock in nanoseconds; compare two readings
   only by their difference."
  ^long [clock]
  (check-clock! clock)
  (long (-mono-ns clock)))

(defn sleep!
  "Waits ms milliseconds on clock, ms an int from 0 to `max-sleep-ms`;
   a longer sleep is refused before it reaches the clock. An interrupted
   thread throws InterruptedException with its interrupt flag set, so a
   caller further up still sees it."
  [clock ms]
  (check-clock! clock)
  (when-not (and (int? ms) (<= 0 (long ms) (long max-sleep-ms)))
    (refuse! (str "a sleep must be an int of milliseconds from 0 to " max-sleep-ms)))
  (try
    (-sleep-ms clock (long ms))
    (catch InterruptedException e
      (.interrupt (Thread/currentThread))
      (throw e)))
  nil)

;; Deadlines

(def max-timeout-ms
  "The longest timeout a deadline takes, about 146 years: half the range
   of the monotonic counter, so the difference between a deadline and any
   reading taken before it passes keeps its sign."
  (quot Long/MAX_VALUE 2000000))

(defrecord Deadline [clock ^long at-ns ^long timeout-ms])

(defn deadline
  "The deadline timeout-ms milliseconds from now on clock, or nil for
   :none, which `remaining-ms` reads as no deadline. timeout-ms is an int
   from 0 to `max-timeout-ms`; 0 is a deadline that has passed already.
   The value carries its clock, so it is never read against another."
  [clock timeout-ms]
  (check-clock! clock)
  (cond
    (= :none timeout-ms) nil
    (and (int? timeout-ms) (<= 0 (long timeout-ms) (long max-timeout-ms)))
    (->Deadline clock
                (unchecked-add (mono-ns clock) (unchecked-multiply 1000000 (long timeout-ms)))
                (long timeout-ms))
    :else (refuse! (str "a timeout must be :none or an int of milliseconds from 0 to " max-timeout-ms))))

(defn deadline?
  "Whether x is a deadline from `deadline`."
  [x]
  (instance? Deadline x))

(defn- check-deadline!
  "Refuses d unless it is nil or a deadline."
  [d]
  (when-not (or (nil? d) (deadline? d))
    (refuse! "expected a briko.clock deadline or nil")))

(defn remaining-ns
  "Nanoseconds left before deadline d, 0 once it has passed, and
   Long/MAX_VALUE for nil, no deadline."
  ^long [d]
  (check-deadline! d)
  (if d
    (max 0 (unchecked-subtract (long (:at-ns d)) (mono-ns (:clock d))))
    Long/MAX_VALUE))

(defn remaining-ms
  "Milliseconds left before deadline d, rounded up, so a partial
   millisecond counts as time left and 0 means the deadline has passed;
   Long/MAX_VALUE for nil, no deadline."
  ^long [d]
  (if d
    (let [ns (remaining-ns d)]
      (+ (quot ns 1000000) (if (zero? (rem ns 1000000)) 0 1)))
    Long/MAX_VALUE))

(defn expired?
  "Whether deadline d has passed; never for nil, no deadline."
  [d]
  (zero? (remaining-ns d)))

(defn wait-ms
  "How long to block for at most cap-ms milliseconds without
   overrunning deadline d: the smaller of cap-ms and `remaining-ms`, at
   least 1, because a timed wait of 0 means 'forever' to Object.wait and
   Thread.join. Check `expired?` before waiting."
  ^long [d cap-ms]
  (when-not (and (int? cap-ms) (pos? (long cap-ms)))
    (refuse! "the cap must be a positive int of milliseconds"))
  (max 1 (min (long cap-ms) (remaining-ms d))))

(defn elapsed-ms
  "Whole milliseconds since start-ns, a `mono-ns` reading of clock,
   rounded down and never negative."
  ^long [clock start-ns]
  (when-not (int? start-ns)
    (refuse! "the start must be a mono-ns reading"))
  (max 0 (quot (unchecked-subtract (mono-ns clock) (long start-ns)) 1000000)))
