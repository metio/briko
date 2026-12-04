;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.clock.fake
  "A scripted `briko.clock/Clock` for tests: its time moves only when the
   test moves it or when code sleeps on it, so a timeout, a retry pause or
   a backoff is tested without waiting and without racing the scheduler.

     (def c (fake/clock {:wall-ms 1700000000000}))
     (clock/sleep! c 2000)   ; returns at once
     (fake/sleeps c)         ; => [2000]
     (clock/wall-ms c)       ; => 1700000002000
     (fake/advance! c 500)   ; both readings move 500 ms
     (fake/set-wall! c 0)    ; the wall clock steps back, the monotonic one does not

   A sleep is recorded, moves both readings forward by its length and
   then calls :on-sleep, if given, with the length, on the sleeping
   thread; a test stops a loop after so many sleeps by throwing from it,
   or cancels something at a chosen moment. A sleep on an interrupted
   thread throws InterruptedException and clears the flag, as
   Thread/sleep does, so interrupt handling is tested too.

   The wall clock never wraps: an advance that would carry it past
   Long/MAX_VALUE is refused, and leaves the clock as it was, while a
   sleep stops it at Long/MAX_VALUE, because a sleep takes every length
   `briko.clock/sleep!` admits, up to `briko.clock/max-sleep-ms`. The
   monotonic counter wraps, as System/nanoTime does.

   With :tick-ns, every monotonic reading moves the counter forward by
   that many nanoseconds after it was read, so code that polls the
   counter between real waits still sees time pass.

   The state belongs to the clock value: two tests with two clocks share
   nothing. Every function is safe to call from several threads.

   Every refusal is an ex-info whose data carries a :type from
   `refusal-types`."
  (:require [briko.clock :as clock]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::invalid-script})

(defn- refuse!
  "Throws an ex-info with message whose data carries :type
   ::invalid-script."
  [message]
  (throw (ex-info message {:type ::invalid-script})))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def ^:private max-move-ms
  "The longest sleep or advance in milliseconds whose nanoseconds fit a
   long."
  clock/max-sleep-ms)

(defn- add-wall
  "wall-ms moved forward by ms, refused when it would pass
   Long/MAX_VALUE."
  ^long [wall-ms ms]
  (when (< (- Long/MAX_VALUE (long ms)) (long wall-ms))
    (refuse! "the move would carry the wall clock past Long/MAX_VALUE"))
  (+ (long wall-ms) (long ms)))

(defn- sleep-wall
  "wall-ms moved forward by ms, stopping at Long/MAX_VALUE."
  ^long [wall-ms ms]
  (if (< (- Long/MAX_VALUE (long ms)) (long wall-ms))
    Long/MAX_VALUE
    (+ (long wall-ms) (long ms))))

(defrecord ^:private FakeClock [state on-sleep tick-ns]
  clock/Clock
  (-wall-ms [_] (:wall-ms @state))
  (-mono-ns [_]
    (let [[before _] (swap-vals! state update :mono-ns unchecked-add (long tick-ns))]
      (:mono-ns before)))
  (-sleep-ms [_ ms]
    (when (Thread/interrupted)
      (throw (InterruptedException. "sleep interrupted")))
    (when (< (long max-move-ms) (long ms))
      (refuse! (str "a sleep on the fake clock must be at most " max-move-ms " ms")))
    (swap! state (fn [s]
                   (-> s
                       (update :wall-ms sleep-wall ms)
                       (update :sleeps conj ms)
                       (update :mono-ns unchecked-add (* 1000000 (long ms))))))
    (when on-sleep (on-sleep ms))))

(def defaults
  "The options of `clock` and their defaults.

   - :wall-ms, the wall-clock time it starts at, in milliseconds since
     the epoch: 0.
   - :mono-ns, the monotonic reading it starts at: 0.
   - :tick-ns, how far every monotonic reading moves the counter after
     it was read, an int from 0: 0.
   - :on-sleep, a function called with the length of every sleep once
     the time has moved, or nil: nil."
  {:wall-ms 0 :mono-ns 0 :tick-ns 0 :on-sleep nil})

(defn clock
  "A fake `briko.clock/Clock` with the options of `defaults`. Unknown
   options and values of the wrong type are refused with
   ::invalid-script."
  ([] (clock nil))
  ([opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! "the options must be a map"))
   (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
     (refuse! (str "unknown options " (pr-str (vec unknown)))))
   (let [{:keys [wall-ms mono-ns tick-ns on-sleep]} (merge defaults opts)]
     (when-not (and (int? wall-ms) (int? mono-ns))
       (refuse! ":wall-ms and :mono-ns must be ints"))
     (when-not (and (int? tick-ns) (<= 0 (long tick-ns)))
       (refuse! ":tick-ns must be an int from 0"))
     (when-not (or (nil? on-sleep) (ifn? on-sleep))
       (refuse! ":on-sleep must be nil or a function"))
     (->FakeClock (atom {:wall-ms (long wall-ms) :mono-ns (long mono-ns) :sleeps []})
                  on-sleep
                  (long tick-ns)))))

(defn- check-fake!
  "Refuses c unless `clock` built it."
  [c]
  (when-not (instance? FakeClock c)
    (refuse! "not a clock built by briko.clock.fake/clock")))

(defn advance-ns!
  "Moves both readings of c forward by ns nanoseconds, an int from 0;
   the wall clock by the whole milliseconds that makes. Returns nil."
  [c ns]
  (check-fake! c)
  (when-not (and (int? ns) (<= 0 (long ns)))
    (refuse! "an advance must be an int from 0"))
  (swap! (:state c) (fn [s]
                      (-> s
                          (update :mono-ns unchecked-add (long ns))
                          (update :wall-ms add-wall (quot (long ns) 1000000)))))
  nil)

(defn advance!
  "Moves both readings of c forward by ms milliseconds, an int from 0.
   Returns nil."
  [c ms]
  (when-not (and (int? ms) (<= 0 (long ms) (long max-move-ms)))
    (refuse! "an advance must be an int of milliseconds from 0"))
  (advance-ns! c (* 1000000 (long ms))))

(defn set-wall!
  "Sets the wall-clock reading of c to ms, forward or back, leaving the
   monotonic reading alone: what an NTP step or a changed system time
   does to a real clock. Returns nil."
  [c ms]
  (check-fake! c)
  (when-not (int? ms)
    (refuse! "the wall-clock time must be an int of milliseconds"))
  (swap! (:state c) assoc :wall-ms (long ms))
  nil)

(defn sleeps
  "Every sleep c was asked for, in milliseconds, in order."
  [c]
  (check-fake! c)
  (:sleeps @(:state c)))
