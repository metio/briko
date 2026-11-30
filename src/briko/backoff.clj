;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.backoff
  "Exponential backoff between restarts of something that keeps
   returning or failing, such as a watcher or a reconnecting client.

   A policy (`policy`, over `defaults`) waits :first-ms before the first
   restart and multiplies the wait by :factor after each one, up to
   :max-ms. With :stable-ms, a run that lasted at least that long counts
   as healthy and the next wait starts over at :first-ms, so a service
   that failed twice an hour ago is not restarted a minute late forever.

   `next-delay` is the pure step: a policy, the state it returned last
   time (nil at first) and how long the last run lasted, in, the wait
   and the next state out. `delays` lists the waits of a run that never
   becomes stable. `supervise!` runs a function again and again with
   those waits between the runs, sleeping and measuring on a
   briko.clock `Clock` (:clock), so a test drives it with
   briko.clock.fake and waits for nothing.

   Every refusal is an ex-info whose data carries a :type from
   `refusal-types`."
  (:require [briko.clock :as clock]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-options})

(defn- refuse!
  "Throws an ex-info with message whose data carries :type
   ::invalid-options."
  [message]
  (throw (ex-info message {:type ::invalid-options})))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def defaults
  "The policy options and their defaults.

   - :first-ms, the wait before the first restart, and after a stable
     run: 1000.
   - :max-ms, the longest wait: 60000.
   - :factor, what each wait is multiplied by for the next, an int from
     1 (1 keeps the wait fixed): 2.
   - :stable-ms, how long a run must last for the next wait to start
     over at :first-ms, or nil for never: nil."
  {:first-ms 1000 :max-ms 60000 :factor 2 :stable-ms nil})

(def ^:private max-ms
  "The longest wait any option may name: about 24 days, the largest
   timed wait the JDK accepts as an int of milliseconds."
  Integer/MAX_VALUE)

(defn- ms?
  "Whether x is an int of milliseconds from lo to `max-ms`."
  [lo x]
  (and (int? x) (<= (long lo) (long x) (long max-ms))))

(defn policy
  "The options opts merged over `defaults`, checked: :first-ms an int
   from 0, :max-ms one from :first-ms, both at most Integer/MAX_VALUE,
   :factor an int from 1 to 1000, and :stable-ms nil or a positive int.
   Unknown options are refused, so a misspelt :max-ms cannot fall back
   to the default unnoticed."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! "the options must be a map"))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! (str "unknown options " (pr-str (vec unknown)))))
  (let [{:keys [first-ms max-ms factor stable-ms] :as p} (merge defaults opts)]
    (when-not (ms? 0 first-ms)
      (refuse! ":first-ms must be an int of milliseconds from 0 to Integer/MAX_VALUE"))
    (when-not (ms? first-ms max-ms)
      (refuse! ":max-ms must be an int of milliseconds from :first-ms to Integer/MAX_VALUE"))
    (when-not (and (int? factor) (<= 1 (long factor) 1000))
      (refuse! ":factor must be an int from 1 to 1000"))
    (when-not (or (nil? stable-ms) (ms? 1 stable-ms))
      (refuse! ":stable-ms must be nil or a positive int of milliseconds"))
    (assoc p ::checked true)))

(defn- checked
  "p when `policy` built it, else the policy of p as options."
  [p]
  (if (::checked p) p (policy p)))

(defn next-delay
  "After a run that lasted ran-ms: {:wait-ms :state}, the wait before the
   next run and the state to pass next time. state is what the last call
   returned, or nil before the first. A run of at least :stable-ms starts
   the waits over at :first-ms."
  [p state ran-ms]
  (let [{:keys [first-ms max-ms factor stable-ms]} (checked p)]
    (when-not (or (nil? state) (ms? 0 state))
      (refuse! "the state must be nil or what next-delay returned"))
    (when-not (and (int? ran-ms) (<= 0 (long ran-ms)))
      (refuse! "the run time must be an int of milliseconds from 0"))
    (let [wait (if (or (nil? state) (and stable-ms (<= (long stable-ms) (long ran-ms))))
                 (long first-ms)
                 (long state))]
      {:wait-ms wait
       :state (min (long max-ms) (* wait (long factor)))})))

(defn delays
  "The waits of policy p between runs that never become stable, as a
   lazy infinite sequence: :first-ms, then each multiplied by :factor up
   to :max-ms."
  [p]
  (let [p (checked p)]
    (map :wait-ms (rest (iterate (fn [{:keys [state]}] (next-delay p state 0)) {:state nil})))))

(def supervise-defaults
  "The options of `supervise!` beside the policy options of `defaults`.

   - :clock, the briko.clock `Clock` it sleeps and measures on, or nil
     for `briko.clock/system`: nil.
   - :on-exit, a function called after each run, before the wait, with
     {:runs :ran-ms :wait-ms :value :error}: how many runs ended so far,
     how long this one lasted, the wait before the next, and what it
     returned or the exception it threw. nil does nothing: nil.
   - :stop?, a predicate over the same map; true ends `supervise!`,
     which returns that map instead of waiting: nil, never."
  {:clock nil :on-exit nil :stop? nil})

(defn supervise!
  "Runs (f) again and again until :stop? says so or the thread is
   interrupted, waiting between two runs as the policy in opts says.
   Options are those of `defaults` and `supervise-defaults`.

   An exception f throws ends that run like a return, with :error set; an
   InterruptedException and any Error are not caught and end
   `supervise!`. A sleep interrupted between runs throws
   InterruptedException with the interrupt flag set, so a supervised
   daemon thread stops when it is interrupted. Returns the map of the run
   :stop? accepted."
  [f opts]
  (when-not (ifn? f)
    (refuse! "f must be a function"))
  (when-not (or (nil? opts) (map? opts))
    (refuse! "the options must be a map"))
  (let [own (select-keys opts (keys supervise-defaults))
        {:keys [on-exit stop?]} (merge supervise-defaults own)
        p (policy (apply dissoc opts (keys supervise-defaults)))
        c (clock/of (:clock own))]
    (when-not (or (nil? on-exit) (ifn? on-exit))
      (refuse! ":on-exit must be nil or a function"))
    (when-not (or (nil? stop?) (ifn? stop?))
      (refuse! ":stop? must be nil or a function"))
    (loop [state nil runs 1]
      (let [start (clock/mono-ns c)
            outcome (try {:value (f)}
                         (catch InterruptedException e (throw e))
                         (catch Exception e {:error e}))
            ran-ms (clock/elapsed-ms c start)
            {:keys [wait-ms] :as step} (next-delay p state ran-ms)
            exit (merge {:runs runs :ran-ms ran-ms :wait-ms wait-ms :value nil :error nil} outcome)]
        (when on-exit (on-exit exit))
        (if (and stop? (stop? exit))
          exit
          (do (clock/sleep! c wait-ms)
              (recur (:state step) (inc runs))))))))
