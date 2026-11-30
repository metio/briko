;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.process.fake
  "A scripted `briko.process/Runner` for tests: it answers `run` and
   `start` from a script instead of launching anything, and records every
   call it was handed.

     (def runner (fake/runner [[[\"git\" \"--version\"] {:out \"git version 2.47.0\\n\"}]
                               [#(= \"kubectl\" (first %)) {:exit 1 :err \"forbidden\"}]
                               [[\"sleep\" \"60\"] (fake/timed-out)]
                               [[\"ssh\" \"-N\" \"bastion\"] {:out \"ready\\n\" :ports #{8443}}]]))
     (process/run [\"git\" \"--version\"] {:runner runner})
     (fake/calls runner) ;; => [{:op :run :argv [\"git\" \"--version\"] :opts {...}}]

   A rule is a pair of a matcher and a response, and the first rule whose
   matcher accepts the argv answers. A matcher is a vector of strings,
   matching that argv exactly, or a predicate of the argv. A response is
   a map, or a function of the argv and the options returning one, for a
   script whose answers depend on what happened before.

   A response map holds the parts of a result the test cares about; the
   rest are those of a program that exited 0 and wrote nothing:

     - :exit, the program's exit, an int from 0 to 255: 0 for `run`. For
       `start`, a program without :exit still runs, and one with it has
       already exited.
     - :out and :err, what the program wrote, strings: \"\".
     - :out-truncated? and :err-truncated?, whether the stream was longer
       than its limit: false.
     - :timed-out?, for `run`, whether the program overran its deadline;
       the run answers exit 124. `timed-out` builds it.
     - :launched?, whether the program could be launched; false answers
       exit 127 with :err as the reason. `not-launched` builds it.
     - :ports, for `start`, the loopback ports the program accepts
       connections on while it runs, for `wait-ready` with :port: none.
     - :on-term, how the program answers SIGTERM when it is stopped with
       a :stop-grace-ms above 0: :exit, ending as a program without a
       handler does, with 143; an int from 0 to 255, the exit its handler
       chooses; or :ignore, so SIGKILL ends it after the grace, with
       137: :exit. Without a grace a stopped program answers 137, as it
       does on the real runner. A stop is :stop from :on-start, a line
       callback that throws, and `close` of a running program; a run
       that overran its deadline answers 124 whatever :on-term says. The
       fake does not wait out the grace.

   A call no rule matches is recorded and then refused with ::unscripted,
   whose message and data name the argv, unless the runner was built with
   an :unmatched response. ::unscripted is not a refusal of
   briko.process, so a caller that turns those into exit 127 still fails
   loudly on a call its script forgot.

   The fake is interchangeable with `briko.process/local-runner` for the
   same call. briko.process checks the argv and the options before it
   calls any runner, so a call the real runner refuses is refused here
   too, and the fake builds its results with the functions of
   briko.process.output, so they carry exactly the keys, byte limits and
   UTF-8 decoding of real ones: :out nil with :out-bytes and :out-error
   when stdout goes to a file, which the fake writes as `run` would;
   :stopped? with :on-start, which is called with {:pid :stop} as `run`
   calls it; an empty :err when stderr is inherited or discarded, and :out
   nil when stdout is. The scripted :out and :err are handed to
   :on-out-line and :on-err-line line by line, a last line without a
   newline included, under :max-line-bytes, before `run` returns; for
   `start`, a program still running keeps its last partial line, as a
   real one would. A callback that throws makes `run` refuse with
   :briko.process/on-line-failed and stops a started program. The fake
   neither reads stdin nor looks at :dir, the environment or a stdin file;
   whether a program could be launched is what the script says. A test
   asserts that a program ran with the terminal, or with exactly some
   environment, from the options `calls` recorded.

   A pid of the fake is above 4194304, Linux's highest possible pid, so it
   never names a process on the host.

   The state of a fake, its log and its pid counter, belongs to the runner
   value, so two tests with two fakes share nothing."
  (:require [briko.protocol :as protocol]
            [briko.process :as process]
            [briko.process.output :as po])
  (:import (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal of this namespace carries."
  #{::unscripted ::invalid-script ::invalid-response})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Responses

(defn timed-out
  "The response of a run that overran its deadline: exit 124 with
   :timed-out? true, with the output in partial, a response map, as
   written before the deadline."
  ([] (timed-out nil))
  ([partial] (assoc partial :timed-out? true)))

(def ^:private not-launched-reason
  "The reason `not-launched` gives when the script names none, worded as
   the reasons of `briko.process/run` are."
  "could not run the program: not found")

(defn not-launched
  "The response of a program that could not be launched: exit 127 with
   :launched? false and reason, a string, in :err."
  ([] (not-launched not-launched-reason))
  ([reason] {:launched? false :err reason}))

(def ^:private response-checks
  "key -> [valid? description, the operations it is allowed for]."
  {:exit [(fn [x] (and (int? x) (<= 0 (long x) 255))) "an int from 0 to 255" #{:run :start}]
   :out [string? "a string" #{:run :start}]
   :err [string? "a string" #{:run :start}]
   :out-truncated? [boolean? "a boolean" #{:run :start}]
   :err-truncated? [boolean? "a boolean" #{:run :start}]
   :timed-out? [boolean? "a boolean" #{:run}]
   :launched? [boolean? "a boolean" #{:run :start}]
   :ports [(fn [x] (and (set? x) (every? (fn [p] (and (int? p) (<= 1 (long p) 65535))) x)))
           "a set of ints from 1 to 65535" #{:start}]
   :on-term [(fn [x] (or (#{:exit :ignore} x) (and (int? x) (<= 0 (long x) 255))))
             ":exit, :ignore or an int from 0 to 255" #{:run :start}]})

(defn- stopped-exit
  "The exit of the program of response when it is stopped under opts:
   137 without a grace or when it ignores SIGTERM, else the exit its
   :on-term names, 143 by default."
  [response {:keys [stop-grace-ms]}]
  (let [on-term (:on-term response :exit)]
    (cond
      (or (not (pos? (long (or stop-grace-ms 0)))) (= :ignore on-term)) 137
      (= :exit on-term) 143
      :else (long on-term))))

(defn- check-response!
  "Returns response, a response map for the operation op (:run, :start,
   or nil for either), or refuses with type when a key is unknown, not
   allowed for op, invalid, or contradicts another."
  [type op response]
  (when-not (map? response)
    (refuse! type "a response must be a map" {:op op}))
  (doseq [[k v] response
          :let [[valid? wanted ops] (get response-checks k)]]
    (cond
      (nil? valid?) (refuse! type (str "unknown response key " k) {:op op :key k})
      (and op (not (contains? ops op))) (refuse! type (str k " is not a response of " op) {:op op :key k})
      (not (valid? v)) (refuse! type (str k " must be " wanted) {:op op :key k})))
  (let [{:keys [exit timed-out? launched?]} response]
    (when (and (false? launched?) (or timed-out? (and exit (not= 127 exit))))
      (refuse! type "a program that was not launched answers 127 and cannot time out" {:op op}))
    (when (and timed-out? exit (not= 124 exit))
      (refuse! type "a timed-out run answers 124" {:op op})))
  response)

;; Rules

(defn- check-matcher!
  "Refuses with ::invalid-script unless m is a vector of strings or a
   function."
  [m]
  (when-not (or (fn? m) (and (vector? m) (every? string? m)))
    (refuse! ::invalid-script "a matcher must be a vector of strings or a predicate of the argv" {})))

(defn- check-response-spec!
  "Returns r, or refuses with ::invalid-script unless it is a function or
   a response map; a map is checked again for the operation that uses
   it."
  [r]
  (cond
    (fn? r) r
    (map? r) (check-response! ::invalid-script nil r)
    :else (refuse! ::invalid-script "a response must be a map or a function of the argv and the options" {})))

(defn- check-rules!
  "Returns rules as a vector of [matcher response], or refuses with
   ::invalid-script."
  [rules]
  (when-not (sequential? rules)
    (refuse! ::invalid-script "the rules must be a sequence of [matcher response] pairs" {}))
  (mapv (fn [rule]
          (when-not (and (vector? rule) (= 2 (count rule)))
            (refuse! ::invalid-script "a rule must be a [matcher response] pair" {}))
          (let [[m r] rule]
            (check-matcher! m)
            (check-response-spec! r)
            rule))
        rules))

(defn- matches?
  "Whether the matcher m accepts argv."
  [m argv]
  (if (fn? m) (boolean (m argv)) (= m argv)))

(defn- respond
  "The checked response of the rules, or of unmatched when none matches,
   for the operation op on argv with opts. Refuses with ::unscripted when
   neither answers."
  [rules unmatched op argv opts]
  (let [spec (or (some (fn [[m r]] (when (matches? m argv) r)) rules)
                 unmatched
                 (refuse! ::unscripted
                          (str "no rule of the fake runner matches " op " of " (pr-str argv))
                          {:op op :argv argv}))]
    (check-response! ::invalid-response op (if (fn? spec) (spec argv opts) spec))))

;; Answers

(defn- pour!
  "Hands the UTF-8 bytes of s to the sink."
  [sink ^String s]
  (let [bs (.getBytes (or s "") StandardCharsets/UTF_8)]
    (when (pos? (alength bs))
      ((:consume sink) bs (alength bs)))))

(defn- flagged
  "The result or output r with the truncation flags the response sets,
   for each stream that is captured under opts."
  [r response opts]
  (cond-> r
    (and (:out-truncated? response) (= :capture (po/out-mode opts))) (assoc :out-truncated? true)
    (and (:err-truncated? response) (= :capture (po/err-mode opts))) (assoc :err-truncated? true)))

(defn- lined
  "sink with its lines handed to on-line under opts when there is one,
   a throw recorded in line-error."
  [sink on-line {:keys [max-line-bytes]} line-error]
  (if on-line
    (po/lines sink on-line max-line-bytes (fn [t] (compare-and-set! line-error nil t)))
    sink))

(defn- end-of-output!
  "Ends the line splitting of sink, which hands over a last partial line."
  [sink]
  (when-let [eof (:eof sink)] (eof)))

(defn- on-start!
  "Calls on-start with {:pid :stop} as `briko.process/run` does, and
   returns a function answering whether :stop took effect. :stop answers
   true once, and false after the run returned, which done! marks. A
   callback that throws finishes the sinks and makes the run refuse with
   :briko.process/on-start-failed; an InterruptedException is rethrown
   with the interrupt flag set."
  [on-start pid sinks]
  (let [state (atom :running)
        finish! (fn [] (run! (fn [s] ((:finish s))) sinks))]
    (try
      (on-start {:pid pid :stop (fn [] (compare-and-set! state :running :stopped))})
      (catch InterruptedException e
        (finish!)
        (.interrupt (Thread/currentThread))
        (throw e))
      #_{:splint/disable [lint/catch-throwable]}
      (catch Throwable e
        (finish!)
        (throw (ex-info "the :on-start callback threw; the program was stopped"
                        {:type :briko.process/on-start-failed}
                        e))))
    (fn done! []
      (compare-and-set! state :running :done)
      (= :stopped @state))))

(defn- run-response
  "The result `briko.process/run` gives for response under opts, with
   pid for :on-start."
  [response {:keys [on-start err-keep max-err-bytes on-out-line on-err-line] :as opts} pid]
  (if (false? (:launched? response))
    (po/launch-failure (:err response not-launched-reason) opts)
    (let [out-sink (po/stdout-sink opts)]
      (if-let [reason (:failure out-sink)]
        (po/launch-failure reason opts)
        (let [err-capture? (= :capture (po/err-mode opts))
              err-sink (if err-capture? (po/capture-sink err-keep max-err-bytes) (po/discard-sink))
              line-error (atom nil)
              out-lines (if (po/piped? (po/out-mode opts)) (lined out-sink on-out-line opts line-error) out-sink)
              err-lines (if err-capture? (lined err-sink on-err-line opts line-error) err-sink)
              done! (when on-start (on-start! on-start pid [out-sink err-sink]))
              _ (when (po/piped? (po/out-mode opts))
                  (pour! out-lines (:out response))
                  (end-of-output! out-lines))
              _ (when err-capture?
                  (pour! err-lines (:err response))
                  (end-of-output! err-lines))
              stopped? (boolean (when done! (done!)))
              line-failed? (some? @line-error)
              ;; A program stopped from :on-start ends before any deadline.
              timed-out? (and (boolean (:timed-out? response)) (not stopped?) (not line-failed?))
              exit (cond (or stopped? line-failed?) (stopped-exit response opts) timed-out? 124 :else (:exit response 0))
              result (po/result exit timed-out? opts ((:finish out-sink)) ((:finish err-sink)))]
          (when line-failed?
            (throw (ex-info "an output line callback threw; the program was stopped"
                            {:type :briko.process/on-line-failed :exit exit}
                            @line-error)))
          (cond-> (flagged result response opts)
            on-start (assoc :stopped? stopped?)))))))

(defn- program
  "A `briko.process/Program` with pid that answers output with (output),
   watches lines with (watch stream pattern matched), accepts connections
   on ports while it runs, and has exit, nil while it runs. Ending it,
   by close or because it had exited already, calls (finish!) once; close
   ends a running one with stop-exit, and so does killed? answering true
   when it is made."
  [{:keys [pid output watch ports exit finish! killed? stop-exit]}]
  (let [lock (Object.)
        stop-exit (or stop-exit 137)
        exit (volatile! (if (and (nil? exit) killed? (killed?)) stop-exit exit))]
    (when @exit (finish!))
    (reify process/Program
      (-pid [_] pid)
      (-alive? [_] (locking lock (nil? @exit)))
      (-exit [_] (locking lock @exit))
      (-output [_] (output))
      (-watch [_ stream pattern matched] (watch stream pattern matched))
      (-accepts? [_ _ port _] (locking lock (and (nil? @exit) (contains? ports port))))
      (-close [_]
        (locking lock
          (when (nil? @exit)
            (vreset! exit stop-exit)
            (finish!))
          @exit)))))

(defn- start-response
  "The Program `briko.process/start` gives for response under opts, with
   pid."
  [response {:keys [max-err-bytes on-out-line on-err-line] :as opts} pid]
  (let [failed (fn [reason]
                 (let [output (dissoc (po/launch-failure reason opts) :exit :timed-out? :launched?)]
                   (program {:pid nil :exit 127 :ports #{}
                             :output (constantly output)
                             :watch (fn [_ _ _] (fn []))
                             :finish! (fn [])})))]
    (if (false? (:launched? response))
      (failed (:err response not-launched-reason))
      (let [out-sink (po/stdout-sink (assoc opts :out-keep :tail))]
        (if-let [reason (:failure out-sink)]
          (failed reason)
          (let [err-capture? (= :capture (po/err-mode opts))
                out-log (po/line-log)
                err-log (po/line-log)
                out-sink (po/watched out-sink out-log)
                err-sink (po/watched (if err-capture? (po/tail-sink max-err-bytes) (po/discard-sink)) err-log)
                line-error (atom nil)
                out-lines (lined out-sink on-out-line opts line-error)
                err-lines (lined err-sink on-err-line opts line-error)
                exited? (some? (:exit response))]
            (when (po/piped? (po/out-mode opts))
              (pour! out-lines (:out response))
              (when exited? (end-of-output! out-lines)))
            (when err-capture?
              (pour! err-lines (:err response))
              (when exited? (end-of-output! err-lines)))
            (program {:pid pid
                      :exit (:exit response)
                      :stop-exit (stopped-exit response opts)
                      :killed? (fn [] (some? @line-error))
                      :ports (:ports response #{})
                      :output (fn [] (cond-> (flagged (po/output-of opts ((:peek out-sink)) ((:peek err-sink))) response opts)
                                       @line-error (assoc :on-line-failed? true)))
                      :watch (fn [stream pattern matched]
                               (po/watch! (if (= :err stream) err-log out-log) pattern matched))
                      :finish! (fn []
                                 ((:finish out-sink))
                                 ((:finish err-sink)))})))))))

;; The runner

(defprotocol ^:private Recorder
  "The log of a fake runner."
  (-calls [runner] "Every call so far, in order."))

(defn runner
  "A `briko.process/Runner` answering from rules, a sequence of [matcher
   response] pairs as the namespace docstring describes. Options:

     - :unmatched, the response, map or function, for a call no rule
       matches: none, so such a call is refused with ::unscripted.

   Refuses with ::invalid-script when a rule, matcher or response is
   malformed. A response function's answer is checked when it is called,
   and refused there with ::invalid-response."
  ([rules] (runner rules nil))
  ([rules opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-script "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:unmatched} (keys opts)))]
     (refuse! ::invalid-script (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (let [rules (check-rules! rules)
         unmatched (some-> (:unmatched opts) check-response-spec!)
         log (atom [])
         pids (atom 4194304)
         answer (fn [op argv opts]
                  (let [argv (vec argv)]
                    (swap! log conj {:op op :argv argv :opts opts})
                    (respond rules unmatched op argv opts)))]
     (reify
       process/Runner
       (-run [_ argv opts]
         (run-response (answer :run argv opts) opts (swap! pids inc)))
       (-start [_ argv opts]
         (start-response (answer :start argv opts) opts (swap! pids inc)))
       Recorder
       (-calls [_] @log)))))

(defn calls
  "Every call the fake runner was handed, in order, as maps {:op :argv
   :opts}: :op is :run or :start, :argv the argv as a vector, and :opts
   the options the runner received, merged over `briko.process/defaults`
   or `briko.process/start-defaults` and without :runner. A call no rule
   matched is in the log too. A call briko.process refused never reached
   the runner and is not."
  [fake]
  (when-not (protocol/implements? Recorder fake)
    (refuse! ::invalid-script "not a runner built by briko.process.fake/runner" {}))
  (-calls fake))
