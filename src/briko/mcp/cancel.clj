;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.cancel
  "Cancellation signals for the requests a briko.mcp server runs.

   A token says whether its request should stop, and why. It is
   cancelled by `cancel!` (a client's `notifications/cancelled`, a
   closed stream, a server shutting down), by its deadline passing, or
   by its parent being cancelled, so a transport can tie a request to the
   connection it arrived on. The first reason wins and stays. A handler
   reads `cancelled?` between steps; nothing interrupts it.

   Time comes from the token's clock, `System/nanoTime` unless the
   caller passes another, so a test can move it by hand.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`.")

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

(defn system-clock
  "The monotonic clock tokens read unless given another: nanoseconds."
  ^long []
  (System/nanoTime))

(defrecord Token [state deadline parent clock])

(defn token
  "A token that is not cancelled. `opts`: :deadline-ms, after which it
   reads as cancelled with reason :deadline; :parent, a token whose
   cancellation it shares; :clock, a function of no arguments returning
   nanoseconds. Other options and values of another type are refused
   with ::invalid-arguments."
  ([] (token nil))
  ([{:keys [deadline-ms parent clock] :as opts}]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:deadline-ms :parent :clock} (keys opts))))
     (throw (ex-info "a token takes :deadline-ms, :parent and :clock" {:type ::invalid-arguments})))
   (when-not (or (nil? deadline-ms) (and (int? deadline-ms) (pos? (long deadline-ms))))
     (throw (ex-info ":deadline-ms must be a positive int" {:type ::invalid-arguments})))
   (when-not (or (nil? parent) (instance? Token parent))
     (throw (ex-info ":parent must be a token" {:type ::invalid-arguments})))
   (when-not (or (nil? clock) (fn? clock))
     (throw (ex-info ":clock must be a function" {:type ::invalid-arguments})))
   (let [clock (or clock system-clock)]
     (->Token (atom nil)
              (when deadline-ms (+ (long (clock)) (* 1000000 (long deadline-ms))))
              parent
              clock))))

(defn token?
  "Whether `x` is a token from `token`."
  [x]
  (instance? Token x))

(defn reason
  "Why token `t` is cancelled: the reason given to `cancel!`, :deadline,
   its parent's reason, or nil while it is not."
  [^Token t]
  (or @(:state t)
      (when-let [p (:parent t)] (reason p))
      (when-let [d (:deadline t)]
        (when (<= (long d) (long ((:clock t)))) :deadline))))

(defn cancelled?
  "Whether token `t` is cancelled."
  [t]
  (some? (reason t)))

(defn cancel!
  "Cancels token `t` for `why` (any value but nil, :cancelled unless
   given) unless it is cancelled already. Returns whether this call
   cancelled it."
  ([t] (cancel! t :cancelled))
  ([t why]
   (when (nil? why) (throw (ex-info "a reason cannot be nil" {:type ::invalid-arguments})))
   (and (not (cancelled? t))
        (compare-and-set! (:state t) nil why))))

(defn remaining-ms
  "The milliseconds left before the deadline of token `t`, at least 0,
   or nil when it has none."
  [t]
  (when-let [d (:deadline t)]
    (max 0 (quot (- (long d) (long ((:clock t)))) 1000000))))
