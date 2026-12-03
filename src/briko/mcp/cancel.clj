;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.mcp.cancel
  "Cancellation signals for the requests a briko.mcp server runs.

   A token says whether its request should stop, and why. It is
   cancelled by `cancel!` (a client's `notifications/cancelled`, a
   closed stream, a server shutting down), by its deadline passing, or
   by its parent being cancelled, so a transport can tie a request to the
   connection it arrived on. The first reason wins and stays: once
   `reason` has answered, it answers the same for good. A deadline that
   passed before the parent was cancelled stays :deadline, and a parent
   cancelled before the deadline passed gives its reason, even when the
   token is first asked after both. That order is read off the clocks:
   when the parent's cancellation and the deadline were measured on
   different clocks, which came first cannot be told and the parent's
   reason wins. A handler reads `cancelled?` between steps; nothing
   interrupts it.

   Time comes from the token's briko.clock `Clock`, its monotonic
   reading, `briko.clock/system` unless the caller passes another, so a
   test moves it with briko.clock.fake.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.clock :as clock]))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments})

;; state holds nil or the cause of the cancellation, {:why reason :clock c
;; :at-ns n}: n is the reading of clock c from which the token counts as
;; cancelled, so a child can tell whether its parent's cancellation or its
;; own deadline came first.
(defrecord Token [state deadline parent clock])

(defn token
  "A token that is not cancelled. `opts`: :deadline-ms, after which it
   reads as cancelled with reason :deadline; :parent, a token whose
   cancellation it shares; :clock, the briko.clock `Clock` the deadline
   is measured on, `briko.clock/system` when nil. Other options and
   values of another type are refused with ::invalid-arguments."
  ([] (token nil))
  ([{:keys [deadline-ms parent clock] :as opts}]
   (when-not (or (nil? opts) (and (map? opts) (every? #{:deadline-ms :parent :clock} (keys opts))))
     (throw (ex-info "a token takes :deadline-ms, :parent and :clock" {:type ::invalid-arguments})))
   (when-not (or (nil? deadline-ms) (and (int? deadline-ms) (pos? (long deadline-ms))))
     (throw (ex-info ":deadline-ms must be a positive int" {:type ::invalid-arguments})))
   (when-not (or (nil? parent) (instance? Token parent))
     (throw (ex-info ":parent must be a token" {:type ::invalid-arguments})))
   (when-not (or (nil? clock) (clock/clock? clock))
     (throw (ex-info ":clock must be a briko.clock/Clock" {:type ::invalid-arguments})))
   (let [clock (clock/of clock)]
     (->Token (atom nil)
              (when deadline-ms (clock/deadline clock deadline-ms))
              parent
              clock))))

(defn token?
  "Whether `x` is a token from `token`."
  [x]
  (instance? Token x))

(defn- deadline-cause
  "The cause of token `t` reading as cancelled by its deadline, when that
   has passed."
  [^Token t]
  (when-let [d (:deadline t)]
    (when (clock/expired? d)
      {:why :deadline :clock (:clock d) :at-ns (:at-ns d)})))

(defn- earlier
  "Of the parent's cause `p` and the deadline cause `d`, either nil, the
   one in force first: `d` when both were measured on the same clock and
   the deadline came no later than the parent's cancellation, else `p`."
  [p d]
  (cond
    (nil? p) d
    (nil? d) p
    (and (identical? (:clock p) (:clock d))
         (<= 0 (unchecked-subtract (long (:at-ns p)) (long (:at-ns d))))) d
    :else p))

(defn- cause
  "The cause of token `t`'s cancellation, or nil while it is not
   cancelled. The first cause found is kept in the token, so every later
   call returns it."
  [^Token t]
  (or @(:state t)
      (when-let [c (earlier (some-> (:parent t) cause) (deadline-cause t))]
        (compare-and-set! (:state t) nil c)
        @(:state t))))

(defn reason
  "Why token `t` is cancelled: the reason given to `cancel!`, :deadline,
   its parent's reason, or nil while it is not. Once it answered a
   reason, it answers that reason for good."
  [t]
  (:why (cause t)))

(defn cancelled?
  "Whether token `t` is cancelled."
  [t]
  (some? (cause t)))

(defn cancel!
  "Cancels token `t` for `why` (any value but nil, :cancelled unless
   given) unless it is cancelled already. Returns whether this call
   cancelled it."
  ([t] (cancel! t :cancelled))
  ([^Token t why]
   (when (nil? why) (throw (ex-info "a reason cannot be nil" {:type ::invalid-arguments})))
   (and (nil? (cause t))
        (compare-and-set! (:state t) nil {:why why :clock (:clock t) :at-ns (clock/mono-ns (:clock t))}))))

(defn remaining-ms
  "The milliseconds left before the deadline of token `t`, rounded up so
   a partial millisecond counts as time left, 0 once it passed, or nil
   when it has none."
  [t]
  (when-let [d (:deadline t)]
    (clock/remaining-ms d)))
