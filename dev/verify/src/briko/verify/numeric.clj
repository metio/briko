;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.verify.numeric
  "The numeric targets of layer C: briko's backoff, clock, fake clock,
   random, text, loopback, http.json and lru functions executed from
   source over 64-bit inputs, each with the claim it must keep. A target
   with no :prop claims only that the function returns or refuses with an
   ex-info typed in its own namespace; a :prop adds a property of the
   value it returns, written as the SMT-LIB negation of what must hold."
  (:require [briko.backoff]
            [briko.clock]
            [briko.clock.fake]
            [briko.http.json]
            [briko.loopback]
            [briko.lru]
            [briko.random]
            [briko.random.fake]
            [briko.text]
            [pruvo.symbolic :as v]
            [pruvo.target :as t]))

(defn- L
  "The SMT-LIB literal of x."
  [x]
  (v/lit x))

(defn- le
  "a <= b, signed."
  [a b]
  (v/app "bvsle" a b))

(defn- ge
  "a >= b, signed."
  [a b]
  (v/app "bvsge" a b))

(def ^:private max-timeout
  "The largest timeout in ms whose deadline briko.clock computes without
   overflow."
  (quot Long/MAX_VALUE 2000000))

(def ^:private below-stub
  "briko.random/-below as an unconstrained draw within its contract."
  {'briko.random/-below
   (fn [ctx [_ bound]]
     (let [x (v/fresh "draw" :bv)]
       [(assoc ctx :val x :pc (conj (:pc ctx)
                                    (v/app "bvsle" (L 0) (:t x))
                                    (v/app "bvslt" (:t x) (:t (v/->bv bound)))))]))})

(defn- sym-fake
  "A briko.clock.fake clock whose state lives in the path heap: wall-ms
   WALL, mono-ns MONO, tick-ns TICK (from 0) or 0."
  [S tick?]
  (let [c (briko.clock.fake/clock)
        st {:wall-ms (S "WALL") :mono-ns (S "MONO") :sleeps []}
        c (if tick? (assoc c :tick-ns (S "TICK")) c)]
    {:c c :heap {(:state c) st} :pre (if tick? [(ge "TICK" (L 0))] [])}))

(defn- real-fake
  "The fake clock a model describes."
  [m]
  (briko.clock.fake/clock (cond-> {:wall-ms (m "WALL" 0) :mono-ns (m "MONO" 0)}
                            (m "TICK") (assoc :tick-ns (m "TICK")))))

(defn- sym-deadline
  "A deadline on a symbolic fake: at-ns AT, timeout T from 0 to
   max-timeout. Every pair of AT and the clock's MONO is reachable,
   because the counter wraps."
  [S]
  (let [{:keys [c heap pre]} (sym-fake S false)
        d (v/construct-record 'briko.clock "Deadline" [c (S "AT") (S "T")])]
    {:d d :heap heap :pre (conj pre (ge "T" (L 0)) (le "T" (L max-timeout)))}))

(defn- real-deadline
  "The deadline a model describes: taken at mono AT - T*10^6, after which
   the clock moved to MONO."
  [m]
  (let [c (briko.clock.fake/clock {:wall-ms (m "WALL" 0)
                                   :mono-ns (unchecked-subtract (m "AT") (unchecked-multiply 1000000 (m "T")))})
        d (briko.clock/deadline c (m "T"))]
    (reset! (:state c) (assoc @(:state c) :mono-ns (m "MONO")))
    d))

(defn- prop-le-max
  "next-delay: no wait or state above :max-ms."
  [res]
  (when (map? res)
    (v/app "not" (v/app "and" (le (:t (v/->bv (:wait-ms res))) "M") (le (:t (v/->bv (:state res))) "M")))))

(defn- jitter-prop
  "jittered: the wait lies between W minus its jitter share and W."
  [r]
  (let [r (:t (v/->bv r)) most "(bvsdiv (bvmul W J) #x0000000000000064)"]
    (v/app "not" (v/app "and" (le r "W") (ge r (v/app "bvsub" "W" most))))))

(defn- clamp-sub
  "The SMT term of a - n computed without wrapping and held within
   Long/MIN_VALUE and Long/MAX_VALUE: the value until-ms promises."
  [a n]
  (let [d (v/app "bvsub" (v/app "(_ sign_extend 1)" a) (v/app "(_ sign_extend 1)" n))
        ext #(v/app "(_ sign_extend 1)" (L %))]
    (v/app "ite" (v/app "bvsgt" d (ext Long/MAX_VALUE)) (L Long/MAX_VALUE)
           (v/app "ite" (v/app "bvslt" d (ext Long/MIN_VALUE)) (L Long/MIN_VALUE)
                  (v/app "(_ extract 63 0)" d)))))

(defn- max0
  "The SMT term of t, or 0 when t is negative."
  [t]
  (v/app "ite" (v/app "bvsgt" t (L 0)) t (L 0)))

(defn- prop-eq
  "A property: the returned number equals the SMT term expected."
  [expected]
  (fn [r] (when (or (v/sym? r) (int? r)) (v/app "not" (v/app "=" (:t (v/->bv r)) expected)))))

(def ^:private date-at
  "The epoch ms of the HTTP date the rate-wait-ms-date target sends."
  (@(resolve 'briko.http.json/http-date-ms) "Wed, 21 Oct 2015 07:28:00 GMT"))

(defn- nonneg
  "A property: the returned number is not negative."
  [r]
  (when (v/sym? r) (v/app "not" (ge (:t r) (L 0)))))

(def targets
  "The numeric targets."
  [{:name "backoff/policy" :own-ns "briko.backoff" :vars ["F" "M" "K" "SB" "J"]
    :build (fn [S] {:f #'briko.backoff/policy :args [{:first-ms (S "F") :max-ms (S "M") :factor (S "K") :stable-ms (S "SB") :jitter (S "J")}]})
    :replay (fn [m] (briko.backoff/policy {:first-ms (m "F") :max-ms (m "M") :factor (m "K") :stable-ms (m "SB") :jitter (m "J")}))}
   {:name "backoff/next-delay" :own-ns "briko.backoff" :vars ["F" "M" "K" "SB" "ST" "R"]
    :build (fn [S] {:f #'briko.backoff/next-delay
                    :args [{:first-ms (S "F") :max-ms (S "M") :factor (S "K") :stable-ms (S "SB") :jitter 0} (S "ST") (S "R")]})
    :prop prop-le-max
    :replay (fn [m] (briko.backoff/next-delay {:first-ms (m "F") :max-ms (m "M") :factor (m "K") :stable-ms (m "SB")} (m "ST") (m "R")))}
   {:name "backoff/next-delay-nostable" :own-ns "briko.backoff" :vars ["F" "M" "K" "ST" "R"]
    :build (fn [S] {:f #'briko.backoff/next-delay
                    :args [{:first-ms (S "F") :max-ms (S "M") :factor (S "K") :stable-ms nil :jitter 0} (S "ST") (S "R")]})
    :prop prop-le-max
    :replay (fn [m] (briko.backoff/next-delay {:first-ms (m "F") :max-ms (m "M") :factor (m "K")} (m "ST") (m "R")))}
   {:name "backoff/jittered-2" :own-ns "briko.backoff" :vars ["J" "W"] :stubs below-stub
    :build (fn [S] {:f #'briko.backoff/jittered :args [{:jitter (S "J")} (S "W")]})
    :prop jitter-prop
    :replay (fn [m] (briko.backoff/jittered {:jitter (m "J")} (m "W")))}
   {:name "backoff/jittered-3" :own-ns "briko.backoff" :vars ["J" "W"] :stubs below-stub
    :build (fn [S] {:f #'briko.backoff/jittered :args [{:jitter (S "J")} (S "W") (briko.random.fake/random [0.0])]})
    :prop jitter-prop
    :replay (fn [m] (briko.backoff/jittered {:jitter (m "J")} (m "W") (briko.random.fake/random [(Math/nextDown 1.0)])))}
   {:name "backoff/delays" :own-ns "briko.backoff" :vars ["F" "M" "K"] :force 6
    :build (fn [S] {:f #'briko.backoff/delays :args [{:first-ms (S "F") :max-ms (S "M") :factor (S "K")}]})
    :prop (fn [res] (when (vector? res)
                      (v/app "not" (apply v/app "and" "true" (for [w res] (le (:t (v/->bv w)) "M"))))))
    :replay (fn [m] (vec (take 6 (briko.backoff/delays {:first-ms (m "F") :max-ms (m "M") :factor (m "K")}))))}

   {:name "clock/deadline" :own-ns "briko.clock" :vars ["WALL" "MONO" "TICK" "T"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S true)] {:f #'briko.clock/deadline :args [c (S "T")] :heap heap :pre pre}))
    ;; a deadline is within half the counter's range ahead of the reading it started from
    :prop (fn [d] (when (and (map? d) (contains? d :at-ns))
                    (v/app "not" (ge (v/app "bvsub" (:t (v/->bv (:at-ns d))) "MONO") (L 0)))))
    :replay (fn [m] (briko.clock/deadline (real-fake m) (m "T")))}
   {:name "clock/elapsed-ms" :own-ns "briko.clock" :vars ["WALL" "MONO" "TICK" "START"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S true)] {:f #'briko.clock/elapsed-ms :args [c (S "START")] :heap heap :pre pre}))
    :prop nonneg
    :replay (fn [m] (briko.clock/elapsed-ms (real-fake m) (m "START")))}
   {:name "clock/expired?" :own-ns "briko.clock" :vars ["WALL" "MONO" "AT" "T"]
    :build (fn [S] (let [{:keys [d heap pre]} (sym-deadline S)] {:f #'briko.clock/expired? :args [d] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock/expired? (real-deadline m)))}
   {:name "clock/remaining-ms" :own-ns "briko.clock" :vars ["WALL" "MONO" "AT" "T"]
    :build (fn [S] (let [{:keys [d heap pre]} (sym-deadline S)] {:f #'briko.clock/remaining-ms :args [d] :heap heap :pre pre}))
    :prop nonneg
    :replay (fn [m] (briko.clock/remaining-ms (real-deadline m)))}
   {:name "clock/remaining-ns" :own-ns "briko.clock" :vars ["WALL" "MONO" "AT" "T"]
    :build (fn [S] (let [{:keys [d heap pre]} (sym-deadline S)] {:f #'briko.clock/remaining-ns :args [d] :heap heap :pre pre}))
    :prop nonneg
    :replay (fn [m] (briko.clock/remaining-ns (real-deadline m)))}
   {:name "clock/wait-ms" :own-ns "briko.clock" :vars ["WALL" "MONO" "AT" "T" "CAP"]
    :build (fn [S] (let [{:keys [d heap pre]} (sym-deadline S)] {:f #'briko.clock/wait-ms :args [d (S "CAP")] :heap heap :pre pre}))
    ;; at least 1, at most cap-ms
    :prop (fn [r] (when (v/sym? r) (v/app "not" (v/app "and" (ge (:t r) (L 1)) (le (:t r) "CAP")))))
    :replay (fn [m] (briko.clock/wait-ms (real-deadline m) (m "CAP")))}
   {:name "clock/sleep!" :own-ns "briko.clock" :vars ["WALL" "MONO" "MS"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)] {:f #'briko.clock/sleep! :args [c (S "MS")] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock/sleep! (real-fake m) (m "MS")))}
   {:name "clock/mono-ns" :own-ns "briko.clock" :vars ["WALL" "MONO" "TICK"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S true)] {:f #'briko.clock/mono-ns :args [c] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock/mono-ns (real-fake m)))}
   {:name "clock/wall-ms" :own-ns "briko.clock" :vars ["WALL" "MONO"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)] {:f #'briko.clock/wall-ms :args [c] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock/wall-ms (real-fake m)))}

   {:name "clock.fake/clock" :own-ns "briko.clock.fake" :vars ["W" "M" "T"]
    :build (fn [S] {:f #'briko.clock.fake/clock :args [{:wall-ms (S "W") :mono-ns (S "M") :tick-ns (S "T")}]})
    :replay (fn [m] (briko.clock.fake/clock {:wall-ms (m "W") :mono-ns (m "M") :tick-ns (m "T")}))}
   {:name "clock.fake/advance!" :own-ns "briko.clock.fake" :vars ["WALL" "MONO" "MS"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)] {:f #'briko.clock.fake/advance! :args [c (S "MS")] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock.fake/advance! (real-fake m) (m "MS")))}
   {:name "clock.fake/advance-ns!" :own-ns "briko.clock.fake" :vars ["WALL" "MONO" "NS"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)] {:f #'briko.clock.fake/advance-ns! :args [c (S "NS")] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock.fake/advance-ns! (real-fake m) (m "NS")))}
   {:name "clock.fake/set-wall!" :own-ns "briko.clock.fake" :vars ["WALL" "MONO" "X"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)] {:f #'briko.clock.fake/set-wall! :args [c (S "X")] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock.fake/set-wall! (real-fake m) (m "X")))}
   {:name "clock.fake/sleeps" :own-ns "briko.clock.fake" :vars ["WALL" "MONO"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)] {:f #'briko.clock.fake/sleeps :args [c] :heap heap :pre pre}))
    :replay (fn [m] (briko.clock.fake/sleeps (real-fake m)))}

   {:name "random/below" :own-ns "briko.random" :vars ["B"] :stubs below-stub
    :build (fn [S] {:f #'briko.random/below :args [(briko.random.fake/random [0.0]) (S "B")]})
    :replay (fn [m] (briko.random/below (briko.random.fake/random [(Math/nextDown 1.0)]) (m "B")))}

   {:name "text/bytes-text" :own-ns "briko.text" :vars ["N"]
    :build (fn [S] {:f #'briko.text/bytes-text :args [(S "N") nil]})
    :replay (fn [m] (briko.text/bytes-text (m "N") nil))}
   {:name "text/duration-text" :own-ns "briko.text" :vars ["N" "U"]
    :build (fn [S] {:f #'briko.text/duration-text :args [(S "N") {:units (S "U")}]})
    :replay (fn [m] (briko.text/duration-text (m "N") {:units (m "U")}))}

   {:name "loopback/length-refusal-100" :own-ns "briko.loopback" :vars ["MB"]
    :build (fn [S] {:f #'briko.loopback/length-refusal :args [(S "MB") {:headers {"content-length" "100"}}]})
    :replay (fn [m] (briko.loopback/length-refusal (m "MB") {:headers {"content-length" "100"}}))}
   {:name "loopback/length-refusal-18" :own-ns "briko.loopback" :vars ["MB"]
    :build (fn [S] {:f #'briko.loopback/length-refusal :args [(S "MB") {:headers {"content-length" "999999999999999999"}}]})
    :replay (fn [m] (briko.loopback/length-refusal (m "MB") {:headers {"content-length" "999999999999999999"}}))}

   {:name "http.json/rate-wait-ms-seconds" :own-ns "briko.http.json" :vars ["NOW"]
    :build (fn [S] {:f #'briko.http.json/rate-wait-ms :args [{"retry-after" ["5"]} (S "NOW")]})
    :prop (prop-eq (L 5000))
    :replay (fn [m] (briko.http.json/rate-wait-ms {"retry-after" ["5"]} (m "NOW")))}
   {:name "http.json/rate-wait-ms-date" :own-ns "briko.http.json" :vars ["NOW"]
    :build (fn [S] {:f #'briko.http.json/rate-wait-ms :args [{"retry-after" ["Wed, 21 Oct 2015 07:28:00 GMT"]} (S "NOW")]})
    :prop (fn [r] ((prop-eq (max0 (clamp-sub (L date-at) "NOW"))) r))
    :replay (fn [m] (briko.http.json/rate-wait-ms {"retry-after" ["Wed, 21 Oct 2015 07:28:00 GMT"]} (m "NOW")))}
   {:name "http.json/rate-wait-ms-reset" :own-ns "briko.http.json" :vars ["NOW"]
    :build (fn [S] {:f #'briko.http.json/rate-wait-ms :args [{"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["1700000000"]} (S "NOW")]})
    :prop (prop-eq (max0 (clamp-sub (L 1700000000000) "NOW")))
    :replay (fn [m] (briko.http.json/rate-wait-ms {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["1700000000"]} (m "NOW")))}

   {:name "http.json/until-ms" :own-ns "briko.http.json" :vars ["AT" "NOW"]
    :build (fn [S] {:f (resolve 'briko.http.json/until-ms) :args [(S "AT") (S "NOW")]})
    :prop (prop-eq (clamp-sub "AT" "NOW"))
    :replay (fn [m] (@(resolve 'briko.http.json/until-ms) (m "AT") (m "NOW")))}
   {:name "http.json/rate-wait-ms-reset-sym" :own-ns "briko.http.json" :vars ["NOW"]
    :doc "reset 999999999999, the largest the 12-digit seconds reader admits (9223372036854775 reads as nil, so the wait is 0)"
    :build (fn [S] {:f #'briko.http.json/rate-wait-ms :args [{"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["999999999999"]} (S "NOW")]})
    :prop (prop-eq (max0 (clamp-sub (L 999999999999000) "NOW")))
    :replay (fn [m] (briko.http.json/rate-wait-ms {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" ["999999999999"]} (m "NOW")))}
   {:name "lru/cache" :own-ns "briko.lru" :vars ["WALL" "MONO" "B" "TTL"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)]
                     {:f #'briko.lru/cache :args [(S "B") {:ttl-ms (S "TTL") :clock c}] :heap heap :pre pre}))
    :replay (fn [m] (briko.lru/cache (m "B") {:ttl-ms (m "TTL") :clock (real-fake m)}))}
   {:name "lru/put!" :own-ns "briko.lru" :vars ["WALL" "MONO" "TTL"]
    :build (fn [S] (let [{:keys [c heap pre]} (sym-fake S false)
                         cache (briko.lru/cache 4 {:clock c})]
                     {:f #'briko.lru/put! :args [cache :k :v {:ttl-ms (S "TTL")}] :heap heap :pre pre}))
    :replay (fn [m] (briko.lru/put! (briko.lru/cache 4 {:clock (real-fake m)}) :k :v {:ttl-ms (m "TTL")}))}])

(defn run-suite
  "Checks the targets whose name contains a string of :only (all when nil)
   over the source root :src with :solver, every bit-vector input in box
   :box. briko.protocol/implements? looks only at a value's type, so the
   executor answers it from the type alone."
  [{:keys [src solver box only label] :or {box :long}}]
  (binding [v/*type-only* (conj v/*type-only* 'briko.protocol/implements?)]
    (t/check-all targets {:src src :solver solver :box box :only only :label label :split true})))
