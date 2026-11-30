;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.protocol
  "Whether a value implements a protocol, with one answer on the JVM and
   under babashka.

   Every brick that takes a seam as an option checks the value with
   `implements?` before it calls the seam, so a wrong value is refused
   with a message naming the option instead of failing in the middle of
   the work. Use it instead of `satisfies?` wherever a caller hands in an
   implementation.

   `satisfies?` alone is not enough under babashka (v1.13.230). A reify
   keeps the protocol's value as it was when the reify was made, and
   `satisfies?` compares that value with the protocol's current one. Any
   later `extend-protocol`, `extend-type`, `defrecord` or `deftype` that
   implements the protocol changes the current value, so `satisfies?`
   answers false for every reify made before it while the reify's
   methods still dispatch. Which answer a caller gets therefore depends on
   the order in which namespaces were loaded. A record or an extended
   type is not affected.

   `implements?` answers true when `satisfies?` does. Under babashka it
   also answers true for a reify that defines every method of the
   protocol. babashka dispatches a reify's protocol methods by name, so
   such a reify answers every call the protocol can make, which is what a
   brick checks for. A reify that leaves a method out is refused under
   babashka once `satisfies?` has lost sight of it, while the JVM accepts
   it; a seam needs every method, so briko's reifies define them all.")

(set! *warn-on-reflection* true)

(def ^:private reified-methods
  "babashka's accessor for the methods of a reify by name, or nil on the
   JVM, where it does not exist."
  (delay (some-> (resolve 'clojure.core/-reified-methods) deref)))

(def ^:private protocol-type-impl
  "babashka's dispatch value of an object for protocol methods, or nil on
   the JVM, where it does not exist."
  (delay (some-> (resolve 'clojure.core/protocol-type-impl) deref)))

(defn- reify-with-every-method?
  "Under babashka, whether x is a reify whose methods include every
   method protocol declares; always false on the JVM."
  [protocol x]
  (let [methods-of @reified-methods
        type-of @protocol-type-impl
        sigs (:sigs protocol)]
    (boolean
     (and methods-of type-of (map? sigs) (seq sigs) (some? x)
          (= :sci.impl.protocols/reified (type-of x))
          (let [methods (methods-of x)]
            (and (map? methods)
                 (every? (fn [k] (contains? methods (symbol (name k))))
                         (keys sigs))))))))

(defn implements?
  "Whether x implements protocol: true when `satisfies?` answers true,
   and under babashka also for a reify defining every method of protocol
   that `satisfies?` no longer recognizes (see the namespace docstring).
   nil implements nothing."
  [protocol x]
  (boolean
   (and (some? x)
        (or (satisfies? protocol x)
            (reify-with-every-method? protocol x)))))
