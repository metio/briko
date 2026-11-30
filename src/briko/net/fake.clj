;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.net.fake
  "A scripted briko.net/Ports for tests, so code that finds, binds or
   probes loopback ports is tested without sockets and without the race
   a real free port carries.

     (let [ports (fake/ports {:free [40001 40002] :listening #{8443} :denied #{80}})]
       (net/free-port {:ports ports})            ;; => 40001
       (net/accepts? 8443 {:ports ports})        ;; => true
       (net/bindable 80 {:ports ports})          ;; => :permission-denied
       (fake/calls ports))

   The script names the state of every port the code under test meets:
   - :free, the ports `free-port` hands out, in order; once they are
     used up `free-port` refuses with briko.net/no-free-port;
   - :listening, the ports that accept connections and are in use;
   - :held, the ports bound by a program that does not accept, in use
     for `bindable` and refusing connections for `accepts?`;
   - :denied, the ports this process may not bind;
   - :failing, the ports whose bind fails for another reason.

   A port in none of the sets is free to bind and refuses connections.
   The script is the same for every loopback address."
  (:require [briko.net :as net])
  (:import (java.io IOException)))

(set! *warn-on-reflection* true)

(defn- record!
  "Appends call to the calls of fake."
  [fake call]
  (swap! (:log fake) conj call))

(defrecord FakePorts [free listening held denied failing log]
  net/Ports
  (-free-port [this address]
    (record! this {:op :free-port :address (.getHostAddress ^java.net.InetAddress address)})
    (let [taken (volatile! nil)]
      (swap! free (fn [ps] (vreset! taken (first ps)) (rest ps)))
      (or @taken (throw (IOException. "the script names no further free port")))))
  (-bind [this address port]
    (record! this {:op :bind :address (.getHostAddress ^java.net.InetAddress address) :port port})
    (cond
      (contains? failing port) (throw (IOException. "scripted bind failure"))
      (contains? denied port) :permission-denied
      (or (contains? listening port) (contains? held port)) :in-use
      :else :free))
  (-accepts? [this address port timeout-ms]
    (record! this {:op :accepts? :address (.getHostAddress ^java.net.InetAddress address)
                   :port port :timeout-ms timeout-ms})
    (contains? listening port)))

(defn ports
  "A briko.net/Ports answering from script (see the namespace
   docstring). Unknown keys and values of the wrong shape are refused
   with briko.net/invalid-arguments."
  ([] (ports nil))
  ([{:keys [free listening held denied failing] :as script}]
   (when-not (or (nil? script) (map? script))
     (throw (ex-info "the script must be a map" {:type ::net/invalid-arguments})))
   (when-let [unknown (seq (remove #{:free :listening :held :denied :failing} (keys script)))]
     (throw (ex-info (str "unknown script keys " (pr-str (vec unknown))) {:type ::net/invalid-arguments})))
   (let [port? (fn [p] (and (int? p) (<= 1 (long p) 65535)))]
     (when-not (and (or (nil? free) (sequential? free)) (every? port? free))
       (throw (ex-info ":free must be a sequence of ports" {:type ::net/invalid-arguments})))
     (doseq [[k v] {:listening listening :held held :denied denied :failing failing}]
       (when-not (and (or (nil? v) (set? v)) (every? port? v))
         (throw (ex-info (str k " must be a set of ports") {:type ::net/invalid-arguments})))))
   (->FakePorts (atom (seq free)) (set listening) (set held) (set denied) (set failing) (atom []))))

(defn calls
  "Every call the fake received, in order, as maps with :op (:free-port,
   :bind or :accepts?), :address (the address as text), and :port and
   :timeout-ms where the call has them."
  [fake]
  @(:log fake))
