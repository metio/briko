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
   The script is the same for every loopback address.

   `resolver` is a scripted briko.net/Resolver: each host maps to the
   addresses it resolves to, as IP literals, or to a function of no
   arguments returning them, called on each lookup, for a name whose
   answer changes between lookups (DNS rebinding) or never comes.

     (fake/resolver {\"api.example.org\" [\"93.184.216.34\" \"2606:2800:220:1::1\"]
                     \"rebind.example\" (let [n (atom 0)]
                                        #(if (= 1 (swap! n inc)) [\"93.184.216.34\"] [\"10.0.0.1\"]))})"
  (:require [briko.net :as net]
            [clojure.string :as str])
  (:import (java.io IOException)
           (java.net InetAddress UnknownHostException)))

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

;; Resolver

(defn- refuse-literal [text]
  (throw (ex-info (str "the fake resolver answers IP literals only, not " (pr-str text))
                  {:type ::net/invalid-arguments})))

(defn- literal
  "The InetAddress of the IP literal text, parsed without a resolver;
   refuses anything that is no IP literal. Text without a colon must be
   a dotted quad, so that no host name reaches InetAddress/getByName;
   text with one is parsed as an IPv6 literal, which never resolves."
  ^InetAddress [text]
  (cond
    (not (string? text)) (refuse-literal text)

    (re-matches #"[0-9]{1,3}(?:\.[0-9]{1,3}){3}" text)
    (if (every? #(<= (parse-long %) 255) (str/split text #"\."))
      (InetAddress/getByName text)
      (refuse-literal text))

    (and (str/includes? text ":") (re-matches #"[0-9A-Fa-f:.]{2,45}" text))
    (try (InetAddress/getByName text)
         (catch UnknownHostException _ (refuse-literal text)))

    :else (refuse-literal text)))

(defrecord FakeResolver [script log]
  net/Resolver
  (-resolve [_ host]
    (swap! log conj host)
    (let [answer (get script host ::unscripted)]
      (when (= ::unscripted answer)
        (throw (UnknownHostException. "the script names no such host")))
      (mapv literal (if (fn? answer) (answer) answer)))))

(defn resolver
  "A briko.net/Resolver answering from script, a map from host to a
   vector of IP literals or a function of no arguments returning one. A
   host the script does not name is unknown, as an empty vector is.
   Refuses a script of another shape with briko.net/invalid-arguments."
  [script]
  (when-not (and (map? script)
                 (every? string? (keys script))
                 (every? #(or (fn? %) (and (vector? %) (every? string? %))) (vals script)))
    (throw (ex-info "the script maps host names to vectors of IP literals or functions"
                    {:type ::net/invalid-arguments})))
  (doseq [v (vals script) :when (vector? v)] (run! literal v))
  (->FakeResolver script (atom [])))

(defn lookups
  "Every host the fake resolver was asked for, in order."
  [fake]
  @(:log fake))
