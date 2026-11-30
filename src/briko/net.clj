;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.net
  "Whether a host names this machine, and the TCP ports of its loopback
   interface.

   `loopback-host?` judges a host by its text alone, never through a
   resolver, so a name that resolves to 127.0.0.1 today does not count.
   briko.http asks it whether plain http may go to a host, and
   briko.loopback whether a server address is a loopback one, so both
   sides of that trust decision follow one rule.

   `free-port`, `bindable` and `accepts?` find, bind and connect to ports
   of a loopback address through the `Ports` protocol, given as the
   :ports option. `local-ports` uses real sockets and is the default;
   briko.net.fake scripts the answers for tests. Every port function
   binds or dials a loopback address only, never the wildcard address,
   so a probe never opens a port to the network, not even for a moment.

   A port that `free-port` returns was free when it was chosen. Another
   program can take it before the caller binds it, so a caller that can
   hand port 0 to the program it starts and read the port back should do
   that, and one that cannot must check it owns the port once bound.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [clojure.string :as str])
  (:import (java.io IOException)
           (java.net BindException InetAddress InetSocketAddress ServerSocket Socket)
           (java.util Locale)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::bind-failed ::no-free-port})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type,
   and cause as its cause."
  ([type message] (refuse! type message {} nil))
  ([type message data] (refuse! type message data nil))
  ([type message data cause]
   (throw (ex-info message (assoc data :type type) cause))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

;; Loopback hosts

(defn- ascii-lower
  "s in lower case when it is printable ASCII without spaces, else nil.
   Refusing anything else first keeps case folding from mapping a
   non-ASCII letter, such as the Kelvin sign, onto an ASCII one."
  [s]
  (when (and (string? s) (re-matches #"[!-~]+" s))
    ;; str/lower-case folds by the default locale, which turns I into a
    ;; dotless i under a Turkish one.
    #_{:splint/disable [style/prefer-clj-string]}
    (.toLowerCase ^String s Locale/ROOT)))

(def ^:private octet "(?:25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9]?[0-9])")

(def ^:private loopback-ipv4
  (re-pattern (str "127\\." octet "\\." octet "\\." octet)))

(defn- ipv6-groups
  "The eight 16-bit groups of an IPv6 literal without brackets, or nil
   for anything else, an embedded IPv4 address and a zone included."
  [^String s]
  (let [hex? (fn [^String g] (and (<= 1 (count g) 4)
                                  (every? #(<= 0 (Character/digit (char %) 16)) g)))
        groups (fn [^String part] (if (= "" part) [] (str/split part #":" -1)))
        [head tail & more] (str/split s #"::" -1)]
    (when (and (nil? more) (every? hex? (concat (groups head) (groups (or tail "")))))
      (let [h (groups head)
            t (groups (or tail ""))
            missing (- 8 (count h) (count t))]
        (when (if tail (pos? missing) (zero? missing))
          (mapv #(Long/parseLong % 16) (concat h (repeat missing "0") t)))))))

(defn- unbracketed
  "h without the brackets of a URL's IPv6 host, or h itself when it has
   none. A lone bracket is kept, so the text is not an address."
  [^String h]
  (if (and (str/starts-with? h "[") (str/ends-with? h "]") (< 1 (count h)))
    (subs h 1 (dec (count h)))
    h))

(defn loopback-host?
  "Whether host is written as a name or address of this machine:
   `localhost`, an IPv4 address in 127.0.0.0/8 in dotted decimal without
   leading zeros, or the IPv6 address ::1 in any spelling of its eight
   groups (`::1`, `0:0::1`, `0:0:0:0:0:0:0:1`), with or without the
   brackets a URL puts around it. Case does not matter.

   The text alone decides; no resolver is asked. Every other spelling is
   refused, also those a resolver would read as loopback: `localhost.`,
   `127.1`, `0x7f.0.0.1`, `2130706433`, `127.000.0.1` (some resolvers
   read a leading zero as octal), an IPv4-mapped `::ffff:127.0.0.1`, an
   address with a zone, and anything that is not a string of printable
   ASCII."
  [host]
  (let [h (ascii-lower host)]
    (boolean (and h (or (= "localhost" h)
                        (re-matches loopback-ipv4 h)
                        (= [0 0 0 0 0 0 0 1] (ipv6-groups (unbracketed h))))))))

;; Ports

(defprotocol Ports
  "How the port functions reach the loopback interface: `local-ports`
   with real sockets, briko.net.fake from a script, or a caller's own.
   The functions check their arguments before they call a method, so
   every implementation sees only a loopback `InetAddress` and a port
   from 1 to 65535. Call `free-port`, `bindable` and `accepts?`, not
   these methods."
  (-free-port [ports address]
    "A port from 1 to 65535 on address that nothing held when it was
     chosen. Throws an IOException when none can be chosen.")
  (-bind [ports address port]
    "Binds port on address and releases it at once. Returns :free when
     the bind succeeded, :in-use when something holds the port and
     :permission-denied when this process may not bind it. Throws an
     IOException for any other failure.")
  (-accepts? [ports address port timeout-ms]
    "Whether a TCP connection to port on address is accepted within
     timeout-ms milliseconds."))

(defn bind-failure
  "Why a bind to port failed, from the message of its BindException:
   :in-use when something holds the port, :permission-denied when this
   process may not bind it, or :other. The JDK raises BindException for
   EADDRINUSE, EACCES and EADDRNOTAVAIL alike and tells them apart only
   by the message, whose wording differs between runtimes: the JVM says
   \"Address already in use\", babashka's native image \"Address in
   use\". A message naming neither cause on a port below 1024 counts as
   denied, since that is what an unprivileged process meets there."
  [port message]
  (let [message (str message)]
    (cond
      (re-find #"(?i)\bin use\b" message) :in-use
      (or (re-find #"(?i)permission denied|not permitted" message)
          (and (int? port) (< (long port) 1024))) :permission-denied
      :else :other)))

(defrecord LocalPorts []
  Ports
  (-free-port [_ address]
    (with-open [socket (ServerSocket. 0 1 ^InetAddress address)]
      (.getLocalPort socket)))
  (-bind [_ address port]
    (try
      (with-open [_socket (ServerSocket. (int port) 1 ^InetAddress address)]
        :free)
      (catch BindException e
        (let [why (bind-failure port (ex-message e))]
          (if (= :other why) (throw e) why)))))
  (-accepts? [_ address port timeout-ms]
    (try
      (with-open [socket (Socket.)]
        (.connect socket (InetSocketAddress. ^InetAddress address (int port)) (int timeout-ms))
        true)
      (catch IOException _ false))))

(def local-ports
  "The `Ports` that binds and dials real sockets on this machine."
  (->LocalPorts))

(def defaults
  "The options of the port functions where the caller gives none.

   - :host, the loopback address to use, as text: an IPv4 address in
     127.0.0.0/8 or ::1 (`loopback-host?` without `localhost`, which
     would need a resolver): \"127.0.0.1\".
   - :ports, the `Ports` to use, or nil for `local-ports`: nil.
   - :timeout-ms, for `accepts?`, the longest wait for the connection,
     from 1 to 60000: 1000."
  {:host "127.0.0.1"
   :ports nil
   :timeout-ms 1000})

(defn- address
  "The InetAddress of the loopback literal host, built from its bytes so
   no resolver is asked. Refuses anything else with ::invalid-arguments."
  ^InetAddress [host]
  (let [h (ascii-lower host)]
    (cond
      (and h (re-matches loopback-ipv4 h))
      (InetAddress/getByAddress ^bytes (byte-array (map #(unchecked-byte (parse-long %)) (str/split h #"\."))))

      (and h (= [0 0 0 0 0 0 0 1] (ipv6-groups (unbracketed h))))
      (InetAddress/getByAddress ^bytes (byte-array (concat (repeat 15 0) [1])))

      :else
      (refuse! ::invalid-arguments ":host must be an IPv4 address in 127.0.0.0/8 or ::1"
               {:option :host}))))

(defn- options
  "opts merged over `defaults`, with :address the InetAddress of :host
   and :ports resolved; refuses what is not a map, an unknown option and
   an invalid value with ::invalid-arguments."
  [opts allowed]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-arguments "the options must be a map"))
  (when-let [unknown (seq (remove allowed (keys opts)))]
    (refuse! ::invalid-arguments (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [host ports timeout-ms] :as o} (merge defaults opts)]
    (when-not (or (nil? ports) (satisfies? Ports ports))
      (refuse! ::invalid-arguments ":ports must be nil or a briko.net/Ports" {:option :ports}))
    (when-not (and (int? timeout-ms) (<= 1 (long timeout-ms) 60000))
      (refuse! ::invalid-arguments ":timeout-ms must be an int from 1 to 60000" {:option :timeout-ms}))
    (assoc o :address (address host) :ports (or ports local-ports))))

(defn- check-port!
  "Refuses port with ::invalid-arguments unless it is an int from 1 to
   65535."
  [port]
  (when-not (and (int? port) (<= 1 (long port) 65535))
    (refuse! ::invalid-arguments "the port must be an int from 1 to 65535" {})))

(defn free-port
  "A port on the loopback address :host that nothing held a moment ago,
   chosen by the kernel from the ephemeral range by binding port 0 and
   releasing it. Options :host and :ports (see `defaults`). A port that
   cannot be chosen is refused with ::no-free-port. See the namespace
   docstring for the race every free port carries."
  ([] (free-port nil))
  ([opts]
   (let [{:keys [address ports]} (options opts #{:host :ports})
         port (try (-free-port ports address)
                   (catch IOException e
                     (refuse! ::no-free-port "no free port could be chosen on the loopback address" {} e)))]
     (when-not (and (int? port) (<= 1 (long port) 65535))
       (refuse! ::no-free-port "the chosen port is not from 1 to 65535" {}))
     port)))

(defn bindable
  "Whether this process could bind port on the loopback address :host
   right now: :free, :in-use when something holds it, also a program
   that binds it without accepting connections, which `accepts?` would
   miss, or :permission-denied when this process may not bind it, such
   as a port below 1024 for an unprivileged user. Any other failure is
   refused with ::bind-failed, its exception as the cause, so it is never
   mistaken for a port in use. Options :host and :ports (see `defaults`)."
  ([port] (bindable port nil))
  ([port opts]
   (check-port! port)
   (let [{:keys [address ports]} (options opts #{:host :ports})
         answer (try (-bind ports address port)
                     (catch IOException e
                       (refuse! ::bind-failed (str "port " port " could not be bound") {:port port} e)))]
     (if (#{:free :in-use :permission-denied} answer)
       answer
       (refuse! ::bind-failed (str "port " port " could not be bound") {:port port})))))

(defn accepts?
  "Whether a TCP connection to port on the loopback address :host is
   accepted within :timeout-ms (see `defaults`), so a listener that never
   answers costs at most that long. Options :host, :ports and
   :timeout-ms."
  ([port] (accepts? port nil))
  ([port opts]
   (check-port! port)
   (let [{:keys [address ports timeout-ms]} (options opts #{:host :ports :timeout-ms})]
     (boolean (-accepts? ports address port timeout-ms)))))
