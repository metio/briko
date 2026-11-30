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

   `public-address?` tells an address on the public internet from one of
   this machine, a private network or a reserved range, and
   `resolve-public` resolves a host through the `Resolver` given as
   :resolver and refuses it unless every address is public. A service
   that fetches URLs its callers name uses them to keep those callers out
   of its own network; briko.http's :public-only? connects to the address
   `resolve-public` checked, so a second answer of the resolver cannot
   redirect the connection (DNS rebinding).

   A port that `free-port` returns was free when it was chosen. Another
   program can take it before the caller binds it, so a caller that can
   hand port 0 to the program it starts and read the port back should do
   that, and one that cannot must check it owns the port once bound.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [briko.protocol :as protocol]
            [clojure.string :as str])
  (:import (java.io IOException)
           (java.net BindException InetAddress InetSocketAddress ServerSocket Socket)
           (java.util Locale)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-arguments ::bind-failed ::no-free-port ::unresolved ::resolve-timeout ::not-public})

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
    (when-not (or (nil? ports) (protocol/implements? Ports ports))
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

;; Public addresses

(defn- prefix?
  "Whether the first bits of the unsigned bytes bs equal those of the
   unsigned bytes of net, for a prefix of bits bits. net may stop early;
   its missing bytes are zero."
  [bs net bits]
  (loop [i 0 left (long bits)]
    (cond
      (<= left 0) true
      (>= left 8) (and (= (nth bs i) (nth net i 0)) (recur (inc i) (- left 8)))
      :else (let [mask (bit-and 0xff (bit-shift-left 0xff (- 8 left)))]
              (= (bit-and (long (nth bs i)) mask) (bit-and (long (nth net i 0)) mask))))))

(def ^:private reserved-ipv4
  "The IPv4 ranges that are not the public internet, as [bytes bits]:
   this network and the unspecified address, private networks (RFC 1918),
   shared address space for carrier-grade NAT, loopback, link-local, IETF
   protocol assignments, the documentation networks, the deprecated 6to4
   relay anycast, benchmarking, multicast, the reserved range and the
   broadcast address."
  [[[0 0 0 0] 8] [[10 0 0 0] 8] [[100 64 0 0] 10] [[127 0 0 0] 8] [[169 254 0 0] 16]
   [[172 16 0 0] 12] [[192 0 0 0] 24] [[192 0 2 0] 24] [[192 88 99 0] 24] [[192 168 0 0] 16]
   [[198 18 0 0] 15] [[198 51 100 0] 24] [[203 0 113 0] 24] [[224 0 0 0] 4] [[240 0 0 0] 4]])

(def ^:private reserved-ipv6
  "The IPv6 ranges that are not the public internet, as [bytes bits],
   beside the ones that embed an IPv4 address (see `public-bytes?`):
   the unspecified address and loopback, the IPv4-compatible block, the
   local-use NAT64 prefix, discard-only, IETF protocol assignments
   (Teredo among them), documentation, 6to4, unique-local, link-local,
   the deprecated site-local and multicast."
  [[(repeat 16 0) 96]
   [[0 0x64 0xff 0x9b 0 1] 48]
   [[1 0] 64]
   [[0x20 0x01 0 0] 23]
   [[0x20 0x01 0x0d 0xb8] 32]
   [[0x3f 0xff 0] 20]
   [[0x20 0x02] 16]
   [[0xfc] 7]
   [[0xfe 0x80] 10]
   [[0xfe 0xc0] 10]
   [[0xff] 8]])

(defn- public-ipv4?
  "Whether the four unsigned bytes bs are a public IPv4 address."
  [bs]
  (and (= 4 (count bs))
       (not-any? (fn [[net bits]] (prefix? bs net bits)) reserved-ipv4)))

(defn- public-bytes?
  "Whether the unsigned bytes bs, 4 or 16 of them, are a public address.
   An IPv6 address that embeds an IPv4 one (IPv4-mapped ::ffff:0:0/96,
   and the NAT64 prefix 64:ff9b::/96, which a gateway translates to the
   embedded address) is public only when the embedded address is."
  [bs]
  (case (count bs)
    4 (public-ipv4? bs)
    16 (cond
         (or (prefix? bs (concat (repeat 10 0) [0xff 0xff]) 96)
             (prefix? bs [0 0x64 0xff 0x9b 0 0 0 0 0 0 0 0] 96))
         (public-ipv4? (subvec bs 12))
         :else (not-any? (fn [[net bits]] (prefix? bs net bits)) reserved-ipv6))
    false))

(defn public-address?
  "Whether the InetAddress address is on the public internet. False for
   every address of this machine (unspecified, loopback), of a private
   or carrier-grade NAT network (10/8, 172.16/12, 192.168/16,
   100.64/10, fc00::/7), link-local (169.254/16, fe80::/10), multicast,
   broadcast, documentation, benchmarking and other reserved ranges, and
   for an IPv4-mapped (::ffff:a.b.c.d) or NAT64 (64:ff9b::a.b.c.d) IPv6
   address whose embedded IPv4 address is one of those. 6to4, Teredo
   and IPv4-compatible addresses are refused whatever they embed. The
   judgement is on the address bytes alone; nothing is resolved."
  [address]
  (boolean (and (instance? InetAddress address)
                (public-bytes? (mapv #(bit-and 0xff (long %)) (.getAddress ^InetAddress address))))))

(defprotocol Resolver
  "How `resolve-public` turns a host name into addresses:
   `system-resolver` through the JDK, briko.net.fake from a script, or a
   caller's own. Call `resolve-public`, not this method."
  (-resolve [resolver host]
    "Every address of host, a name or an IP literal without brackets, as
     a sequence of InetAddress. Throws an IOException, such as
     UnknownHostException, when the host has none."))

(defrecord SystemResolver []
  Resolver
  (-resolve [_ host] (seq (InetAddress/getAllByName ^String host))))

(def system-resolver
  "The `Resolver` that asks the JDK, and so the system's resolver."
  (->SystemResolver))

(defn- resolver-thread
  "Runs (f) on a daemon thread and returns a promise of its value or the
   Throwable it threw. A resolver that never answers holds only that
   thread."
  [f]
  (let [p (promise)]
    (doto (Thread. ^Runnable (fn [] (deliver p (try (f)
                                                    #_{:splint/disable [lint/catch-throwable]}
                                                    (catch Throwable t t))))
                   "briko-net-resolve")
      (.setDaemon true)
      (.start))
    p))

(defn resolve-public
  "Every address of host, resolved once through :resolver (nil for
   `system-resolver`), as a vector of InetAddress, when each of them is
   public (`public-address?`). host is a name or an IP literal, the
   brackets of a URL's IPv6 host allowed. Refuses with ::not-public when
   any address is not public, with ::unresolved when the host has none
   or the resolver fails, and with ::resolve-timeout when the resolver
   has not answered within :timeout-ms (1 to 600000; 10000 by default).
   No refusal names an address, so a caller's error message cannot tell
   a client what lies inside the network.

   A caller must connect to one of the returned addresses, not resolve
   the name again: the resolver may answer differently a moment later."
  ([host] (resolve-public host nil))
  ([host {:keys [resolver timeout-ms] :or {timeout-ms 10000} :as opts}]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-arguments "the options must be a map"))
   (when-let [unknown (seq (remove #{:resolver :timeout-ms} (keys opts)))]
     (refuse! ::invalid-arguments (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (when-not (or (nil? resolver) (protocol/implements? Resolver resolver))
     (refuse! ::invalid-arguments ":resolver must be nil or a briko.net/Resolver" {:option :resolver}))
   (when-not (and (int? timeout-ms) (<= 1 (long timeout-ms) 600000))
     (refuse! ::invalid-arguments ":timeout-ms must be an int from 1 to 600000" {:option :timeout-ms}))
   (when-not (and (string? host) (re-matches #"[!-~]{1,255}" host))
     (refuse! ::invalid-arguments "the host must be 1 to 255 printable ASCII characters" {}))
   (let [h (unbracketed host)
         r (or resolver system-resolver)
         answer (deref (resolver-thread #(vec (-resolve r h))) timeout-ms ::timeout)]
     (cond
       (= ::timeout answer)
       (refuse! ::resolve-timeout (str "resolving " host " took longer than " timeout-ms " ms") {:host host})

       (instance? Throwable answer)
       (refuse! ::unresolved (str host " could not be resolved") {:host host})

       (or (empty? answer) (not-every? #(instance? InetAddress %) answer))
       (refuse! ::unresolved (str host " has no address") {:host host})

       (not-every? public-address? answer)
       (refuse! ::not-public (str host " resolves to an address that is not on the public internet") {:host host})

       :else answer))))

(defn address-text
  "The InetAddress address as text a URL or briko.http's :connect-to
   takes: dotted decimal for IPv4, the full form in brackets for IPv6."
  [^InetAddress address]
  ;; Rebuilt from its bytes, the address loses any scope and an
  ;; IPv4-mapped one becomes its IPv4 address.
  (let [plain (InetAddress/getByAddress (.getAddress address))]
    (if (= 4 (alength (.getAddress plain)))
      (.getHostAddress plain)
      (str "[" (.getHostAddress plain) "]"))))
