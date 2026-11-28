;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.ssh-tunnel
  "An SSH local port forward: `ssh -N -L 127.0.0.1:<port>:<target>
   <destination>` on a free loopback port, held open while the caller
   talks to `target` through it.

   A tunnel is a map {:ssh :target}, plus :ssh-port when the SSH server
   does not listen on the port the SSH configuration names:

     - :ssh, the SSH destination, `host` or `user@host`;
     - :target, the address the far end connects to, `host:port` or
       `[ipv6]:port`;
     - :ssh-port, the SSH server's port, an int from 1 to 65535.

   `command` builds the ssh argv from it alone. The local end is bound to
   127.0.0.1 only, so nothing else on the network reaches the forward.
   ssh runs with BatchMode, so it fails instead of prompting; with
   ExitOnForwardFailure, so it exits when it cannot bind the port; with
   keepalives, so a dead connection ends it; without agent or X11
   forwarding; and without connection sharing, so the forward lives in
   this ssh process and ends with it. No ssh option is taken from the
   tunnel map: a destination or target host starting with `-`, or holding
   whitespace or control characters, is refused before ssh sees it, and
   the destination follows `--`. Forwards that the user's SSH
   configuration declares for the host still apply; that configuration
   is trusted.

   `open` starts ssh through `briko.process/start` and waits through
   `briko.process/wait-ready` until the port accepts connections and ssh
   still runs :settle-ms later. The free port is found by binding port 0
   and releasing it, so another program can take it before ssh binds it.
   ssh then exits on the failed bind, which the settle time tells apart
   from a working forward even when the other program accepts on the
   port, and `open` tries a fresh port, up to three times in all. Any
   other early exit fails at once, so a refused login is not repeated.

   `close` stops ssh and every process it started. `with-tunnel` holds a
   tunnel open for one call. ssh is also stopped when the JVM shuts down.

   Every function takes the `briko.process/Runner` that runs ssh as the
   :runner option, so a test hands it briko.process.fake and needs no
   ssh. Refusals throw an ex-info whose :type is in `refusal-types`."
  (:require [briko.process :as process]
            [clojure.string :as str])
  (:import (java.net InetAddress ServerSocket)))

(set! *warn-on-reflection* true)

(def defaults
  "The options `open` and `with-tunnel` use where the caller gives none.

   - :timeout-ms, how long one attempt waits for the port to accept, in
     milliseconds: 15000.
   - :settle-ms, how long ssh must still run once the port accepted:
     1000. ssh exits right after authenticating when the forward fails.
   - :runner, the `briko.process/Runner` that runs ssh, or nil for
     `briko.process/local-runner`: nil."
  {:timeout-ms 15000
   :settle-ms 1000
   :runner nil})

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-tunnel ::invalid-options ::exited ::timeout})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(def ^:private attempts
  "How many free ports `open` tries before a lost bind race fails it."
  3)

(def ^:private ssh-options
  "The ssh options of every forward, ahead of the port and the forward."
  ["-N" "-a" "-x"
   "-o" "BatchMode=yes"
   "-o" "ExitOnForwardFailure=yes"
   "-o" "ServerAliveInterval=15"
   "-o" "ServerAliveCountMax=3"
   "-o" "ControlMaster=no"
   "-o" "ControlPath=none"])

;; Arguments

(def ^:private host-name
  "A host as ssh reads it on the command line: a name or IPv4 address
   that does not start with `-`."
  #"[A-Za-z0-9_.][A-Za-z0-9_.-]*")

(def ^:private user-name
  "A login name that does not start with `-`, holding no whitespace,
   control character or `@`."
  #"[^\s\p{Cc}@-][^\s\p{Cc}@]*")

(defn- port?
  "Whether x is an int from 1 to 65535."
  [x]
  (and (int? x) (<= 1 (long x) 65535)))

(defn- destination?
  "Whether x is an SSH destination `host` or `user@host`."
  [x]
  (and (string? x)
       (let [[user host] (if (str/includes? x "@") (str/split x #"@" 2) [nil x])]
         (and (or (nil? user) (boolean (re-matches user-name user)))
              (boolean (re-matches host-name host))))))

(defn- target?
  "Whether x is a forward target `host:port` or `[ipv6]:port`."
  [x]
  (boolean
   (when (string? x)
     (when-let [[_ host port] (or (re-matches #"(\[[0-9A-Fa-f:.]+\]):([0-9]{1,5})" x)
                                  (re-matches #"([^:\[\]]+):([0-9]{1,5})" x))]
       (and (or (str/starts-with? host "[") (re-matches host-name host))
            (port? (parse-long port)))))))

(def ^:private tunnel-checks
  {:ssh [destination? "an SSH destination, host or user@host, not starting with -"]
   :target [target? "host:port or [ipv6]:port with a port from 1 to 65535, the host not starting with -"]
   :ssh-port [(fn [x] (or (nil? x) (port? x))) "nil or an int from 1 to 65535"]})

(defn- check-tunnel!
  "Refuses with ::invalid-tunnel unless tunnel is a tunnel map as the
   namespace docstring describes, naming no key it does not know."
  [tunnel]
  (when-not (map? tunnel)
    (refuse! ::invalid-tunnel "the tunnel must be a map" {}))
  (when-let [unknown (seq (remove (set (keys tunnel-checks)) (keys tunnel)))]
    (refuse! ::invalid-tunnel (str "unknown tunnel keys " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (doseq [[k [valid? wanted]] tunnel-checks]
    (when-not (valid? (get tunnel k))
      (refuse! ::invalid-tunnel (str k " must be " wanted) {:key k}))))

(def ^:private option-checks
  {:timeout-ms [(fn [x] (and (int? x) (< 0 (long x) Integer/MAX_VALUE)))
                "a positive int below Integer/MAX_VALUE milliseconds"]
   :settle-ms [(fn [x] (and (int? x) (<= 0 (long x) Integer/MAX_VALUE)))
               "an int from 0 to Integer/MAX_VALUE milliseconds"]})

(defn- options
  "opts merged over `defaults`; refuses with ::invalid-options what is not
   a map, an unknown option, or a value out of range. briko.process
   checks :runner when it starts ssh."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove (set (keys defaults)) (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [opts (merge defaults opts)]
    (doseq [[k [valid? wanted]] option-checks]
      (when-not (valid? (get opts k))
        (refuse! ::invalid-options (str k " must be " wanted) {:option k})))
    opts))

;; The command

(defn command
  "The ssh argv forwarding 127.0.0.1:`port` to the tunnel's :target, as
   seen from its :ssh destination, with the options the namespace
   docstring lists. Refuses an invalid tunnel with ::invalid-tunnel and a
   port that is not an int from 1 to 65535 with ::invalid-options."
  [{:keys [ssh target ssh-port] :as tunnel} port]
  (check-tunnel! tunnel)
  (when-not (port? port)
    (refuse! ::invalid-options "the local port must be an int from 1 to 65535" {:option :port}))
  (-> ["ssh"]
      (into ssh-options)
      (into (when ssh-port ["-p" (str ssh-port)]))
      (into ["-L" (str "127.0.0.1:" port ":" target) "--" ssh])))

(defn connect-to
  "The briko.http options that send an https request to the local end of
   a forward on `port`, keeping the URL's host for TLS: {:connect-to
   {:host \"127.0.0.1\" :port port}}, or {} when port is nil, as
   `with-tunnel` passes without a tunnel."
  [port]
  (if port {:connect-to {:host "127.0.0.1" :port port}} {}))

;; Opening and closing

(defn- free-port
  "A loopback TCP port that was free a moment ago."
  []
  (with-open [socket (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
    (.getLocalPort socket)))

(defn- printable-line
  "The last non-blank line of text with control and format characters
   replaced by `?`, at most 300 characters, or \"\" when there is none.
   ssh's stderr can carry a server's banner, which must not reach a
   terminal raw through an exception message."
  [text]
  (let [line (or (last (remove str/blank? (str/split-lines (str text)))) "")
        line (str/replace (str/trim line) #"[\p{Cc}\p{Cf}]" "?")]
    (subs line 0 (min 300 (count line)))))

(defn- lost-bind?
  "Whether ssh's stderr says it could not bind the local port."
  [err]
  (boolean (re-find #"Address already in use|cannot listen to port" (str err))))

(defn- attempt
  "Starts ssh forwarding a fresh free port and waits until it is ready.
   Returns {:port :process}, or {:lost-bind port :exit :err} when ssh
   exited because it could not bind the port. Refuses any other early exit with ::exited
   and a port that never became ready with ::timeout; ssh is stopped
   either way."
  [{:keys [ssh target] :as tunnel} {:keys [timeout-ms settle-ms runner]}]
  (let [port (free-port)
        handle (process/start (command tunnel port) {:runner runner})]
    (try
      (process/wait-ready handle {:port port :settle-ms settle-ms :timeout-ms timeout-ms})
      {:port port :process handle}
      (catch clojure.lang.ExceptionInfo e
        (let [type (:type (ex-data e))
              err (:err (process/output handle))]
          (cond
            (and (= ::process/exited-before-ready type) (lost-bind? err))
            {:lost-bind port :exit (:exit (ex-data e)) :err err}

            (= ::process/exited-before-ready type)
            (refuse! ::exited (str "ssh " ssh " ended before forwarding " target ": " (printable-line err))
                     {:exit (:exit (ex-data e)) :err err :ssh ssh :target target :port port})

            (= ::process/ready-timeout type)
            (refuse! ::timeout (str "ssh " ssh " did not forward " target " within " timeout-ms " ms")
                     {:timeout-ms timeout-ms :ssh ssh :target target :port port})

            :else
            (do (process/close handle)
                (throw e))))))))

(defn open
  "Opens the forward of `tunnel` on a free loopback port with the options
   in `defaults`, and returns {:port :process}: the local port and the
   briko.process handle of ssh. Waits until the port accepts connections
   and ssh still runs :settle-ms later. A port another program took
   before ssh could bind it is replaced by a fresh one, up to three ports
   in all.

   Refuses an invalid tunnel with ::invalid-tunnel, invalid options with
   ::invalid-options (and an invalid :runner with
   :briko.process/invalid-options), an ssh that exits first, or that
   lost the bind race on every port, with ::exited (data :exit, :err with
   the end of ssh's stderr, :ssh, :target, :port; the message carries
   the last line of stderr made printable), and a port that does
   not accept within :timeout-ms with ::timeout. ssh is stopped before
   any refusal."
  ([tunnel] (open tunnel nil))
  ([tunnel opts]
   (check-tunnel! tunnel)
   (let [opts (options opts)]
     (loop [n 1]
       (let [result (attempt tunnel opts)]
         (cond
           (:process result) result

           (< n (long attempts)) (recur (inc n))

           :else
           (refuse! ::exited (str "ssh " (:ssh tunnel) " could not bind a local port for " (:target tunnel)
                                  " in " attempts " attempts")
                    {:exit (:exit result) :err (:err result)
                     :ssh (:ssh tunnel) :target (:target tunnel) :port (:lost-bind result)})))))))

(defn close
  "Stops the ssh of a tunnel `open` returned, with every process it
   started, and returns its exit. Idempotent."
  [{handle :process}]
  (process/close handle))

(defn with-tunnel
  "Calls `f` with the local port of a forward of `tunnel` opened for the
   call, with the options in `defaults`, and closes the forward when f
   returns or throws. Returns what f returns. A nil tunnel opens nothing
   and calls f with nil. Refuses as `open` does."
  ([tunnel f] (with-tunnel tunnel nil f))
  ([tunnel opts f]
   (if (nil? tunnel)
     (f nil)
     (let [t (open tunnel opts)]
       (try
         (f (:port t))
         (finally (close t)))))))
