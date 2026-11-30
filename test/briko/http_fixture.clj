;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.http-fixture
  "Loopback HTTP and HTTPS servers for the briko.http tests, on
   briko.http.fake-server, whose :write response hands a test the
   connection's OutputStream so it controls every byte and every pause. The HTTPS server
   presents the self-signed certificate in http_server.p12 (CN=localhost,
   SANs localhost, 127.0.0.1 and ::1, valid until 2126); http_server.pem
   holds the same certificate for the client's trust. With {:cert :forge}
   it presents http_forge.p12 instead (CN and only SAN forge.briko.test,
   valid until 2126, certificate in http_forge.pem), a name no resolver
   answers, so a request for it can only arrive through :connect-to."
  (:require [briko.http.fake-server :as fake-server]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io OutputStream)
           (java.nio.charset StandardCharsets)
           (java.security KeyStore)
           (javax.net.ssl KeyManagerFactory SSLContext)))

(set! *warn-on-reflection* true)

(def keystore-password "briko-test")

(def ^:private cert-files
  {:localhost "test/briko/http_server"
   :forge "test/briko/http_forge"})

(defn certificate-pem
  "The PEM text of the certificate a test server presents, by default the
   one for localhost."
  ([] (certificate-pem :localhost))
  ([cert] (slurp (io/file (str (cert-files cert) ".pem")))))

(defn- server-context
  ^SSLContext [cert]
  (let [password (.toCharArray ^String keystore-password)
        store (with-open [in (io/input-stream (io/file (str (cert-files cert) ".p12")))]
                (doto (KeyStore/getInstance "PKCS12") (.load in password)))
        kmf (doto (KeyManagerFactory/getInstance (KeyManagerFactory/getDefaultAlgorithm))
              (.init store password))]
    (doto (SSLContext/getInstance "TLS")
      (.init (.getKeyManagers kmf) nil nil))))

(defn write!
  "Writes s (ISO-8859-1) or bytes to out and flushes."
  [^OutputStream out x]
  (.write out (if (string? x) (.getBytes ^String x StandardCharsets/ISO_8859_1) ^bytes x))
  (.flush out))

(defn respond!
  "Writes a whole response with a Content-Length."
  ([out status body] (respond! out status {} body))
  ([out status headers ^String body]
   (let [bs (.getBytes body StandardCharsets/UTF_8)]
     (write! out (str "HTTP/1.1 " status " X\r\n"
                      (str/join (for [[k v] headers] (str k ": " v "\r\n")))
                      "Content-Length: " (alength bs) "\r\nConnection: close\r\n\r\n"))
     (write! out bs))))

(defn start!
  "Starts a briko.http.fake-server on a free loopback port and returns
   {:port :base :requests :stop}. handler is called with the parsed
   request {:method :path :headers :body} and the connection's
   OutputStream, on a thread per connection, and writes the whole
   response; every request is also appended to the :requests atom, over
   TLS with the SNI name the client sent as :sni. Options: :tls? for
   HTTPS, :cert for its certificate (:localhost or :forge), :bind for
   the address (127.0.0.1), :stall-handshake? to accept connections and
   never answer the TLS handshake, and :linger-zero? to end every
   connection with a reset instead of a FIN."
  [handler {:keys [tls? cert bind stall-handshake? linger-zero?] :or {bind "127.0.0.1" cert :localhost}}]
  (let [requests (atom [])
        s (fake-server/start! (fn [req]
                                ;; the tests read :path as the whole request target
                                (let [req (-> req
                                              (update :path #(cond-> % (:query req) (str "?" (:query req))))
                                              (dissoc :query :body-bytes))]
                                  (swap! requests conj req)
                                  {:write (fn [out] (handler req out))}))
                              (cond-> {:bind bind}
                                tls? (assoc :ssl-context (server-context cert))
                                stall-handshake? (assoc :stall-handshake? true)
                                linger-zero? (assoc :linger-zero? true)))]
    {:port (:port s)
     :base (str (if tls? "https" "http") "://" bind ":" (:port s))
     :requests requests
     :stop (:stop s)}))

(defmacro with-server
  "Runs body with sym bound to the server start-expr starts, stopped
   afterwards."
  [[sym start-expr] & body]
  `(let [~sym ~start-expr]
     (try
       (let [res# (do ~@body)] res#)
       (finally ((:stop ~sym))))))
