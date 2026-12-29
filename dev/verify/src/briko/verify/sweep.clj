(ns briko.verify.sweep
  "The targets of layer A, the refusal sweep: the briko functions it calls
   with boundary values, the domain of each parameter kind, and the run
   over a source root. A function keeps its claim when every call returns
   or refuses with an ex-info whose :type lies in the refusal types of its
   own namespace."
  (:require [clojure.string :as str]
            [pruvo.domain :as d]
            [pruvo.layers :as layers]
            [pruvo.sweep :as s]))

(defn ns-file
  "The source file of namespace ns under src."
  [src ns]
  (str src "/" (-> (name ns) (.replace "-" "_") (.replace "." "/")) ".clj"))

(defn- docstring
  "The docstring of the var fname of ns."
  [ns fname]
  (:doc (meta (ns-resolve ns fname))))

(defn- defaults-of
  "The defaults map of ns, when it has one."
  [ns]
  (some-> (ns-resolve ns 'defaults) deref))

(defn- deep-vec
  "A vector nested n deep, each level's hash computed as it is built, so
   hashing the whole later does not recurse n deep."
  [n]
  (reduce (fn [acc _] #_{:clj-kondo/ignore [:unused-value]} (doto [acc] hash)) [] (range n)))

(defn domains
  "Domain builders keyed by kind, for one namespace."
  [src ns fname]
  (let [ints (d/ints-for (ns-file src ns))
        strs (s/strings-for ints)
        bytes (vec (s/byte-arrays ints))
        okeys (s/doc-keys (docstring ns fname) (defaults-of ns))
        _ (require 'briko.clock.fake 'briko.random.fake 'briko.clock)
        fake-clock (resolve 'briko.clock.fake/clock)
        fake-random (resolve 'briko.random.fake/random)
        below-one (Math/nextDown 1.0)
        clock-starts [0 1 -1 Long/MAX_VALUE (dec Long/MAX_VALUE) Long/MIN_VALUE Integer/MAX_VALUE]
        fclocks (vec (concat [(s/fresh "fake-clock{}" #(fake-clock))]
                             (for [k [:wall-ms :mono-ns] v clock-starts]
                               (s/fresh (str "fake-clock{" k " " v "}") #(fake-clock {k v})))
                             [(s/fresh "fake-clock{:tick-ns Long/MAX_VALUE}" #(fake-clock {:tick-ns Long/MAX_VALUE}))]))
        rnds (vec (for [fr [[0.0] [0.5] [below-one]]]
                    (s/fresh (str "fake-random" fr) #(fake-random fr))))
        any (vec (concat [0 -1 Long/MAX_VALUE Long/MIN_VALUE 9223372036854775808N 1.5 ##NaN ##Inf ##-Inf -0.0
                          1/3 1.5M "" "a" "\u001b[31m" "\ud800" :a :a/b 'a 'a/b \a true false nil
                          [] [1 "a"] {} {:a 1} {"a" 1} {1 2} {nil 1} {[1] 2} #{} #{1} '(1 2) (list)
                          (java.util.Date. 0) (java.util.UUID. 0 0) (byte-array 3) (Object.)
                          {:a {:b {:c "\u001b"}}} (range 5)
                          (deep-vec 100) (deep-vec 1000) (deep-vec 10000)

                          (apply str (repeat 70000 "a")) (vec (range 10000))]))]
    {:int ints
     :str strs
     :strs (vec (concat [[] [""] ["a"] ["a" "b"] [nil] ["a" nil] ["a=b" "x"] ["-x"] ["--"] ["'" "\""]
                         ["\u0000"] ["\ud800"] ["~"] ["a b"] '("a") (list) #{"a"} ["\n"] [1] [:a]
                         (vec (repeat 1000 "a")) [(apply str (repeat 70000 "a"))]]
                        (for [x (take 40 strs)] [x])))
     :bytes bytes
     :bytes-or-str (vec (concat bytes (take 40 strs) [(apply str (repeat 70000 "a"))]))
     :cp s/code-points
     :opts (s/opts-domain okeys)
     :any any
     :any-endless (into any [(s/fresh "(range)" #(range)) (s/fresh "(repeat \"x\")" #(repeat "x"))])
     :fclock fclocks
     :rnd rnds
     :fractions [[0.0] [0.5] [below-one] [] [1.0] [-0.0] [##NaN] [1/2] [0.0 0.99] '(0.0) (list) [nil]
                 [Double/MIN_VALUE] [(float 0.5)] [0.5M] [-1] [0] [1] #{0.5}]
     :deadline (vec (for [c [0 1 Long/MAX_VALUE Long/MIN_VALUE] t [0 1 -1 Integer/MAX_VALUE
                                                                   (quot Long/MAX_VALUE 2000000)
                                                                   (inc (quot Long/MAX_VALUE 2000000))
                                                                   Long/MAX_VALUE]]
                      (s/fresh (str "deadline{mono " c " timeout " t "}")
                               #((resolve 'briko.clock/deadline) (fake-clock {:mono-ns c}) t))))
     :policy (vec (concat [(s/fresh "policy{}" #((resolve 'briko.backoff/policy) {}))]
                          (for [o [{:jitter 100} {:jitter 0} {:max-ms Integer/MAX_VALUE :jitter 100}
                                   {:first-ms 0 :max-ms 0} {:first-ms Integer/MAX_VALUE :max-ms Integer/MAX_VALUE}
                                   {:factor 1} {:factor 1000 :max-ms Integer/MAX_VALUE}
                                   {:first-ms 1 :max-ms Integer/MAX_VALUE :factor 2 :jitter 100}]]
                            (s/fresh (str "policy" o) #((resolve 'briko.backoff/policy) o)))))
     :algo [:md5 :sha1 :sha256 :sha512 :sha384 "sha256" nil]
     :parts (vec (concat [[] [""] ["a" "b"] [(byte-array 0)] [nil] #{"a"} '("a") [{:file "/nonexistent-q17"}]
                          [{:file "/tmp"}] [{:file nil}] [{}] [1] [(apply str (repeat 70000 "a"))]]))
     :headers (vec (concat [nil {} {"retry-after" []} {"retry-after" nil} {"Retry-After" ["5"]}]
                           (for [v (concat (map str ints)
                                           ["" " 5" "5 " "+5" "1.5" "1e3" "-0" "Wed, 21 Oct 2015 07:28:00 GMT"
                                            "Fri, 31 Dec 9999 23:59:59 GMT" "Thu, 01 Jan 1970 00:00:00 GMT"
                                            "Mon, 01 Jan 0001 00:00:00 GMT" "99999999999999999999999"])
                                 h [{"retry-after" [v]}
                                    {"x-ratelimit-remaining" ["0"] "x-ratelimit-reset" [v]}
                                    {"retry-after" [v v]}]]
                             h)))
     :request (vec (concat [nil {} {:headers nil} {:headers {}} {:headers {"host" ["a" "b"]}}]
                           (for [v (concat ["localhost" "localhost:8080" "LOCALHOST:8080" "localhost:" "localhost:80"
                                            "localhost:08080" "localhost:+8080" "localhost:99999999999999999999"
                                            "localhost:-1" "[::1]:8080" "[::1]" "::1" "127.0.0.1:8080" "127.1:8080"
                                            "localhost.:8080" "xn--localhost:8080" "" " "]
                                           (map str ints))
                                 h ["host" "origin" "content-length" "authorization" "transfer-encoding"]]
                             {:headers (assoc {"host" "localhost:8080"} h v)})))
     :lcfg (vec (for [o [{:host "localhost" :port 8080} {:host "127.0.0.1" :port 80 :max-body-bytes 10}
                         {:host "::1" :port 65535 :max-body-bytes (dec Integer/MAX_VALUE)}]]
                  (s/fresh (str "loopback-config" o) #((resolve 'briko.loopback/config) o))))
     :cli-spec (vec (concat
                     [nil {} {:options []} {:options [{:name :x}]} {:options [{:name :x :coerce :long}]}
                      {:options [{:name :x :coerce :boolean}]} {:options [{:name :x :repeat? true}]}
                      {:options [{:name :x :aliases [:h]}]} {:options [{:name :x :default Long/MAX_VALUE}]}
                      {:options [{:name :x :coerce {"a" 1}}]} {:options [{:name :x :coerce #{"a"}}]}
                      {:options [{:name :x :coerce (fn [_] (throw (ex-info "boom" {:type :q17/x})))}]}
                      {:options [{:name :x :coerce (fn [_] (throw (StackOverflowError.)))}]}
                      {:options [{:name :x} {:name :x}]} {:options [{:name :no-x :coerce :boolean} {:name :x :coerce :boolean}]}
                      {:commands [{:name "run" :pass-through? true}]} {:commands [{:name ""}]}
                      {:commands [{:name "a"} {:name "a"}]} {:usage (apply str (repeat 5000 "u"))}
                      {:options [{:name (keyword (apply str (repeat 300 "x")))}]}
                      {:options [{:name :x :desc "\u001b[31m"}]} {:notes "\u0000"}]))
     :argv (vec (concat [[] ["--"] ["-"] ["--x"] ["--x=1"] ["--x" "1"] ["--x" "-1"] ["--x=-9223372036854775809"]
                         ["--x=9223372036854775808"] ["--x=-9223372036854775808"] ["--x=+1"] ["--x=\u0663"]
                         ["--no-x"] ["--no-x=1"] ["-h"] ["-hx"] ["--x" "--x"] ["run" "--x"] ["--=1"] ["---x"]
                         ["--X"] ["--x="] [nil] [1] nil "x" ["\u0000"] ["--\ud800"]]
                        (for [x (take 30 strs)] ["--x" x])))
     :service [:slack :discord :matrix :mattermost :rocketchat :googlechat :teams :ntfy :gotify :pushover
               :telegram :opsgenie :alertmanager :pagerduty :email nil "slack"]
     :message (vec (concat ["" "a" [] [""] [[:code "x"]] [[:strong "x"]] [[:em "x"]] [[:link "x"]] [[:code]]
                            [[:code nil]] [[:code 1]] [:code "x"] [nil] [1] ["<b>" [:code "&"]]
                            (apply str (repeat 70000 "a")) (vec (repeat 1000 "a")) (vec (repeat 1001 "a"))]
                           (take 60 strs)))
     :layout [[] [["H" :a]] [["H" :a] ["I" :b]] [["H" (fn [r] (:a r))]] [["H"]] [[nil :a]] [["H" "a"]]
              [["H" nil]] [["\u001b[31m" :a]] '(["H" :a])]
     :rows [[] [{:a 1}] [{:a "\u001b[31mx"}] [{:a "x\ny"}] [{}] [nil] [{:a (apply str (repeat 70000 "a"))}]
            (vec (repeat 1000 {:a 1})) '({:a 1}) [1]]
     :width-of [(constantly 10) (constantly 0) (constantly -1) (constantly nil) (constantly 1.5)
                (constantly Long/MAX_VALUE) (constantly Integer/MAX_VALUE) {nil 10} {} (fn [_] (throw (ex-info "b" {})))]
     :schema (vec (concat [{} true false {"type" "string"} {"type" "integer" "minimum" Long/MAX_VALUE}
                           {"type" "integer" "maximum" 9223372036854775808N} {"maxLength" -1} {"maxLength" 1.5}
                           {"minLength" 9223372036854775808N} {"pattern" "("} {"pattern" "(a+)+$"}
                           {"pattern" "\\p{Foo}"} {"$ref" "#/x"} {"$ref" "#"} {"$ref" "http://x/"}
                           {"enum" []} {"type" "number" "multipleOf" 0} {"multipleOf" 1.0E-300}
                           {"multipleOf" -1} {"type" ["string" "string"]} {"type" "nope"}
                           {"items" {"$ref" "#"}} {"properties" {"a" {"$ref" "#/properties/a"}}}
                           {"$defs" {"a" {"$ref" "#/$defs/a"}} "$ref" "#/$defs/a"}
                           {"allOf" [{"$ref" "#"}]} {"minItems" Long/MAX_VALUE} {"format" "date-time"}
                           {"const" ##NaN} {"type" "integer" "minimum" ##Inf} {:type "string"}]
                          [(deep-vec 1000)
                           (reduce (fn [acc _] {"items" acc}) {} (range 2000))]))
     :validator (vec (for [sch [{} {"type" "string" "maxLength" 3} {"type" "integer" "minimum" Long/MAX_VALUE}
                                {"type" "number" "multipleOf" 0.1} {"pattern" "^a+$"}
                                {"items" {"$ref" "#"}} {"type" "integer" "maximum" 0}]]
                       (s/fresh (str "validator" sch) #((resolve 'briko.json-schema/compile) sch))))
     :values (vec (concat [nil {} {"x" "1"} {:x "1"} {:x nil} {:x 1} {:x "{x}"} {:x (apply str (repeat 70000 "a"))}
                           {:x "\u0000"} {:x :k} {:x [1]} {:x {}} {"x" nil} {1 "a"} [[:x "a"]]]))
     :ks [nil #{} #{:x} #{"x"} [:x] '(:x) {:x 1} #{1}]
     :sgr ["" "0" "1;31" "999" "1000" "1;2;3;4;5;6;7;8;9;10;11;12;13;14;15;16" "1;2;3;4;5;6;7;8;9;10;11;12;13;14;15;16;17"
           ";" "1;" "-1" "1:2" "\u0663" nil 1]
     :shell [:posix :fish :bash nil "posix"]
     :vstr (vec (concat (d/strings ["0" "9" "a" "." "-" "rc" "00"] 3)
                        (d/padded ["1" "9" "1.9" "a"] (filter #(<= 1 % 70000) ints) "9")
                        (d/padded ["1"] (filter #(<= 1 % 70000) ints) "x")
                        (take 40 strs)))
     :sig (vec (concat ["" "-----BEGIN SSH SIGNATURE-----\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nAAAA\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nU1NIU0lH\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nU1NIU0lHAAAAAQ\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nU1NIU0lH/////w==\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nU1NIU0lHAAAAAf////8=\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nU1NIU0lHAAAAAQAAAAA=\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\n====\n-----END SSH SIGNATURE-----"
                        "-----BEGIN SSH SIGNATURE-----\nA\n-----END SSH SIGNATURE-----"
                        "a ssh-ed25519 AAAA" "a ssh-ed25519 AAAAC3NzaC1lZDI1NTE5" "a ssh-ed25519 ////"
                        "a ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIP////8=" "a ssh-rsa AAAAB3NzaC1yc2EAAAAD/////w=="
                        "a ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIA" "a namespaces=\"\" ssh-ed25519 AAAA"
                        "a cert-authority ssh-ed25519 AAAA" "a valid-after=\"99999999999999\" ssh-ed25519 AAAA"
                        "* ssh-ed25519 AAAA" "\"a ssh-ed25519 AAAA" "AAAA" "U1NIU0lH" "U1NIU0lHAAAAAf////8="
                        "AAAAC3NzaC1lZDI1NTE5AAAAIP////8="]
                       (take 30 strs)))}))

(defn- t
  "The target calling ns/fname with one argument of each parameter kind."
  ([ns fname kinds] (t ns fname kinds {}))
  ([ns fname kinds extra] (merge {:ns ns :fn fname :kinds kinds :arity (count kinds)} extra)))

(def targets
  "The sweep targets."
  [(t 'briko.backoff 'policy [:opts])
   (t 'briko.backoff 'delays [:policy])
   (t 'briko.backoff 'next-delay [:policy :int :int])
   (t 'briko.backoff 'jittered [:policy :int])
   (t 'briko.backoff 'jittered [:policy :int :rnd])
   (t 'briko.clock 'deadline [:fclock :int])
   (t 'briko.clock 'elapsed-ms [:fclock :int])
   (t 'briko.clock 'expired? [:deadline])
   (t 'briko.clock 'remaining-ms [:deadline])
   (t 'briko.clock 'remaining-ns [:deadline])
   (t 'briko.clock 'wait-ms [:deadline :int])
   (t 'briko.clock 'sleep! [:fclock :int] {:junk? false})
   (t 'briko.clock 'mono-ns [:fclock])
   (t 'briko.clock 'wall-ms [:fclock])
   (t 'briko.clock.fake 'clock [:opts])
   (t 'briko.clock.fake 'advance! [:fclock :int])
   (t 'briko.clock.fake 'advance-ns! [:fclock :int])
   (t 'briko.clock.fake 'set-wall! [:fclock :int])
   (t 'briko.clock.fake 'sleeps [:fclock])
   (t 'briko.random 'below [:rnd :int])
   (t 'briko.random.fake 'random [:fractions])
   (t 'briko.random.fake 'draws [:rnd])
   (t 'briko.cli 'parse [:argv :cli-spec])
   (t 'briko.cli 'help [:cli-spec])
   (t 'briko.cli 'help [:cli-spec :opts])
   (t 'briko.digest 'hex [:bytes])
   (t 'briko.digest 'sha256 [:bytes-or-str])
   (t 'briko.digest 'sha512-hex [:bytes-or-str])
   (t 'briko.digest 'checksum-hex [:algo :bytes-or-str])
   (t 'briko.digest 'constant-time= [:bytes-or-str :bytes-or-str])
   (t 'briko.digest 'hmac-sha256 [:bytes-or-str :bytes-or-str])
   (t 'briko.digest 'hmac-sha256-matches? [:bytes-or-str :bytes-or-str :str])
   (t 'briko.digest 'sha256-framed [:parts :opts])
   (t 'briko.digest 'sha512-hex-framed [:parts :opts])
   (t 'briko.edn 'read-string [:str :opts])
   (t 'briko.edn 'read-bytes [:bytes :opts])
   (t 'briko.edn 'write-string [:any :opts])
   (t 'briko.edn 'write-pretty [:any :opts])
   (t 'briko.edn 'name-readers [:any])
   (t 'briko.http.json 'rate-wait-ms [:headers :int])
   (t 'briko.http.server 'parse-query [:str :opts])
   (t 'briko.http.server 'security-headers [:opts])
   (t 'briko.http.server 'with-security-headers [:any :opts])
   (t 'briko.inventory 'id [:any])
   (t 'briko.inventory 'parse [:str :opts])
   (t 'briko.inventory 'render [:any])
   (t 'briko.json 'parse-string [:str :opts])
   (t 'briko.json 'parse-bytes [:bytes :opts])
   (t 'briko.json 'write-string [:any :opts])
   (t 'briko.json 'escape-hidden [:str])
   (t 'briko.json 'hidden? [:cp])
   (t 'briko.json-schema 'compile [:schema :opts])
   (t 'briko.json-schema 'valid? [:validator :any])
   (t 'briko.json-schema 'errors [:validator :any])
   (t 'briko.loopback 'config [:opts])
   (t 'briko.loopback 'loopback-literal? [:str])
   (t 'briko.loopback 'token [:str])
   (t 'briko.loopback 'token-matches? [:str :str])
   (t 'briko.loopback 'host-refusal [:lcfg :request])
   (t 'briko.loopback 'origin-refusal [:lcfg :request])
   (t 'briko.loopback 'guard [:lcfg :request])
   (t 'briko.loopback 'length-refusal [:int :request])
   (t 'briko.loopback 'bearer-refusal [:str :request])
   (t 'briko.mcp 'header-value [:any])
   (t 'briko.mcp 'classify [:any])
   (t 'briko.mcp 'read-json [:str :opts])
   (t 'briko.mcp 'write-json [:any])
   (t 'briko.notify 'payload [:service :message :opts])
   (t 'briko.notify 'plain [:message])
   (t 'briko.notify 'html [:message])
   (t 'briko.notify 'escape-html [:str])
   (t 'briko.notify 'encode-path-segment [:str])
   (t 'briko.notify 'webhook-request [:str :any])
   (t 'briko.notify 'matrix-send-request [:str :str :str :any])
   (t 'briko.shell 'command-line [:strs])
   (t 'briko.shell 'export-sh [:str :str])
   (t 'briko.shell 'export-fish [:str :str])
   (t 'briko.shell 'quote-sh [:str])
   (t 'briko.shell 'quote-fish [:str])
   (t 'briko.shell 'quote-sh-if-needed [:str])
   (t 'briko.ssh 'destination? [:str])
   (t 'briko.ssh 'host? [:str])
   (t 'briko.ssh 'exec-argv [:str :strs :opts])
   (t 'briko.ssh 'remote-command [:strs :shell])
   (t 'briko.sshsig 'parse [:sig])
   (t 'briko.sshsig 'unarmor [:sig])
   (t 'briko.sshsig 'key-blob [:sig])
   (t 'briko.sshsig 'parse-signer-line [:sig])
   (t 'briko.sshsig 'principals [:sig])
   (t 'briko.sshsig 'signer-key-type [:sig])
   (t 'briko.sshsig 'verify [:sig :bytes-or-str :sig :str :str])
   (t 'briko.sshsig 'verify [:sig :bytes-or-str :sig :str :str :opts])
   (t 'briko.sshsig 'find-principals [:sig :bytes-or-str :sig :str])
   (t 'briko.sshsig 'find-principals [:sig :bytes-or-str :sig :str :opts])
   (t 'briko.template 'placeholders [:str :opts])
   (t 'briko.template 'check [:str :ks :opts])
   (t 'briko.template 'render [:str :values :opts])
   (t 'briko.template 'render-argv [:strs :values :opts])
   (t 'briko.text 'bytes-text [:int :opts])
   (t 'briko.text 'duration-text [:int :opts])
   (t 'briko.text 'closest [:str :strs :opts])
   (t 'briko.text 'code-point-columns [:cp])
   (t 'briko.text 'hidden? [:cp])
   (t 'briko.text 'columns [:str])
   (t 'briko.text 'cut [:str :int])
   (t 'briko.text 'elide [:str :int])
   (t 'briko.text 'pad [:str :int])
   (t 'briko.text 'wrap [:str :int])
   (t 'briko.text 'edit-distance [:str :str])
   (t 'briko.text 'edit-distance [:str :str :int])
   (t 'briko.text 'excerpt [:str :opts])
   (t 'briko.text 'jaccard [:any :any])
   (t 'briko.text 'paint [:any :sgr])
   (t 'briko.text 'printable [:str])
   (t 'briko.text 'printable-data [:any-endless :width-of :int] {:cap 60000})
   (t 'briko.text 'strip-escapes [:str])
   (t 'briko.text 'table [:layout :rows])
   (t 'briko.utf8 'decode [:bytes])
   (t 'briko.utf8 'encoded-length [:str])
   (t 'briko.version 'compare [:vstr :vstr])
   (t 'briko.version 'older? [:vstr :vstr])
   (t 'briko.version 'at-least? [:vstr :vstr])
   (t 'briko.version 'next-version [:vstr])
   (t 'briko.version 'numeric [:vstr])
   (t 'briko.version 'comparator [:opts])
   (t 'briko.paths 'expand-home [:str :opts])
   (t 'briko.paths 'abbreviate-home [:str :opts])
   (t 'briko.skill-catalog 'frontmatter [:str])
   (t 'briko.skill-catalog 'mime-type [:str :any])])

(defn- own-types
  "The refusal types of namespace n."
  [n]
  (or (some-> (ns-resolve n 'refusal-types) deref) #{}))

(defn run
  "Sweeps the targets whose ns/fn matches the regex flt (all when nil) over
   the source root src and returns one sweep row each; a target whose
   harness throws becomes a row with :harness-error."
  [src flt]
  (let [ts (cond->> targets flt (filter #(re-find (re-pattern flt) (str (:ns %) "/" (:fn %)))))
        _ (apply require (distinct (map :ns ts)))
        all (into #{} (mapcat #(own-types (ns-name %)))
                  (filter #(str/starts-with? (name (ns-name %)) "briko") (all-ns)))]
    (vec (for [{:keys [ns kinds] fname :fn :as tg} ts]
           (let [doms (domains src ns fname)]
             (try (s/sweep-fn (assoc tg :doms (mapv doms kinds) :frame-prefix "briko") (own-types ns) all)
                  (catch Throwable e {:ns ns :fn fname :arity (:arity tg) :harness-error (str e)})))))))

(defn rows
  "The verdict rows of a sweep over the root labelled root."
  [root src flt]
  (mapv #(layers/a-row root %) (run src flt)))

