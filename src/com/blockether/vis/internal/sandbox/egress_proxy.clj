(ns com.blockether.vis.internal.sandbox.egress-proxy
  "Gateway-hosted loopback EGRESS PROXY — the one door a jailed shell child may use
   to reach the network. Paired with the OS jail's *net-off-except-loopback* wall
   (`process-jail`), it turns vis.yml `:network` (allowed/denied domains + verb/path
   `:rules`) into REAL enforcement for shell children — `curl`, `wget`, a script,
   `subprocess` — not a cooperative env-var hint.

   How the wall + door fit together:
     - The jail denies ALL sockets except TCP to `127.0.0.1:<this-port>`, so a raw
       `socket()` / `/dev/tcp` in a script has nowhere to go — the kernel, not
       politeness, forces every byte through here.
     - `http_proxy`/`https_proxy`/`ALL_PROXY` point the child's HTTP clients at this
       port, so ordinary tools proxy voluntarily; the wall covers the rest.

   What it enforces (no MITM — no new deps, no CA):
     - Plain HTTP  (absolute-form proxy request): FULL host + method + path, because
       the request line is cleartext. GET-not-POST works here.
     - HTTPS (`CONNECT host:443`): HOST allow/deny always; FULL method + path too when
       a MITM capability is supplied and the policy asks for it (`:mitm?`) — the proxy
       terminates the child's TLS with an ephemeral per-host leaf cert (see
       `internal.tls-mitm`), reads the real verb/path, then re-encrypts to the real
       upstream (whose real cert it still validates). Without MITM it is a raw byte
       tunnel (verb opaque) — the documented CONNECT-only ceiling.

   The policy is a plain VALUE (per session), read fresh per connection via `policy-fn`
   so `/reload` + config edits take effect with no restart. One request per upstream
   connection (we force `Connection: close`), so HTTP keep-alive can't smuggle a second,
   unfiltered verb onto an already-approved socket."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io InputStream OutputStream)
           (java.net InetAddress InetSocketAddress ServerSocket Socket URI)
           (java.util.concurrent Executors ExecutorService)
           (javax.net.ssl SSLContext SSLSocket SSLSocketFactory)))

;; Policy: normalize vis.yml :network into a matcher, then decide per request.
;; Mirrors env_python/normalize-network-rules (the interpreter method-guard) so the
;; shell proxy and the Python guard read ONE config with the SAME semantics.

(defn- nm
  "Trim a keyword/string to a non-blank string, or nil."
  [x]
  (some-> (if (keyword? x) (name x) (str x))
          str/trim
          not-empty))

(defn- host-key
  "Canonical host: lower-cased, trailing dots stripped."
  [x]
  (some-> (nm x)
          str/lower-case
          (str/replace #"\.+$" "")))

(defn- access->methods
  "Expand an `:access` preset to a method set (upper-cased)."
  [a]
  (case (some-> (nm a)
                str/lower-case)
    ("read-only" "readonly" "ro")
    #{"GET" "HEAD" "OPTIONS"}

    ("read-write" "readwrite" "rw" "full" "all")
    #{"*"}

    ("none" "deny" "closed")
    #{}

    #{}))

(defn- methods-of
  [ms]
  (into #{}
        (keep #(some-> (nm %)
                       str/upper-case))
        (if (coll? ms) ms [ms])))

(defn- allow-of
  [al]
  (vec (keep (fn [a]
               (when-let [m (some-> (nm (:method a))
                                    str/upper-case)]
                 {"method" m "path" (or (nm (:path a)) "*")}))
             al)))

(defn- ports-of
  "Normalize a rule's `:ports` (scalar or coll of ints / numeric strings) to a set of longs."
  [ps]
  (into #{}
        (keep (fn [p]
                (cond (integer? p) (long p)
                      (string? p) (try (Long/parseLong (str/trim p)) (catch Exception _ nil))
                      :else nil)))
        (if (coll? ps) ps [ps])))

(defn normalize-rules
  "Normalize the `:rules` list into a vector of
   `{\"host\" h \"methods\" #{UPPER…} \"allow\" [{\"method\" M \"path\" P}…] \"ports\" #{int…}}`.
   Multiple rules for one host merge (union) their methods, allow-exceptions, and ports."
  [{:keys [rules]}]
  (let [add
        (fn [m h ms al ps]
          (cond-> m
            (and h (or (seq ms) (seq al) (seq ps)))
            (update h
                    (fn [e]
                      (-> (or e {:methods #{} :allow [] :ports #{}})
                          (update :methods into ms)
                          (update :allow into al)
                          (update :ports into ps))))))

        acc
        (reduce (fn [m r]
                  (add m
                       (host-key (:host r))
                       (into (access->methods (:access r)) (methods-of (:methods r)))
                       (allow-of (:allow r))
                       (ports-of (:ports r))))
                {}
                rules)]

    (mapv (fn [[h {:keys [methods allow ports]}]]
            {"host" h "methods" methods "allow" allow "ports" ports})
          acc)))

(defn compile-policy
  "Compile raw network-opts `{:allowed-domains :denied-domains :rules}`
   into the value the proxy consults: canonical domain lists + normalized rules. Returns
   nil when there is nothing to enforce (no domain restriction and no rules) — the caller
   then need not route through the proxy at all."
  [{:keys [allowed-domains denied-domains exclude-domains] :as net}]
  (let [allowed
        (vec (keep host-key allowed-domains))

        denied
        (vec (keep host-key denied-domains))

        excluded
        (vec (keep host-key exclude-domains))

        rules
        (normalize-rules net)

        allow-private
        (boolean (:allow-private net))

        restrict-domains?
        (or (seq denied) (and (seq allowed) (not (some #{"*"} allowed))))]

    ;; `:exclude-domains` alone never forces enforcement — it only tells an already-
    ;; enforced policy to tunnel those hosts opaquely instead of terminating their TLS.
    ;; `:allow-private` DOES force a policy value so the SSRF floor can read the opt-in.
    (when (or restrict-domains? (seq rules) allow-private)
      {:allowed-domains allowed
       :denied-domains denied
       :exclude-domains excluded
       :rules rules
       :allow-private? allow-private})))

(defn- host-matches?
  "Does domain pattern `p` match host `h`? `*` = any; `*.x` = x + subdomains; a bare
   `x` = x + its subdomains (suffix match)."
  [p h]
  (let [p
        (host-key p)

        h
        (host-key h)]

    (cond (nil? p) false
          (= p "*") true
          (str/starts-with? p "*.") (let [base (subs p 2)]
                                      (or (= h base) (str/ends-with? h (str "." base))))
          :else (or (= h p) (str/ends-with? h (str "." p))))))

(defn- host-ok?
  "Host-level allow/deny specificity. A SPECIFIC (non-`*`) match wins over a `*`
   in the OTHER list. Specific deny wins
   (incl. both-specific); then specific allow (beats a `*` denylist); then a `*`
   denylist blocks the rest; else an empty/`*` allowlist allows and a non-empty
   allowlist with no match blocks."
  [{:keys [allowed-domains denied-domains]} host]
  (let [specific
        (fn [ds]
          (remove #(= "*" %) ds))

        deny-star
        (boolean (some #{"*"} denied-domains))

        allow-star
        (or (empty? allowed-domains) (some #{"*"} allowed-domains))]

    (cond (some #(host-matches? % host) (specific denied-domains)) false
          (some #(host-matches? % host) (specific allowed-domains)) true
          deny-star false
          :else (boolean allow-star))))

(defn- glob->re
  "fnmatch-ish glob → regex; `*`/`**` match anything (incl. `/`), `?` one char."
  [g]
  (let [g (str g)]
    (re-pattern (str "^"
                     (-> g
                         (str/replace #"[.\\+^$(){}\[\]|]" "\\\\$0")
                         (str/replace "?" ".")
                         (str/replace "*" ".*"))
                     "$"))))

;; Cache the compiled pattern, never the result of an egress decision.
(def ^:private path-pattern
  (util/bounded-memoize (fn [_policy pat] (glob->re pat))
                        256 1048576 (fn [[policy pat] _]
                                      (+ (util/string-chars policy) (count (str pat))))))

(defn- path-matches?
  [policy pat path]
  (or (nil? pat) (= pat "*") (= pat "**")
      (boolean (re-matches (path-pattern policy pat) (str path)))))

(defn- rule-for-host
  "The matching rule with the longest host string. The first rule wins a tie."
  [rules host]
  (loop [remaining (seq rules) best nil best-length -1]
    (if remaining
      (let [rule (first remaining)
            pattern (get rule "host")
            length (count (str pattern))]
        (if (and (> length best-length) (host-matches? pattern host))
          (recur (next remaining) rule length)
          (recur (next remaining) best best-length)))
      best)))

(defn- method-path-ok?
  [policy rule method path]
  (let [methods
        (get rule "methods")

        allow
        (get rule "allow")]

    ;; A rule that declares NO verb constraint (only `:ports`) never restricts verbs.
    (or (and (empty? methods) (empty? allow))
        (contains? methods "*")
        (contains? methods method)
        (boolean (some (fn [a]
                         (and (or (= (get a "method") "*") (= (get a "method") method))
                              (path-matches? policy (get a "path") path)))
                       allow)))))

(defn- port-ok?
  "Nil/empty rule `:ports` ⇒ any port. Otherwise `port` must be listed."
  [rule port]
  (let [ports (get rule "ports")]
    (or (empty? ports) (nil? port) (contains? ports (long port)))))

(defn decide
  "Decide a request. `method`/`path` nil ⇒ HTTPS CONNECT / SOCKS (host+port only).
   The 5-arity `port` is enforced against the matched host rule's `:ports` (when the
   rule declares any) for EVERY protocol. Returns `{:allow? bool :reason str}`."
  ([policy method host path] (decide policy method host path nil))
  ([policy method host path port]
   (cond (nil? policy) {:allow? true}
         (:deny-all? policy) {:allow? false :reason (:reason policy "vis-agent: egress denied")}
         (not (host-ok? policy host)) {:allow? false :reason (str "host not permitted: " host)}
         :else (let [rule (rule-for-host (:rules policy) host)]
                 (cond (and rule (not (port-ok? rule port)))
                       {:allow? false :reason (str "port " port " not allowed for host " host)}
                       (nil? method) {:allow? true} ; CONNECT/SOCKS: host+port only
                       :else (let [m (str/upper-case (str method))]
                               (if (or (nil? rule) (method-path-ok? policy rule m path))
                                 {:allow? true}
                                 {:allow? false
                                  :reason
                                  (str "method " m " " path " not allowed for host " host)})))))))

(defn mitm-excluded?
  "True when `host` matches the policy's `:exclude-domains` — a client MITM cannot
   serve (cert-pinned tools, mTLS upstreams, Go/`gh` on macOS that ignores the CA
   env). Such a host stays HOST-allowlisted but its TLS is tunnelled opaquely, so
   verb/path is unenforced there. nil policy / empty list ⇒ never excluded."
  [policy host]
  (boolean (some #(host-matches? % host) (:exclude-domains policy))))

;; SSRF deny-floor. The proxy runs UNJAILED with full host network, so it is a
;; confused deputy: a jailed child (whose only door is this proxy) could ask it
;; to fetch the host's OWN trust plane — loopback services, the gateway's control
;; port, cloud metadata (169.254.169.254 → IAM creds), the internal LAN. This
;; floor is INDEPENDENT of the domain allowlist: `allowed-domains ["*"]` means
;; "any PUBLIC host," never the box itself. It applies even when the policy is
;; nil (the friendly default-allow-public posture).

(defn- cgnat-address?
  "100.64.0.0/10 — carrier-grade-NAT / shared address space (RFC 6598)."
  [^bytes b]
  (and (= 4 (alength b)) (= 100 (bit-and (aget b 0) 0xff)) (<= 64 (bit-and (aget b 1) 0xff) 127)))

(defn- ula-address?
  "fc00::/7 — IPv6 unique-local (RFC 4193)."
  [^bytes b]
  (and (= 16 (alength b)) (= 0xfc (bit-and (aget b 0) 0xfe))))

(defn- non-loopback-always-blocked?
  "Link-local (incl. metadata 169.254.169.254 and fe80::/10), wildcard/any-local, and
   multicast — the host's own trust plane. Blocked ALWAYS: never a legitimate egress
   target, not even via `:allow-private` or a reserved-port carve-out."
  [^InetAddress a]
  (or (.isLinkLocalAddress a) (.isAnyLocalAddress a) (.isMulticastAddress a)))

(defn- private-address?
  "Overridable deny (opt in via policy `:allow-private`): RFC1918 site-local, CGNAT
   100.64/10, IPv6 ULA fc00::/7 — the internal LAN, reachable from the gateway but
   off-limits to a jailed child by default."
  [^InetAddress a]
  (let [b (.getAddress a)]
    (or (.isSiteLocalAddress a) (cgnat-address? b) (ula-address? b))))

(defn- loopback-allowed?
  "Loopback egress is ALLOWED by default: the agent runs on the user's OWN machine,
   so reaching local dev servers (127.0.0.1:3000, a local DB) is expected. The ONLY
   loopback targets denied are the RESERVED gateway ports (the shared proxy itself +
   the control-plane API), non-overridably — a jailed child can never reach vis's own
   control plane. (Cloud metadata / link-local / any-local are a SEPARATE always-on
   floor; the internal LAN stays behind `:allow-private`.)"
  [policy port]
  (and (not (contains? (set (:reserved-loopback-ports policy)) port))
       (if-let [current-ports (::reserved-loopback-ports-fn (meta policy))]
         (try (not (contains? (current-ports) port))
              (catch Exception _ false))
         true)))

(defn- denied-address-set
  "Resolve every CONCRETE (non-glob) `:denied-domains` entry to its IP set — the
   addresses a jailed child must not reach even by dialing a raw IP literal or a
   DIFFERENT name that resolves to the same address. Glob entries (`*.evil.com`)
   can't be resolved and are skipped (their hostname form is still caught by
   `host-ok?` name matching); IP-literal entries resolve to themselves. Empty deny
   list ⇒ empty set (no DNS)."
  [denied-domains]
  (into #{}
        (comp (remove #(str/includes? (str %) "*"))
              (mapcat (fn [d]
                        (try (seq (InetAddress/getAllByName (str d))) (catch Throwable _ nil))))
              (map (fn [^InetAddress a]
                     (.getHostAddress a))))
        denied-domains))

(defn safe-upstream-address
  "Resolve `host` and validate EVERY resolved address against the SSRF deny-floor, then
   return `{:addr InetAddress}` to dial — the validated IP LITERAL, so the later connect
   can't be re-resolved to an internal address (DNS-rebind TOCTOU). `{:blocked reason}`
   when any resolved address is off-limits (or resolution fails).

   `policy` supplies `:allow-private?` (opts into RFC1918/CGNAT/ULA) and
   `:reserved-loopback-ports` (gateway ports that stay blocked). Link-local / metadata /
   any-local / multicast stay blocked ALWAYS; loopback is ALLOWED by default EXCEPT the
   reserved gateway/proxy ports; the internal LAN needs `:allow-private?`. nil host is blocked."
  [host port policy]
  (let [allow-private?
        (:allow-private? policy)

        addrs
        (when host (try (vec (InetAddress/getAllByName (str host))) (catch Throwable _ nil)))

        ;; `:deny-names-only?` matches denied domains by name alone. The gateway proxy
        ;; asks for it: many VPC hosts share one load balancer address, and a denied
        ;; name must not block the allowed names on the same address.
        denied-ips
        (when-not (:deny-names-only? policy) (denied-address-set (:denied-domains policy)))

        loopback?
        (fn [^InetAddress a]
          (.isLoopbackAddress a))]

    (cond (empty? addrs) {:blocked (str "cannot resolve host: " host)}
          (and (seq denied-ips)
               (some (fn [^InetAddress a]
                       (contains? denied-ips (.getHostAddress a)))
                     addrs))
          {:blocked (str "blocked denied-domain address for host: " host)}
          (some non-loopback-always-blocked? addrs)
          {:blocked (str "blocked internal address for host: " host)}
          (some loopback? addrs) (if (loopback-allowed? policy port)
                                   {:addr (first (filter loopback? addrs))}
                                   {:blocked (str "blocked loopback address for host: " host)})
          (and (not allow-private?) (some private-address? addrs))
          {:blocked (str "blocked private address for host: " host)}
          :else {:addr (first addrs)})))

;; ── Tier-2 request filters (turn 46) ─────────────────────────────────────────
;; Registered fns that see the FULL request (method/host/path/headers) at the
;; proxy boundary — for HTTPS this is POST-DECRYPTION — and may DENY it. The
;; extension escape valve ABOVE the declarative `:rules` policy: trusted
;; extension code deciding over untrusted egress. Global (like op-hooks), keyed
;; by owner so an extension's filters die with it. FAIL-CLOSED: a filter that
;; throws DENIES (a security filter must never fail open).
(defonce ^:private network-filters (atom {})) ; owner -> [ (fn [ctx] decision) ]

(defn register-network-filter!
  "Register a Tier-2 network filter `f` `(fn [ctx] -> decision)` under `owner`.
   Fires at BOTH phases of an exchange: on the way OUT `ctx` is the request
   `{:phase :method :host :path :headers}`, on the way BACK it is the upstream
   response `{:phase :method :host :path :status :headers}` (`:phase`
   distinguishes them; headers a lower-cased name->value map). `f` returns nil /
   `{:allow? true}` to allow, or `{:allow? false :reason s}` to DENY — a denied
   response yields a 403 so the child never sees the body. Only fires on MITM'd
   HTTPS + plain HTTP (a tunnelled/excluded host is encrypted and opaque).
   `{:descriptor? true}` marks a filter installed from
   an extension descriptor; sessions supply those themselves (see
   `non-extension-network-filters`)."
  ([owner f] (register-network-filter! owner f nil))
  ([owner f {:keys [descriptor?]}]
   (when (and owner (ifn? f))
     (swap! network-filters update
       owner
       (fnil conj [])
       (if descriptor?
         (with-meta (fn [ctx]
                      (f ctx))
           {::descriptor? true})
         f)))
   owner))

(defn unregister-network-filters-for-owner!
  "Remove every network filter registered by `owner` (extension teardown)."
  [owner]
  (when owner (swap! network-filters dissoc owner))
  nil)

(defn registered-network-filters
  "All currently registered network-filter fns, across owners."
  []
  (into [] cat (vals @network-filters)))

(defn non-extension-network-filters
  "Process filters not installed from extension descriptors (which sessions supply themselves)."
  []
  (into [] (comp cat (remove (comp ::descriptor? meta))) (vals @network-filters)))

(defn- policy-network-filters
  [policy]
  (if-let [filters-fn (:network-filters-fn policy)]
    (filters-fn)
    (registered-network-filters)))

(defn- unrestricted-rule?
  "True when `rule` narrows no method, path or port, so direct traffic loses nothing."
  [rule]
  (and (empty? (get rule "ports"))
       (or (and (empty? (get rule "methods")) (empty? (get rule "allow")))
           (contains? (get rule "methods") "*"))))

(defn loopback-direct?
  "True when a confined child may connect to loopback without the proxy (#469): the
   proxy already passes every request to `localhost` and `127.0.0.1`. So no allowlist
   or deny entry stops those names, no denied name resolves to a loopback address, no
   rule narrows their methods, paths or ports, and no Tier-2 filter would inspect the
   traffic. The reserved gateway ports stay closed
   on both paths; the jail denies them by port."
  [policy]
  (and (not (:deny-all? policy))
       (every? (fn [host]
                 (and (host-ok? policy host)
                      (let [rule (rule-for-host (:rules policy) host)]
                        (or (nil? rule) (unrestricted-rule? rule)))))
               ["localhost" "127.0.0.1"])
       (not-any? #(.isLoopbackAddress (InetAddress/getByName %))
                 (denied-address-set (:denied-domains policy)))
       (empty? (policy-network-filters policy))))

(defn- headers->map
  "Raw header lines `[\"Name: value\" …]` -> a lower-cased name->value map."
  [headers]
  (reduce (fn [m ^String h]
            (let [i (.indexOf h ":")]
              (if (pos? i)
                (assoc m (str/lower-case (str/trim (subs h 0 i))) (str/trim (subs h (inc i))))
                m)))
          {}
          headers))

(def ^:private ^:const max-buffered-body
  "Max request-body bytes buffered so a network filter can inspect `:body`.
   A larger or chunked/unsized body streams through with `:body` nil — a content
   rule on a 100 MB upload would mean holding the whole thing in heap."
  1048576)

(defn- content-length
  "Non-negative `Content-Length` from a lower-cased header map, or nil."
  [hmap]
  (when-let [v (get hmap "content-length")]
    (try (let [n (Long/parseLong (str/trim (str v)))]
           (when (nat-int? n) n))
         (catch Throwable _ nil))))

(defn- read-body-bytes
  "Read exactly `n` request-body bytes from `in` into a fresh array (or nil on
   early EOF), but only when `n` is in `(0, max-buffered-body]`. nil otherwise ⇒
   caller leaves the body to stream unbuffered."
  ^bytes [^java.io.InputStream in n]
  (when (and (integer? n) (pos? ^long n) (<= ^long n (long max-buffered-body)))
    (let [n
          (long n)

          buf
          (byte-array n)]

      (loop [off 0]
        (if (< off n)
          (let [r (.read in buf off (- n off))]
            (if (neg? r) nil (recur (+ off r))))
          buf)))))

(defn- filter-decision
  "Interpret ONE filter's return value into `{:allow? bool :reason str}`.
   nil / `{:allow? true}` ⇒ allow; `{:allow? false}` or `false` ⇒ deny; any other
   value ⇒ allow."
  [res]
  (cond (nil? res) {:allow? true}
        (map? res) (if (false? (:allow? res))
                     {:allow? false :reason (str (or (:reason res) "blocked by filter"))}
                     {:allow? true})
        (false? res) {:allow? false :reason "blocked by filter"}
        :else {:allow? true}))

(defn run-filters
  "Run `filters` (seq of `(fn [req])`) over request `req`; FIRST DENY WINS.
   FAIL-CLOSED: a filter that throws denies. Returns `{:allow? bool :reason str}`."
  [filters req]
  (reduce (fn [_ f]
            (let [d (try (filter-decision (f req))
                         (catch Throwable t
                           {:allow? false :reason (str "filter error: " (.getMessage t))}))]
              (if (:allow? d) {:allow? true} (reduced d))))
          {:allow? true}
          filters))

(defn apply-network-filters
  "Run the policy's session filters, or process filters for a standalone caller."
  ([ctx] (apply-network-filters nil ctx))
  ([policy ctx] (run-filters (policy-network-filters policy) ctx)))

(defn decide+filter
  "Tier-1 `decide` then, only if allowed, the Tier-2 registered request filters.
   `req` = `{:phase :method :host :path :port :headers}`."
  [policy {:keys [method host path port] :as req}]
  (let [d (decide policy method host path port)]
    (if (:allow? d) (apply-network-filters policy req) d)))

(defn- filter-error
  "Pull a structured error out of a filter's RAW return (the network-filter
   adapter carries `:error {:message :trace}` when a Python filter threw)."
  [raw]
  (when (map? raw) (:error raw)))

(defn probe
  "DEV/DEBUG probe: run Tier-1 `decide` then EACH registered network filter
   individually over a synthetic `ctx`, WITHOUT collapsing on the first deny —
   so you see every filter's verdict AND its Python traceback. Pure: no socket,
   no egress, no MITM. `ctx` = `{:phase :method :host :path :port :headers :body}`
   (`:body` is the decrypted request body on the HTTP/MITM path when it is a small,
   Content-Length-sized upload; nil for larger/chunked bodies and for SOCKS).
   Returns
     {:tier1   {:allow? … :reason …}                 ; host allow/deny + SSRF + port
      :filters [{:owner o :allow? b :reason s :error {:message :trace}}] ; per filter
      :final   {:allow? b :reason s}}                 ; the verdict egress would use"
  [policy {:keys [method host path port] :as ctx}]
  (let [tier1
        (decide policy method host path port)

        per
        (when (:allow? tier1)
          (vec (for [[owner fs]
                     (if (:network-filters-fn policy)
                       (group-by #(or (:owner (meta %)) :session) (policy-network-filters policy))
                       @network-filters)

                     f
                     fs]

                 (let [r (try (let [raw (f ctx)
                                    d (filter-decision raw)]

                                (assoc d :error (filter-error raw)))
                              (catch Throwable t
                                {:allow? false
                                 :reason (str "filter threw: " (.getMessage t))
                                 :error {:message (.getMessage t)}}))]
                   {:owner owner :allow? (:allow? r) :reason (:reason r) :error (:error r)}))))

        denied
        (first (filter #(false? (:allow? %)) per))

        final
        (cond (not (:allow? tier1)) tier1
              denied (select-keys denied [:allow? :reason])
              :else {:allow? true})]

    {:tier1 tier1 :filters (or per []) :final final}))

;; Wire protocol helpers

(defn- read-line-bytes
  "Read one CRLF-terminated line from `in` as a String (sans CRLF). nil at EOF."
  [^InputStream in]
  (let [sb (StringBuilder.)]
    (loop [prev -1]
      (let [b (.read in)]
        (cond (neg? b) (when (pos? (.length sb)) (.toString sb))
              (and (= b 10) (= prev 13)) (do (.setLength sb (max 0 (dec (.length sb))))
                                             (.toString sb))
              :else (do (.append sb (char b)) (recur b)))))))

(defn- read-headers
  "Read header lines up to (and consuming) the blank line. Returns a vector of raw
   header strings (order preserved)."
  [^InputStream in]
  (loop [acc []]
    (let [l (read-line-bytes in)]
      (if (or (nil? l) (= l "")) acc (recur (conj acc l))))))

(defn- header-name [h] (str/lower-case (str/trim (first (str/split h #":" 2)))))

(defn- proxy-auth-token
  "The session token a jailed child sends as `Proxy-Authorization: Basic
   base64(<token>:<filler>)` (the token rides the proxy URL userinfo as the USER;
   the password is filler a few clients insist on). nil when absent or malformed —
   the caller then fails closed on an unattributable request."
  [headers]
  (some (fn [^String h]
          (when (= "proxy-authorization" (header-name h))
            (let [v (str/trim (subs h (inc (.indexOf h ":"))))]
              (when (str/starts-with? (str/lower-case v) "basic ")
                (try (let [decoded (String. (.decode (java.util.Base64/getDecoder)
                                                     ^String (str/trim (subs v 6))))
                           user (first (str/split decoded #":" 2))]

                       (when-not (str/blank? user) user))
                     (catch Throwable _ nil))))))
        headers))

(def ^:private HANDSHAKE_READ_TIMEOUT_MS
  "Read deadline for the request line + headers (or SOCKS greeting) a freshly
   accepted child must send before it gets a tunnel. Applies to the HANDSHAKE
   only — `splice` re-arms the socket, because a TUNNELLED client is legitimately
   silent for as long as its response streams."
  30000)

(def ^:private TUNNEL_READ_TIMEOUT_MS
  "Poll granularity for a spliced tunnel. NOT an end-of-stream signal: a read
   that times out only wakes the relay so it can notice a closed peer, a
   stopping proxy, or a fully idle tunnel. A blocking socket read ignores
   `Thread.interrupt`/`shutdownNow`, so this bounded read is the ONLY thing that
   makes a wedged tunnel reclaimable at all."
  5000)

(def ^:private TUNNEL_MAX_IDLE_MS
  "Give up on a tunnel where NOT ONE byte moved in EITHER direction for this
   long. That is a dead peer (half-open TCP after a NAT/VPN drop never sends a
   FIN, so both directions would park forever, pinning two pool threads for the
   life of the process). Generous enough that a quiet-but-live SSE/websocket
   with keepalives is never cut."
  900000)

(defn- splice
  "Full-duplex byte relay between two sockets on `pool`; returns when BOTH
   directions have ended, when either side aborts, when the proxy is stopping, or
   when the tunnel has been fully idle for `TUNNEL_MAX_IDLE_MS`.

   WHY A TIMEOUT IS NOT AN EOF — the client socket arrives carrying the
   handshake read deadline, and a tunnelled client sends NOTHING client→upstream
   for the entire life of a streaming response (a long LLM completion, an SSE
   feed, an idle ssh session). Treating that read timeout as end-of-stream
   half-closed live tunnels mid-stream: the relay called `shutdownOutput` on the
   half-closed live tunnels mid-stream: the relay called `shutdownOutput` on the
   upstream and the origin tore the response down. So both sockets are re-armed
   with a SHORT poll timeout here and a timed-out read simply loops.

   WHY ONE EOF IS NOT THE END OF THE TUNNEL — a client that half-closes after
   sending its request (`shutdownOutput`, ordinary for HTTP/1 and ssh) EOFs the
   client→upstream direction immediately. That is the REQUEST ending, not the
   tunnel: the response is still to come, and a first token can be many seconds
   away. Only an ABORT (an exception on either leg, i.e. a socket that really
   died) stops the sibling direction early."
  [^ExecutorService pool ^Socket a ^Socket b]
  (let [abort
        (atom false)

        last-io
        (atom (util/now-ms))

        give-up?
        (fn [^Socket from ^Socket to]
          (or @abort
              (.isClosed from)
              (.isClosed to)
              (.isShutdown pool)
              (> (- (util/now-ms) (long @last-io)) (long TUNNEL_MAX_IDLE_MS))))

        copy
        (fn [^Socket from ^Socket to]
          (try
            (.setSoTimeout from TUNNEL_READ_TIMEOUT_MS)
            (let [in
                  (.getInputStream from)

                  out
                  (.getOutputStream to)

                  buf
                  (byte-array 16384)]

              (loop []

                ;; -1 ends the relay, 0 is "quiet, still live — keep waiting"
                (let [n (long (try (.read in buf)
                                   (catch java.net.SocketTimeoutException _
                                     (if (give-up? from to) -1 0))))]
                  (when-not (neg? n)
                    (when (pos? n) (reset! last-io (util/now-ms)) (.write out buf 0 n) (.flush out))
                    (recur)))))
            (catch Throwable _ (reset! abort true))
            (finally (try (.shutdownOutput to) (catch Throwable _ nil)))))

        f
        (.submit pool
                 ^Runnable
                 (fn []
                   (copy a b)))]

    (copy b a)
    (try (.get f) (catch Throwable _ nil))))

(defn- write-str [^OutputStream out ^String s] (.write out (.getBytes s "ISO-8859-1")) (.flush out))

(defn- deny-response
  [^OutputStream out reason]
  (write-str out
             (str "HTTP/1.1 403 Forbidden\r\n"
                  "Content-Type: text/plain\r\n"
                  "Connection: close\r\n"
                  "Content-Length: "
                  (count (str reason "\n"))
                  "\r\n"
                  "\r\n"
                  reason
                  "\n")))

(defn- proxy-auth-response
  [^OutputStream out reason]
  (write-str out
             (str "HTTP/1.1 407 Proxy Authentication Required\r\n"
                  "Proxy-Authenticate: Basic realm=\"vis-session\"\r\n"
                  "Content-Type: text/plain\r\n"
                  "Connection: close\r\n"
                  "Content-Length: "
                  (count (str reason "\n"))
                  "\r\n\r\n"
                  reason
                  "\n")))

(defn- copy-until-eof
  "Copy `in`→`out` until EOF, flushing each chunk; swallow IO errors (peer closed)."
  [^InputStream in ^OutputStream out]
  (let [buf (byte-array 16384)]
    (try (loop []

           (let [n (.read in buf)]
             (when (pos? n) (.write out buf 0 n) (.flush out) (recur))))
         (catch Throwable _ nil))))

(defn- status-code
  "Parse the numeric status out of a response status line \"HTTP/1.1 200 OK\"."
  [line]
  (when line
    (let [parts (str/split (str/trim (str line)) #"\s+")]
      (when (>= (count parts) 2) (try (Integer/parseInt (nth parts 1)) (catch Throwable _ nil))))))

(defn- relay-with-response-filter
  "Forward the child's remaining request body to `upstream` (async) while reading
   the upstream RESPONSE status line + headers, running the registered response
   filters, and — only if allowed — writing them back to `client` followed by a
   streamed body. A denial replaces the response with a 403; the child never sees
   the upstream body. `req` is the originating request context (host/method/path/
   phase). Used only when response filters are registered; callers otherwise use
   the cheaper full-duplex `splice`."
  [^ExecutorService pool ^Socket client ^Socket upstream req on-log policy]
  (let [cin
        (.getInputStream client)

        cout
        (.getOutputStream client)

        uin
        (.getInputStream upstream)

        uout
        (.getOutputStream upstream)

        ;; Push any remaining request body child→upstream concurrently, so reading
        ;; the response on this thread can't deadlock against a body still in flight.
        _body
        (.submit pool
                 ^Runnable
                 (fn []
                   (copy-until-eof cin uout)
                   (try (.shutdownOutput ^Socket upstream) (catch Throwable _ nil))))

        status-line
        (read-line-bytes uin)]

    (when status-line
      (let [resp-headers
            (read-headers uin)

            resp
            (assoc req
              :phase (keyword (str (name (:phase req)) "-response"))
              :status (status-code status-line)
              :headers (headers->map resp-headers))

            {:keys [allow? reason]}
            (apply-network-filters policy resp)]

        (if-not allow?
          (do (on-log (assoc resp
                        :allow? false
                        :reason reason))
              (deny-response cout reason))
          (do (write-str cout
                         (str status-line
                              "\r\n"
                              (str/join "\r\n" resp-headers)
                              (when (seq resp-headers) "\r\n")
                              "\r\n"))
              (copy-until-eof uin cout)))))))

;; Connection handling

(defn- parse-request-line
  "\"METHOD TARGET VERSION\" → [method target version] (or nil)."
  [line]
  (let [parts (str/split (str line) #"\s+")]
    (when (= 3 (count parts)) parts)))

(defn- raw-tunnel
  "CONNECT fallback (no MITM): a raw byte tunnel to `host:port` — verb/path opaque."
  [^ExecutorService pool ^Socket client ^OutputStream cout ^InetAddress addr ^String host port
   on-log]
  (let [upstream (Socket.)]
    (on-log {:phase :connect :host host :port port :allow? true})
    (try (.connect upstream (InetSocketAddress. ^InetAddress addr (int port)) 15000)
         (write-str cout "HTTP/1.1 200 Connection Established\r\n\r\n")
         (splice pool client upstream)
         (catch Throwable t
           (try (deny-response cout (str "upstream error: " (.getMessage t)))
                (catch Throwable _ nil)))
         (finally (try (.close upstream) (catch Throwable _ nil))))))

(defn- mitm-intercept
  "CONNECT with a MITM capability: terminate the child's TLS with a per-host leaf,
   read the real method+path, apply the policy, then re-encrypt to the real
   upstream (system-validated) and relay. One request per connection (Connection:
   close) so keep-alive can't smuggle a second, unfiltered verb."
  [^ExecutorService pool ^Socket client ^OutputStream cout ^InetAddress addr ^String host port
   policy cap on-log]
  (write-str cout "HTTP/1.1 200 Connection Established\r\n\r\n")
  (let [^SSLContext ctx
        ((:ctx-for cap) host)

        ^SSLSocket ssl-client
        (.createSocket (.getSocketFactory ctx) ^Socket client host (int port) true)]

    (try
      (.setUseClientMode ssl-client false)
      (.startHandshake ssl-client)
      (let [cin
            (.getInputStream ssl-client)

            scout
            (.getOutputStream ssl-client)

            rl
            (parse-request-line (read-line-bytes cin))]

        (when rl
          (let [[method target version]
                rl

                headers
                (read-headers cin)

                hmap
                (headers->map headers)

                path
                (str target)

                ;; Buffer a small body ONLY when a filter is registered, so a
                ;; filter can inspect `:body`; larger/chunked bodies stream with
                ;; `:body` nil (the honest envelope — no unbounded heap buffering).
                body-bytes
                (when (seq (policy-network-filters policy))
                  (read-body-bytes cin (content-length hmap)))

                req
                {:phase :https
                 :method method
                 :host host
                 :path path
                 :headers hmap
                 :body (when body-bytes
                         (String. ^bytes body-bytes java.nio.charset.StandardCharsets/UTF_8))}

                {:keys [allow? reason]}
                (decide+filter policy req)]

            (if-not allow?
              (do
                (on-log
                  {:phase :https :method method :host host :path path :allow? false :reason reason})
                (deny-response scout reason))
              (let [^SSLSocketFactory usf
                    (:upstream-factory cap)

                    ;; Dial the SSRF-validated IP literal, then layer TLS using the
                    ;; real `host` for SNI + cert verification — so a rebind can't
                    ;; swap in an internal address between resolve and connect.
                    ^Socket plain
                    (doto (Socket.)
                      (.connect (InetSocketAddress. ^InetAddress addr (int port)) 15000))

                    ^SSLSocket upstream
                    (.createSocket usf plain host (int port) true)]

                (on-log {:phase :https :method method :host host :path path :allow? true})
                (try (.startHandshake upstream)
                     (let [uout
                           (.getOutputStream upstream)

                           kept
                           (remove (fn [h]
                                     (#{"proxy-connection" "connection" "keep-alive"
                                        "proxy-authorization"}
                                      (header-name h)))
                             headers)

                           req
                           (str method
                                " "
                                path
                                " "
                                version
                                "\r\n"
                                (str/join "\r\n" kept)
                                (when (seq kept) "\r\n")
                                "Connection: close\r\n\r\n")]

                       (write-str uout req)
                       (when body-bytes (.write uout ^bytes body-bytes) (.flush uout))
                       (if (seq (policy-network-filters policy))
                         (relay-with-response-filter
                           pool
                           ssl-client
                           upstream
                           {:phase :https :method method :host host :path path}
                           on-log
                           policy)
                         (splice pool ssl-client upstream)))
                     (catch Throwable t
                       (try (deny-response scout (str "upstream error: " (.getMessage t)))
                            (catch Throwable _ nil)))
                     (finally (try (.close upstream) (catch Throwable _ nil)))))))))
      (catch Throwable _ nil)
      (finally (try (.close ssl-client) (catch Throwable _ nil))))))

(defn- handle-connect
  "HTTPS CONNECT host:port — host-level allow/deny first, then either a MITM
   inspection (when a capability is supplied and the policy asks, `:mitm?`) for
   full verb/path, or a raw byte tunnel (verb opaque)."
  [^ExecutorService pool ^Socket client ^OutputStream cout target policy mitm on-log]
  (let [[host port-s]
        (str/split (str target) #":" 2)

        port
        (try (Integer/parseInt (str/trim (or port-s "443"))) (catch Exception _ 443))

        {:keys [allow? reason]}
        (decide policy nil host nil port)]

    (if-not allow?
      (do (on-log {:phase :connect :host host :allow? false :reason reason})
          (deny-response cout reason))
      ;; Host allowed by policy — now the SSRF floor: resolve + reject the host's
      ;; own trust plane (loopback / metadata / internal LAN), dial the validated IP.
      (let [{:keys [addr blocked]} (safe-upstream-address host port policy)]
        (if blocked
          (do (on-log {:phase :connect :host host :allow? false :reason blocked})
              (deny-response cout blocked))
          (let [cap (when (and mitm (:mitm? policy) (not (mitm-excluded? policy host)))
                      (try (mitm) (catch Throwable _ nil)))]
            (if cap
              (mitm-intercept pool client cout addr host port policy cap on-log)
              (raw-tunnel pool client cout addr host port on-log))))))))

(defn- handle-http
  "Plain HTTP absolute-form proxy request — full host+method+path, then forward the one
   request (Connection: close) and relay the response."
  [^ExecutorService pool ^Socket client ^OutputStream cout method target version headers policy
   on-log]
  (let [uri
        (try (URI. (str target)) (catch Throwable _ nil))

        host
        (some-> ^URI uri
                .getHost)

        port
        (let [p (int (if uri (.getPort ^URI uri) -1))]
          (if (pos? p) p 80))

        path
        (let [p
              (.getRawPath ^URI uri)

              q
              (.getRawQuery ^URI uri)]

          (str (if (str/blank? p) "/" p) (when q (str "?" q))))

        hmap
        (headers->map headers)

        ;; Buffer a small body ONLY when a filter is registered (see mitm-intercept).
        body-bytes
        (when (seq (policy-network-filters policy))
          (read-body-bytes (.getInputStream client) (content-length hmap)))

        req
        {:phase :http
         :method method
         :host host
         :path path
         :port port
         :headers hmap
         :body (when body-bytes
                 (String. ^bytes body-bytes java.nio.charset.StandardCharsets/UTF_8))}

        {:keys [allow? reason]}
        (decide+filter policy req)

        ;; SSRF floor (only worth resolving once the host is policy-allowed).
        {:keys [addr blocked]}
        (when (and host allow?) (safe-upstream-address host port policy))]

    (cond (nil? host) (deny-response cout "malformed proxy request")
          (not allow?)
          (do (on-log
                {:phase :http :method method :host host :path path :allow? false :reason reason})
              ;; Consume a bounded upload before closing: unread request bytes can
              ;; reset the TCP connection and discard the denial response.
              (when-not body-bytes (read-body-bytes (.getInputStream client) (content-length hmap)))
              (deny-response cout reason))
          blocked
          (do (on-log
                {:phase :http :method method :host host :path path :allow? false :reason blocked})
              (deny-response cout blocked))
          :else (let [upstream (Socket.)]
                  (on-log {:phase :http :method method :host host :path path :allow? true})
                  (try (.connect upstream (InetSocketAddress. ^InetAddress addr (int port)) 15000)
                       (let [uout (.getOutputStream upstream)
                             ;; origin-form request line + headers, minus hop-by-hop/proxy headers,
                             ;; forcing single-request semantics so keep-alive can't smuggle a verb.
                             kept (remove (fn [h]
                                            (#{"proxy-connection" "connection" "keep-alive"
                                               "proxy-authorization"}
                                             (header-name h)))
                                    headers)
                             req (str method
                                      " "
                                      path
                                      " "
                                      version
                                      "\r\n"
                                      (str/join "\r\n" kept)
                                      (when (seq kept) "\r\n")
                                      "Connection: close\r\n\r\n")]

                         (write-str uout req)
                         (when body-bytes (.write uout ^bytes body-bytes) (.flush uout))
                         ;; body (client→upstream) + response (upstream→client), then done.
                         (if (seq (policy-network-filters policy))
                           (relay-with-response-filter
                             pool
                             client
                             upstream
                             {:phase :http :method method :host host :path path}
                             on-log
                             policy)
                           (splice pool client upstream)))
                       (catch Throwable t
                         (try (deny-response cout (str "upstream error: " (.getMessage t)))
                              (catch Throwable _ nil)))
                       (finally (try (.close upstream) (catch Throwable _ nil))))))))

;; SOCKS5 lane (RFC 1928 + RFC 1929) — the generic-TCP door for ssh / git+ssh /
;; databases / any raw TCP the jail's net-off-except-loopback wall would block.
;; Multiplexed on the SAME loopback port as the HTTP proxy: the first byte of a
;; SOCKS5 greeting is 0x05, never a printable HTTP method letter (G/P/C/…), so
;; ONE listener serves both and the jail profile needs only one allowed port.
;; Enforcement = host-level allow/deny + the SSRF floor (same policy as an HTTPS
;; CONNECT). No verb/path — ssh/postgres/raw TCP carry none.

(defn- read-n
  "Read exactly `n` bytes from `in` into a fresh array, or nil on early EOF."
  ^bytes [^InputStream in ^long n]
  (let [buf (byte-array n)]
    (loop [off 0]
      (if (= off n)
        buf
        (let [r (.read in buf off (- n off))]
          (if (neg? r) nil (recur (+ off r))))))))

(defn- socks-reply
  "Write a SOCKS5 reply (RFC 1928 §6) with code `rep` and a null BND (0.0.0.0:0)."
  [^OutputStream out rep]
  (.write out (byte-array (map unchecked-byte [0x05 rep 0x00 0x01 0 0 0 0 0 0])))
  (.flush out))

(defn- socks-connect
  "Read the SOCKS5 CONNECT request, apply host+port allow/deny, the registered
   network filters (Tier-2, host+port ctx — same guard as HTTP), and the SSRF
   floor under the token's `policy`, then a raw byte relay on success. `token` came from the
   RFC 1929 username (nil ⇒ no-auth ⇒ fails closed if the policy needs a token)."
  [^ExecutorService pool ^Socket client ^InputStream cin ^OutputStream cout policy-fn on-log token]
  (let [ver
        (.read cin)

        cmd
        (.read cin)

        _rsv
        (.read cin)

        atyp
        (.read cin)

        host
        (case atyp
          1
          (when-let [b (read-n cin 4)]
            (.getHostAddress (InetAddress/getByAddress b)))

          4
          (when-let [b (read-n cin 16)]
            (.getHostAddress (InetAddress/getByAddress b)))

          3
          (let [l (.read cin)]
            (when (and l (pos? l))
              (when-let [b (read-n cin l)]
                (String. ^bytes b "UTF-8"))))

          nil)

        ^bytes pb
        (read-n cin 2)

        port
        (when pb
          (bit-or (bit-shift-left (bit-and 0xff (long (aget pb 0))) 8)
                  (bit-and 0xff (long (aget pb 1)))))

        policy
        (try (policy-fn token) (catch Throwable _ nil))]

    (cond (not= ver 5) nil
          (not= cmd 1) (socks-reply cout 0x07) ; command not supported
          (nil? host) (socks-reply cout 0x08) ; address type not supported
          (:proxy-auth-required? policy)
          (do (on-log {:phase :socks :host host :allow? false :reason "auth required"})
              (socks-reply cout 0x02))
          :else
          (let [{:keys [allow? reason]} (decide+filter policy
                                                       {:phase :socks :host host :port port})]
            (if-not allow?
              (do (on-log {:phase :socks :host host :allow? false :reason reason})
                  (socks-reply cout 0x02)) ; connection not allowed by ruleset
              (let [{:keys [addr blocked]} (safe-upstream-address host port policy)]
                (if blocked
                  (do (on-log {:phase :socks :host host :allow? false :reason blocked})
                      (socks-reply cout 0x02))
                  (let [upstream (Socket.)]
                    (try (.connect upstream (InetSocketAddress. ^InetAddress addr (int port)) 15000)
                         (on-log {:phase :socks :host host :port port :allow? true})
                         (socks-reply cout 0x00)
                         (splice pool client upstream)
                         (catch Throwable _ (try (socks-reply cout 0x05) (catch Throwable _ nil)))
                         (finally (try (.close upstream) (catch Throwable _ nil))))))))))))

(defn- handle-socks5
  "Serve one SOCKS5 exchange: method negotiation (RFC 1928 §3) with optional
   username/password auth (RFC 1929) carrying the session token, then CONNECT.
   Prefers user/pass when offered so the token attributes the connection; falls
   back to no-auth (nil token ⇒ fails closed under a token-required policy)."
  [^ExecutorService pool ^Socket client ^InputStream cin ^OutputStream cout policy-fn on-log]
  (let [ver (.read cin)] ; 0x05, peeked + unread in handle-client
    (when (= ver 5)
      (let [nm (.read cin)
            methods (when (and nm (pos? nm)) (read-n cin nm))
            offered (set (map #(bit-and 0xff (long %)) (or methods [])))]

        (cond (contains? offered 0x02)
              (do (.write cout (byte-array (map unchecked-byte [0x05 0x02])))
                  (.flush cout)
                  (let [_av (.read cin) ; auth version 0x01
                        ulen (.read cin)
                        uname (when (and ulen (pos? ulen)) (read-n cin ulen))
                        plen (.read cin)
                        _pw (when (and plen (pos? plen)) (read-n cin plen))
                        token (when uname (String. ^bytes uname "UTF-8"))]

                    (.write cout (byte-array (map unchecked-byte [0x01 0x00]))) ; auth OK
                    (.flush cout)
                    (socks-connect pool
                                   client
                                   cin
                                   cout
                                   policy-fn
                                   on-log
                                   (when-not (str/blank? token) token))))
              (contains? offered 0x00) (do
                                         (.write cout (byte-array (map unchecked-byte [0x05 0x00])))
                                         (.flush cout)
                                         (socks-connect pool client cin cout policy-fn on-log nil))
              :else (do (.write cout (byte-array (map unchecked-byte [0x05 0xFF]))) ; no acceptable method
                        (.flush cout)))))))

(defn- handle-client
  [^ExecutorService pool ^Socket client policy-fn mitm on-log]
  (try (.setSoTimeout client HANDSHAKE_READ_TIMEOUT_MS)
       (let [cin
             (java.io.PushbackInputStream. (.getInputStream client) 1)

             cout
             (.getOutputStream client)

             b0
             (.read cin)]

         (cond (neg? b0) nil
               ;; SOCKS5 greeting starts 0x05 — the generic-TCP lane (ssh/db/raw TCP).
               (= b0 0x05) (do (.unread cin b0)
                               (handle-socks5 pool client cin cout policy-fn on-log))
               :else (do
                       (.unread cin b0)
                       (let [line
                             (read-line-bytes cin)

                             rl
                             (parse-request-line line)]

                         (if-not rl
                           nil
                           (let [[method target version]
                                 rl

                                 ;; Read headers ONCE, up front, for both CONNECT and plain HTTP:
                                 ;; the session token lives in `Proxy-Authorization`, so the policy
                                 ;; can only be resolved AFTER the headers are in hand.
                                 headers
                                 (read-headers cin)

                                 token
                                 (proxy-auth-token headers)

                                 policy
                                 (try (policy-fn token) (catch Throwable _ nil))]

                             (if (:proxy-auth-required? policy)
                               (proxy-auth-response
                                 cout
                                 (:reason policy "vis-agent: proxy authentication required"))
                               (if (= (str/upper-case method) "CONNECT")
                                 (handle-connect pool client cout target policy mitm on-log)
                                 (handle-http pool
                                              client
                                              cout
                                              method
                                              target
                                              version
                                              headers
                                              policy
                                              on-log)))))))))
       (catch Throwable _ nil)
       (finally (try (.close client) (catch Throwable _ nil)))))

;; Lifecycle

(defn bind-loopback!
  "Bind a loopback socket. The proxy does not serve it until [[start!]]."
  ^ServerSocket []
  (let [server (ServerSocket.)]
    (try (doto server
           (.setReuseAddress true)
           (.bind (InetSocketAddress. (InetAddress/getByName "127.0.0.1") 0)))
         (catch Throwable e
           (.close server)
           (throw e)))))

(defn start!
  "Start a loopback egress proxy. `policy-fn` is a 1-arg fn `(fn [token] policy)` — it
   receives the per-connection session TOKEN (from `Proxy-Authorization`, nil when
   absent) and returns the compiled policy (see `compile-policy`), nil (⇒ allow all),
   or a `:deny-all?` sentinel (fail-closed). Binds `127.0.0.1` on an
   ephemeral port. Returns `{:port <int> :stop! (fn [])}`. Idempotent stop.

   `:on-log` (optional) receives a decision map per request for audit.

   `:mitm` (optional) a 0-arg fn returning a `tls-mitm/create!` capability (or nil).
   When present AND the per-connection policy carries `:mitm?`, HTTPS CONNECT is
   TLS-terminated so method+path are enforced; otherwise CONNECT is a raw tunnel.

   `:server` (optional) is a bound `ServerSocket` to serve instead of a new one, for
   a port that had to be reserved before the proxy starts.

   `:admit?` (optional) is a 1-arg fn of the accepted `Socket`. A false answer closes
   the connection before the proxy reads from it."
  [{:keys [policy-fn on-log mitm server admit?]}]
  (let [on-log
        (or on-log
            (fn [_]
              nil))

        ^ServerSocket server
        (or server (bind-loopback!))

        port
        (.getLocalPort server)

        pool
        (Executors/newCachedThreadPool (util/daemon-thread-factory "vis-egress"))

        running
        (atom true)

        accept
        (fn []
          (while @running
            (let [client (try (.accept server)
                              (catch Throwable _
                                ;; A failing accept must not HOT-SPIN this thread: back off
                                ;; briefly, and treat a closed server socket as "stopping".
                                (when (.isClosed server) (reset! running false))
                                (when @running
                                  (try (Thread/sleep 50) (catch InterruptedException _ nil)))
                                nil))]
              (when client
                (.submit pool
                         ^Runnable
                         (fn []
                           (if (or (nil? admit?) (admit? client))
                             (handle-client pool client (or policy-fn (constantly nil)) mitm on-log)
                             (try (.close ^Socket client) (catch Throwable _ nil)))))))))]

    (doto (Thread. ^Runnable accept "vis-egress-accept") (.setDaemon true) (.start))
    {:port port
     :stop! (fn []
              (reset! running false)
              (try (.close server) (catch Throwable _ nil))
              (try (.shutdownNow pool) (catch Throwable _ nil))
              nil)}))
