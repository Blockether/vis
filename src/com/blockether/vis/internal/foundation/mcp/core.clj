(ns com.blockether.vis.internal.foundation.mcp.core
  "Built-in Model Context Protocol (MCP) surface. The gateway daemon owns ONE
   shared pool of MCP connections (`{server {:conn spec}}`); every session sees
   the same live tools. Always on: MCP is core infrastructure, not a droppable
   plug-in and not gated by any toggle. The pool is empty (and costs nothing)
   until at least one server is declared in config.

   Servers are declared natively in `~/.vis/state.yml`:

     {:mcp {:servers {\"filesystem\" {:transport :stdio :command \"npx\"
                                    :args [\"-y\" \"@modelcontextprotocol/server-filesystem\" \"/path\"]}
                      \"remote\"     {:transport :streamable-http :url \"https://.../mcp\"
                                    :headers {\"Authorization\" \"Bearer ${MY_TOKEN}\"}
                                    :timeout_ms 60000}
                      \"stale\"      {:enabled false :url \"https://.../mcp\"}}}}

   Every string in `:headers` / `:env` / `:args` / `:url` / `:command` / `:cwd`
   supports `${ENV_VAR}` interpolation from the host environment. `:enabled
   false` skips the server without deleting the entry. HTTP servers with no
   static bearer transparently negotiate OAuth 2.1 on first 401 (RFC 9728
   discovery + RFC 7591 dynamic client registration + PKCE loopback).

   ONE host verb, with the wire name `mcp__call`:
     mcp__call(server, tool, args) - call a tool
     mcp__call(server)             - that server's descriptions + input schemas
     mcp__call(server, method, params) - an MCP request for resources or prompts,
                                         such as `resources/read`

   A block does not type that verb: the sandbox binds it under a private name, and
   has no `mcp` name. The sandbox binds each server as a name
   (`mcp.py` in the runtime dependency), the `guest-name` of the server:
   `await linear.save_issue(title=...)`. `inspect.signature` gives the parameters
   of a tool or a prompt. `doc` prints the page of a server, a tool
   or a prompt, `apropos` finds them, and the resources of the servers are rows of
   `list_attachments()`.

   There is deliberately NO connect/disconnect verb. The daemon connects every
   enabled server, health-checks the pool on its own clock, and reaps/respawns a
   dead one; a tool call self-heals its connection too. Starting or stopping a
   server is a human admin action on the gateway API (save/enable/kill/start),
   never something one session does to a resource every other session shares.

   Every visible server rides in ctx under `env.mcp` with its sandbox name and its
   status, keyed by server name so a change diffs per server. Its tools and its
   prompts are not in ctx: `apropos` and `doc` give them."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.activity.presenter :as presenter]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.config.validation :as validation]
            [com.blockether.vis.internal.docs.corpus :as doc-corpus]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mcp.apps :as apps]
            [com.blockether.vis.internal.foundation.mcp.client :as mcp]
            [com.blockether.vis.internal.foundation.mcp.elicitation :as elicitation]
            [com.blockether.vis.internal.foundation.mcp.oauth :as mcp-oauth]
            [com.blockether.vis.internal.foundation.mcp.sampling :as sampling]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel])
  (:import (java.nio.charset StandardCharsets)
           (java.text Normalizer Normalizer$Form)
           (java.util Base64 Locale)))

;; Config — declared servers from ~/.vis/state.yml :mcp :servers

(defn- transport-of
  [spec]
  (let [transport (:transport spec)]
    (case (some-> transport
                  name)
      ("streamable_http" "streamable-http")
      :streamable-http

      "stdio"
      :stdio

      "sse"
      :sse

      (throw (ex-info "Unsupported MCP transport" {:transport transport})))))

(defn- wire-transport
  "The transport as every wire surface spells it: snake_case, matching what a
   client PUTs back. `transport-of` is the internal kebab keyword; rendering it
   with `name` leaked `streamable-http` into ctx while `/v1/mcp/servers` said
   `streamable_http`, so one MCP server appeared to have two transports."
  [spec]
  (case (transport-of spec)
    :streamable-http
    "streamable_http"

    :sse
    "sse"

    "stdio"))

(defn- interpolate-env
  "Substitute `${VAR}` in `s` from the host environment; leave unknowns intact.
   Non-strings pass through unchanged so a numeric header/arg stays numeric."
  [s]
  (if-not (string? s)
    s
    (str/replace s
                 #"\$\{([A-Za-z_][A-Za-z0-9_]*)\}"
                 (fn [[whole var-name]]
                   (or (System/getenv var-name) whole)))))

(defn- deep-interpolate
  "Walk `x`, interpolating `${VAR}` in every string leaf."
  [x]
  (cond (map? x) (into (empty x)
                       (map (fn [[k v]]
                              [k (deep-interpolate v)]))
                       x)
        (vector? x) (mapv deep-interpolate x)
        (seq? x) (mapv deep-interpolate x)
        (set? x) (into #{} (map deep-interpolate) x)
        :else (interpolate-env x)))

(defn- enabled?
  "Per-server on/off switch — default true. `false` skips reconciliation
   without deleting the entry."
  [spec]
  (let [e (:enabled spec)]
    (if (nil? e) true (boolean e))))

(defn- auth-hint
  "The `auth` block with keyword keys for the OAuth client. `runtime-config`
   keywordizes only the keys that it knows, so this block arrives string-keyed."
  [auth]
  (when (map? auth) (update-keys auth #(keyword (str/replace (name %) "_" "-")))))

(defn- option
  "The value of the option `k` (a text) of the server `spec`, or `default` when
   the spec does not have it. `runtime-config` keywordizes only the keys that it
   knows, so an option comes under its keyword or under its text."
  [spec k default]
  (let [value (get spec (keyword k) (get spec k))]
    (if (some? value) value default)))

(defn- ->client-spec
  "Coerce a user spec (already `runtime-config`'d) into what `mcp/connect`
   wants: env-interpolated, `:bearer-fn` synthesised for HTTP servers without a
   static `Authorization` header, `:timeout-ms` forwarded. Every connection
   declares form elicitation. A Streamable HTTP server gets the listen channel
   unless `listen` is false: a server sends an elicitation there. The client
   declares roots unless `roots` is false; the default is true only for a stdio
   server, because a remote server has no use for local paths. The client
   declares sampling only when `sampling` is true.

   The `WWW-Authenticate` atom is SHARED with the transport instead of staying
   private to the token provider: every HTTP server without a static header gets
   a `:bearer-fn`, so having one says nothing about whether the server wants
   OAuth - a recorded Bearer challenge does."
  [server-name spec]
  (let [s
        (deep-interpolate spec)

        transport
        (transport-of s)

        headers
        (or (:headers s) {})

        has-static-auth?
        (some (fn [[k _]]
                (= "authorization" (str/lower-case (name k))))
              headers)

        www-auth
        (atom nil)

        auth
        (auth-hint (or (:auth s) (get s "auth")))

        bearer-fn
        (when (and server-name
                   (contains? #{:streamable-http :sse} transport)
                   (not has-static-auth?))
          (mcp-oauth/make-bearer-fn server-name
                                    (:url s)
                                    www-auth
                                    (when (:client-id auth) (:client-secret auth))
                                    auth))]

    (cond-> (assoc (dissoc s :roots "roots" :sampling "sampling")
              :transport transport
              :elicitation? true
              :roots? (true? (option s "roots" (= :stdio transport)))
              :sampling? (true? (option s "sampling" false)))
      auth
      (assoc :auth auth)

      (:timeout_ms s)
      (assoc :timeout-ms (:timeout_ms s))

      (and (= :streamable-http transport) (not (false? (option s "listen" true))))
      (assoc :listen? true)

      bearer-fn
      (assoc :bearer-fn
        bearer-fn :proof-fn
        (mcp-oauth/make-proof-fn server-name) :www-auth-atom
        www-auth))))

(defn canonical-name
  "The one spelling of an MCP server name, or nil when nothing is left: lower case,
   accents dropped, and each run of characters other than `a-z` and `0-9` (blanks,
   newlines, `_`, `.`) as one `-`. `Figma Dev` is `figma-dev`. The name keys the
   config, the token file and the host verb, so every reader and writer uses it."
  [name]
  (let [s (some-> name
                  str
                  (Normalizer/normalize Normalizer$Form/NFD)
                  (str/replace #"\p{M}+" "")
                  (.toLowerCase Locale/ROOT)
                  ;; Letters that NFD does not decompose.
                  (str/escape {\ł \l \ø \o \đ \d \ß "ss"})
                  (str/replace #"[^a-z0-9]+" "-")
                  (str/replace #"^-+|-+$" ""))]
    (when (seq s) s)))

(defn- server-name
  [name]
  (or (canonical-name name)
      (throw (ex-info "MCP server name must contain a letter or a digit"
                      {:type :mcp/invalid-name}))))

(defn- normalize-servers
  "`servers` keyed by `canonical-name`. A key that is already canonical wins over
   another spelling of it, so `figma` beats `Figma`. A key with no name left is
   dropped with a warning."
  [servers]
  (reduce-kv (fn [acc k v]
               (if-let [nm (canonical-name k)]
                 (if (and (contains? acc nm) (not= nm (str k))) acc (assoc acc nm v))
                 (do (tel/log! {:level :warn :id ::invalid-server-name :data {:server (str k)}}
                               "MCP server name has no letter or digit; server ignored")
                     acc)))
             {}
             (if (map? servers) servers {})))

(defonce ^:private servers-cache
  ;; {:hash <hash-of-raw-mcp-map> :value {server-name coerced-spec}}
  (atom {:hash ::none :value {}}))

(defn- configured-servers
  "Enabled `{server-name spec}` from config, coerced for the client. Cached
   behind the hash of the raw `:mcp` block so a hot loop (per-turn ctx-fn) does
   not re-parse or re-wrap on every call. `${ENV_VAR}` is interpolated."
  []
  (let [raw
        {"servers"
         (merge (normalize-servers (get-in (config/load-global-yaml-config-raw) ["mcp" "servers"]))
                (normalize-servers (get-in (config/load-global-config-raw) ["mcp" "servers"])))}

        h
        (hash raw)]

    (if (= h (:hash @servers-cache))
      (:value @servers-cache)
      (let [m
            (get raw "servers")

            coerced
            (if (map? m)
              (into {}
                    (keep (fn [[k v]]
                            (let [nm
                                  (str k)

                                  rt
                                  (config/runtime-config v)]

                              (when (enabled? rt) [nm (->client-spec nm rt)]))))
                    m)
              {})]

        (reset! servers-cache {:hash h :value coerced})
        coerced))))

;; Live connections — ONE daemon-wide pool shared across every session. MCP
;; servers are gateway infrastructure, not per-session backgrounds: the pool is
;; reconciled to `:mcp :servers` proactively per turn and on every `/reload`.

(defonce ^:private conns (atom {})) ; {server {:conn conn :spec spec}}

(defonce ^:private reconciling? (atom false)) ; single-flight guard

;; A failed handshake is not "still connecting". Keep the failed spec so a retry
;; cannot briefly paint it connecting again; a new spec or a successful handshake
;; clears the verdict. Keys match the global and session connection pools.
(defonce ^:private connect-failures (atom {})) ; {pool-key spec}

(defn- failed-connect?
  [k spec]
  (let [failures @connect-failures]
    (and (contains? failures k) (= spec (get failures k)))))

(defn- clear-connect-failure!
  [k spec]
  (swap! connect-failures (fn [failures]
                            (if (= spec (get failures k)) (dissoc failures k) failures))))

;; Servers a client explicitly KILLED. `reconcile!` runs on every turn and every
;; `/reload`, so simply closing a connection is not a stop: the very next turn
;; respawns the stdio child the user just killed. A kill is therefore REMEMBERED
;; until someone starts the server again (start, save, enable). Deliberately
;; in-memory and never persisted: this is a runtime brake for a runaway or
;; unwanted server, not an edit to the user's config, so a gateway restart brings
;; the server back exactly as declared.
(defonce ^:private killed (atom #{})) ; #{server}

(defn- killed? [server] (contains? @killed server))

(def ^:private ^:const AUTH_BACKOFF_MS
  "How long a server that answered `oauth-required` is left alone before a
   connect is tried again on its own. Two health-loop periods: long enough that
   a turn's reconcile, a handler's nudge and the loop stop stacking round trips
   against a server that can only be moved by a human, short enough that a
   sign-in nobody told the gateway about is noticed within a couple of minutes.
   Every explicit path - start, a completed flow, a spec change - clears it."
  60000)

(defonce ^:private auth-backoff
  ;; pool key -> {:until epoch-ms :spec spec-at-refusal}
  (atom {}))

(defn- oauth-required?
  "True when `t` or anything in its cause chain is the typed `oauth-required`
   refusal - the ONE connect failure that no retry can change."
  [^Throwable t]
  (loop [c t]
    (cond (nil? c) false
          (= :mcp/oauth-required (:type (ex-data c))) true
          :else (recur (ex-cause c)))))

(defn- grant-refused?
  "True when `t` or a cause is a token request that failed without a person in
   it: the grant of the `auth` block was refused, or the block is incomplete. A
   retry sends the same request, so the connect is left alone like a sign-in."
  [^Throwable t]
  (loop [c t]
    (cond (nil? c) false
          (contains? #{:mcp/oauth-token :mcp/oauth-error} (:type (ex-data c))) true
          :else (recur (ex-cause c)))))

(defn- auth-backoff?
  "Whether a connect under `k` should be skipped: a refusal is on record, its
   window has not passed, and the spec it was refused under is still the spec -
   an edited server (a token added, a URL changed) is a new question."
  [k spec]
  (when-let [{:keys [until] refused-spec :spec} (get @auth-backoff k)]
    (and (= spec refused-spec) (< (util/now-ms) (long until)))))

(defn- note-auth-refusal!
  [k spec]
  (swap! auth-backoff assoc k {:until (+ (util/now-ms) (long AUTH_BACKOFF_MS)) :spec spec})
  nil)

(defn- clear-auth-backoff! [k] (swap! auth-backoff dissoc k) nil)

(defn- server-of-key
  "The server name of a pool key: `server` or `[session-id server]`."
  [k]
  (if (vector? k) (second k) k))

(defonce ^:private challenged-origins (atom #{})) ; #{[server origin]} that a probe saw ask for OAuth

(defn- awaits-sign-in?
  "Whether a connect of `server`, in any pool, ended in an OAuth sign-in request,
   or a probe of `server` at `origin` did. A project or group server has no
   connection until a session uses it, so only its probe can tell."
  ([server] (boolean (some #(= server (server-of-key %)) (keys @auth-backoff))))
  ([server origin] (or (awaits-sign-in? server) (contains? @challenged-origins [server origin]))))

(defn- release-auth-everywhere!
  "Forget the auth refusals and failed connects of `server` in every pool, so the
   next connect after a sign-in, sign-out or credential edit asks again."
  [server]
  (let [ours? #(= server (server-of-key %))]
    (swap! auth-backoff #(into {} (remove (comp ours? key)) %))
    (swap! connect-failures #(into {} (remove (comp ours? key)) %)))
  nil)

(defn- revive!
  "Release the kill brake on `server` — every explicit start path calls this, or
   the start would be undone by the next reconcile. Releases the auth backoff
   too: a human asked, so the answer is fetched now."
  [server]
  (swap! killed disj server)
  (swap! connect-failures dissoc server)
  (clear-auth-backoff! server)
  server)

;; Session-scoped servers — servers a CLIENT attaches to ONE session when it
;; opens or loads that session. They are NEVER written
;; to config and never leak into another session: an editor wiring a server for
;; its own workspace must not mutate the daemon for the TUI, the phone, and every
;; other session. Their pool is keyed by `[session-id server]`, so a session
;; server SHADOWS a global one of the same name without disturbing it.
(defonce ^:private session-specs (atom {})) ; {session-id {server client-spec}}

(defonce ^:private session-conns (atom {})) ; {[session-id server] {:conn :spec}}

(defn- close-connection!
  [conn]
  (when conn (try (mcp/close conn) (catch Throwable _ nil)))
  nil)

(defn- detach-in-pool!
  "Remove and return a connection while the caller holds the pool monitor.
   When `observed` is supplied, leave any replacement alone."
  [pool k observed]
  (when-let [entry (get @pool k)]
    (when (or (nil? observed) (identical? observed entry))
      (swap! pool dissoc k)
      (:conn entry))))

(defn- close-in-pool!
  "Detach under the publication monitor. Close outside it: teardown can block."
  ([pool k] (close-in-pool! pool k nil))
  ([pool k observed]
   (close-connection! (locking pool (detach-in-pool! pool k observed)))))

(defn- close-session-conns!
  "Close every session connection of `server`; the next call connects again."
  [server]
  (doseq [k
          (keys @session-conns)

          :when (= server (second k))]

    (close-in-pool! session-conns k)))

(defn- ensure-in-pool!
  "Idempotently connect `server` under `spec`, caching the conn (with the spec it
   was connected under) in `pool` at `k`. `accept?` is checked while publishing:
   if a kill, disable, delete, or spec change won during the handshake, the new
   connection is closed instead of leaking past that decision. Concurrent handshakes
   also converge on one cached conn; every losing process is closed. Returns the
   accepted conn, or nil when connection failed / became stale.

   Publication decides under the monitor and closes the losers OUTSIDE it, for the
   same reason `close-in-pool!` does: a loser's teardown can block for seconds and
   must not stall the pool it has already been excluded from."
  [pool k server spec accept?]
  (let [existing (get @pool k)]
    (cond
      (and existing (= spec (:spec existing)) (mcp/alive? (:conn existing)))
      (locking pool
        (when (and (accept?) (identical? existing (get @pool k)) (mcp/alive? (:conn existing)))
          (:conn existing)))

      existing
      (let [[eligible? detached] (locking pool
                                   (when (accept?) [true (detach-in-pool! pool k existing)]))]
        (close-connection! detached)
        (when eligible? (recur pool k server spec accept?)))

      :else
      (try
        (let [conn (mcp/connect server spec)
              ;; List the tools before publication, on this connecting thread. A
              ;; render that met a fresh conn paid the `tools/list` round trip
              ;; (perf pass 2026-11: 420 ms in one context render).
              _ (try
                  (mcp/list-tools conn)
                  (catch Throwable e
                    (tel/log!
                      {:level :warn :id ::tools-prelist-failed :data {:server server} :error e})))
              ;; The prompts and the resources too: `apropos` and
              ;; `list_attachments` read what the conn keeps.
              _ (doseq [[method capability] {"prompts/list" "prompts" "resources/list" "resources"}
                        :when (contains? (:server-capabilities conn) capability)]

                  (try (mcp/list-all conn method)
                       (catch Throwable e
                         (tel/log! {:level :warn
                                    :id ::list-prelist-failed
                                    :data {:server server :method method}
                                    :error e}))))
              ;; Skills too: `apropos` reads their rows from the kept list.
              _ (when (mcp/skills? conn)
                  (try (mcp/list-all conn "skills/list")
                       (catch Throwable e
                         (tel/log! {:level :warn
                                    :id ::list-prelist-failed
                                    :data {:server server :method "skills/list"}
                                    :error e}))))
              [accepted stale]
              (locking pool
                (let [{winner :conn winner-spec :spec} (get @pool k)]
                  (cond
                    (not (accept?)) [nil [conn]]
                    (and winner (= spec winner-spec) (mcp/alive? winner)) [winner [conn]]
                    (not (mcp/alive? conn)) [nil [conn]]
                    :else (do (swap! pool assoc k {:conn conn :spec spec})
                              [conn [winner]]))))]

          (run! close-connection! stale)
          ;; A loser can take time to close. Sample again before returning the
          ;; winner, but the transport can still die before its first use.
          (when (and accepted
                     (locking pool
                       (and (accept?) (identical? accepted (get-in @pool [k :conn]))
                            (mcp/alive? accepted))))
            (clear-connect-failure! k spec)
            accepted))
        (catch Throwable t
          (when (cancellation/preserve-interrupt! t) (throw t))
          (if (oauth-required? t)
            ;; Not a failure to repair, a sign-in to wait for. A JFR profile of
            ;; a live gateway caught one unauthorized server being re-asked every
            ;; couple of seconds - the per-turn reconcile, the handlers' nudges
            ;; and the health loop each paying an HTTP round trip for the same
            ;; 401 - so it is now asked once per `AUTH_BACKOFF_MS`.
            (do (clear-connect-failure! k spec)
                (note-auth-refusal! k spec)
                (tel/log! {:level :info
                           :id ::connect-awaits-sign-in
                           :data {:server server :retry-in-ms AUTH_BACKOFF_MS}}
                          "MCP server awaits sign-in; connect deferred"))
            (do (when (accept?) (swap! connect-failures assoc k spec))
                (when (grant-refused? t) (note-auth-refusal! k spec))
                (tel/log!
                  {:level :warn :id ::connect-failed :data {:server server :error (ex-message t)}}
                  "MCP connect failed")))
          nil)))))

(defonce ^:private scoped-spec-cache (atom {}))

(defn definitions
  "The MCP server definitions that settings `target` resolves, under canonical names."
  [db target]
  (scoped/definitions db target ["mcp" "servers"] canonical-name))

(defn- drop-scoped-aliases!
  "Remove the other spellings of `name` that settings `target` itself defines, so a
   save or delete leaves one definition under the canonical name."
  [db target name]
  (doseq [k
          (keys (scoped/own-definitions db target ["mcp" "servers"]))

          :when (and (not= k name) (= name (canonical-name k)))]

    (scoped/set-definition! db target ["mcp" "servers"] k nil)))

(defn- session-definitions
  "The MCP server definitions that `session-id` resolves, read once for each
   settings snapshot."
  [session-id]
  (let [env
        extension/*current-environment*

        db
        (:db-info env)]

    (when (and session-id db)
      (util/scope-cached [::session-definitions session-id]
                         [db]
                         #(definitions db (scoped/session-target db session-id))))))

(defn- local-session-specs
  [session-id]
  (into {}
        (keep (fn [{:keys [name value source]}]
                (when (not= "global" source)
                  (let [k
                        [session-id name]

                        cached
                        (get @scoped-spec-cache k)]

                    (if (= value (:raw cached))
                      [name (:spec cached)]
                      ;; Tokens are bound to their origin, so a scoped namesake at
                      ;; another URL never gets the token of the global server.
                      (let [spec (->client-spec name (config/runtime-config value))]
                        (swap! scoped-spec-cache assoc k {:raw value :spec spec})
                        [name spec]))))))
        (session-definitions session-id)))

(defn- session-spec-of
  [session-id server]
  (or (get-in @session-specs [session-id server]) (get (local-session-specs session-id) server)))

(defn- pooled-connection
  "The pool entry for the server as seen by the session. A session's own server
   never falls back to a global server of the same name."
  [session-id server]
  (if (session-spec-of session-id server)
    (get @session-conns [session-id server])
    (get @conns server)))

(defn- conn-of
  "The pooled connection for `server` as seen by `session-id`."
  ([server] (conn-of nil server))
  ([session-id server] (:conn (pooled-connection session-id server))))

(defn- disconnect!
  "Close `server` in `session-id`'s scope and drop it from that pool."
  ([server] (disconnect! nil server))
  ([session-id server]
   (if (session-spec-of session-id server)
     (close-in-pool! session-conns [session-id server])
     (close-in-pool! conns server))
   server))

(defn- ensure-connected!
  "Idempotently connect `server` as `session-id` sees it, caching the conn in the
   matching pool. Returns the conn or nil (unknown / disabled / killed / failed).

   The kill brake is enforced HERE, not only in `reconcile!`: a TOOL CALL is a
   connect path of its own, so checking only in the reconcile loop let the first
   tool call after a kill respawn the very stdio child the user just stopped.
   The publication predicate also closes a handshake that loses a race with kill,
   disable, detach, delete, or a spec replacement. Session-scoped servers are never
   governed by the daemon-wide kill brake."
  ([server] (ensure-connected! nil server))
  ([session-id server]
   (if-let [spec (session-spec-of session-id server)]
     (when (and (enabled? spec) (not (auth-backoff? [session-id server] spec)))
       (ensure-in-pool! session-conns
                        [session-id server]
                        server
                        spec
                        #(= spec (session-spec-of session-id server))))
     (when-not (killed? server)
       (when-let [spec (get (configured-servers) server)]
         (when-not (auth-backoff? server spec)
           (ensure-in-pool! conns
                            server
                            server
                            spec
                            #(and (not (killed? server))
                                  (= spec (get (configured-servers) server))))))))))

(defn- visible-servers
  "`{server spec}` visible to `session-id`: the configured (daemon-wide) servers
   plus that session's own, which win on a name clash."
  [session-id]
  (let [env
        extension/*current-environment*

        live
        (delay (scoped/live-values env))]

    (into {}
          (filter (fn [[name spec]]
                    (and (enabled? spec) (scoped/resource-enabled? env :mcp name live))))
          (merge (configured-servers)
                 (local-session-specs session-id)
                 (get @session-specs session-id)))))

(defn- reconcile!
  "Reconcile the daemon-wide pool to config: connect newly-enabled servers,
   close entries whose server is gone / disabled / spec-changed, and reap dead
   conns (crashed stdio child, closed HTTP session). Runs on every `/reload`
   and proactively per turn. Session-scoped servers have no config to drift
   from, so they are only reaped when DEAD."
  []
  (let [cfg (configured-servers)]
    (doseq [[server {:keys [conn spec] :as entry}] @conns]
      (when (or (killed? server) (not= spec (get cfg server)) (not (mcp/alive? conn)))
        (close-in-pool! conns server entry)))
    ;; `ensure-connected!` owns the kill brake, so this loop stays a plain
    ;; "connect what config declares" — one place decides, not two.
    (run! ensure-connected! (keys cfg))
    (doseq [[k {:keys [conn] :as entry}] @session-conns]
      (when-not (mcp/alive? conn) (close-in-pool! session-conns k entry)))
    nil))

(defn- reconcile-once!
  "Single-flight `reconcile!`: one already in flight wins, and a throwing one is
   logged rather than propagated to whoever nudged it."
  []
  (when (compare-and-set! reconciling? false true)
    (try (reconcile!)
         (catch Throwable t
           (tel/log! {:level :warn :id ::reconcile-failed :data {:error (ex-message t)}}
                     "MCP reconcile failed"))
         (finally (reset! reconciling? false)))))

(defonce ^:private supervisor (atom nil))

(def ^:private health-interval-ms 30000)

(defn- ensure-supervisor!
  "Arm the daemon-wide MCP health loop, once. Every `health-interval-ms` it
   reconciles the pool, so a crashed stdio child, a dropped HTTP session, or an
   edited spec is repaired on the GATEWAY's clock instead of waiting for a turn —
   which is what lets sessions have no connect/disconnect verb at all. Idempotent,
   armed only once a server is configured, and daemon-threaded so it can never
   hold the JVM open."
  []
  (when (and (nil? @supervisor) (seq (configured-servers)))
    (let [^java.util.concurrent.ScheduledExecutorService ex
          (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
            (util/daemon-thread-factory "vis-mcp-health"))]
      (if (compare-and-set! supervisor nil ex)
        (.scheduleWithFixedDelay ex
                                 ^Runnable
                                 (fn []
                                   (reconcile-once!))
                                 (long health-interval-ms)
                                 (long health-interval-ms)
                                 java.util.concurrent.TimeUnit/MILLISECONDS)
        (.shutdownNow ex))))
  nil)

(defn- reconcile-async!
  "Nudge the pool toward config in the background — safe from a turn's ctx-fn or
   an HTTP handler without blocking either on a slow stdio spawn — and arm the
   health loop, so the first look at MCP puts the gateway in charge of keeping
   those servers alive from then on."
  []
  (ensure-supervisor!)
  (when-not @reconciling?
    (cancellation/worker-future "vis-mcp-reconcile" (bound-fn [] (reconcile-once!))))
  nil)

(defn clear-session-servers!
  "Drop and CLOSE every session-scoped server attached to `session-id`."
  [session-id]
  (let [detached (locking session-conns
                   (let [[previous] (swap-vals! session-specs dissoc session-id)]
                     (doseq [server (keys (get previous session-id))]
                       (swap! connect-failures dissoc [session-id server])))
                   (->> (keys @session-conns)
                        (filter #(= session-id (first %)))
                        (keep #(detach-in-pool! session-conns % nil))
                        vec))]
    (run! close-connection! detached))
  (swap! scoped-spec-cache #(into {}
                                  (remove (fn [[k _]]
                                            (= session-id (first k))))
                                  %))
  nil)

(defn session-servers
  "The session-scoped servers attached to `session-id` as string-keyed rows
   `[{name, transport, is_connected}]`, in name order — like every MCP surface."
  [session-id]
  (mapv (fn [[nm spec]]
          {"name" nm
           "transport" (wire-transport spec)
           "is_connected" (boolean (get-in @session-conns [[session-id nm] :conn]))})
        (sort-by key (get @session-specs session-id))))

;; Gateway management — persisted on the gateway, never in a Companion client.

(defn- raw-servers
  []
  (merge (normalize-servers (get-in (config/load-global-yaml-config-raw) ["mcp" "servers"]))
         (normalize-servers (get-in (config/load-global-config-raw) ["mcp" "servers"]))))

(defn- machine-servers
  "The servers THIS GATEWAY owns: the `:mcp :servers` block of the machine-written
   `~/.vis/state.yml` it read-modify-writes. Every other server in the merged view
   comes from a hand-written tier (`~/.vis/config.yml`, `vis.yml`,
   `.vis/config.yml`) that belongs to the user, so this API lists those but never
   rewrites them."
  []
  (normalize-servers (get-in (or (config/load-global-config-raw) {}) ["mcp" "servers"])))

(defn- ensure-managed!
  "Guard on every gateway write: `name` must be unknown, or owned by the machine
   tier. Writing a hand-written entry from here is never what the caller means —
   the project tier WINS on merge, so the edit is either silently shadowed or
   forks a stale duplicate of the user's own spec into `state.yml`."
  [name]
  (when (and (not (contains? (machine-servers) name)) (contains? (raw-servers) name))
    (throw (ex-info (str
                      "MCP server '" name
                      "' is declared in a hand-written config file, not in this gateway's state; "
                      "edit it there.")
                    {:type :mcp/not-managed :server name}))))

(defn- url-origin
  "The lower-case `scheme://authority` of `url`, or nil."
  [url]
  (when (string? url)
    (try (let [u (java.net.URI. ^String url)]
           (when (.getAuthority u) (str/lower-case (str (.getScheme u) "://" (.getAuthority u)))))
         (catch Exception _ nil))))

(defn- with-preserved-secrets
  "Carry `env`, `headers` and `auth` forward from the persisted spec when the
   incoming one OMITS that key. The sanitized inventory a client reads never
   carries those values, so a save that round-tripped through a UI would otherwise
   wipe the server's credentials. An explicit key — including `{}` — still
   replaces. A client edits the token apart from the other headers, so non-empty
   `headers` without `Authorization` keep the stored one, and a blank header value
   removes that header. `headers` and `auth` follow only an unchanged URL origin:
   a token must never go to a new host."
  [previous next]
  (let [same-origin?
        (= (url-origin (get previous "url")) (url-origin (get next "url")))

        auth-key
        (fn [headers]
          (some #(when (= "authorization" (str/lower-case (name %))) %) (keys headers)))

        spec
        (reduce (fn [spec k]
                  (if (or (contains? next k)
                          (not (contains? previous k))
                          (and (not= "env" k) (not same-origin?)))
                    spec
                    (assoc spec k (get previous k))))
                next
                ["env" "headers" "auth"])

        headers
        (get spec "headers")

        stored
        (when same-origin?
          (some->> (get previous "headers")
                   auth-key
                   (find (get previous "headers"))))

        headers
        (cond-> headers
          (and (seq headers) stored (not (auth-key headers)))
          (conj stored))]

    (if (map? headers)
      (assoc spec "headers" (into {} (remove (comp str/blank? str val)) headers))
      spec)))

(defn- credential-names
  "The names, never the values, of the headers and environment variables of
   `raw-spec`, so a client can say what is stored without seeing it."
  [raw-spec]
  (let [names (fn [k]
                (some->> (get raw-spec k)
                         not-empty
                         keys
                         (map name)
                         sort
                         vec))]
    (cond-> {}
      (names "headers")
      (assoc "header_names" (names "headers"))

      (names "env")
      (assoc "env_names" (names "env")))))

(defn- auth-row
  "The OAuth fields of the inventory row of HTTP server `name` at `url`."
  [name url]
  (let [authorized? (boolean (get (mcp-oauth/token-status name url) "is_authorized"))]
    {"is_authorized" authorized? "needs_auth" (and (not authorized?) (awaits-sign-in? name (url-origin url)))}))

(defn set-session-servers!
  "Attach `servers` — `{name raw-spec}`, each raw spec shaped exactly like a
   `:mcp :servers` config entry — to `session-id`, REPLACING whatever that
   session had, and connect each one EAGERLY so the caller learns now whether the
   client's servers actually work. Nothing is persisted. Returns
   `{connected [name…], failed [{server …, error …}…]}` — STRING-keyed, like every
   MCP surface. A detach/replacement
   racing a handshake wins: the just-opened transport is closed, never leaked."
  [session-id servers]
  (when-not (and (string? session-id) (seq session-id))
    (throw (ex-info "MCP session id must be a non-blank string" {:type :mcp/invalid-session})))
  (clear-session-servers! session-id)
  (let [coerced (into {}
                      (map (fn [[k v]]
                             (let [nm (server-name k)
                                   spec (->> (dissoc v "name")
                                             config/runtime-config
                                             (->client-spec nil))]

                               [nm spec])))
                      servers)]
    (when (seq coerced)
      (locking session-conns (swap! session-specs assoc session-id coerced)))
    (reduce (fn [acc [nm spec]]
              (if (ensure-in-pool! session-conns
                                   [session-id nm]
                                   nm
                                   spec
                                   #(= spec (session-spec-of session-id nm)))
                (update acc "connected" conj nm)
                (update acc
                        "failed"
                        conj
                        {"server" nm "error" "MCP session server was detached while connecting"})))
            {"connected" [] "failed" []}
            coerced)))

(defn- conn-tools
  "The tools `conn` exposes, as raw `{\"name\" \"description\" \"inputSchema\"}` maps.
   `mcp/list-tools` CACHES into the conn, so the first read pays one RPC and every
   later read is free. Reading the raw `:tools` atom instead reports NOTHING for a
   freshly connected server — that cache is only filled on demand — which is what
   made a healthy gateway server look empty in the Companion inventory. Never throws: a failed listing closes the stale
   connection so this snapshot reports it disconnected and reconciliation can retry."
  [conn]
  (if-not (and conn (mcp/alive? conn))
    []
    (or (some-> (:tools conn)
                deref)
        (try (mcp/list-tools conn) (catch Throwable _ (mcp/close conn) []))
        [])))

(defn- tool-count
  "How many tools `conn` exposes; 0 when it is not connected."
  [conn]
  (count (conn-tools conn)))

(defn- server-summary
  "One sanitized inventory row. STRING-KEYED, snake_case — exactly what a client
   reads off the wire. Nothing here is a keyword: this map is JSON the moment it
   leaves the gateway, and the TUI/Companion read it back by string key."
  [name raw-spec is-managed]
  (let [spec
        (config/runtime-config raw-spec)

        conn
        (conn-of name)

        tools
        (tool-count conn)

        connected?
        (boolean (and conn (mcp/alive? conn)))]

    (cond-> (merge (credential-names raw-spec)
                   {"name" name
             "transport" (wire-transport spec)
             "enabled" (enabled? spec)
             "is_connected" connected?
             "status" (cond (killed? name) "killed"
                            (not (enabled? spec)) "disabled"
                            connected? "connected"
                            (failed-connect? name (get (configured-servers) name)) "unhealthy"
                            :else "connecting")
             ;; Whether the GATEWAY owns this entry. A server declared in a hand-written
             ;; tier is the user's file: listed, never rewritten from here.
             "is_managed" (boolean is-managed)
             ;; Stopped by a client and HELD down until explicitly started again.
             "is_killed" (killed? name)
                    "tools" tools})
      (:command spec)
      (assoc "command" (:command spec))

      (:cwd spec)
      (assoc "cwd" (:cwd spec))

      ;; `args` and `timeout_ms` are NOT secrets — they are the rest of the spec a
      ;; client needs to render an edit form. Without them an edit round-trip
      ;; would save back a server that had silently lost its arguments; `env` and
      ;; `headers` stay out and are instead preserved by omission on save.
      (seq (:args spec))
      (assoc "args" (mapv str (:args spec)))

      ;; `runtime-config` has already kebab-cased the wire key `timeout_ms`.
      (:timeout-ms spec)
      (assoc "timeout_ms" (:timeout-ms spec))

      ;; OAuth is only ever an HTTP concern. `needs_auth` lets a client offer
      ;; "Sign in" only to a server that asked for it, not to a public one.
      (:url spec)
      (merge {"url" (:url spec)} (auth-row name (:url spec))))))

(defn gateway-servers
  "Sanitized MCP inventory for gateway management. Secrets (env and header values)
   deliberately never cross this boundary. Every configured server is listed —
   gateway-owned and hand-written alike — and `is_managed` says which of them
   this API may write. Reading the inventory also nudges the pool toward config
   and arms the health loop, so a client that has not run a turn yet still gets —
   not merely sees — the connections the gateway owes it.

   String-keyed throughout, like every MCP surface."
  []
  (reconcile-async!)
  (let [machine (machine-servers)]
    {"servers" (->> (raw-servers)
                    (map (fn [[name spec]]
                           (scoped/register-resource! :mcp (str name))
                           [(str name) spec]))
                    (sort-by first)
                    (mapv (fn [[name spec]]
                            (server-summary name spec (contains? machine name)))))}))

(defn- reset-server-cache! [] (reset! servers-cache {:hash ::none :value {}}))

(defn save-gateway-server!
  "Validate and persist a complete string-keyed server spec in this gateway's
   machine state, then reconnect it in the background. Returns its sanitized row.

   `env` and `headers` survive a save that omits them: see `with-preserved-secrets`."
  [name raw-spec]
  (when-not (map? raw-spec)
    (throw (ex-info "MCP server must be an object" {:type :mcp/invalid-server})))
  (let [name
        (server-name name)

        raw-spec
        (dissoc raw-spec "name")]

    (ensure-managed! name)
    (let [spec (volatile! nil)
          detached
          (locking conns
            ;; `update-machine-config!` is the LOCKED read-modify-write of the machine
            ;; store — a second writer would otherwise drop this server — and the
            ;; write boundary still validates the schema and preserves secret references.
            (config/update-machine-config!
              (fn [machine]
                ;; Every write stores canonical names, which also renames an older key.
                (let [machine (update-in machine ["mcp" "servers"] normalize-servers)
                      spec* (with-preserved-secrets (get-in machine ["mcp" "servers" name]) raw-spec)]

                  (vreset! spec spec*)
                  (assoc-in machine ["mcp" "servers" name] spec*)))
              :gateway-mcp)
            (reset-server-cache!)
            ;; Saving a server is an explicit start: never leave it pinned down by a
            ;; kill the user has plainly moved on from.
            (revive! name)
            (detach-in-pool! conns name nil))]
      (close-connection! detached)
      (reconcile-async!)
      (server-summary name @spec true))))

(defn set-gateway-server-enabled!
  "Persist an enabled/disabled override without exposing or accepting secrets."
  [name enabled]
  (let [name
        (server-name name)

        current
        (get (machine-servers) name)]

    (when-not current
      (ensure-managed! name)
      (throw (ex-info "Unknown MCP server" {:type :mcp/not-found :server name})))
    (save-gateway-server! name (assoc current "enabled" (boolean enabled)))))

(defn delete-gateway-server!
  "Remove a server from this gateway's machine-owned state and stop it now."
  [name]
  (let [name
        (server-name name)

        machine
        (or (config/load-global-config-raw) {})]

    (when-not (get (normalize-servers (get-in machine ["mcp" "servers"])) name)
      ;; A hand-written server LOOKS deletable in the inventory; deleting the
      ;; machine tier would appear to work and the entry would come straight
      ;; back on the next merge. Say so instead.
      (ensure-managed! name)
      (throw (ex-info "Unknown MCP server in gateway state" {:type :mcp/not-found :server name})))
    (close-connection!
      (locking conns
        (config/update-machine-config!
          (fn [machine]
            (let [servers
                  (dissoc (normalize-servers (get-in machine ["mcp" "servers"])) name)

                  machine*
                  (if (seq servers)
                    (assoc-in machine ["mcp" "servers"] servers)
                    (update machine "mcp" dissoc "servers"))]

              (if (seq (get machine* "mcp")) machine* (dissoc machine* "mcp"))))
          :gateway-mcp)
        (reset-server-cache!)
        (revive! name)
        (detach-in-pool! conns name nil)))
    {"name" name "is_deleted" true}))

(defn scoped-servers
  "Sanitized definitions and provenance for one settings target; does not change other pools."
  [db target]
  (if (= "global" (:scope target))
    (gateway-servers)
    (let [definitions
          (definitions db target)

          ;; Register every server first so its availability row is in the settings.
          available
          (do (run! #(scoped/register-resource! :mcp (:name %)) definitions)
              (into {} (map (juxt :id :value)) (scoped/settings db target)))]

      {"scope" (:scope target)
       "target_id" (:target-id target)
       "servers" (mapv (fn [{:keys [name value source is-override]}]
                         (let [conn
                               (if (= "global" source)
                                 (get-in @conns [name :conn])
                                 (when (= "session" (:scope target))
                                   (get-in @session-conns [[(:target-id target) name] :conn])))

                               connected?
                               (boolean (and conn (mcp/alive? conn)))]

                           (merge (select-keys value ["command" "args" "cwd" "url" "timeout_ms"])
                                  (credential-names value)
                                  (when-let [url (get value "url")]
                                    (auth-row name url))
                                  {"name" name
                                   "transport" (wire-transport (config/runtime-config value))
                                   "enabled" (and (not (false? (get value "enabled")))
                                                  (not (false? (get available
                                                                    (scoped/resource-id :mcp
                                                                                        name)))))
                                   "status" (if connected? "connected" "disconnected")
                                   "is_connected" connected?
                                   "tools" (tool-count conn)
                                   "source" source
                                   "is_override" is-override
                                   "is_managed" true})))
                       definitions)})))

(defn- own-definition
  "The definition of `name` that settings `target` itself writes, or nil."
  [db target name]
  (if (= "global" (:scope target))
    (get (machine-servers) name)
    (get (normalize-servers (scoped/own-definitions db target ["mcp" "servers"])) name)))

(defn- without-literal-client-secret
  "`spec` without a literal `auth.client_secret`, which goes to the owner-only
   secret store of `name` instead: a scoped definition can live in a project
   file. An `${ENV}` reference stays in the definition."
  [name spec]
  (let [secret (get-in spec ["auth" "client_secret"])]
    (if (and (string? secret) (not (str/blank? secret)) (not (str/includes? secret "${")))
      (do (mcp-oauth/save-client-secret! name secret) (update spec "auth" dissoc "client_secret"))
      spec)))

(defn- connect-in-session!
  "Connect `name` now in the session of settings `target`, so its row shows the
   tools at once; a disabled server is closed. A failure only marks the row
   unhealthy. Project and group servers connect when a session uses them."
  [db target name]
  (when (= "session" (:scope target))
    (let [sid (:target-id target)]
      (binding [extension/*current-environment* {:session-id sid :db-info db}]
        (if (scoped/resource-enabled? extension/*current-environment* :mcp name)
          (ensure-connected! sid name)
          (disconnect! sid name))))))

(defn save-scoped-server!
  "Write a scoped definition with its own credentials. A save that omits `env`,
   `headers` or `auth` keeps the ones this target stores (`with-preserved-secrets`)."
  [db target name raw-spec]
  (if (= "global" (:scope target))
    (save-gateway-server! name raw-spec)
    (let [name
          (server-name name)

          spec
          (when (map? raw-spec)
            (->> (dissoc raw-spec "name")
                 (with-preserved-secrets (own-definition db target name))
                 (without-literal-client-secret name)))]

      (when-not (and spec (validation/valid? {"mcp" {"servers" {name spec}}}))
        (throw (ex-info "Invalid MCP server definition" {:type :mcp/invalid-server})))
      (drop-scoped-aliases! db target name)
      (scoped/set-definition! db target ["mcp" "servers"] name spec)
      (release-auth-everywhere! name)
      (connect-in-session! db target name)
      (first (filter #(= name (get % "name")) (get (scoped-servers db target) "servers"))))))

(defn delete-scoped-server!
  "Remove only the selected definition override, revealing an inherited server if present."
  [db target name]
  (if (= "global" (:scope target))
    (delete-gateway-server! name)
    (let [name (server-name name)]
      (drop-scoped-aliases! db target name)
      (scoped/set-definition! db target ["mcp" "servers"] name nil)
      {"name" name "is_deleted" true})))

(defn set-scoped-server-enabled!
  "Change availability without mutating an ancestor definition or stopping another session."
  [db target name enabled]
  (if (= "global" (:scope target))
    (set-gateway-server-enabled! name enabled)
    (let [name
          (server-name name)

          _
          (when-not (some #(= name (:name %)) (definitions db target))
            (throw (ex-info "MCP server not found in this target" {:type :mcp/not-found})))

          id
          (scoped/register-resource! :mcp (server-name name))]

      (scoped/set-setting! db target id "value" enabled)
      (connect-in-session! db target name)
      (first (filter #(= name (get % "name")) (get (scoped-servers db target) "servers"))))))

(defn kill-gateway-server!
  "Stop `name` NOW and keep it stopped: close the connection (for stdio that
   destroys the child process, forcibly if it will not go) and set the kill brake
   so the per-turn reconcile does not respawn it. Nothing is persisted — use
   `set-gateway-server-enabled!` for a durable off switch. Works for hand-written
   servers too: killing a runaway process is not editing the user's file."
  [name]
  (let [name
        (server-name name)

        spec
        (get (raw-servers) name)]

    (when-not spec (throw (ex-info "Unknown MCP server" {:type :mcp/not-found :server name})))
    (close-connection!
      (locking conns
        (swap! killed conj name)
        (detach-in-pool! conns name nil)))
    (tel/log! {:level :info :id ::killed :data {:server name}} (str "MCP server killed: " name))
    (server-summary name spec (contains? (machine-servers) name))))

(defn start-gateway-server!
  "Undo a kill: release the brake and connect `name` right now. A disabled server
   stays down — `enabled false` is the user's decision, not a stale brake."
  [name]
  (let [name
        (server-name name)

        spec
        (get (raw-servers) name)]

    (when-not spec (throw (ex-info "Unknown MCP server" {:type :mcp/not-found :server name})))
    (revive! name)
    (ensure-connected! name)
    (server-summary name spec (contains? (machine-servers) name))))

;; Headless OAuth — the Companion app and the TUI are CLIENTS of this gateway,
;; possibly on another device, so they cannot use the loopback browser dance the
;; daemon runs for itself. They start a flow, show the URL, and either the flow
;; lands by itself (the browser did reach this host's listener) or they hand back
;; the redirect URL the user was dumped on.

(defn- http-spec!
  "`spec` of `name` when it is an HTTP server, or a typed refusal."
  [name spec]
    (when-not spec
      (throw (ex-info "Unknown or disabled MCP server" {:type :mcp/not-found :server name})))
    (when-not (:url spec)
      (throw (ex-info (str "MCP server '" name "' is a stdio server; OAuth applies to HTTP servers")
                      {:type :mcp/invalid-server :server name})))
  spec)

(defn- scoped-definition
  "The resolved definition row of `name` at settings `target`, or a typed refusal."
  [db target name]
  (or (first (filter #(= name (:name %)) (definitions db target)))
      (throw (ex-info "Unknown MCP server in this settings target"
                      {:type :mcp/not-found :server name}))))

(defn- oauth-server-spec
  "The live client spec for an HTTP `name` as settings `target` resolves it (nil
   is global), or a typed refusal. A session spec keeps the live challenge."
  ([name] (http-spec! name (get (configured-servers) name)))
  ([db target name]
   (if (or (nil? target) (= "global" (:scope target)))
     (oauth-server-spec name)
     (let [{:keys [value source]}
           (scoped-definition db target name)

           cached
           (when (= "session" (:scope target)) (get @scoped-spec-cache [(:target-id target) name]))]

       (cond (= "global" source) (oauth-server-spec name)
             (= value (:raw cached)) (http-spec! name (:spec cached))
             :else (http-spec! name (->client-spec name (config/runtime-config value))))))))

(defn start-gateway-server-auth!
  "Begin a headless OAuth 2.1 flow for HTTP server `name`. Returns
   `{flow_id, server, kind, url, redirect_uri, callback_mode, expires_at_ms, status}`.
   `callback-mode` is loopback (default) or app (direct native return); never a relay."
  ([name] (start-gateway-server-auth! name {}))
  ([name {:keys [callback-mode db target]}]
   (let [name
         (server-name name)

         spec
         (oauth-server-spec db target name)

         auth
         (:auth spec)]

     (try (when-let [ref (first (config/unresolved-env-refs (:client-secret auth)))]
            (throw (ex-info (str "MCP server '"
                                 name
                                 "': auth.client_secret references ${"
                                 ref
                                 "}, which the gateway environment does not set.")
                            {:type :mcp/oauth-client :server name :step "registration"})))
          ;; The live challenge names the metadata URL and the scope to ask for.
          (mcp-oauth/start-authorization! name
                                          (:url spec)
                                          {:www-auth (some-> (:www-auth-atom spec)
                                                             deref)
                                           :auth-hint auth
                                           :callback-mode callback-mode})
          (catch Throwable t
            (tel/log! {:level :warn
                       :id ::auth-start-failed
                       :data (merge {:server name :error (ex-message t)}
                                    (select-keys (ex-data t)
                                                 [:type :step :upstream-status :upstream-url]))}
                      "MCP sign-in could not start")
            (throw t))))))

(defn- settle-auth!
  "A flow that landed leaves the server connected with a STALE 401'd session (or
   not connected at all), so reconnect it once the tokens exist. `row` is the
   string-keyed wire view of the flow."
  [row]
  (let [status
        (get row "status")

        server
        (get row "server")]

    (when (and (= "ok" status) server)
      ;; Every pool may hold a refusal of this server: a scoped definition too.
      (release-auth-everywhere! server)
      (when-not (conn-of server) (revive! server) (reconcile-async!))))
  row)

(defn complete-gateway-server-auth!
  "Finish flow `flow-id` with the redirect URL the user pasted back (or a bare
   authorization code) and reconnect the server."
  [flow-id input]
  (settle-auth! (mcp-oauth/complete-authorization! flow-id input)))

(defn poll-gateway-server-auth!
  "Non-blocking verdict for `flow-id`: `pending`, `ok`, or `error`. This is how a
   client learns the loopback listener already finished the flow for it."
  [flow-id]
  (settle-auth! (mcp-oauth/poll-authorization! flow-id)))

(defn cancel-gateway-server-auth!
  "Forget an abandoned flow and release its listener."
  [flow-id]
  (mcp-oauth/cancel-authorization! flow-id))

(defn gateway-server-auth-status
  "Non-secret OAuth state for `name`: whether tokens exist, whether they expired."
  [name]
  (let [name (server-name name)]
    (mcp-oauth/token-status name (:url (get (configured-servers) name)))))

(defn logout-gateway-server-auth!
  "Forget the persisted OAuth tokens for `name` and drop every connection that was
   using them. The tokens belong to the machine, so a scoped definition of `name`
   at settings `target` signs out the same tokens."
  ([name] (logout-gateway-server-auth! nil nil name))
  ([db target name]
  (let [name
        (server-name name)

        tokens
         (mcp-oauth/token-status name)

         scoped?
         (and db target (not= "global" (:scope target)))]

    ;; Tokens of a removed server may still be on file; forgetting them stays allowed.
    (when-not (or (get (raw-servers) name)
                   (and scoped? (some #(= name (:name %)) (definitions db target)))
                  (get tokens "is_authorized")
                  (get tokens "has_refresh_token"))
      (throw (ex-info "Unknown MCP server" {:type :mcp/not-found :server name})))
    (mcp-oauth/forget! name)
    (disconnect! name)
    (close-session-conns! name)
    (release-auth-everywhere! name)
    (mcp-oauth/token-status name))))

(defn test-gateway-server!
  "Probe a candidate without saving it; return only non-secret tool metadata.
   An HTTP 401 Bearer challenge without static credentials returns disconnected
   with no tools, allowing save followed by OAuth sign-in. Other failures throw.
   Any opened connection is always closed."
  [name raw-spec]
  (let [name
        (server-name name)

        spec
        (->> (dissoc raw-spec "name")
             config/runtime-config
             (->client-spec name))]

    (try (let [conn (mcp/connect name spec)]
           (try {"name" name
                 "is_connected" true
                 "needs_auth" false
                 "tools" (mapv (fn [tool]
                                 {"name" (get tool "name") "description" (get tool "description")})
                               (mcp/list-tools conn))}
                (finally (mcp/close conn))))
         (catch clojure.lang.ExceptionInfo e
           (if (and (or (oauth-required? e)
                        (and (= :mcp/http-error (:type (ex-data e))) (= 401 (:status (ex-data e)))))
                    (:bearer-fn spec)
                    (some->> (some-> ^clojure.lang.IDeref (:www-auth-atom spec)
                                     deref)
                             (re-find #"(?i)^\s*Bearer(?:\s|$)")))
             (do (swap! challenged-origins conj [name (url-origin (:url spec))])
                 {"name" name "is_connected" false "needs_auth" true "tools" []})
             (throw e))))))

(defn test-scoped-server!
  "Probe a candidate for settings `target` without saving it. An edit that omits
   `env`, `headers` or `auth` is probed with what this target stores for `name`,
   as the save will keep them."
  [db target name raw-spec]
  (when-not (map? raw-spec)
    (throw (ex-info "MCP server must be an object" {:type :mcp/invalid-server})))
  (let [name (server-name name)]
    (test-gateway-server! name
                          (with-preserved-secrets (own-definition db target name)
                                                  (dissoc raw-spec "name")))))

;; Verb implementations (env injected by the gate as the first arg)

(defn- ok [op result] (extension/success {:op op :result result}))

(defn- err
  "Failure envelope. `:message` and `:hint` are the ENGINE's error contract (and
   the only keywords allowed through here); every MCP fact carried alongside them
   — server, tool, catalog, target — is snake_case STRING-keyed, so nothing
   keyword-shaped can reach the model or a client."
  [op message & {:as extra}]
  (extension/failure
    {:result nil
     :op op
     :metadata {:started-at-ms (util/now-ms) :finished-at-ms (util/now-ms) :duration-ms 0}
     :error (reduce-kv (fn [m k v]
                         (assoc m (if (= :hint k) :hint (str/replace (name k) "-" "_")) v))
                       {:message message}
                       extra)}))

(defn- needs-auth?
  "True when `server` is an OAuth server nobody has signed into: it answered a
   request with a `WWW-Authenticate` challenge and no usable token is persisted.

   The challenge is the load-bearing half. Every HTTP server without a static
   `Authorization` header gets a synthesised `:bearer-fn`, so keying off that
   alone would label a plain unauthenticated server that is merely DOWN as
   \"signed out\" and send its user hunting for a login screen that does not
   exist."
  [session-id server]
  (let [spec
        (get (visible-servers session-id) server)

        challenged?
        (boolean (some-> ^clojure.lang.IDeref (:www-auth-atom spec)
                         deref))

        status
        (when challenged? (mcp-oauth/token-status server (:url spec)))]

    (boolean (and challenged?
                  ;; No person can sign in for a grant that needs none.
                  (not (mcp-oauth/machine-grant? (:auth spec)))
                  (or (not (get status "is_authorized"))
                      (and (get status "is_expired") (not (get status "has_refresh_token"))))))))

(defn- authorize-hint
  "Where a human goes to authorize `server`. The gateway route is headless: it
   answers with a URL to open, so it works from a phone as well as from the
   machine running the daemon."
  [server]
  (str "Authorize it in Settings -> MCP Servers, or POST /v1/mcp/servers/"
       server
       "/auth/start, which answers with the URL to open."))

(defn- shown-url
  "`url` for a message: without user info, query and fragment. The query of an MCP
   URL can hold a key, also one that `${VAR}` put there."
  [url]
  (let [plain (-> (str url)
                  (str/split #"[?#]" 2)
                  first)]
    (str/replace plain #"^([A-Za-z][A-Za-z0-9+.-]*://)[^/@]*@" "$1")))

(defn- unavailable-err
  "The refusal for a server ctx advertises but the pool cannot reach. Four very
   different instructions hide behind one failure, so they are told apart: an
   OAuth server nobody signed into needs a sign-in; a KILLED server is configured
   and enabled, so pointing at `:mcp :servers` would send its user editing a file
   that is already right; a configured server that simply will not connect is a
   transport problem, and telling its user it \"is not configured\" while listing
   it as enabled in the same breath is a lie; only an unknown name is config."
  [env server]
  (let [spec (get (visible-servers (:session-id env)) server)]
    (cond
      (needs-auth? (:session-id env) server)
      (err :mcp/call (str "MCP server '" server "' is not authorized yet - nobody has signed in.")
           :server server
           :hint (authorize-hint server))
      (killed? server)
      (err :mcp/call
           (str "MCP server '" server "' was stopped and is held down until it is started again.")
           :hint (str "Start it from Settings -> MCP Servers, or POST /v1/mcp/servers/"
                      server
                      "/actions/start"))
      (and (mcp-oauth/machine-grant? (:auth spec))
           (some-> ^clojure.lang.IDeref (:www-auth-atom spec)
                   deref))
      (err
        :mcp/call
        (str "MCP server '" server "' wants a token, and the grant of its `auth` block gave none.")
        :server server
        :hint
        "Check the `auth` block of the server: grant, client_id, and the key, secret or assertion. The daemon tries again after one minute.")
      spec
      (err
        :mcp/call
        (str "MCP server '" server "' is configured but unreachable - the connection failed.")
        :server server
        :target (or (some-> (:url spec)
                            shown-url)
                    (:command spec))
        :hint
        "Check its url/command and that the server is up; the daemon retries on its own, so a later call may work.")
      :else (err :mcp/call
                 (str "MCP server '"
                      server
                      "' is not configured or is disabled (see ~/.vis/state.yml :mcp :servers).")
                 :hint (str "Enabled servers: "
                            (wire/json-str (vec (keys (visible-servers (:session-id env))))))))))

(defn- model-tools
  "The tools of `conn` that the agent may see. An MCP App can keep a tool for its
   view only (`_meta.ui.visibility` without \"model\"): the agent never sees it."
  [conn]
  (filterv apps/model-visible? (mcp/list-tools conn)))

(defn- tool-rows
  "`conn`'s catalog in wire shape. Reads the conn's CACHED listing, so asking for
   schemas twice in a turn costs one RPC, not two."
  [conn]
  (mapv (fn [t]
          {"name" (get t "name")
           "description" (get t "description")
           "input_schema" (get t "inputSchema")})
        (model-tools conn)))

(defn- identifier
  "`name` as a block types it after a server: each character that a Python
   identifier cannot have becomes `_`."
  [name]
  (str/replace (str name) #"[^A-Za-z0-9_]" "_"))

(defn- match-name
  "The name of `names` that `wanted` means: the same name, else the ONE name with
   the same `identifier`. Nil when no name fits, or more than one."
  [names wanted]
  (or (some #{wanted} names)
      (let [same (into [] (comp (filter #(= (identifier wanted) (identifier %))) (distinct)) names)]
        (when (= 1 (count same)) (first same)))))

(def ^:private engine-names
  "The sandbox names that the engine binds itself, with no extension."
  #{"apropos" "defs" "doc" "gather" "network_filter" "network_probe" "package_paths" "print"
    "council" "fold_session" "println" "project_root_path" "session" "vis_introspection"
    "vis_results" "vis_runtime" "wait"})

(def ^:private python-keywords
  "The words that Python does not let a block write as an attribute."
  #{"False" "None" "True" "and" "as" "assert" "async" "await" "break" "class" "continue" "def" "del"
    "elif" "else" "except" "finally" "for" "from" "global" "if" "import" "in" "is" "lambda"
    "nonlocal" "not" "or" "pass" "raise" "return" "try" "while" "with" "yield"})

(defn- attribute?
  "Whether a block can write `id` as an attribute of a handle."
  [id]
  (boolean (and (re-matches #"[A-Za-z][A-Za-z0-9_]*" id) (not (python-keywords id)))))

(defn- python-string
  [text]
  (json/write-json-str text :escape-slash false :escape-unicode false))

(defn- child-form
  "The Python expression for the child `name` of the handle `parent`: an attribute
   when the `identifier` of the name can be one, else an item with the exact name.
   A name of `reserved` is an item too."
  ([parent name] (child-form parent name #{}))
  ([parent name reserved]
   (let [id (identifier name)]
     (if (and (attribute? id) (not (reserved id)))
       (str parent "." id)
       (str parent "[" (python-string (str name)) "]")))))

(defonce ^:private reserved-server-names (atom #{}))

(defn install-reserved-server-names!
  "Set the names that boot wiring reserves for the guest."
  [names]
  (reset! reserved-server-names (set names)))

(defn- sandbox-names
  "The sandbox names that Vis has: those that the engine binds itself, then for
   each registered extension its alias, its symbols, its shim globals and its shim
   modules."
  []
  (let [snake (comp extension/sym->py-name name)]
    (into (into engine-names @reserved-server-names)
          (mapcat (fn [ext]
                    (let [alias (some-> (extension/ext-alias-symbol ext)
                                        snake)
                          symbols (keep #(some-> (:ext.symbol/symbol %)
                                                 snake)
                                        (extension/ext-symbols ext))]

                      (concat symbols
                              (when alias (cons alias (map #(str alias "_" %) symbols)))
                              (mapcat #(concat (:shim/imports %) (:shim/globals %))
                                      (extension/ext-sandbox-shims ext))))))
          (extension/registered-extensions))))

(defn- snake
  "The canonical name `server` with `_` for each `-`."
  [server]
  (str/replace (str server) "-" "_"))

(defn- bare-name
  "The `snake` name of `server` as the sandbox name of its handle. Nil when it is
   not an identifier, when Python or one of `taken` has that name, and when it is
   the `mcp_` name of a server that has no bare name."
  [server taken]
  (let [id
        (snake server)

        [_ inner]
        (re-matches #"mcp_(.+)" id)]

    (when (and (re-matches #"[a-z][a-z0-9_]*" id)
               (not (taken id))
               (or (nil? inner) (bare-name inner taken)))
      id)))

(defn- guest-name
  "What a block types for `server`, always an identifier: its `bare-name`, else
   its `snake` name after `mcp_`. No two servers get one name."
  ([server] (guest-name server (sandbox-names)))
  ([server taken] (or (bare-name server taken) (str "mcp_" (snake server)))))

(defn- handle
  "The `doc` handle of `server`, or of its tool or its prompt that `names` gives:
   what a block types, with an identifier for each name."
  [taken server & names]
  (str/join "." (cons (guest-name server taken) (map identifier names))))

(defn- arguments-form
  "The arguments of a call as a block writes them: each name of `required` with a
   placeholder, or `**arguments` when the call has only optional ones."
  [required optional?]
  (cond (and (seq required) (every? #(attribute? (str %)) required))
        (str "(" (str/join ", " (map #(str % "=...") required)) ")")
        (or (seq required) optional?) "(**arguments)"
        :else "()"))

(defn- described
  "The first line of an entry: its call, then what the server says about it."
  [call about description]
  (str "`" call "` - " (or description about) (when description (str "\n\n" about))))

(defn- tool-entry
  "The tool `t` of `server` as a `doc-corpus` entry, or nil for a tool with no
   name. `taken` is the names that the sandbox has."
  [taken server t]
  (when-let [nm (not-empty (str (get t "name")))]
    (let [schema (get t "inputSchema")
          call (str "await "
                    (child-form (guest-name server taken) nm #{"prompts"})
                    (arguments-form (get schema "required") (seq (get schema "properties"))))
          ;; The server's own words open the row, after the call form, so
          ;; `apropos` finds the tool by what it does.
          description (not-empty (str/trim (str (get t "description"))))]

      {:name (handle taken server nm)
       :kind "tool"
       :call call
       :text (str (described call (str "MCP tool `" nm "` on server `" server "`.") description)
                  ;; JSON, as the server gave it: a block reads no EDN.
                  (when schema (str "\n\nInput schema: " (json/write-json-str schema))))})))

(defn- prompt-entry
  "The prompt `prompt` of `server` as a `doc-corpus` entry, or nil for a prompt
   with no name. `body` is the text of its messages, when the caller has it.
   `taken` is the names that the sandbox has."
  ([taken server prompt] (prompt-entry taken server prompt nil))
  ([taken server prompt body]
   (when-let [nm (not-empty (str (get prompt "name")))]
     (let [arguments (get prompt "arguments")
           call (str "await "
                     (child-form (str (guest-name server taken) ".prompts") nm)
                     (arguments-form (keep #(when (get % "required") (get % "name")) arguments)
                                     (seq arguments)))
           description (some #(not-empty (str/trim (str (get prompt %)))) ["description" "title"])]

       {:name (handle taken server "prompts" nm)
        :kind "prompt"
        :call call
        :text (str (described call (str "MCP prompt `" nm "` on server `" server "`.") description)
                   (when (seq arguments)
                     (str "\n\nArguments:\n"
                          (str/join "\n"
                                    (map (fn [a]
                                           (str "- `"
                                                (get a "name")
                                                "`"
                                                (when (get a "required") " (required)")
                                                (when-let [d (not-empty (str (get a
                                                                                  "description")))]
                                                  (str ": " d))))
                                         arguments))))
                   (when (seq (str body)) (str "\n\n" body)))}))))

(defn- skill-name
  "The name of the skill entry `skill`: the `name` of its frontmatter."
  [skill]
  (not-empty (str/trim (str (get-in skill ["frontmatter" "name"])))))

(defn- skill-files
  "The files of the skill entry `skill` other than its `SKILL.md`, each with the
   path in the skill directory: `[[path size] ...]`. Empty for `dynamic`."
  [skill]
  (let [root (str/replace (str (get skill "uri")) #"/SKILL\.md$" "")]
    (keep (fn [file]
            (let [uri (str (get file "uri"))]
              (when (and (not= uri (get skill "uri")) (str/starts-with? uri (str root "/")))
                [(subs uri (inc (count root))) (get file "size")])))
          (when (sequential? (get skill "resources")) (get skill "resources")))))

(defn- skill-entry
  "The skill entry `skill` of `server` as a `doc-corpus` entry, or nil for a skill
   with no name. `body` is its verified `SKILL.md`, when the caller has it: then
   the entry also lists the other files of the skill. `taken` is the names that
   the sandbox has."
  ([taken server skill] (skill-entry taken server skill nil))
  ([taken server skill body]
   (when-let [nm (skill-name skill)]
     (let [id (handle taken server "skills" nm)
           call (str "doc(" (python-string id) ")")
           description (not-empty (str/trim (str (get-in skill ["frontmatter" "description"]))))
           files (skill-files skill)]
       {:name id
        :kind "skill"
        :call call
        :text (str (described call (str "MCP skill `" nm "` on server `" server "`.") description)
                   (when (seq (str body)) (str "\n\n" body))
                   (when (and (seq (str body)) (seq files))
                     (str "\n\nFiles, each at `doc(\"" id "/<path>\")`:\n"
                          (str/join "\n" (map (fn [[path size]] (str "- `" path "` (" size " bytes)")) files)))))}))))

(defn- server-status
  "The status word of `server` as `session-id` sees it, with its `conn` or nil:
   `connected`, `killed`, `needs_auth`, `unhealthy` or `disconnected`."
  [session-id server spec conn]
  (let [session? (some? (session-spec-of session-id server))]
    (cond (and conn (mcp/alive? conn)) "connected"
          (and (not session?) (killed? server)) "killed"
          (needs-auth? session-id server) "needs_auth"
          (failed-connect? (if session? [session-id server] server) spec) "unhealthy"
          :else "disconnected")))

(defn- named-rows
  "One line for each row of a server list: its name and the first line of its
   description."
  [rows]
  (str/join "\n"
            (keep (fn [row]
                    (when-let [nm (not-empty (str (get row "name")))]
                      (let [about (doc-corpus/gist (str (get row "description")) 120)]
                        (str "- `" nm "`" (when (seq about) (str " - " about))))))
                  rows)))

(defn- server-entry
  "`server` as a `doc-corpus` entry: its `status`, and the names of the `tools`,
   `prompts` and `skills` that the caller has. `resources?` says that it gives
   resources. `taken` is the names that the sandbox has."
  [taken server status tools prompts skills resources?]
  (let [mine (guest-name server taken)]
    {:name (handle taken server)
     :kind "module"
     :call (str "await " mine ".<tool>(**arguments)")
     :text (str "MCP server `"
                server
                "`: "
                status
                (if (or (seq tools) (seq prompts))
                  (str ", " (count tools) " tools, " (count prompts) " prompts.")
                  ".")
                (if (= "connected" status)
                  (str " `doc(" mine ".<tool>)` prints the input schema of one tool.")
                  (str " `await " mine "()` gives the cause when it cannot connect."))
                (when (seq tools) (str "\n\nTools:\n" (named-rows tools)))
                (when (seq prompts)
                  (str "\n\nPrompts, each at `" mine ".prompts.<name>`:\n" (named-rows prompts)))
                (when (seq skills)
                  (str "\n\nSkills, each at `doc(\"" mine ".skills.<name>\")`:\n"
                       (named-rows (map (fn [s]
                                          {"name" (skill-name s)
                                           "description" (get-in s ["frontmatter" "description"])})
                                        skills))))
                (when resources?
                  "\n\nResources: `list_attachments()` lists them, with `source` \"mcp\"."))}))

(defn- cached-list
  "The rows of the list request `method` that `conn` keeps, or nil. Never an RPC."
  [conn method]
  (some-> (:lists conn)
          deref
          (get method)))

(defn- connect-idle!
  "Connect each server of `servers` that `session-id` sees as `disconnected`, all
   at one time. So the first `apropos` of a session has the tools of a server
   that no reconcile connected yet. A server that does not connect becomes
   `unhealthy`, and the next search leaves it alone."
  [session-id servers]
  (->> servers
       (filterv (fn [[server spec]]
                  (= "disconnected"
                     (server-status session-id server spec (conn-of session-id server)))))
       (mapv (fn [[server _]]
               (future (try (ensure-connected! session-id server) (catch Throwable _ nil)))))
       (run! deref)))

(defn- doc-corpus-entries
  "Every VISIBLE MCP server, each of its tools and each of its prompts as a
   `doc-corpus` entry, under the handle that a block types: `linear`,
   `linear.save_issue` and `linear.prompts.<name>`. So `apropos(\"jira\")`
   reaches a server-supplied description — the only place that text survives now
   that `mcp__call` carries no schema.

   Reads the lists that a connection keeps from its connect: a connected server
   costs no RPC. `connect-idle!` connects a server that nobody tried."
  []
  (let [sid
        (:session-id extension/*current-environment*)

        servers
        (visible-servers sid)

        taken
        (sandbox-names)]

    (connect-idle! sid servers)
    (into []
          (mapcat
            (fn [[server spec]]
              (let [conn
                    (conn-of sid server)

                    tools
                    (some->> (some-> (:tools conn)
                                     deref)
                             (filterv apps/model-visible?))

                    prompts
                    (cached-list conn "prompts/list")

                    skills
                    (cached-list conn "skills/list")]

                (concat [(server-entry taken
                                       server
                                       (server-status sid server spec conn)
                                       tools
                                       prompts
                                       skills
                                       (contains? (:server-capabilities conn) "resources"))]
                        (keep #(tool-entry taken server %) tools)
                        (keep #(prompt-entry taken server %) prompts)
                        (keep #(skill-entry taken server %) skills)))))
          servers)))

(doc-corpus/register-source! :mcp-tools #'doc-corpus-entries)

(defn- missing-scope
  "The scope that `server` asked for when it refused `t` with HTTP 403 and an
   `insufficient_scope` challenge, or nil. Empty when the challenge names none."
  [session-id server ^Throwable t]
  (when (and (= :mcp/http-error (:type (ex-data t))) (= 403 (:status (ex-data t))))
    (let [challenge (some-> ^clojure.lang.IDeref
                            (:www-auth-atom (get (visible-servers session-id) server))
                            deref)]
      (when (= "insufficient_scope" (mcp-oauth/challenge-param challenge "error"))
        (or (mcp-oauth/challenge-param challenge "scope") "")))))

(defn- call-failed-err
  "Turn anything thrown below this point into a typed refusal. A tool call
   crosses a process boundary or a network, so it fails in ways no argument check
   predicts: a token that expired mid-turn, a server that died between the
   catalog and the call, a payload the peer rejects. None of it may escape as a
   raw exception - a throwing extension ends the turn, while an error envelope
   leaves the model free to fix its arguments or the user free to sign in."
  [env server tool ^Throwable t]
  (let [scope (missing-scope (:session-id env) server t)]
    (cond (= :mcp/oauth-required (:type (ex-data t)))
          (err :mcp/call (str "MCP server '"
                              server
                              "' is not authorized - its OAuth token is missing or expired.")
               :server server
               :hint (authorize-hint server))
          ;; A new sign-in asks for the scope of this challenge.
          scope (err :mcp/call (str "MCP server '"
                                    server
                                    "' refused the call: the sign-in does not grant "
                                    (if (seq scope) (str "the scope '" scope "'") "enough access")
                                    ". Sign in again.")
                     :server server
                     :tool (when (string? tool) tool)
                     :hint (authorize-hint server))
          :else (err :mcp/call (str "MCP call to '" server
                                    "'" (when (string? tool) (str " tool '" tool "'"))
                                    " failed: " (or (ex-message t) (str t)))
                     :server server
                     :tool (when (string? tool) tool)
                     :hint (str "`doc("
                                (guest-name server)
                                ")` prints the tools of the server"
                                (when-not (needs-auth? (:session-id env) server)
                                  ", and `session[\"env\"][\"mcp\"]` has its status")
                                ".")))))

(defn- roots-of
  "The roots of the session of `env` for an MCP server: the workspace root, then
   each filesystem root that a search covers. Each is a `file` URI with the name
   of its directory."
  [env]
  (into []
        (comp (keep identity)
              (distinct)
              (map (fn [root]
                     (let [directory (io/file root)]
                       {"uri" (str/replace (str (.toUri (.toPath directory))) #"(?<=[^/])/$" "")
                        "name" (.getName directory)}))))
        (cons (workspace/workspace-root env)
              (keep #(when-not (:no-search? %) (:root %)) (workspace/env-filesystem-roots env)))))

(defn- call-answers
  "The answers of a request of `env` on `conn` to the inputs that `server` can ask
   for: the person of the session answers an elicitation and allows a sampling
   request, and the roots are those of the session."
  [env server conn]
  (let [sid
        (:session-id env)

        spec
        (:spec conn)]

    {:asker sid
     :on-elicitation (when sid #(elicitation/ask! sid server %))
     :on-sampling (when (and sid (:sampling? spec)) #(sampling/ask! sid server %))
     :roots (when (:roots? spec) (roots-of env))}))

(defn- with-current-era
  "The value of `(f conn)`. A server can change its era or lose its session after
   the connect: then it refuses the request itself (`mcp/stale-era?`), and the
   request did not run. The pool connects again, which finds the era again, and
   a read runs one more time on a connection of the other era or of a new
   session. A tool call is not sent again."
  [session-id server conn f]
  (try (f conn)
       (catch clojure.lang.ExceptionInfo failure
         (when-not (mcp/stale-era? conn failure) (throw failure))
         (disconnect! session-id server)
         (when (::no-repeat (ex-data failure)) (throw failure))
         (let [fresh (ensure-connected! session-id server)]
           (if (and fresh
                    (or (not= (boolean (:modern? conn)) (boolean (:modern? fresh)))
                        (and (not (:modern? conn)) (= 404 (:status (ex-data failure))))))
             (f fresh)
             (throw failure))))))

(defn- call-once
  "Send a tool call. A stale connection is no proof that the tool did not run."
  [conn tool args timeout opts]
  (try (mcp/call-tool conn tool args timeout opts)
       (catch Throwable e
         (let [type (:type (ex-data e))]
           (if (or (cancellation/cancellation? e)
                   (and (not (mcp/stale-era? conn e))
                         (contains? #{:mcp/rpc-error :mcp/oauth-required :mcp/task-cancelled} type)))
             (throw e)
             (throw (ex-info (str (or (ex-message e) "MCP call failed")
                                  ". The tool might have run. Do not repeat the call.")
                             (assoc (ex-data e) ::no-repeat true) e)))))))

(def ^:private mcp-methods
  "The MCP requests that `mcp_call` sends when its `tool` names one, each with the
   capability that the server must have."
  (array-map "resources/list" "resources"
             "resources/templates/list" "resources"
             "resources/read" "resources"
             "prompts/list" "prompts"
             "prompts/get" "prompts"))

(defn- methods-of
  "The methods of `mcp-methods` that the server of `conn` has."
  [conn]
  (filterv #(contains? (:server-capabilities conn) (mcp-methods %)) (keys mcp-methods)))

(defn- prompt-named
  "`params` of `prompts/get` with the exact name of the prompt that its name
   means. Only the list that `conn` keeps decides: without a list, no change."
  [conn params]
  (if-let [named (match-name (map #(get % "name") (cached-list conn "prompts/list"))
                             (get params "name"))]
    (assoc params "name" named)
    params))

(defn- method-result
  "The answer of `mcp_call` for the MCP request `method` with the params `args`:
   the result of the server under its own keys, one page for a list."
  [env server conn method args & [exact?]]
  (if (some #{method} (methods-of conn))
    (ok :mcp/call
        (merge {"server" server "method" method}
               (dissoc (mcp/request conn
                                    method
                                    (cond->> (if (map? args) args {})
                                      (and (not exact?) (= "prompts/get" method))
                                      (prompt-named conn))
                                    (or (:timeout-ms conn) mcp/default-timeout-ms)
                                    (call-answers env server conn))
                 "_meta"
                 "resultType")))
    (err :mcp/call (str "MCP server '" server "' has no " (mcp-methods method) ".")
         :server server
         :hint (str "`doc(" (guest-name server) ")` prints what this server has."))))

(defn- open-app!
  "Host the MCP App of `tool` after the agent called it with `args` and got
   `result`: read the view resource on `conn` and record the app envelope as a
   user attachment of the running block. Gives `{\"resource_uri\" uri
   \"attachment_id\" id}`, the URI with `\"error\"` when the view cannot open, or
   nil for a tool without a view and for a call outside a block. A view that
   fails never fails the call: the tool already ran."
  [env server conn tool args result]
  (when-let [uri (apps/resource-uri tool)]
    (when (and mpl-capture/*attachment-sink* (not (.isInterrupted (Thread/currentThread))))
      (try (let [read
                 (mcp/request conn
                              "resources/read"
                              {"uri" uri}
                              (or (:timeout-ms conn) mcp/default-timeout-ms)
                              (call-answers env server conn))

                 bytes
                 (.getBytes ^String (json/write-json-str
                                      (apps/envelope {:server server
                                                      :tool tool
                                                      :arguments args
                                                      :result result
                                                      :view (apps/view-resource uri read)
                                                      :call-id (str (random-uuid))}))
                            StandardCharsets/UTF_8)

                 _ (when (.isInterrupted (Thread/currentThread)) (throw (InterruptedException.)))

                 recorded
                 (mpl-capture/record-attachment!
                   {:kind "file"
                    :media-type apps/envelope-media-type
                    :base64 (.encodeToString (Base64/getEncoder) bytes)
                    :size (alength bytes)
                    :filename (str (identifier server) "-" (identifier (get tool "name")) ".mcp-app.json")
                    :audience "user"
                    :label (or (not-empty (str (get tool "title"))) (get tool "name"))})]

             {"resource_uri" uri "attachment_id" (:id recorded)})
           (catch Throwable t
             ;; The tool reply already won. An interrupt can only stop the view.
             (when-not (cancellation/preserve-interrupt! t)
               (tel/log! {:level :warn :id ::app-open-failed :data {:server server :uri uri} :error t})
               {"resource_uri" uri "error" (ex-message t)}))))))

(defn app-request
  "Send the MCP request `method` with `params` of a hosted view to its own server
   `server`, as session `sid` sees it in `db`, and give the raw MCP result. A view reaches
   only its own server, only the requests of [[apps/app-method?]], and only the
   tools that list \"app\". A refusal throws an ex-info with an HTTP `:status`."
  [db sid server method params]
  (when-not (apps/app-method? method)
    (throw (ex-info (str "An MCP App cannot send " (wire/json-str method) " through Vis.")
                    {:type :mcp-app/forbidden :status 403})))
  ;; Scoped definitions are read from the bound session environment.
  (binding [extension/*current-environment* {:session-id sid :db-info db}]
    (let [env extension/*current-environment*
          params (if (map? params) params {})
          conn (when (scoped/resource-enabled? env :mcp server) (ensure-connected! sid server))]

      (when-not conn
        (throw (ex-info (str "MCP server '" server "' is not available.")
                        {:type :mcp/unavailable :status 503})))
      (with-current-era
        sid
        server
        conn
        (fn [conn]
          (let [timeout (or (:timeout-ms conn) mcp/default-timeout-ms)]
            (case method
              "tools/call"
              (let [tool (get params "name")]
                (when-let [why (apps/refuse-app-call (mcp/list-tools conn) tool)]
                  (throw (ex-info why {:type :mcp-app/forbidden :status 403})))
                (call-once conn
                           tool
                           (let [a (get params "arguments")]
                             (if (map? a) a {}))
                           timeout
                           (call-answers env server conn)))

              "tools/list"
              {"tools" (filterv apps/app-callable? (mcp/list-tools conn))}

              (mcp/request conn method params timeout (call-answers env server conn)))))))))

(declare handle-arguments)

(defn- mcp-call-impl
  "The whole model-facing surface. `server` alone answers with that server's tools,
   descriptions and input schemas; `server` + `tool` invokes. A `tool` that names
   an MCP request of `mcp-methods` sends that request: resources and prompts.
   There is no inventory verb: each visible server rides in ctx under `env.mcp`
   with its status, so a call only has to name the server.

   Every failure leaves here as an error envelope, never as a throw: connecting,
   listing and calling all reach a remote peer."
  ([env server] (mcp-call-impl env server nil nil))
  ([env server tool] (mcp-call-impl env server tool nil))
  ([env requested tool args] (mcp-call-impl env requested tool args nil))
  ([env requested tool args kwargs]
   (let [server
         (or (canonical-name requested) requested)

         mcp-task?
         (and task/*task* (= :mcp (:kind (apply task/state task/*task*))))

         exact?
         (some? kwargs)

         prompt?
         (and exact? (vector? tool) (= 2 (count tool)) (= "prompt" (first tool)))

         tool
         (if prompt? (second tool) tool)]

     (try
       (when (and exact? (not (and (vector? args) (map? kwargs) (string? tool) (seq tool))))
         (throw (ex-info "Give an exact MCP name, a list of arguments, and an options map."
                         {:type :mcp/arguments})))
       (if-let [conn (when (scoped/resource-enabled? env :mcp server)
                       (ensure-connected! (:session-id env) server))]
         (with-current-era
           (:session-id env)
           server
           conn
           (fn [conn]
             (let [rows (tool-rows conn)
                   names (map #(get % "name") rows)
                   ;; The name as a block types it after the server also finds the tool.
                   ;; An MCP request keeps its name for a tool with that exact name.
                   named (when (string? tool)
                           (if (or exact? (contains? mcp-methods tool))
                             (some #{tool} names)
                             (match-name names tool)))
                   row (when named (first (filter #(= named (get % "name")) rows)))
                   tool (or named tool)
                   methods (methods-of conn)]

               (cond
                 prompt? (let [arguments (handle-arguments tool args kwargs)
                               prompts (cached-list conn "prompts/list")]

                           (if (and (some? prompts) (not-any? #(= tool (get % "name")) prompts))
                             (err :mcp/call
                                  (str "MCP server '" server "' exposes no prompt '" tool "'.")
                                  :server server)
                             (method-result env
                                            server
                                            conn
                                            "prompts/get"
                                            (cond-> {"name" tool}
                                              (seq arguments)
                                              (assoc "arguments" arguments))
                                            true)))
                 ;; No tool named - or an args map drifted into its slot. Answer with the
                 ;; catalog rather than guessing at a call: this IS the schema lookup.
                 (or (not (string? tool)) (str/blank? tool)) (ok :mcp/call
                                                                 (cond-> {"server" server
                                                                          "tools" rows}
                                                                   (seq methods)
                                                                   (assoc "methods" methods)))
                 ;; A tool of the server wins over a request of the same name.
                 (and (not exact?) (nil? row) (contains? mcp-methods tool))
                 (method-result env server conn tool args)
                 ;; A tool that an MCP App keeps for its view only.
                 (some #(and (= tool (get % "name")) (not (apps/model-visible? %)))
                       (mcp/list-tools conn))
                 (err
                   :mcp/call
                   (str "MCP server '" server "' keeps the tool '" tool "' for its app view only.")
                   :server server)
                 ;; Unknown name, judged only against a catalog we actually have: a
                 ;; momentarily empty listing must never refuse a real call.
                 (and (or exact? (seq rows)) (nil? row))
                 (err :mcp/call (str "MCP server '" server "' exposes no tool '" tool "'.")
                      :server server
                      :tools (mapv #(get % "name") rows)
                      :hint (let [mine (guest-name server)]
                              (str "`doc("
                                   mine
                                   ")` lists the tools, and `doc("
                                   mine
                                   ".<tool>)` prints the input schema of one.")))
                 :else
                 (let [args (if exact? (handle-arguments tool args kwargs) (if (map? args) args {}))
                       app-tool (first (filter #(= tool (get % "name")) (mcp/list-tools conn)))
                       r (call-once conn
                                    tool
                                    args
                                    (or (:timeout-ms conn) mcp/default-timeout-ms)
                                    ;; The server can ask the person of this session.
                                    (call-answers env server conn))
                       is-error (boolean (get r "isError"))
                       app (open-app! env server conn app-tool args r)]

                   (ok :mcp/call
                       (cond-> {"server" server
                                "tool" tool
                                "content" (get r "content")
                                "is_error" is-error}
                         ;; The person sees the view of an MCP App in the session.
                         app
                         (assoc "app" app)

                         ;; The typed result of a tool with an output schema.
                         (contains? r "structuredContent")
                         (assoc "structured_content" (get r "structuredContent"))

                         ;; A refused call is nearly always an argument mismatch, and the
                         ;; schema is already cached: ship it WITH the refusal so the retry
                         ;; costs no extra round trip.
                         (and is-error row)
                         (assoc "input_schema" (get row "input_schema")))))))))
         (if (and mcp-task? (.isInterrupted (Thread/currentThread)))
           (throw (InterruptedException.))
           (unavailable-err env server)))
       (catch Throwable t
         (if (and mcp-task? (cancellation/preserve-interrupt! t))
           (throw (ex-info "MCP Task cancelled." {:vis/task-cancelled true} t))
           (call-failed-err env server tool t)))))))

;; Public vars retain developer examples and fallback docs. Native symbols
;; below own compact model-facing semantics and exact schemas. The wire name
;; has two underscores; the sandbox binds the verb under a private name.

(def
  ^{:doc
    "Invoke `tool` on configured MCP server `server` with `args` matching its input schema (omit or {} for none): {\"server\": S, \"tool\": S, \"content\": [<MCP content blocks>], \"is_error\": bool}; text is at content[i][\"text\"], a tool with an output schema adds \"structured_content\", a tool with an MCP App view adds \"app\": {\"resource_uri\": S, \"attachment_id\": S} (the person sees the view in the session), and a refused call carries \"input_schema\" back with it. Called with `server` alone it lists that server's catalog instead: {\"server\": S, \"tools\": [{\"name\": S, \"description\": S, \"input_schema\": <JSON schema dict>}], \"methods\": [S]}; \"methods\" is there only for a server with resources or prompts. A `tool` that names one of these MCP requests sends it: `resources/list`, `resources/templates/list`, `resources/read` with {\"uri\": S}, `prompts/list`, `prompts/get` with {\"name\": S, \"arguments\": {...}}. The answer is {\"server\": S, \"method\": S} plus the keys of the MCP result; a list gives one page, and its \"nextCursor\" goes back as {\"cursor\": S}. Server names and status ride in ctx under env.mcp; the gateway connects and heals every enabled server on its own clock, so there is no connect/disconnect verb. Config: ~/.vis/state.yml :mcp :servers."
    :arglists '([server] [server tool] [server tool args])}
  mcp-call
  mcp-call-impl)

;; `doc` for one handle, and the resources as attachments

(defn- content-text
  "One content of a prompt message as text."
  [content]
  (cond (sequential? content) (str/join "\n\n" (map content-text content))
        (= "text" (get content "type")) (str (get content "text"))
        (get-in content ["resource" "text"]) (str (get-in content ["resource" "text"]))
        :else (str "["
                   (str/join " "
                             (remove str/blank?
                               [(str (get content "type"))
                                (str (or (get content "mimeType")
                                         (get-in content ["resource" "uri"])))]))
                   "]")))

(defn- prompt-body
  "The messages of `prompt` as text, each with its role, when the prompt needs no
   argument. A refusal of the server gives its message instead."
  [conn prompt]
  (when-not (some #(get % "required") (get prompt "arguments"))
    (try (when-let [messages (seq (get (mcp/request conn "prompts/get" {"name" (get prompt "name")})
                                       "messages"))]
           (str "Messages:\n\n"
                (str/join "\n\n"
                          (map #(str "**" (get % "role") "**: " (content-text (get % "content")))
                               messages))))
         (catch Throwable failure (str "The server gave no messages: " (ex-message failure))))))

(defn- handle-parts
  "`[name rest bare?]` of the handle `target`: a bare name with what follows its
   first `.`, or one of the older forms, `mcp.<server>` with what follows its next
   `.` and `<server>/<tool>`. A skill file, `<server>.skills.<name>/<path>`, is a
   bare name. Nil for any other text."
  [target]
  (let [target (str/trim (str target))]
    (or (when-let [[_ server rest] (re-matches #"mcp\.([^.\s]+)(?:\.(.+))?" target)]
          [server rest false])
        ;; A skill file has a `/` in its path, but it is no `<server>/<tool>`.
        (when-let [[_ server rest] (re-matches #"([a-z][a-z0-9_]*)\.(skills\.[^/\s]+/.+)" target)]
          [server rest true])
        (when-let [[_ server tool] (re-matches #"([^/\s]+)/(.+)" target)]
          [server tool false])
        (when-let [[_ server rest] (re-matches #"([a-z][a-z0-9_]*)(?:\.(.+))?" target)]
          [server rest true]))))

(defn- doc-entry
  "The `doc-corpus` entry of the handle `target`, for `doc` only: a server, one of
   its tools or one of its prompts. It connects the server and reads its lists
   when that is necessary, so `doc` has a page before the first call. A prompt
   that needs no argument comes with its messages. A name that the server does
   not have gives the page of the server. Nil for a handle of no visible server:
   a bare name is the `guest-name` of its server, so `doc(\"time\")` is the
   module of Python."
  [target]
  (when-let [[typed rest bare?] (handle-parts target)]
    (let [sid (:session-id extension/*current-environment*)
          visible (visible-servers sid)
          taken (when (seq visible) (sandbox-names))
          server (if bare?
                   (some #(when (= typed (guest-name % taken)) %) (keys visible))
                   (canonical-name typed))
          spec (get visible server)
          down (fn [note]
                 (cond-> (server-entry taken
                                       server
                                       (server-status sid server spec (conn-of sid server))
                                       nil
                                       nil
                                       nil
                                       false)
                   note
                   (update :text str "\n\n" note)))]

      (when spec
        (try
          (if-let [conn (ensure-connected! sid server)]
            (with-current-era
              sid
              server
              conn
              (fn [conn]
                (let [tools (model-tools conn)
                      capabilities (:server-capabilities conn)
                      prompts (when (contains? capabilities "prompts")
                                (mcp/list-all conn "prompts/list"))
                      skills (when (mcp/skills? conn) (mcp/list-all conn "skills/list"))
                      page (fn [note]
                             (cond-> (server-entry taken
                                                   server
                                                   "connected"
                                                   tools
                                                   prompts
                                                   skills
                                                   (contains? capabilities "resources"))
                               note
                               (update :text #(str note "\n\n" %))))
                      found (fn [rows nm]
                              (when-let [named (match-name (map #(get % "name") rows) nm)]
                                (first (filter #(= named (get % "name")) rows))))
                      prompt-name (second (re-matches #"prompts\.(.+)" (str rest)))
                      [_ skill-typed path] (re-matches #"skills\.([^/]+)(?:/(.+))?" (str rest))
                      skill (when-let [named (match-name (keep skill-name skills) skill-typed)]
                              (first (filter #(= named (skill-name %)) skills)))
                      ;; A skill file that fails its checks gives the server page
                      ;; with the cause, never the content.
                      verified (fn [entry]
                                 (try (entry)
                                      (catch clojure.lang.ExceptionInfo e
                                        (if (= :mcp/skill-verification (:type (ex-data e)))
                                          (page (ex-message e))
                                          (throw e)))))]

                  (cond (or (nil? rest) (= "prompts" rest) (= "skills" rest)) (page nil)
                        (and skill-typed (nil? skill))
                        (page (str "MCP server `" server "` has no skill `" skill-typed "`."))
                        path
                        (verified
                          #(let [uri (str (str/replace (str (get skill "uri")) #"/SKILL\.md$" "") "/" path)
                                 {:keys [text size mime-type]} (mcp/read-skill-file conn skill uri)]
                             {:name (str (handle taken server "skills" (skill-name skill)) "/" path)
                              :kind "doc"
                              :text (or text
                                        (str "Binary file, " size " bytes"
                                             (when mime-type (str ", " mime-type)) "."))}))
                        skill
                        (verified #(skill-entry taken
                                                server
                                                skill
                                                (:text (mcp/read-skill-file conn skill (get skill "uri")))))
                        prompt-name
                        (if-let [prompt (found prompts prompt-name)]
                          (prompt-entry taken server prompt (prompt-body conn prompt))
                          (page (str "MCP server `" server "` has no prompt `" prompt-name "`.")))
                        :else (if-let [tool (found tools rest)]
                                (tool-entry taken server tool)
                                (page (str "MCP server `" server "` has no tool `" rest "`.")))))))
            (down nil))
          (catch Throwable failure
            (down (str "The server gave no answer: " (ex-message failure)))))))))

(doc-corpus/register-resolver! :mcp #'doc-entry)

(defn- warm-catalog
  "Read the session's authorized catalog without connecting or listing. An empty
   catalog is known; nil means discovery has not run or the server changed it.

   `:revision` is the READ value the rows came from, and keeps its identity until a
   new listing replaces it in the connection — which is what lets [[guest-catalog]]
   project the same rows once instead of once per block."
  [server kind]
  (let [sid (:session-id extension/*current-environment*)
        spec (get (visible-servers sid) server)]
    (when-not spec
      (throw (ex-info (str "MCP server '" server "' is not available.") {:type :mcp/unavailable})))
    (or (let [{:keys [conn] attached-spec :spec} (pooled-connection sid server)]
          (when (and (= spec attached-spec) (mcp/alive? conn))
            (if (= kind "prompt")
              (if (contains? (:server-capabilities conn) "prompts")
                (let [rows (cached-list conn "prompts/list")]
                  {:rows rows :revision rows})
                {:rows [] :revision ::none})
              (when-some [listed (some-> (:tools conn) deref)]
                {:rows (filterv apps/model-visible? listed) :revision listed}))))
        (throw (ex-info (str "MCP discovery required for server '" server
                             "'. Call doc(" (python-string (guest-name server)) ") first.")
                        {:type :mcp/discovery-required})))))

(defn- catalog-parameters
  "The schema rows of one tool or prompt. The shim makes Python types from these."
  [row kind]
  (if (= kind "prompt")
    {"parameters" (mapv (fn [argument]
                          {"name" (get argument "name")
                           "schema" {"type" "string"}
                           "required" (boolean (get argument "required"))})
                        (get row "arguments"))
     "defs" {}}
    (let [required (set (get-in row ["inputSchema" "required"]))]
      {"parameters" (mapv (fn [[nm property]]
                            {"name" nm
                             "schema" (if (map? property) property {})
                             "required" (contains? required nm)})
                          (get-in row ["inputSchema" "properties"]))
       "defs" (merge (get-in row ["inputSchema" "definitions"])
                     (get-in row ["inputSchema" "$defs"]))})))

(defn- catalog-descriptor
  [kind rows]
  (let [signatures
        (into {}
              (map (fn [row]
                     [(get row "name") (catalog-parameters row kind)]))
              rows)

        candidates
        (group-by identifier (keys signatures))]

    {"attributes" (into (sorted-map)
                        (keep (fn [[alias names]]
                                (when (and (attribute? alias)
                                           (not (and (= kind "tool") (= "prompts" alias))))
                                  (when-let [exact (or (when (contains? signatures alias) alias)
                                                       (when (= 1 (count names)) (first names)))]
                                    [alias exact]))))
                        candidates)
     "signatures" signatures}))

(defonce ^:private catalog-cache
  ;; `{[server kind] descriptor}`. The descriptor is a pure projection of the rows the
  ;; connection already holds, and a block asks for it again on EVERY turn — so the
  ;; signatures, alias groups and sorted attribute map were rebuilt per block from
  ;; lists that had not changed. The key carries the connection's own listing as its
  ;; revision, so a re-listed server (a tool added, a description edited, a member
  ;; removed) projects again, while a block that changes nothing pays one lookup.
  ;; Authorization is untouched: `visible-servers` and the pool are read per call.
  (atom {}))

(defn guest-catalog
  "Read one authorized catalog from the gateway cache only."
  [server kind]
  (try (let [{:keys [rows revision]} (warm-catalog server kind)]
         (util/cached catalog-cache
                      64
                      [(:session-id extension/*current-environment*) server kind]
                      [revision]
                      #(catalog-descriptor kind rows)))
       (catch clojure.lang.ExceptionInfo e {"error" (ex-message e)})))

(defn guest-catalogs
  "Snapshot the authorized MCP handles for one guest block without contacting MCP servers.
   New members become visible at the next block. Calls recheck the selected target."
  [env]
  (binding [extension/*current-environment* env]
    (into {}
          (map (fn [server]
                 [server (into {} (map (fn [kind] [kind (guest-catalog server kind)])) ["tool" "prompt"])]))
          (keys (visible-servers (:session-id env))))))

(defn- handle-arguments
  "The one dict of arguments of a call of the handle `target`: one dict, keyword
   arguments, or both."
  [target args kwargs]
  (when (or (next args) (and (seq args) (not (map? (first args)))))
    (throw (ex-info (str target " takes keyword arguments, or one dict of arguments.")
                    {:type :mcp/arguments})))
  (into {} (concat (first args) kwargs)))

(defn- handle-call
  "`:argv` of `:ext.symbol/handles` of the verb. `target` is the name of a handle
   as a block types it: `linear`, `linear.get_issue`, `linear.prompts` or
   `linear.prompts.greet`. Gives the `(fn [args kwargs])` that makes the arguments
   of the verb, as the handle of the sandbox shim does. Nil when no visible server
   has that name."
  [target]
  (let [[typed rest bare?]
        (handle-parts target)

        visible
        (when bare? (visible-servers (:session-id extension/*current-environment*)))

        taken
        (when (seq visible) (sandbox-names))

        server
        (some #(when (= typed (guest-name % taken)) %) (keys visible))

        prompt
        (some->> rest
                 (re-matches #"prompts\.(.+)")
                 second)]

    (when server
      (fn [args kwargs]
        (let [arguments (handle-arguments target args kwargs)]
          (cond prompt [server "prompts/get"
                        (cond-> {"name" prompt}
                          (seq arguments)
                          (assoc "arguments" arguments))]
                (and rest (not= "prompts" rest)) [server rest arguments]
                (seq arguments) (throw (ex-info (str target " takes no arguments.")
                                                {:type :mcp/arguments}))
                rest [server "prompts/list"]
                :else [server]))))))

(defn- handle-names
  "`:names` of `:ext.symbol/handles` of the verb: what a block types for each
   server that Vis knows now. These are the servers of the current session or of
   each session, of the configuration of the project, and of each live session
   that added its own."
  []
  (let [taken
        (sandbox-names)

        project
        (keep canonical-name (keys (get-in (config/load-project-tiers-raw) ["mcp" "servers"])))]

    (map #(guest-name % taken)
         (distinct (concat (keys (visible-servers (:session-id extension/*current-environment*)))
                           project
                           (mapcat keys (vals @session-specs)))))))

(defn- hook-call
  "`:call` of `:ext.symbol/handles` of the verb: the call of a handle that the
   arguments `[server tool arguments]` of the verb make, which is what an op hook
   sees. `:name` is the handle as a block types it: `linear`, `linear.get_issue`,
   `linear.prompts` or `linear.prompts.greet`. An MCP request other than a prompt
   is a tool name, so `resources/read` is `linear.resources_read`. `:args` holds
   the one dict of arguments of the call, and `:argv` gives the arguments of the
   verb for the `:args` that the hooks give back. Nil when the session has no
   server with that name."
  [env [requested tool arguments kwargs :as original]]
  (let [server (or (canonical-name requested) requested)
        exact? (some? kwargs)
        exact-prompt? (and exact? (vector? tool) (= 2 (count tool)) (= "prompt" (first tool)))
        prompt (cond exact-prompt? (second tool)
                     (and (not exact?) (= "prompts/get" tool) (map? arguments))
                     (get arguments "name"))
        tool-name (when (and (string? tool) (not (str/blank? tool))) tool)]
    (when (contains? (visible-servers (:session-id env)) server)
      (let [given (cond exact? (handle-arguments tool arguments kwargs)
                        prompt (get arguments "arguments")
                        :else arguments)]
        {:name (str/join "."
                         (cons (guest-name server)
                               (cond prompt ["prompts" (identifier prompt)]
                                     (and (not exact?) (= "prompts/list" tool)) ["prompts"]
                                     tool-name [(identifier tool-name)])))
         :args [(or given {})]
         :argv (fn [[updated]]
                 (cond exact? (if (= updated given) original [server tool [] updated])
                       prompt [server tool
                               (cond-> (dissoc arguments "arguments")
                                 (seq updated) (assoc "arguments" updated))]
                       (= "prompts/list" tool) (cond-> [server tool] (seq updated) (conj updated))
                       tool-name [server tool updated]
                       :else [server]))}))))

(def ^:private resource-source
  "The `:source` of the attachment descriptor of an MCP resource."
  "mcp")

(defn- resource-descriptor
  "The attachment descriptor of `resource` of `server`, or nil without a URI. Its
   id is `mcp:<server>:<uri>`."
  [server resource]
  (when-let [uri (not-empty (str (get resource "uri")))]
    (cond-> {:id (str resource-source ":" server ":" uri)
             :source resource-source
             :server server
             :uri uri
             :filename (or (not-empty (str (get resource "name"))) uri)
             :version 1}
      (get resource "mimeType")
      (assoc :media-type (get resource "mimeType"))

      (get resource "size")
      (assoc :size (get resource "size"))

      (not-empty (str (get resource "description")))
      (assoc :description (get resource "description")))))

(defn- resource-servers
  "`[server conn]` for each server that the running session sees, that is
   connected and that gives resources, in name order."
  []
  (let [sid (:session-id extension/*current-environment*)]
    (into []
          (keep (fn [server]
                  (let [conn (conn-of sid server)]
                    (when (and conn
                               (mcp/alive? conn)
                               (contains? (:server-capabilities conn) "resources"))
                      [server conn]))))
          (sort (keys (visible-servers sid))))))

(defn- resource-descriptors
  "The resources of the connected servers as attachment descriptors. A server
   whose list fails gives no rows."
  []
  (into []
        (mapcat (fn [[server conn]]
                  (try
                    (into []
                          (keep #(resource-descriptor server %))
                          (mcp/list-all conn "resources/list"))
                    (catch Throwable e
                      (tel/log!
                        {:level :warn :id ::resources-list-failed :data {:server server} :error e})
                      nil))))
        (resource-servers)))

(defn- locate-resource
  "The descriptor of the id `mcp:<server>:<uri>` for a URI that the list of the
   server does not have, such as the URI of a resource template. Nil for any
   other target, and for a server with no resources."
  [target]
  (when-let [[_ server uri] (re-matches #"mcp:([^:]+):(.+)" (str target))]
    (when (some #(= server (first %)) (resource-servers))
      (resource-descriptor server {"uri" uri}))))

(defn- read-resource
  "The attachment of the resource descriptor `row`: the first content that
   `resources/read` gives, a text as its UTF-8 bytes."
  [row]
  (let [env
        extension/*current-environment*

        sid
        (:session-id env)

        server
        (:server row)

        conn
        (or (ensure-connected! sid server)
            (throw (ex-info (str "MCP server '" server "' is not connected.") {:server server})))

        result
        (with-current-era sid
                          server
                          conn
                          (fn [conn]
                            (mcp/request conn
                                         "resources/read"
                                         {"uri" (:uri row)}
                                         (or (:timeout-ms conn) mcp/default-timeout-ms)
                                         (call-answers env server conn))))

        content
        (or (first (get result "contents"))
            (throw (ex-info (str "MCP resource " (wire/json-str (:uri row)) " has no content.")
                            {:server server :uri (:uri row)})))

        blob
        (not-empty (str (get content "blob")))

        ^bytes data
        (if blob
          (.decode (Base64/getMimeDecoder) ^String blob)
          (.getBytes (str (get content "text")) StandardCharsets/UTF_8))]

    (assoc row
      :base64 (.encodeToString (Base64/getEncoder) data)
      :media-type (or (get content "mimeType")
                      (:media-type row)
                      (if blob "application/octet-stream" "text/plain"))
      :size (alength data))))

(shim-attach/register-outside-source!
  resource-source
  {:list #'resource-descriptors :locate #'locate-resource :read #'read-resource})

;; Symbols + ctx + extension

;; Tool NAMES use a `mcp__` (DOUBLE-underscore) prefix, never `mcp_`.
;; Anthropic's Claude-subscription OAuth endpoint reserves the
;; single-underscore `mcp_<x>` namespace for its own managed MCP-connector
;; tools; a CLIENT tool named `mcp_<x>` makes the whole request classify as a
;; third-party MCP integration and 400s. Do NOT revert to single underscore.
(def ^:private mcp-symbols
  [(extension/symbol
     #'mcp-call
     {:activity (presenter/for-tool :mcp__call)
      :symbol 'call
      ;; A block calls a server by its name. The handles of the shim call this.
      :binding '__vis_mcp_call__
      :task-kind :mcp
      :handles {:names handle-names :argv handle-call :call hook-call}
      :hidden? true
      :name "mcp__call"
      :result
      "String-keyed `{op,server,tool,content,is_error,structured_content?,input_schema?,app?}`. The text of each content block is at `block[\"text\"]`. `app` is `{resource_uri,attachment_id}` when the tool has an MCP App view: the person sees that view in the session, or `{resource_uri,error}` when it could not open. With `tool` omitted: `{op,server,tools:[{name,description,input_schema}],methods?}`. With an MCP request as `tool`: `{op,server,method}` plus the keys of the MCP result."
      :description
      "Call a tool on an MCP server, with the names as strings. The call connects automatically. In `py3`, each server is a name of the sandbox, the `python_name` of its row in `session[\"env\"][\"mcp\"][\"servers\"]`: write `await <python_name>.<tool>(**arguments)`. Omit `tool` to get the input schemas of that server. For resources and prompts, pass an MCP request as `tool`: `resources/list`, `resources/templates/list`, `resources/read`, `prompts/list` or `prompts/get`. A tool name also matches when it has `_` for each character that an identifier cannot have."
      :call {:pos ["server"] :opt-pos ["tool" "args"]}
      :tag :mutation
      :inject-env? true
      :on-error-fn extension/tool-failure-on-error})])

(defn- server-alias [server taken] {"python_name" (guest-name server taken)})

(defn- contribute
  "`:ext/ctx-fn` - proactively reconcile the daemon-wide MCP pool, then surface
   every VISIBLE server at `session[\"env\"][\"mcp\"][\"servers\"]`: its
   `\"python_name\"`, which is what a block types and what the sandbox binds, its
   scope, its transport and its status. The tools and the prompts stay out of
   ctx: `apropos` and `doc` give them, so a server with hundreds of tools costs
   one row.

   Keyed BY SERVER NAME (a sorted map, never a list) on purpose: the ctx delta is
   a recursive structural diff, so one server connecting or dying emits exactly
   `session[\"env\"][\"mcp\"][\"servers\"][\"<name>\"][...] = ...` instead of
   re-sending the whole inventory. A list would re-send every server on any
   change.

   Servers that are not usable are listed too, with `\"status\"`: the model must be
   able to tell \"no such server\" from \"stopped - start it again\" from \"signed
   out\" (`\"needs_auth\"` - an OAuth server with no live token, where asking for
   tools can only produce a refusal). The daemon-wide pool is shared across every
   session; servers a client attached to THIS session are
   listed alongside it and shadow a global one of the same name, marked
   `\"scope\": \"session\"`."
  [env]
  (reconcile-async!)
  (let [sid
        (:session-id env)

        taken
        (sandbox-names)

        entry
        (fn [[nm spec]]
          [nm
           (assoc (server-alias nm taken)
             "scope" (if (session-spec-of sid nm) "session" "global")
             "transport" (wire-transport spec)
             "status" (server-status sid nm spec (conn-of sid nm)))])

        rows
        (into (sorted-map) (map entry) (visible-servers sid))]

    (when (seq rows) {"session_env" {"mcp" {"servers" rows}}})))

(defn- activation-fn
  "Active when at least one MCP server is configured, or a client attached one to
   this session."
  [env]
  (binding [extension/*current-environment* env]
    (boolean (seq (visible-servers (:session-id env))))))

;; `/reload` re-reads config, so it is also where a gateway that has never run a
;; turn first learns it owns servers: reconcile synchronously (so the reply
;; reflects the new pool) and arm the health loop that keeps it that way.
(defonce ^:private _mcp-reload-hook
  (extension/register-reload-hook! ::reconcile
                                   (fn []
                                     (ensure-supervisor!)
                                     (reconcile!))))

(def ^:private mcp-prompt
  "The one thing the ctx inventory cannot say: what to TYPE. Short on purpose: the
   request carries it each time, and `apropos` and `doc` have the rest."
  (str "Use the MCP server's `python_name` from `session[\"env\"][\"mcp\"][\"servers\"]`. "
       "Use `apropos` to find its tools and `doc(\"mcp\")` for the call. "
       "If the catalog needs discovery, call `doc` on the server first. "
       "Do not repeat a call that can already have changed data."))

(def vis-extension
  (extension/extension
    {:ext/name "foundation-mcp"
     :ext/description
     "MCP client. One pool in the gateway connects each enabled MCP server (`mcp.servers` in config.yml), stdio or Streamable HTTP. It checks their health and reconnects them on `/reload`. In the sandbox each server is a name, its lower-case snake name: `await linear.save_issue(...)` calls a tool. `apropos` finds the tools, the prompts and the skills, `doc` prints a server, a tool, a prompt or a skill, and `list_attachments()` lists the resources. It supports remote OAuth 2.1 sign-in with PKCE. It is active when servers are configured."
     :ext/version "0.1.0"
     :ext/author "Blockether"
     :ext/owner "vis"
     :ext/license "Apache-2.0"
     :ext/activation-fn activation-fn
     :ext/engine {:ext.engine/alias 'mcp :ext.engine/symbols mcp-symbols}
     :ext/ctx-fn contribute
     :ext/prompt-fn (fn [env]
                      (if (runtime/babashka-session? env)
                        (str "Use `(get-in vis/session [\"env\" \"mcp\" \"servers\"])` to find the server name. "
                             "Bind its tools with `(vis/mcp! 'server)`, then read a tool with "
                             "`(vis/doc 'server/tool)` and call it with `(server/tool {:key value})`. "
                             "Do not repeat a call that can already have changed data.")
                        mcp-prompt))
     :ext/sandbox-shims
     [{:shim/name "mcp" :shim/source "vis-host-python/mcp.py" :shim/globals ["__vis_mcp_names__"]}]
     :ext/kind "foundation"}))

(defn package-catalogs
  "Send the admitted server aliases and cached tool catalogs as block facts."
  [env]
  (if-let [catalogs (not-empty (guest-catalogs (update env :session-id str)))]
    (let [taken (sandbox-names)]
      (into (sorted-map)
            (map (fn [[server catalog]]
                   [server (assoc (server-alias server taken) "catalog" catalog)]))
            catalogs))
    {}))

(defn package-call
  "Call the observed MCP door after checking the server in the live session."
  [env!]
  (let [mcp-env!
        #(update (env!) :session-id str)

        call
        (get (extension/wrap-extension-thunked vis-extension mcp-env!) 'call)]

    (fn [{:strs [server tool arguments exact]}]
      (let [env
            (mcp-env!)

            server
            (when (string? server) (canonical-name server))]

        (extension/with-context
          {:env env}
          (when-not (and server (contains? (visible-servers (:session-id env)) server))
            (throw (ex-info "The MCP server is not active in this session."
                            {:type :tool/disabled :vis/user-error true}))))
        (cond exact (call server tool [] (or arguments {}))
              tool (call server tool arguments)
              :else (call server))))))

(defn register! [] (extension/register-extension! vis-extension))
