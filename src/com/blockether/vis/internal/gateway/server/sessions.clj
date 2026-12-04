(ns com.blockether.vis.internal.gateway.server.sessions
  "Session routes: create, list and search sessions, and read or change one
   session's metadata, model, usage, context, forks, alerts, slash commands,
   suggestions and background resources."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.channel.file-picker :as file-picker]
            [com.blockether.vis.internal.channel.slash :as slash]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.extension.client :as client-extensions]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.push :as push]
            [com.blockether.vis.internal.gateway.resources :as resources]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gw-view]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.session.runtime :as session-runtime]
            [com.blockether.vis.internal.session.snapshot :as snapshot]
            [com.blockether.vis.internal.workspace.core :as workspace]))

(def ^:private web-native-slashes
  [{:name "/help" :doc "Show the available slash commands."}
   {:name "/new-session" :doc "Create and open a new session. Optional text starts its first turn."}
   {:name "/sessions" :doc "Return to the session list."}])

(defn- package-command-catalog
  "List bound commands in the session workspace."
  []
  (let [packages (package-catalog/command-catalog)
        names (into #{} (map :ext/name) packages)]
    (into (filterv #(not (or (contains? % :ext/source-scope) (names (:ext/name %))))
                   (extension/registered-extensions))
          packages)))

(defn- slashes-handler
  "GET /v1/sessions/:sid/slashes[?channel=web|tui] — load Python extensions in
   the gateway on first demand, then resolve slash/template discovery in the active
   session workspace. The omitted channel defaults to Companion's web catalog."
  [request]
  (if-let [sid (http/path-sid request)]
    (if-let [info (state/session-workspace-info sid)]
      (let [root (get info "root")
            requested (get-in request [:query-params "channel"])
            channel (case requested
                      nil
                      :web

                      "web"
                      :web

                      "tui"
                      :tui

                      nil)]

        (if channel
          (extension/with-context {:env {:session-id sid :workspace/root root
                                                         :runtime-id (state/session-runtime-id sid)}}
                                  (let [native (when (= :web channel) web-native-slashes)
                                        commands
                                        (if (package-catalog/extension-runtime? (:runtime-id extension/*current-environment*))
                                          (slash/slash-palette channel
                                                               native
                                                               (mapcat :ext/slash-commands
                                                                       (package-command-catalog)))
                                          (do (python-extensions/ensure-python-extensions-loaded!)
                                              (slash/slash-palette channel native)))]

                                    (http/json-response {:commands commands})))
          (http/error-response 400 :invalid-request "channel must be web or tui")))
      (http/session-404 (get-in request [:path-params :sid])))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- keybindings-handler
  "GET /v1/sessions/:sid/keybindings — load Python extensions in the gateway on
   first demand, then list the TUI key bindings of the extensions of the session
   workspace, in extension order, then declaration order."
  [request]
  (if-let [sid (http/path-sid request)]
    (if-let [info (state/session-workspace-info sid)]
      (let [root (get info "root")]
        (extension/with-context {:env {:session-id sid :workspace/root root
                                                         :runtime-id (state/session-runtime-id sid)}}
                                (let [bindings
                                      (if (package-catalog/extension-runtime? (:runtime-id extension/*current-environment*))
                                        (extension/extension-keybindings (package-command-catalog))
                                        (do (python-extensions/ensure-python-extensions-loaded!)
                                            (extension/keybindings)))]
                                  (http/json-response {:keybindings bindings}))))
      (http/session-404 (get-in request [:path-params :sid])))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- run-keybinding-handler
  "POST /v1/sessions/:sid/keybindings/run — run the function of one extension run
   binding in the session's extension context. The body names the `extension`, the
   listed `group` and the `key`. The answer is the function's result; a failure of
   the function is an `error` result, not an HTTP error. The run adds no turn."
  [request]
  (let [sid
        (http/path-sid request)

        info
        (when sid (state/session-workspace-info sid))

        body
        (http/body-json request)]

    (cond (nil? info) (http/session-404 (get-in request [:path-params :sid]))
          (not (document/valid-json? "gateway" "keybinding_run" body))
          (http/error-response 400 :invalid-request "Supply a valid keybinding run")
          :else (let [{:strs [extension key group]}
                      body

                      group
                      (or group "Extensions")]

                  (extension/with-context
                    {:env {:session-id sid :workspace/root (get info "root") :channel :tui
                           :runtime-id (state/session-runtime-id sid)}}
                    (if-let [run! (if (package-catalog/extension-runtime? (:runtime-id extension/*current-environment*))
                                    (extension/find-keybinding-fn (package-command-catalog) extension group key)
                                    (do (python-extensions/ensure-python-extensions-loaded!)
                                        (extension/run-keybinding-fn extension group key)))]
                      (http/json-response
                        (try (run! {:key key :group group :channel :tui})
                             (catch Throwable t
                               {"status" "error"
                                "title"
                                (str extension ": " (or (ex-message t) (.getName (class t))))})))
                      (http/error-response 404
                                           :keybinding-not-found "no such run key binding"
                                           :extension extension
                                           :key key)))))))

(defn- trimmed
  "The trimmed text of `value`, or nil when it is blank."
  [value]
  (some-> value
          str
          str/trim
          not-empty))

(defn- model-text?
  [provider model]
  (every? #(or (nil? %) (string? %)) [provider model]))

(defn- unknown-provider-error
  "A 400 answer when `pid` is not in the picker fleet of this gateway, else nil."
  [pid]
  (when (and pid (not (contains? (into #{} (map (comp name :id)) (providers/picker-fleet)) pid)))
    (http/public-error-response 400
                                :unknown-provider
                                "Select a provider configured on this gateway."
                                :provider_id pid)))

(defn- list-runtimes-handler
  [_request]
  (http/json-response {:runtimes (session-runtime/descriptors)}))

(defn- create-session-handler
  "POST /v1/sessions — mint one session.

   An optional `group_id` STARTS it inside that session group, so a client that
   offered the verb ON a group never has to file the row a beat after it appears
   (BLO-167). An unknown group refuses the create instead of quietly making a
   loose session somewhere else in the project.

   An optional `sources` list (`global`, `project`) limits the configuration tiers
   the session reads. An optional `extensions` list keeps only the named
   extensions, turns off `-name` entries, or turns off every optional extension
   when it is empty. An optional `tools` list does the same for the tools of
   optional extensions (`py.lint_code`, `-py.repl_*`). A bad value refuses the
   create with a 400 answer.

   An optional `idempotency_key` makes a retry return the session that the
   first create with the same key made.

   A `root` that is not an existing directory refuses the create with a 400
   `not-a-directory` answer (`state/create-session!`, #484).

   Optional `provider` and `model` pin the session model before the answer, as
   `PATCH /v1/sessions/:sid/model` does. Give both or neither.

   The extension host exchange sets `:vis.host/origin` on the request. The new
   session then records which extension created it. With `is_child` set to true,
   the new session is a child of the session bound to the extension. An HTTP
   client cannot set the origin or create a child."
  [request]
  (let [body
        (http/body-json request)

        raw
        (get body "group_id")

        gid
        (some-> (not-empty (str raw))
                parse-uuid)

        sources
        (get body "sources")

        extensions
        (get body "extensions")

        tools
        (get body "tools")

        idempotency-key
        (get body "idempotency_key")

        client-registration
        (when (and (map? body) (contains? body "client_extensions"))
          (let [owner (get-in request [:headers "x-vis-client-id"])]
            {:owner owner
             :payload (get body "client_extensions")
             :live? #(boolean (instance/live-client? owner))}))

        runtime-id
        (get body "runtime_id")

        raw-provider
        (get body "provider")

        raw-model
        (get body "model")

        pid
        (when (string? raw-provider) (trimmed raw-provider))

        model
        (when (string? raw-model) (trimmed raw-model))

        is-child
        (get body "is_child")

        origin
        (:vis.host/origin request)

        parent-session-id
        (when (true? is-child) (trimmed (get origin "session_id")))

        provider-error
        (unknown-provider-error pid)

        string-list?
        #(or (nil? %) (and (sequential? %) (every? string? %)))]

    (cond (and (map? body) (contains? body "is_child") (not (boolean? is-child)))
          (http/public-error-response 400 :invalid-request "is_child must be a boolean")
          (and (true? is-child) (nil? parent-session-id))
          (http/public-error-response 400 :invalid-request "is_child needs the bound session of an extension")
          (and (not (str/blank? (str raw))) (nil? gid))
          (http/public-error-response 400 :invalid-request "group_id must be a session group id")
          (and gid (nil? (state/get-session-group gid))) (http/group-404 (str raw))
          (not (string-list? sources))
          (http/public-error-response 400 :invalid-request "sources must be a list of global and project")
          (not (string-list? extensions))
          (http/public-error-response 400 :invalid-request "extensions must be a list of extension names")
          (not (string-list? tools))
          (http/public-error-response 400 :invalid-request "tools must be a list of tool names")
          (not (model-text? raw-provider raw-model))
          (http/public-error-response 400 :invalid-request "provider and model must be text")
          ;; Blank text is not an absent field: a lone blank pin is an incomplete pair.
          (not (or (and (nil? raw-provider) (nil? raw-model)) (and pid model)))
          (http/public-error-response 400 :invalid-request "provider and model must be given together")
          provider-error provider-error
          (not (or (nil? idempotency-key)
                   (and (string? idempotency-key) (<= 1 (count idempotency-key) 200))))
          (http/public-error-response 400
                               :invalid-request
                               "idempotency_key must be a string of 1 to 200 characters")
          (and client-registration (some? idempotency-key))
          (http/public-error-response 400 :invalid-request "client_extensions cannot use idempotency_key")
          (and client-registration (not ((:live? client-registration))))
          (http/public-error-response 403 :client_extension_owner "A live client lease is required")
          :else (try (let [created (state/create-session!
                                     (cond-> {:channel (some-> (get body "channel")
                                                               keyword)
                                              :title (get body "title")
                                              :external-id (get body "external_id")
                                              :workspace-id (get body "workspace_id")
                                              :root (get body "root")
                                              :sources sources
                                              :extensions extensions
                                              :tools tools
                                              :idempotency-key idempotency-key
                                              :runtime-id runtime-id
                                              :client-registration client-registration}
                                       gid
                                       (assoc :group-id gid)

                                       origin
                                       (assoc :origin origin)

                                       parent-session-id
                                       (assoc :parent-session-id parent-session-id)))]
                       (when pid (state/set-session-model! (get created "id") pid model))
                       (http/json-response 201
                                           (if (= "resume" (get-in request [:query-params "include"]))
                                             (let [sid (get created "id")]
                                               (assoc created :resume
                                                      {:workspace (state/session-workspace-info sid)
                                                       :cursor (state/current-seq sid)}))
                                             created)))
                     (catch clojure.lang.ExceptionInfo e
                       (let [{:keys [status type code runtime-id manifest-field is-public] :as data} (ex-data e)
                             code (or code type :invalid-request)
                             extra (when (contains? data :runtime-id) {:runtime_id runtime-id})]
                         (cond
                           (not status) (throw e)
                           is-public (http/public-error-response status code (ex-message e) extra)
                           (= code :config/invalid-runtime)
                           (http/public-error-response status code (ex-message e))
                           (= code :unknown-runtime)
                           (http/public-error-response status code "Select an installed runtime from GET /v1/runtimes." extra)
                           (= code :runtime-unavailable)
                           (http/public-error-response status code "Select an available session runtime." extra)
                           (packages/selection-error? code)
                           (http/runtime-package-error e)
                           (= code :extension/unknown)
                           (http/public-error-response status code "Select a known extension." extra)
                           :else (http/client-extension-error-response status code (ex-message e)
                                                                       manifest-field extra))))))))

(defn- sessions-etag
  "Conditional-GET validator for a session-list ANSWER: SHA-256 over the rows
   MINUS `server_time_ms`, together with the window frame (total/limit/root and
   the cursor it was cut after) that identifies WHICH answer they are.

   `total` inside the validator is what lets an unchanged FIRST window prove the
   whole list: a session created or deleted anywhere changes the count, and a
   session that gains content ranks to the very top and so lands in this window.
   A client holding a full list can therefore stop after one 304 instead of
   revalidating every window behind it (see `GatewayClient.listSessions`).

   `server_time_ms` is a per-request clock sample (`state/soul` takes it fresh on
   every call), so hashing it would make every poll a guaranteed miss and no
   client could ever revalidate. WEAK (`W/`) for exactly that reason: the bytes
   may differ between two answers, the CONTENT a client renders cannot."
  ^String [payload]
  (http/weak-etag [(:total payload) (:limit payload) (:root payload) (:after payload)
                   (mapv #(dissoc % "server_time_ms") (:sessions payload))
                   ;; These rows can change even when the window rows stay the same.
                   (mapv #(dissoc % "server_time_ms") (:awaiting payload))
                   (mapv #(dissoc % "server_time_ms") (:grouped payload))
                   (some-> (:overview payload)
                           (dissoc :server_time_ms))
                   ;; A renamed or filed group moves no row, but the head carries the walls.
                   (:session-groups payload)
                   (:session-group-page payload)]))

(def ^:private default-session-window
  "Rows a list read is answered with when it named neither a window nor a cut. Nothing
   paints a thousand rows at once, and building them cost ~825KB and ~450ms of gateway
   time per ask; a client that wants more walks `next_cursor`."
  20)

(defonce ^:private session-list-validators (atom nil))

(defn- session-list-not-modified
  [etag]
  {:status 304 :headers {"ETag" etag "Cache-Control" "no-cache"} :body nil})

(defn- remember-session-list-validator!
  [version request-key entry]
  (swap! session-list-validators
         (fn [{seen :version entries :entries}]
           (let [entries (when (and (state/same-session-list-version? version seen)
                                    (< (count entries) 32))
                           entries)]
             {:version version :entries (assoc entries request-key entry)}))))

(defn- revalidate-session-list
  [request request-key build]
  (let [validator (get-in request [:headers "if-none-match"])
        version (state/session-list-version)
        cached @session-list-validators
        entry (when (and validator (state/same-session-list-version? version (:version cached)))
                (get (:entries cached) request-key))]
    (if (and entry (= validator (:etag entry)) (state/session-list-inputs-current? (:inputs entry)))
      (session-list-not-modified validator)
      (let [[payload inputs] (if version
                               (state/capture-session-list-inputs version build)
                               [(build) nil])
            etag (sessions-etag payload)]
        (when (and inputs (state/same-session-list-version? version (state/session-list-version)))
          (remember-session-list-validator! version request-key {:etag etag :inputs inputs}))
        (if (= etag validator)
          (session-list-not-modified etag)
          (update (http/json-response payload) :headers merge {"ETag" etag "Cache-Control" "no-cache"}))))))

(defn- session-list-payload
  [{:keys [root project-id grouped archived dirty after group-id ids id-prefix] :as opts} group-limit group-offset]
  (let [;; ONE project's wall, cut to the page of bands the client paints. The
        ;; shelves follow it, and the head of the read carries it whole, so a project
        ;; reads its bands and their rows in one request (`session_group_page`).
        project-cut?
        (or (some? root) (seq (str project-id)))

        pid
        (when (and (= "aside" grouped) project-cut? (or (some? group-limit) (nil? after)))
          (or (some-> project-id parse-uuid)
              (some-> (when (seq root) (state/get-project-by-root "local" root))
                      (get "id")
                      parse-uuid)))

        wall
        (when pid
          (state/list-session-groups-page pid {:archived archived :limit group-limit :offset group-offset}))

        group-ids
        (when (and wall (some? group-limit))
          (mapv #(get % "id") (:groups wall)))

        page
        (state/list-sessions-page :all (assoc opts :group-ids group-ids))]

    (cond-> {:sessions (:sessions page)
             :awaiting (:awaiting page)
             :root root
             :total (:total page)
             :limit (:limit page)
             :after after
             :next-cursor (:next-cursor page)
             :has-more (:has-more page)}
      (seq grouped) (assoc :grouped (:grouped page))
      (:grouped-rest page) (assoc :grouped-rest (:grouped-rest page))
      (nil? after) (assoc :overview (state/projects-overview :all dirty (:facts page)))
      ;; The live wall of EVERY project rides the fleet head: one read instead of
      ;; one `/v1/session-groups` read for each project on the screen.
      (and (nil? after) (nil? root) (empty? (str project-id)) (nil? group-id) (empty? ids)
           (nil? id-prefix) (= :exclude archived))
      (assoc :session-groups (state/live-session-groups))

      ;; A project the gateway holds no project for has no bands: an empty page, never
      ;; an absent one, because absent means a gateway that does not carry the wall.
      (and (= "aside" grouped) project-cut? (nil? after))
      (assoc :session-group-page
             (if wall
               {:project_id (str pid)
                :groups (:groups wall)
                :total (:total wall)
                :session_total (:session-total wall)
                :limit (:limit wall)
                :offset (:offset wall)
                :has-more (:has-more wall)}
               {:project_id nil
                :groups []
                :total 0
                :session_total 0
                :limit group-limit
                :offset (max 0 (long (or group-offset 0)))
                :has-more false})))))

(defn- list-sessions-handler
  "GET /v1/sessions[?limit=&after=&root=&project_id=&id_prefix=&ids=&grouped=&include_empty=] —
   sessions in
   navigator order, WINDOWED, with a validator so a poller can revalidate instead of
   re-downloading.

   A read that names NO window and NO cut is answered with the head window
   (`default-session-window`), never the fleet: that answer was ~825KB built in ~450ms
   and no surface paints a thousand rows. A caller that wants the tail walks
   `next_cursor`; a caller that wants a NARROW answer names its cut (`project_id` for
   one project's tab set, `id_prefix` for the session a short id names, `ids` for the
   rows a picker's window does not hold) and is bounded by its own question. The reply
   carries `total` / `limit` / `next_cursor` / `has_more` and the gateway only decorates
   the rows it returns: the ordering is derived from cheap facts (see
   `state/list-sessions-page`), so a 100-row first page of a 448-session store costs
   roughly a fifth of the ~257ms full build and a fifth of its ~300KB — the app paints
   its first screen without waiting for the tail.

   The HEAD also carries `overview`: every project's stable counts from the same
   gateway snapshot. Rows and totals therefore land in one response and one React
   patch instead of racing two requests and repainting the list as pages arrive.
   Tail windows omit it; the head is always read first.

   A window is addressed by a CURSOR, never an offset: `after` is the
   `next_cursor` of the previous answer, which names the last ROW the client
   holds, so the page after it is the same page however much the fleet moved in
   between. Offsets indexed an ordering recomputed per request, which duplicated
   one row and dropped another whenever a turn landed mid-walk. A cursor that is
   PRESENT but unparsable is a 400, exactly like a bad `limit`, never a silent
   fallback to the head of the list.

   `dirty` names the sessions holding words the ASKING device has typed and not
   sent - the one part of the navigator list this process cannot see. They are
   listed even when otherwise empty and band above the rest, so the window a device
   walks is the list it paints, and its page count is the gateway's own.

   `awaiting` carries the sessions parked on an unanswered input View,
   complete and OUTSIDE the window, so a client pins them above a list that no
    longer reorders itself when a turn starts or ends.

   `grouped=aside` does the same for the sessions a human has FILED in a group:
   they leave the window and come back complete under `grouped`, while `total`,
   `next_cursor` and `has_more` describe the loose sessions the pager is walking.
   A group is a shelf the client paints whole, so paging it was hiding rows the
   human had just filed.

   `group_limit`/`group_offset` name the PAGE OF BANDS a client is painting — the
   same window `/v1/session-groups` cuts — and the shelves under `grouped` follow
   it, so the two reads agree by construction instead of by timing. Clients send
   them only while archived groups are on screen: live groups are never paged.
   Without them every filed session comes back, as before.

   `shelf_limit` is the number of rows ONE shelf paints. Each shelf then holds its
   first `shelf_limit` rows, and `grouped_rest` counts the rows that each longer
   shelf left out (`state/list-sessions-page`). Without it every shelf is whole.

   `group_id` cuts the same list to ONE group's sessions: with `archived=only` it
   answers the rows a human archived INSIDE a group that is still active, which is
   what a group's own reveal asks for.

   `include_empty=true` also lists the sessions with no title, no turns and nothing
   running. A navigator leaves them out, but an SDK caller must find the session it
   just created (#484). `total`, `next_cursor` and `has_more` count the same rows.
   A value other than `true` or `false` is a 400.

   The companion refreshes this on a timer and the payload is BIG while the
   content is identical until a turn moves. With `If-None-Match` the steady state
   collapses to a 304 with no body: nothing transferred, nothing parsed, nothing
   reconciled, nothing repainted."
  [request]
  (let [given?
        (fn [k]
          (some? (get-in request [:query-params k])))

        limit
        (http/query-long request "limit")

        after
        (some-> (get-in request [:query-params "after"])
                str
                not-empty)

        ;; One PROJECT's window. The companion pages a project header in place, and a
        ;; page it slices locally is not a page: it needs the whole fleet downloaded
        ;; first. With `root` the gateway cuts the ordering to that project, so
        ;; `total`/`has_more` describe the project the pager is printing.
        ;;
        ;; A root that is PRESENT and BLANK is a cut of its own: the sessions no project
        ;; holds, which the overview counts under the same blank root and a client paints
        ;; as `No project`. Dropped to nil, that shelf was answered with the whole fleet -
        ;; one session in its header over 128 pages of every other project's work.
        root
        (when (given? "root") (str (get-in request [:query-params "root"])))

        ;; The TUI asks this list two narrow questions - ONE project's tab set, and the
        ;; session a short id names - so both are CUTS of the gateway's ordering here
        ;; instead of a fleet download the channel filters afterwards.
        project-id
        (some-> (get-in request [:query-params "project_id"])
                str
                not-empty)

        id-prefix
        (some-> (get-in request [:query-params "id_prefix"])
                str
                not-empty)

        ;; ONE group's sessions, so a group shelf can reveal its own archive
        ;; without the fleet being downloaded and sliced on the device.
        group-id
        (some-> (get-in request [:query-params "group_id"])
                str
                not-empty)

        dirty
        (http/query-session-ids request "dirty")

        ;; The rows a SET of ids names. Session search is ranked over the whole store, so
        ;; a hit can sit outside the window a picker holds; it asks for those rows here
        ;; instead of downloading the fleet to find one of them.
        ids
        (http/query-session-ids request "ids")

        ;; Which sessions stand BESIDE the window. `aside` lifts the filed rows out of
        ;; the page, so a group shelf is complete however deep its sessions sit.
        grouped
        (some-> (get-in request [:query-params "grouped"])
                str
                not-empty)

        ;; The page of BANDS the client is painting. The shelves `aside` answers
        ;; follow this window, so a wall of groups is not a wall of shelves on
        ;; the first paint.
        group-limit
        (http/query-long request "group_limit")

        group-offset
        (http/query-long request "group_offset")

        ;; The rows ONE shelf paints before its reader asks for more. The rest of each
        ;; shelf comes back as counts under `grouped_rest`, so a project poll does not
        ;; decorate and send every filed session for a band that paints sixty.
        shelf-limit
        (http/query-long request "shelf_limit")

        ;; A read that named neither a window nor a cut asked for every session in the
        ;; store. The head window is what it gets, and `next_cursor` carries anyone who
        ;; wants the rest.
        window-limit
        (if (or (given? "limit")
                (some? root)
                (seq project-id)
                (seq id-prefix)
                (seq ids)
                (seq group-id))
          limit
          default-session-window)

        ;; WHICH VIEW of the list: the active sessions (the default), the archive
        ;; alone - what a reveal asks for - or both.
        archived
        (http/query-archived request)

        ;; The rows a navigator does not paint: no title, no turns, nothing running.
        include-empty
        (some-> (http/query-str request "include_empty")
                str/lower-case)

        ;; The ways this read is refused before it costs anything: an archive view
        ;; this gateway does not have, a flag that is not a boolean, and a window
        ;; nobody can cut.
        refusal
        (cond (= :invalid archived) (http/archived-400)
              (not (contains? #{nil "true" "false"} include-empty))
              (http/error-response 400 :invalid-request "include_empty must be true or false")
              (or (and (given? "limit") (nil? limit))
                  (and (some? after) (nil? (state/parse-session-cursor after))))
              (http/error-response
                400
                :invalid-window
                "limit must be an integer and after must be a <band>:<key>:<id> cursor")
              (and (given? "shelf_limit") (not (and shelf-limit (<= 0 (long shelf-limit)))))
              (http/error-response 400 :invalid-window "shelf_limit must be a non-negative integer"))]

    (if refusal
      refusal
      (let [opts (cond-> {:limit window-limit
                          :after after
                          :root root
                          :project-id project-id
                          :id-prefix id-prefix
                          :group-id group-id
                          :ids ids
                          :dirty dirty
                          :grouped grouped
                          :archived archived
                          :include-empty (= "true" include-empty)}
                   shelf-limit
                   (assoc :shelf-limit shelf-limit))
            request-key [opts group-limit group-offset]]
        (revalidate-session-list request request-key
                                 #(session-list-payload opts group-limit group-offset))))))

(def ^:private search-session-window
  "Rows one search answer carries when the caller names no window: a dialog's worth of
   recents or hits. A client that wants more walks `next_cursor`."
  50)

(defn- search-sessions-handler
  "GET /v1/sessions/actions/search with query, window, project and group scopes - THE
   session search every surface asks (`state/search-sessions`).

   A blank `q` answers the RECENTS, a query the sessions whose title or transcript
   matches it. Both are `GET /v1/sessions` rows in one freshest-first order, windowed
   by the same keyset cursor, and a matched row carries `match` (rank, WHERE flags and
   snippets). The SERVER decides that order and those rows: clients paint the answer
   as it stands, with no second read to fetch a hit and no local ranking, so a third
   client cannot invent a fourth ordering."
  [request]
  (let [given?
        (fn [k]
          (some? (get-in request [:query-params k])))

        limit
        (http/query-long request "limit")

        after
        (some-> (get-in request [:query-params "after"])
                str
                not-empty)

        archived
        (http/query-archived request)

        channel
        (or (some-> (get-in request [:query-params "channel"])
                    keyword)
            :all)]

    (cond (= :invalid archived) (http/archived-400)
          (or (and (given? "limit") (nil? limit))
              (and (some? after) (nil? (state/parse-session-cursor after))))
          (http/error-response
            400
            :invalid-window
            "limit must be an integer and after must be a <band>:<key>:<id> cursor")
          :else (http/json-response
                  (state/search-sessions
                    channel
                    (cond-> {:query (str (get-in request [:query-params "q"]))
                             :limit (max 1 (min 1000 (long (or limit search-session-window))))
                             :after after
                             :archived archived
                             :dirty (http/query-session-ids request "dirty")}
                      (given? "root")
                      (assoc :root (str (get-in request [:query-params "root"])))

                      (given? "project_id")
                      (assoc :project-id (str (get-in request [:query-params "project_id"])))

                      (given? "group_ids")
                      (assoc :group-ids (http/query-session-ids request "group_ids"))))))))

(def ^:private archive-scope-window
  "Rows one step of the bulk archive walk reads. The search route caps a window at the same
   size, so the walk asks for the largest page that the store already answers."
  1000)

(defn- archive-scope-ids
  "The ids of the ACTIVE sessions one bulk archive names, in the list's own order. The walk
   uses the cut that the pager counts (`state/list-sessions-page`): `:root` or
   `:project-id` names the project, `:loose?` keeps only the sessions outside a group, and
   `:ids` keeps only the rows that a search answered on the device."
  [{:keys [root project-id ids loose?]}]
  (loop [after
         nil

         found
         []]

    (let [page
          (state/list-sessions-page :all
                                    (cond-> {:limit archive-scope-window
                                             :after after
                                             :root root
                                             :project-id project-id
                                             :ids ids
                                             :archived :exclude}
                                      loose?
                                      (assoc :grouped
                                        "aside" :group-ids
                                        [])))

          found
          (into found
                (keep #(some-> (get % "id")
                               str))
                (:sessions page))]

      (if (and (:has-more page) (seq (:next-cursor page)))
        (recur (:next-cursor page) found)
        (vec (distinct found))))))

(defn- archive-sessions-handler
  "POST /v1/sessions/actions/archive - archive many active sessions in one request (#387).

   The body names a scope: `root` (a blank root is the `No project` shelf), `project_id` or
   `ids`, and with `loose` only the sessions outside a group. Without a scope the request is
   refused, so that no caller archives the whole fleet by mistake. A session that is still
   working is never archived: it is answered under `working`, the same rule that
   `PATCH /v1/sessions/:sid` applies to one session. With `dry_run` nothing changes, and the
   answer counts what a real run would archive. A client confirms with that count first."
  [request]
  (let [body
        (http/body-json request)

        ids
        (when (map? body) (get body "ids"))

        root
        (when (and (map? body) (contains? body "root")) (str (get body "root")))

        project-id
        (when (map? body)
          (some-> (get body "project_id")
                  str
                  not-empty))]

    (cond (not (map? body)) (http/error-response 400 :invalid-body "the body must be a JSON object")
          (and (some? ids) (not (and (sequential? ids) (every? string? ids))))
          (http/error-response 400 :invalid-ids "ids must be a list of session ids")
          (and (nil? root) (nil? project-id) (nil? ids))
          (http/error-response 400 :invalid-scope "name the sessions with root, project_id or ids")
          :else (let [dry-run?
                      (true? (get body "dry_run"))

                      ;; An empty `ids` list names no session. It must never fall through to the
                      ;; whole project or to the whole fleet.
                      sids
                      (if (and (some? ids) (empty? ids))
                        []
                        (archive-scope-ids {:root root
                                            :project-id project-id
                                            :ids (some->> ids
                                                          (into #{}))
                                            :loose? (true? (get body "loose"))}))

                      working?
                      #(state/session-working? (parse-uuid %))

                      working
                      (filterv working? sids)

                      idle
                      (into [] (remove (set working)) sids)

                      archived
                      (if dry-run?
                        idle
                        (into []
                              (filter #(some-> %
                                               parse-uuid
                                               (state/set-archived! true)))
                              idle))]

                  (http/json-response {:archived archived :working working :dry-run dry-run?})))))

(defn- soul-handler
  [request]
  (let [sid (http/path-sid request)
        include (get-in request [:query-params "include"])]
    (if-let [soul (when sid
                    (if (= "resume" include) (state/soul sid true) (state/soul sid)))]
      (http/json-response (if (= "queued" include)
                            (assoc soul :queued_turns (state/list-queued-turns sid)
                                        :queue_paused (state/queue-paused-info sid))
                            soul))
      (http/session-404 (get-in request [:path-params :sid])))))

(defn- patch-session-handler
  "PATCH /v1/sessions/:sid - star (`{is_favorite}`), archive (`{archived}`),
   rename (`{title}`), change project membership (`{project_id}`, null to remove
   from project) OR replace the tool list (`{tools}`, see `create-session-handler`)."
  [request]
  (let [sid
        (http/path-sid request)

        body
        (http/body-json request)]

    (cond (not sid) (http/session-404 (get-in request [:path-params :sid]))
          (contains? body "runtime_id")
          (http/public-error-response 400 :immutable-runtime "A session's runtime cannot change")
          ;; The star is a STATE the human sets, not an event: the request carries
          ;; the intent (`is_favorite`) and the soul that comes back carries the
          ;; `favorite_rank` the gateway allocated for it. Backend-owned, so the
          ;; other devices on this gateway see the same star without being told.
          (contains? body "is_favorite")
          (if-let [soul (state/set-favorite! sid (boolean (get body "is_favorite")))]
            (http/json-response soul)
            (http/session-404 (get-in request [:path-params :sid])))
          ;; The ARCHIVE is the same kind of state as the star above: the request
          ;; carries the intent, the soul that comes back carries the stamp this
          ;; gateway wrote, and every other device sees the session leave the list
          ;; without being told about this call.
          ;;
          ;; A session still WORKING cannot be put away: the turn would keep running with
          ;; nothing in any list naming it, and cancelling it behind a swipe verb would be
          ;; worse. Unarchiving is never refused.
          (contains? body "archived") (let [archived? (boolean (get body "archived"))]
                                        (if (and archived? (state/session-working? sid))
                                          (http/session-busy-409 sid)
                                          (if-let [soul (state/set-archived! sid archived?)]
                                            (http/json-response soul)
                                            (http/session-404 (get-in request
                                                                      [:path-params :sid])))))
          (contains? body "project_id") (if-let [soul (state/assign-project!
                                                        sid
                                                        (some-> (get body "project_id")
                                                                parse-uuid))]
                                          (http/json-response soul)
                                          (http/session-404 (get-in request [:path-params :sid])))
          ;; READ-ONLY: a tool list is a write, and an archived session takes none.
          (contains? body "tools")
          (let [tools (get body "tools")]
            (cond (state/session-archived? sid) (http/session-archived-409 sid)
                  (not (and (sequential? tools) (every? string? tools)))
                  (http/public-error-response 400 :invalid-request "tools must be a list of tool names")
                  :else (try (if-let [soul (state/set-tools! sid tools)]
                               (http/json-response soul)
                               (http/session-404 (get-in request [:path-params :sid])))
                             (catch clojure.lang.ExceptionInfo e
                               (if-let [status (:status (ex-data e))]
                                 (http/error-response status
                                                      (or (:type (ex-data e)) :invalid-request)
                                                      (ex-message e))
                                 (throw e))))))
          (str/blank? (str (get body "title")))
          (http/public-error-response 400 :invalid-request "title must be a non-blank string")
          :else (if-let [soul (state/set-title! sid (get body "title"))]
                  (http/json-response soul)
                  (http/session-404 (get-in request [:path-params :sid]))))))

(defn- delete-session-handler
  [request]
  (when-let [sid (http/path-sid request)]
    (client-extensions/detach! sid)
    (state/close-session! sid))
  {:status 204 :headers {} :body nil})

(defn- release-session-handler
  "POST /v1/sessions/:sid/release — a client closed its VIEW of the session
   (TUI tab/exit). Releases the live runtime and stops the session's background
   resources; the persisted transcript stays resumable. Idempotent, 204 always
   (mirrors DELETE — releasing an unknown sid is a no-op, not an error)."
  [request]
  (some-> (http/path-sid request)
          state/release-session!)
  {:status 204 :headers {} :body nil})

(defn- mark-session-read-handler
  "PUT /v1/sessions/:sid/read {seen_answers} — how far this reader has read the
   conversation. An absent or null `seen_answers` means ALL of it, which is what a
   surface opening the session reports. The watermark never moves backwards, and
   the receipt carries the count the gateway now holds, so a caller repaints the
   row from the gateway's own answer instead of counting answers itself."
  [request]
  (let [sid-str
        (get-in request [:path-params :sid])

        sid
        (http/path-sid request)

        raw
        (get (http/body-json request) "seen_answers")

        text
        (str/trim (str raw))

        seen
        (cond (number? raw) (max 0 (long raw))
              (re-matches #"\d+" text) (parse-long text)
              :else nil)]

    (cond (or (nil? sid) (nil? (state/soul sid))) (http/session-404 sid-str)
          (and (some? raw) (nil? seen)) (http/error-response
                                          400
                                          :invalid-request
                                          "seen_answers must be a whole number of answers")
          :else (http/json-response (state/mark-session-read! sid {:seen-answers seen})))))

(defn- context-handler
  [request]
  (if-let [snapshot (some-> (http/path-sid request)
                            state/context-snapshot)]
    (http/json-response snapshot)
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- prompt-handler
  "GET /v1/sessions/:sid/prompt — the stable system prompt of the session, part by part,
   with the owner of each part. `runtime`, `audience` and `interactive` select a variant."
  [request]
  (let [query (:query-params request)
        interactive (get query "interactive")]
    (if-let [sid (http/path-sid request)]
      (cond
        (and interactive (not (#{"true" "false"} interactive)))
        (http/public-error-response 400 :invalid-query "interactive must be true or false")

        :else
        (try (if-let [prompt (state/prompt-map sid {:runtime-id (not-empty (get query "runtime"))
                                                    :audience (not-empty (get query "audience"))
                                                    :interactive? (some-> interactive (= "true"))})]
               (http/json-response prompt)
               (http/session-404 (get-in request [:path-params :sid])))
             (catch clojure.lang.ExceptionInfo e
               (if (= 400 (:status (ex-data e)))
                 (http/public-error-response 400 (:type (ex-data e)) (ex-message e))
                 (throw e)))))
      (http/session-404 (get-in request [:path-params :sid])))))

(defn- req-rid
  "Resource id from the request. It rides as the `rid` QUERY PARAM (not a path
   segment) because resource ids can embed absolute paths (e.g. an nREPL id
   `nrepl:/Users/.../ws`); an encoded `/` in a path segment trips Jetty's
   \"Ambiguous URI path separator\" 400."
  [request]
  (get-in request [:query-params "rid"]))

(defn- resources-handler
  "GET /v1/sessions/:sid/resources — the session's live vis-managed resources
   (background `bash` children, managed REPLs, MCP connections, …) FROM THE DAEMON's
   registry. An in-process client reads its own registry directly because
   it runs INSIDE the daemon, but the TUI and remote clients run in a DIFFERENT
   process from the one the agent's tools execute in; without this endpoint they
   read an empty local registry and never learn a background started."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:resources (resources/list-resources sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- resource-stop-handler
  "POST /v1/sessions/:sid/resources/stop?rid=… — run the resource's stop-fn in
   the daemon (the single canonical stop path) and unregister it."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response (resources/stop! sid (req-rid request)))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- resource-logs-handler
  "GET /v1/sessions/:sid/resources/logs?rid=… — captured output lines for a
   background via its logs-fn (nil when the resource has none)."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:lines (resources/logs sid (req-rid request))})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- session-model-handler
  "GET /v1/sessions/:sid/model — the session's pinned `model` (nil without a pin)
   and the `default` pair that its turns use without a pin. The default follows
   the project's `.vis/config.yml` overlay. The global `/v1/router` default does
   not (issue #311)."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:model (state/session-model-cached sid)
                         :default (state/session-default-model sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- set-session-model-handler
  "PATCH /v1/sessions/:sid/model {provider, model} — pin the session to a
   provider+model from THIS gateway's fleet (blank/omitted clears the pin).

   The provider is validated against the PICKER fleet because the gateway OWNS
   the fleet: a client that pins an id this gateway does not serve would silently
   degrade to the default route on every turn while every picker/footer kept
   rendering the phantom pick. Unknown id -> 400 `unknown-provider`.

   `picker-fleet` — not `configured-providers` — is the exact set the TUI picker
   and the companion's `/v1/router` dialog OFFER: it also carries providers that
   are AUTHENTICATED but not yet persisted into `:providers`, and the engine
   routes those too (the router build appends them). Validating against config
   alone answered 400 for a provider the user had just picked from the list.

   The MODEL name is deliberately NOT restricted to the configured names — the
   live catalog (`/v1/providers/:id/models`, the TUI's \"Show all models\")
   legitimately offers models that are not pinned in vis.yml."
  [request]
  (if-let [sid (http/path-sid request)]
    (let [{:strs [provider model]} (http/body-json request)
          pid (when (string? provider) (trimmed provider))
          provider-error (unknown-provider-error pid)]

      (cond
        ;; READ-ONLY: pinning a model is a write, and an archived session takes none.
        (state/session-archived? sid) (http/session-archived-409 sid)
        (not (model-text? provider model))
        (http/error-response 400 :invalid-request "provider and model must be text")
        provider-error provider-error
        :else (do (state/set-session-model! sid pid model)
                  (http/json-response {:model (state/session-model sid)
                                       :default (state/session-default-model sid)}))))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- usage-handler
  "GET the whole-session usage rollup (turns, iterations, tool calls, folds,
   token split, cache hit rate, cost). ON-DEMAND only: it decodes every
   iteration's tool-call BLOB to count tools, so it is never folded into
   `list-sessions`. A session with no turns or extension children gives null usage."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:usage (state/session-usage-info sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- fork-points-handler
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:turns (state/fork-points sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- fork-session-handler
  [request]
  (if-let [sid (http/path-sid request)]
    (let [{through "through_turn_id"} (http/body-json request)]
      (try (http/json-response {:session (state/fork-session! sid through)})
           (catch clojure.lang.ExceptionInfo e
             (if (packages/selection-error? (:type (ex-data e)))
               (http/runtime-package-error e)
               (http/error-response 409 (:type (ex-data e) :session/fork-failed) (ex-message e))))))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- session-alert-handler
  "GET /v1/sessions/:sid/alert - the banner this session would raise right now,
   `{\"title\": …, \"body\": …}`, worded by the one place that words alerts:
   [[push/answer-alert]] and [[push/question-alert]].

   The desktop app cannot be pushed to at all - its WKWebView has no
   `PushManager` - so it raises its own alerts from the fleet it already polls,
   and asks HERE what they say. `?reason=question` is a run parked on a human;
   anything else is its answer."
  [request]
  (let [sid
        (http/path-sid request)

        session
        (when sid (state/soul sid))]

    (if session
      (http/json-response (if (= "question" (get-in request [:query-params "reason"]))
                            (push/question-alert (some-> (first (gw-view/input-views sid))
                                                         wire/canonical))
                            (push/answer-alert {:title (get session "title")
                                                :answer (state/newest-answer-text sid)})))
      (http/session-404 (get-in request [:path-params :sid])))))

(defn- suggest-handler
  "GET /v1/sessions/:sid/suggest?kind=file&q=&limit=20. Search the session's
   workspace, not the daemon's working directory. Returns wire rows
   {:name :size :age :status}; limit is clamped to 1–1000 so attachment pickers
   can request more candidates than the inline @ overlay. Trigger handling
   and attachment admission remain client-side."
  [request]
  (let [sid (http/path-sid request)]
    (if-not (and sid (state/soul sid))
      (http/session-404 (get-in request [:path-params :sid]))
      (let [kind (or (http/query-str request "kind") "file")
            q (or (http/query-str request "q") "")
            limit (max 1 (min 1000 (long (or (http/query-long request "limit") 20))))]

        (if (= "file" kind)
          (if-let [workspace-root (get (state/session-workspace-info sid) "root")]
            (binding [workspace/*workspace-root* workspace-root]
              (http/json-response (file-picker/suggest-file-rows q {:limit limit})))
            (http/error-response 409 :workspace-unavailable "Session workspace is unavailable."))
          (http/error-response 400 :invalid-request (str "unknown suggest kind: " kind)))))))

(defn- snapshot-error
  [^clojure.lang.ExceptionInfo e]
  (case (:type (ex-data e))
    :session/invalid-atif
    (http/public-error-response 400 :session/invalid-atif (ex-message e))

    :session/invalid-snapshot
    (http/public-error-response 400 :session/invalid-snapshot (ex-message e))

    :session/unsupported-version
    (http/public-error-response 400 :session/unsupported-version (ex-message e))

    (:runtime-package-unavailable :runtime-unsupported-platform)
    (http/runtime-package-error e)

    (:unknown-runtime :runtime-unavailable)
    (http/public-error-response 400
                                (:type (ex-data e))
                                "Select an available session runtime."
                                :runtime_id
                                (:runtime-id (ex-data e)))

    :session/snapshot-too-large
    (http/public-error-response 413 :session/snapshot-too-large (ex-message e))

    :session/snapshot-incomplete
    (http/public-error-response 409 :session/snapshot-incomplete (ex-message e))

    (throw e)))

(defn- export-session-handler
  "GET /v1/sessions/:sid/snapshot — the `.vissnap` file of the session and its children."
  [request]
  (if-let [sid (http/path-sid request)]
    (try (if-let [^bytes data (state/export-session sid)]
           {:status 200
            :headers {"Content-Type" "application/octet-stream"
                      "Content-Length" (str (alength data))
                      "Content-Disposition" (str "attachment; filename=\"" sid ".vissnap\"")}
            :body data}
           (http/session-404 sid))
         (catch clojure.lang.ExceptionInfo e (snapshot-error e)))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- export-atif-handler
  "GET /v1/sessions/:sid/trajectory.json — the session and its children as ATIF."
  [request]
  (if-let [sid (http/path-sid request)]
    (if-let [json (state/export-atif sid)]
      {:status 200 :headers {"Content-Type" "application/json"} :body json}
      (http/session-404 sid))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- read-snapshot-body
  "The request body bytes, or nil past `limit`."
  ^bytes [request limit]
  (with-open [^java.io.InputStream in (or (:body request)
                                          (java.io.ByteArrayInputStream. (byte-array 0)))]
    (let [out (java.io.ByteArrayOutputStream.)
          buffer (byte-array 1048576)]

      (loop [total 0]
        (let [n (.read in buffer)]
          (cond (neg? n) (.toByteArray out)
                (> (+ total n) (long limit)) nil
                :else (do (.write out buffer 0 n) (recur (+ total n)))))))))

(defn- import-session-handler
  "POST /v1/sessions/actions/import — restore a snapshot or ATIF as a new session tree.
   Query: optional `root`, `group_id` and `key`."
  [request]
  (if-let [data (read-snapshot-body request (snapshot/max-bytes))]
    (try (http/json-response 201
                             (state/import-session! data
                                                    {:root (http/query-str request "root")
                                                     :group-id (http/query-str request "group_id")
                                                     :key (http/query-str request "key")}))
         (catch clojure.lang.ExceptionInfo e (snapshot-error e)))
    (http/public-error-response 413
                                :session/snapshot-too-large
                                "The session snapshot exceeds the size limit")))

(def handlers
  "Handlers for this namespace's routes, keyed by the gateway contract's `[method path]`."
  {[:get "/v1/runtimes"] list-runtimes-handler
   [:get "/v1/sessions"] list-sessions-handler
   [:post "/v1/sessions"] create-session-handler
   [:post "/v1/sessions/actions/archive"] archive-sessions-handler
   [:post "/v1/sessions/actions/import"] import-session-handler
   [:get "/v1/sessions/actions/search"] search-sessions-handler
   [:get "/v1/sessions/:sid"] soul-handler
   [:patch "/v1/sessions/:sid"] patch-session-handler
   [:delete "/v1/sessions/:sid"] delete-session-handler
   [:put "/v1/sessions/:sid/read"] mark-session-read-handler
   [:get "/v1/sessions/:sid/slashes"] slashes-handler
   [:get "/v1/sessions/:sid/keybindings"] keybindings-handler
   [:post "/v1/sessions/:sid/keybindings/run"] run-keybinding-handler
   [:post "/v1/sessions/:sid/release"] release-session-handler
   [:get "/v1/sessions/:sid/alert"] session-alert-handler
   [:get "/v1/sessions/:sid/context"] context-handler
   [:get "/v1/sessions/:sid/prompt"] prompt-handler
   [:get "/v1/sessions/:sid/resources"] resources-handler
   [:post "/v1/sessions/:sid/resources/stop"] resource-stop-handler
   [:get "/v1/sessions/:sid/resources/logs"] resource-logs-handler
   [:get "/v1/sessions/:sid/model"] session-model-handler
   [:patch "/v1/sessions/:sid/model"] set-session-model-handler
   [:get "/v1/sessions/:sid/usage"] usage-handler
   [:get "/v1/sessions/:sid/forks"] fork-points-handler
   [:post "/v1/sessions/:sid/forks"] fork-session-handler
   [:get "/v1/sessions/:sid/snapshot"] export-session-handler
   [:get "/v1/sessions/:sid/trajectory.json"] export-atif-handler
   [:get "/v1/sessions/:sid/suggest"] suggest-handler})
