(ns com.blockether.vis.internal.provider.auth
  "Model-provider adapter to the shared gateway authentication lifecycle in `flow`.
   Registered providers own protocol start/complete/await and credential persistence;
   `flow` owns callback transport, expiry, cancellation, single exchange and verdicts.
   This adapter handles provider eligibility, API-key storage and fleet invalidation.
   No browser, relay, token or PKCE verifier crosses the public flow view."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.provider.auth-health :as auth-health]
            [com.blockether.vis.internal.provider.flow :as auth-flow]
            [com.blockether.vis.internal.provider.limits :as provider-limits]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.extension.registry :as registry]
            [taoensso.telemere :as tel]))

(set! *unchecked-math* :warn-on-boxed)

(defn- provider-descriptor [provider-id] (registry/provider-by-id provider-id))

(defn shared-project-provider-message
  "Why a machine request cannot use `provider-id`, or nil when it can. Several
   projects register that ID, and a request without a project cannot choose one (#410)."
  [provider-id]
  (let [roots (registry/provider-project-roots provider-id)]
    (when (and (< 1 (count roots)) (nil? (provider-descriptor provider-id)))
      (str (name provider-id)
           " is registered by " (count roots)
           " projects, so machine settings cannot choose one."
           " Each session uses the provider of its own project."))))

(defn- auth-kinds
  "Which headless legs `provider-id` supports."
  [provider-id]
  (let [p (provider-descriptor provider-id)]
    {:start (:provider/auth-start-fn p)
     :complete (:provider/auth-complete-fn p)
     :await (:provider/auth-await-fn p)
     :logout (:provider/logout-fn p)}))

(defn- api-key-leg?
  "True when `provider-id` is REGISTERED, has no headless OAuth leg, and
   authenticates with a plain API key. The gateway still owns it: the client
   only collects the key, the DAEMON writes it into its OWN config."
  [provider-id]
  (and (some? (provider-descriptor provider-id))
       (nil? (:start (auth-kinds provider-id)))
       (= :api-key (providers/auth-kind provider-id))))

(defn- api-key-instructions
  "The provider's own guidance lines (`:provider/auth-prompt-fn`) for the
   API-key dialog. Never throws — a broken prompt must not block auth."
  [provider-id]
  (try (when-let [f (:provider/auth-prompt-fn (provider-descriptor provider-id))]
         (into [] (comp (map str) (remove str/blank?)) (f)))
       (catch Throwable _ nil)))

(defn- configured-provider
  "The configured provider map for `provider-id`, or nil when the fleet does
   not carry it. Cached — this sits on the auth request path."
  [provider-id]
  (let [pid (keyword (name provider-id))]
    (first (filter (fn [p]
                     (= pid (:id p)))
                   (providers/configured-providers-cached)))))

(defn self-minted?
  "True when configuration mints this provider's credential itself (an
   `api_key_command` helper). There is no key for a human to collect, so no
   auth flow may be offered for it — a key typed into a dialog would silently
   outrank the helper on the next request."
  [provider-id]
  (try (providers/command-minted? (configured-provider provider-id)) (catch Throwable _ false)))

(defn- interactive?
  "True when `provider-id` is managed and signs in only through its own
   `:provider/auth-fn`, with no headless leg."
  [provider-id]
  (boolean (and (nil? (:start (auth-kinds provider-id)))
                (auth-health/managed? (provider-descriptor provider-id)))))

(defn supported?
  "True when `provider-id` can be authenticated over the wire — OAuth (PKCE or
   device), a plain API key, or the background `:provider/auth-fn` of a managed
   provider."
  [provider-id]
  (boolean (and (not (self-minted? provider-id))
                (or (:start (auth-kinds provider-id))
                    (interactive? provider-id)
                    (api-key-leg? provider-id)))))

(defn- refresh-fleet!
  "Auth changed the credential file, so every cached status/limits view is stale —
   and so is the shared ROUTER, which SKIPS a provider whose credential could not be
   resolved when it was built. Rebuild it here or a sign-in never reaches routing:
   the provider stays absent, and a session pinned to it degrades onto whatever other
   vendor advertises the same model name. Invalidate before the caller re-reads
   `/v1/router`."
  []
  (try (providers/rebuild-shared-router!) (catch Throwable _ nil)))

(defn- settle!
  "Auth landed: drop the cached fleet, status and limits views once, before
   publishing success."
  [provider-id]
  (auth-health/note-ok! provider-id)
  (refresh-fleet!)
  (providers/forget-provider-status! provider-id)
  (provider-limits/auth-changed! provider-id)
  nil)

(defn- signed-in!
  "A credential just landed. Settle the cached views, then pull this provider's
   LIVE model catalog in the background: for most vendors the key is what makes
   `/models` answerable at all, and the models CONFIG carries are what routing
   and every picker read. Off-thread — the flow answers now."
  [provider-id]
  (settle! provider-id)
  (providers/refresh-models-async! provider-id :provider-auth)
  nil)

(defn- interactive-legs
  "Flow legs that run a managed provider's own `auth-fn` as a background `device`
   flow. Each line that `auth-fn` prints shows as `:instructions`, so a client can
   show a fallback sign-in URL. A first-use sign-in already in flight is joined,
   so the two never run at the same time."
  [provider-id]
  {:start (fn []
            (let [lines (atom [])]
              {:kind :device :interval-ms 1000 :instructions lines :flow {:lines lines}}))
   :await (fn [{:keys [lines]}]
            (let [descriptor
                  (provider-descriptor provider-id)

                  rejected
                  (when (auth-health/rejection-status provider-id)
                    (some-> descriptor
                            :provider/get-token-fn
                            (apply [])
                            :token))]

              (auth-health/reauthenticate! provider-id descriptor rejected lines)))
   :settle #(signed-in! provider-id)})

(defn- bound-legs
  "Flow legs that keep the caller's provider context on worker and callback threads (#410)."
  [legs]
  (update-vals legs #(if (fn? %) (bound-fn* %) %)))

(defn- provider-view
  [result]
  (if-let [flow (:flow result)]
    {:ok? true
     :flow (-> flow
               (assoc :provider-id (name (:subject flow)))
               (dissoc :subject :status :message))}
    result))

(defn start-auth!
  "Begin headless auth for `provider-id`. Returns `{:ok? true :flow {…}}` with
   the public flow view, or `{:ok? false :error kw :message str}`.

   THREE kinds, ONE wire shape, so a client never special-cases a provider:
   `pkce` uses the adapter's registered callback transport and accepts `complete-auth!`;
   `device` starts its background await; `api-key` asks the client to collect a
   key and hand it back to `complete-auth!`. Even plain key providers
   are persisted BY THE DAEMON, never by the calling process. A managed provider
   with only `:provider/auth-fn` runs it as a `device` flow (`interactive-legs`)."
  [provider-id]
  (auth-flow/cancel-owner! [:provider provider-id])
  (let [{:keys [start await complete]}
        (auth-kinds provider-id)

        interactive
        (interactive? provider-id)

        shared
        (shared-project-provider-message provider-id)]

    (cond (self-minted? provider-id)
          {:ok? false
           :error :auth-self-minted
           :message (str
                      (name provider-id)
                      " mints its own credential with api_key_command — there is no key to enter")}
          (and (not interactive) (= :managed (providers/auth-kind provider-id)))
          {:ok? false
           :error :auth-managed
           :message (str (name provider-id)
                         " is managed — its credential is issued by the runtime, so there is no key"
                         " to enter or change")}
          shared {:ok? false :error :ambiguous-provider :message shared}
          (nil? (provider-descriptor provider-id))
          {:ok? false :error :unknown-provider :message (str "no registered provider " provider-id)}
          (and (nil? start) (not interactive) (not (api-key-leg? provider-id)))
          {:ok? false
           :error :auth-unsupported
           :message (str (name provider-id) " has no headless auth flow")}
          :else (try (provider-view
                       (auth-flow/start!
                         [:provider provider-id]
                         (bound-legs
                           (if interactive
                             (interactive-legs provider-id)
                             {:start (or start
                                         (fn []
                                           {:kind :api-key
                                            :instructions (api-key-instructions provider-id)}))
                              :complete (if start
                                          complete
                                          (fn [_ value]
                                            (providers/save-provider-api-key! provider-id value)))
                              :await await
                              :settle #(signed-in! provider-id)
                              :label (:provider/label (provider-descriptor provider-id))}))))
                     (catch Throwable _
                       {:ok? false
                        :error :auth-start-failed
                        :message "Could not start authorization. Try signing in again."})))))

(defn complete-auth!
  "Complete a provider flow through the same callback validation and exchange as MCP."
  [flow-id input]
  (dissoc (auth-flow/complete! :provider flow-id input) :flow))

(defn poll-auth!
  "Read a retained browser/device verdict without blocking. The verdict keeps the
   flow's current `:instructions`, so an interactive sign-in can show the lines that
   its `auth-fn` prints while it runs."
  [flow-id]
  (let [v (auth-flow/poll! :provider flow-id)]
    (merge (dissoc v :flow) (select-keys (:flow v) [:instructions]))))

(defn cancel-auth!
  "Forget a provider flow and stop its callback/device worker. Idempotent."
  [flow-id]
  (auth-flow/cancel! :provider flow-id))

(defn logout!
  "Clear `provider-id`'s persisted credentials, then invalidate the cached fleet so
   status flips on the next read.

   Two shapes of credential:
     - a registered `:logout` (OAuth/device providers) revokes the session;
     - everything else is an API key, which is cleared from the config entry.

   The CONFIG ENTRY always survives — logging out forgets the credential, never the
   provider's models/base-url. Returning `:auth-unsupported` for key providers made
   the gateway answer 400 and channels surface an ordinary logout as a fatal error."
  [provider-id]
  ;; A flow still in flight for this provider would land AFTER the logout and
  ;; silently re-authenticate it.
  (auth-flow/cancel-owner! [:provider provider-id])
  (let [logout-fn (:logout (auth-kinds provider-id))]
    (if-not logout-fn
      (try (let [cleared? (providers/clear-provider-api-key! provider-id :provider-auth-logout)]
             (settle! provider-id)
             (tel/log! :info ["provider-auth: cleared stored api key" provider-id])
             {:ok? true :status (if cleared? "logged-out" "not-authenticated")})
           (catch Throwable t
             {:ok? false :error :logout-failed :message (or (ex-message t) "logout failed")}))
      (try (logout-fn)
           (settle! provider-id)
           (tel/log! :info ["provider-auth: logged out" provider-id])
           {:ok? true :status "logged-out"}
           (catch Throwable t
             {:ok? false :error :logout-failed :message (or (ex-message t) "logout failed")})))))
