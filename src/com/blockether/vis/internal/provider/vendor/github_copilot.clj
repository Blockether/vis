(ns com.blockether.vis.internal.provider.vendor.github-copilot
  "GitHub Copilot OAuth provider - device flow authentication + token lifecycle.

   Auth flow:
   1. Device flow -> user visits github.com/login/device, enters code
   2. Poll until authorized -> receive OAuth token (`ghu_...`)
   3. Exchange OAuth token for short-lived Copilot API token
      via `api.github.com/copilot_internal/v2/token`
   4. Auto-refresh the API token before expiry

   Token detection priority (same as Copilot CLI):
   1. Persisted OAuth token in `~/.vis/github-copilot-auth.json`
   2. `COPILOT_GITHUB_TOKEN` env var
   3. `GH_TOKEN` env var
   4. `GITHUB_TOKEN` env var
   5. macOS Keychain (`copilot-cli` service) - if `security` CLI available

   Works with both Individual and Business/Enterprise plans.
   Enterprise users can pass `:enterprise-domain` for GHE."
  (:require [com.blockether.vis.internal.util :as util]
            [babashka.http-client :as http]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.provider.oauth :as oauth]))

;; Constants

(def ^:private CLIENT_ID
  "GitHub App client ID for VS Code Copilot Chat extension.
   This is the public client ID used by all Copilot integrations."
  "Iv1.b507a08c87ecfe98")

(def ^:private DEVICE_CODE_URL "https://github.com/login/device/code")

(def ^:private ACCESS_TOKEN_URL "https://github.com/login/oauth/access_token")

(def ^:private COPILOT_TOKEN_URL "https://api.github.com/copilot_internal/v2/token")

(def ^:private COPILOT_API_FALLBACK_URL "https://api.individual.githubcopilot.com")

(def ^:private COPILOT_ACCOUNT_BASE_URLS
  {:individual "https://api.individual.githubcopilot.com"
   :business "https://api.business.githubcopilot.com"
   ;; Copilot Enterprise Cloud seats report/use the business API host; there is
   ;; no public `api.enterprise.githubcopilot.com` chat/action-service host.
   ;; GHE installs still pass `:enterprise-domain` and derive `copilot-api.<domain>`.
   :enterprise "https://api.business.githubcopilot.com"})

(def ^:private COPILOT_ACCOUNT_TYPES #{:individual :business :enterprise})

(def ^:private COPILOT_PROVIDER_ID
  "The ONE registered Copilot provider. A seat tier (individual / business /
   enterprise) is something the signed-in account REPORTS - never a question put
   to a human who has no credential yet."
  :github-copilot)

(def ^:private COPILOT_PROVIDER_LABEL "GitHub Copilot")

(def ^:private COPILOT_STATIC_LIMITS {:rpm 500 :tpm 2000000})

(def ^:private COPILOT_HEADERS
  "Required headers for Copilot API calls."
  {"Editor-Version" "vscode/1.100.0"
   "Editor-Plugin-Version" "copilot-chat/0.26.7"
   "Copilot-Integration-Id" "vscode-chat"
   "User-Agent" "GitHubCopilotChat/0.26.7"})

(defn- auth-file
  "Persisted OAuth token file. A FUNCTION: native-image folds top-level `def`s at
   build time, which would bake the builder's home directory into the binary."
  ^String []
  (str (paths/vis-home) "/github-copilot-auth.json"))

(def ^:private ^:const REFRESH_MARGIN_MS
  "Refresh the Copilot API token 5 minutes before expiry."
  (* 5 60 1000))

;; HTTP helpers

(defn- json-body [body] (json/read-json (or body "") :key-fn keyword))

(defn- post-form
  "POST application/x-www-form-urlencoded through babashka.http-client;
   return parsed JSON map on HTTP 2xx, nil otherwise."
  [url params & [extra-headers]]
  (let [body
        (str/join "&"
                  (map (fn [[k v]]
                         (str (java.net.URLEncoder/encode (str k) "UTF-8")
                              "="
                              (java.net.URLEncoder/encode (str v) "UTF-8")))
                       params))

        resp
        (http/post url
                   {:headers (merge COPILOT_HEADERS
                                    {"Accept" "application/json"
                                     "Content-Type" "application/x-www-form-urlencoded"}
                                    (or extra-headers {}))
                    :body body
                    :timeout 30000
                    :throw false})

        status
        (:status resp)]

    (when (<= 200 status 299) (json-body (:body resp)))))

(defn- get-json
  "GET with Bearer auth through babashka.http-client, return parsed JSON map."
  [url bearer-token]
  (let [resp
        (http/get url
                  {:headers (merge COPILOT_HEADERS
                                   {"Accept" "application/json"
                                    "Authorization" (str "Bearer " bearer-token)})
                   :timeout 30000
                   :throw false})

        status
        (:status resp)]

    (if (<= 200 status 299)
      (json-body (:body resp))
      (throw (ex-info (str "GitHub API returned " status)
                      {:status status :body (:body resp) :url url})))))

;; Token persistence

(defn- auth-json-key
  "JSON key -> engine keyword. What we write is snake_case (`oauth_token`);
   the kebab spelling older builds persisted reads back onto the same key."
  [k]
  (keyword (str/replace (name k) "_" "-")))

(defn- load-auth-file
  "Load persisted auth state from ~/.vis/github-copilot-auth.json.
   Returns map or nil."
  []
  (let [f (io/file (auth-file))]
    (when (.exists f)
      (try (json/read-json (slurp f) :key-fn auth-json-key) (catch Exception _ nil)))))

(defn- save-auth-file!
  "Persist auth state to ~/.vis/github-copilot-auth.json through the ONE JSON
   boundary (`oauth/auth-json-str`): snake_case string keys, total encoding."
  [auth-state]
  (paths/spit-private! (auth-file) (oauth/auth-json-str auth-state)))

(defn- normalize-account-type
  [value]
  (let [raw (cond (keyword? value) (name value)
                  (string? value) value
                  :else nil)]
    (when-let [s (some-> raw
                         str/lower-case
                         str/trim
                         not-empty)]
      (let [account-type (keyword s)]
        (when (contains? COPILOT_ACCOUNT_TYPES account-type) account-type)))))

(defn- env-account-type
  []
  (or (normalize-account-type (System/getenv "VIS_GITHUB_COPILOT_ACCOUNT_TYPE"))
      (normalize-account-type (System/getenv "GITHUB_COPILOT_ACCOUNT_TYPE"))))

(defn- auth-account-type [] (normalize-account-type (:account-type (load-auth-file))))

(defn- credential-account-type
  "Seat tier of the credential ON THIS MACHINE: forced by env, else the tier
   recorded for the token once the account reported it, else `:individual` for a
   bare token (env var / Copilot CLI keychain) that names none.

   Display and host-fallback only. The tier is NOT an identity: one OAuth token
   file holds one Copilot account and it drives one provider."
  []
  (or (env-account-type) (auth-account-type) :individual))

(defn- remember-account-type!
  "Persist an OBSERVED seat tier so status can name it without a network call.
   Writes only when the recorded tier actually changed."
  [account-type]
  (when-let [auth (load-auth-file)]
    (when (and account-type (not= account-type (normalize-account-type (:account-type auth))))
      (save-auth-file! (assoc auth :account-type (name account-type))))))

(defn- delete-auth-file!
  "Remove persisted auth state."
  []
  (paths/delete-private! (auth-file)))

;; Token detection - env vars, keychain, persisted file

(defn- env-token
  "Check env vars in Copilot CLI priority order."
  []
  (or (System/getenv "COPILOT_GITHUB_TOKEN")
      (System/getenv "GH_TOKEN")
      (System/getenv "GITHUB_TOKEN")))

(defn- read-keychain-token
  "Read the OAuth token from macOS Keychain (copilot-cli service).
   Returns token string or nil. Silent on non-macOS or missing entry."
  []
  (when (= "Mac OS X" (System/getProperty "os.name"))
    (try (let [proc
               (-> (ProcessBuilder. ["security" "find-generic-password" "-s" "copilot-cli" "-a"
                                     "github.com" "-w"])
                   (.redirectErrorStream true)
                   (.start))

               out
               (str/trim (slurp (.getInputStream proc)))

               ok
               (.waitFor proc 5 java.util.concurrent.TimeUnit/SECONDS)]

           (when (and ok (zero? (.exitValue proc)) (not (str/blank? out))) out))
         (catch Exception e (cancellation/preserve-interrupt! e) nil))))

(def ^:private keychain-ttl-ms "How long one Keychain answer, a token or none, stays valid." 60000)

(def ^:private keychain-cache
  "`{:at-ms read-time :token token-or-nil}` of the last Keychain read."
  (atom nil))

(defn- keychain-token
  "The copilot-cli Keychain token, read again at most once per [[keychain-ttl-ms]].
   Model pickers detect credentials on every read, and each Keychain read starts
   a `security` process."
  ([] (keychain-token (util/now-ms)))
  ([now-ms]
   (let [{:keys [at-ms token]} @keychain-cache]
     (if (and at-ms (< (- (long now-ms) (long at-ms)) (long keychain-ttl-ms)))
       token
       (let [token (read-keychain-token)]
         (reset! keychain-cache {:at-ms now-ms :token token})
         token)))))

(defn detect-oauth-token
  "Detect an existing OAuth token from all known sources.
   Returns {:oauth-token str :source keyword} or nil."
  []
  (or
    ;; 1. Persisted auth file
    (when-let [auth (load-auth-file)]
      (when-let [t (:oauth-token auth)]
        (cond-> {:oauth-token t :source :auth-file}
          (normalize-account-type (:account-type auth))
          (assoc :account-type (normalize-account-type (:account-type auth))))))
    ;; 2. Env vars
    (when-let [t (env-token)]
      {:oauth-token t :source :env-var})
    ;; 3. macOS Keychain
    (when-let [t (keychain-token)]
      {:oauth-token t :source :keychain})))

;; OAuth Device Flow

(defn start-device-flow!
  "Start the GitHub OAuth device flow.
   Returns {:user-code :verification-uri :device-code :interval :expires-in}.
   The caller must display user-code and verification-uri to the user."
  ([] (start-device-flow! nil))
  ([{:keys [enterprise-domain]}]
   (let [url
         (if enterprise-domain
           (str "https://" enterprise-domain "/login/device/code")
           DEVICE_CODE_URL)

         resp
         (post-form url {"client_id" CLIENT_ID "scope" "read:user"})]

     (when-not resp
       (throw (ex-info "Failed to start device flow - no response from GitHub" {:url url})))
     {:user-code (:user_code resp)
      :verification-uri (:verification_uri resp)
      :device-code (:device_code resp)
      :interval (or (:interval resp) 5)
      :expires-in (or (:expires_in resp) 900)})))

(defn poll-for-token!
  "Poll GitHub for the OAuth access token after user has authorized.
   Blocks until authorized, denied, or expired.
   Returns {:oauth-token str} on success, throws on failure.

   `device-code` - from start-device-flow!
   `interval`    - poll interval in seconds (from start-device-flow!)
   `expires-in`  - max wait in seconds"
  ([device-code interval] (poll-for-token! device-code interval 900 nil))
  ([device-code interval expires-in] (poll-for-token! device-code interval expires-in nil))
  ([device-code interval expires-in {:keys [enterprise-domain]}]
   (let [account-type
         (credential-account-type)

         url
         (if enterprise-domain
           (str "https://" enterprise-domain "/login/oauth/access_token")
           ACCESS_TOKEN_URL)

         deadline
         (+ (util/now-ms) (* (long (or expires-in 900)) 1000))

         interval-ms
         (long (* (max 5 (long (or interval 5))) 1000))]

     (loop []

       (when (> (util/now-ms) deadline)
         (throw (ex-info "Device flow expired - user did not authorize in time" {})))
       (Thread/sleep interval-ms)
       (let [resp (post-form url
                             {"client_id" CLIENT_ID
                              "device_code" device-code
                              "grant_type" "urn:ietf:params:oauth:grant-type:device_code"})]
         (cond (:access_token resp) (let [oauth-token (:access_token resp)]
                                      (save-auth-file! {:oauth-token oauth-token
                                                        :refresh-token (:refresh_token resp)
                                                        :account-type (name account-type)
                                                        :created-at (util/now-ms)})
                                      {:oauth-token oauth-token})
               (= "authorization_pending" (:error resp)) (recur)
               (= "slow_down" (:error resp)) (do (Thread/sleep 5000) (recur))
               :else (throw (ex-info (str
                                       "Device flow failed: "
                                       (or (:error_description resp) (:error resp) "unknown error"))
                                     {:response resp}))))))))

;; Copilot API Token Exchange + Refresh

(def ^:private COPILOT_POLICY_MODELS
  ["claude-haiku-4.5" "claude-haiku-5.5" "claude-sonnet-4" "claude-sonnet-4.5" "claude-sonnet-4.6"
   "claude-sonnet-5" "claude-sonnet-5.5" "claude-fable-5" "claude-fable-5.1" "claude-fable-5.2"
   "claude-opus-4.5" "claude-opus-4.6" "claude-opus-4.7" "claude-opus-4.8" "claude-opus-5.5" "gpt-5"
   "gpt-5-mini" "gpt-5.1" "gpt-5.1-codex" "gpt-5.1-codex-max" "gpt-5.1-codex-mini" "gpt-5.2"
   "gpt-5.2-codex" "gpt-5.3-codex" "gpt-5.4" "gpt-5.4-mini" "gpt-6-sol" "gpt-6-luna" "gpt-6.1-sol"
   "gpt-6.2-sol" "gpt-6.2-astra" "gpt-4.1" "gpt-4o" "gemini-2.5-pro" "gemini-3-flash-preview"
   "gemini-3-pro-preview" "gemini-3.1-pro-preview" "grok-code-fast-1"])

(defn- valid-copilot-host?
  [host]
  (and (string? host)
       (re-matches #"(?i)[a-z0-9][a-z0-9.-]*\.githubcopilot\.com" host)
       (not (str/includes? host "/"))
       (not (str/includes? host "@"))))

(defn- host-url [host] (when (valid-copilot-host? host) (str "https://" host)))

(defn- endpoint-api-url [response] (get-in response [:endpoints :api]))

#_{:clj-kondo/ignore [:unused-private-var]}

#_{:clj-kondo/ignore [:unused-private-var]}

(defn- copilot-base-url-from-token
  [token]
  (when-let [[_ proxy-host] (re-find #"(?:^|;)proxy-ep=([^;]+)" (or token ""))]
    (host-url proxy-host)))

(defn- copilot-api-base-url
  "ROOT Copilot API host for the account (no `/v1`). Source of truth is the
   token-exchange `endpoints.api` - the seat-tier host map and
   `COPILOT_API_FALLBACK_URL` are only fallbacks for when the token response
   carries no endpoints. NEVER guess the host from the recorded tier when the
   token tells us: an Enterprise Cloud seat still reports
   `endpoints.api = api.business.githubcopilot.com`, and
   `api.enterprise.githubcopilot.com` does not exist (-> 404). Used for the
   model-policy endpoint (root) and as the base for `copilot-llm-base-url`."
  [_token response enterprise-domain]
  ;; Token `proxy-ep` is NES/inline-completion traffic. Chat models use
  ;; account API host; `/messages` and proxy chat return 404/model-missing.
  (or (endpoint-api-url response)
      (when-not (str/blank? enterprise-domain) (str "https://copilot-api." enterprise-domain))
      (get COPILOT_ACCOUNT_BASE_URLS (credential-account-type))
      COPILOT_API_FALLBACK_URL))

(defn- ensure-api-version
  "Copilot serves Claude at `/v1/messages` and GPT at `/v1/responses`, so the
   LLM base-url MUST carry the `/v1` API-version segment. The token-exchange
   `endpoints.api` and the account fallback hosts are bare roots (no `/v1`), so
   the base svar receives must be suffixed — otherwise `{base}/messages` hits
   `…/messages` and the proxy returns `404 page not found`. Idempotent."
  [base-url]
  (when base-url
    (let [trimmed (str/replace base-url #"/+$" "")]
      (if (str/ends-with? trimmed "/v1") trimmed (str trimmed "/v1")))))

(defn- copilot-llm-base-url
  "Account API host WITH the `/v1` API-version segment - the base svar uses to
   reach `/v1/messages` (Claude) and `/v1/responses` (GPT)."
  [token response enterprise-domain]
  (ensure-api-version (copilot-api-base-url token response enterprise-domain)))

(defn- enable-copilot-model!
  [token api-url model-id]
  (try (let [resp (http/post (str api-url "/models/" model-id "/policy")
                             {:headers (merge COPILOT_HEADERS
                                              {"Content-Type" "application/json"
                                               "Authorization" (str "Bearer " token)
                                               (str "openai-" "inten" "t") "chat-policy"
                                               "x-interaction-type" "chat-policy"})
                              :body "{\"state\":\"enabled\"}"
                              :timeout 30000
                              :throw false})]
         (<= 200 (:status resp) 299))
       (catch Throwable _ false)))

(defn- enable-known-copilot-models!
  [token api-url]
  (let [results (doall (pmap #(enable-copilot-model! token api-url %) COPILOT_POLICY_MODELS))]
    {:attempted (count COPILOT_POLICY_MODELS) :enabled (count (filter true? results))}))

;; Cached Copilot API token. Shape: {:token str :expires-at-ms long :oauth-token str}
(defonce ^:private token-cache (atom nil))

(defn- cached-token-usable?
  "True when a cached Copilot token map may still be SERVED: it carries a token,
   its hard expiry is still in the future, and we are BEFORE its
   proactive-refresh deadline.

   `:refresh-at-ms` honors GitHub's `refresh_in` (refresh after N seconds) - the
   AUTHORITATIVE refresh signal - instead of holding the token until `expires_at`.
   Accounts whose `refresh_in` is far shorter than `expires_at - now` otherwise
   keep a token the LLM proxy already rejects (`IDE token expired`), and the 401
   recovery loop, trusting `expires_at`, re-serves/re-mints it forever without
   converging. Falls back to `expires_at - REFRESH_MARGIN_MS` for caches minted
   before `:refresh-at-ms` existed."
  [cached ^long now]
  (let [hard
        (long (or (:expires-at-ms cached) 0))

        refresh-at
        (long (or (:refresh-at-ms cached) (- hard (long REFRESH_MARGIN_MS))))]

    (boolean (and cached (:token cached) (> hard now) (< now refresh-at)))))

(defn- exchange-for-copilot-token!
  "Exchange an OAuth token for a short-lived Copilot API token.
   Returns {:token str :expires-at-ms long :api-url str}. `:api-url` is the LLM
   base WITH `/v1` (`{host}/v1`), derived from the token's `endpoints.api`."
  [oauth-token & [{:keys [enterprise-domain]}]]
  (let [url
        (if enterprise-domain
          (str "https://api." enterprise-domain "/copilot_internal/v2/token")
          COPILOT_TOKEN_URL)

        resp
        (get-json url oauth-token)]

    (when-not (:token resp)
      (throw (ex-info "Copilot token exchange failed - no token in response"
                      {:response resp :url url})))
    (let [token
          (:token resp)

          now
          (util/now-ms)

          hard-ms
          (* (long (:expires_at resp)) 1000)

          refresh-in
          (:refresh_in resp)]

      {:token token
       :expires-at-ms hard-ms
       ;; `refresh_in` (seconds) is GitHub's AUTHORITATIVE proactive-refresh
       ;; signal — refresh once it elapses, NOT at `expires_at`. Accounts whose
       ;; `refresh_in` is far shorter than `expires_at - now` otherwise keep a
       ;; token the proxy already rejects ("IDE token expired"), storming the 401
       ;; recovery loop. Clamp to the hard expiry; ALWAYS subtract the fixed
       ;; margin (skew + round-trip slack) from whichever expiry is sooner, so
       ;; the `refresh_in` branch never serves a token right up to the soft
       ;; deadline — matching the margin the anthropic/openai-codex providers keep.
       :refresh-at-ms (- (if refresh-in (min hard-ms (+ now (* (long refresh-in) 1000))) hard-ms)
                         (long REFRESH_MARGIN_MS))
       :api-url (copilot-llm-base-url token resp enterprise-domain)
       :account-type (credential-account-type)
       :sku (or (:sku resp) (:access_type_sku resp))
       :oauth-token oauth-token})))

(defn- cache-account
  "Stable prompt-cache account of one GitHub sign-in. The short-lived Copilot token
   renews often; the OAuth token behind it stays until the next sign-in."
  [oauth-token]
  (when (util/non-blank-string? oauth-token)
    (str "github-oauth:" (util/sha256-hex oauth-token))))

(defn- exchange-and-cache!
  "Exchange the OAuth token for a new Copilot API token and cache it.
   `trigger` is :expired or :rejected-token. Every exchange is logged once
   through `oauth/log-refresh!`, also when no OAuth token is on file."
  [cached opts trigger]
  (let [entry
        {:store :github-copilot :trigger trigger :started-ms (util/now-ms)}

        oauth-token
        (or (:oauth-token cached) (:oauth-token (detect-oauth-token)))]

    (when-not oauth-token
      (oauth/log-refresh! (assoc entry :outcome :no-refresh-token))
      (throw (ex-info (str "No GitHub Copilot OAuth token found. Run `vis-agent providers auth "
                           (name COPILOT_PROVIDER_ID)
                           "` to authenticate.")
                      {:type :vis/copilot-not-authenticated})))
    (let [fresh (try (exchange-for-copilot-token! oauth-token opts)
                     (catch Throwable e
                       (oauth/log-refresh! (assoc entry
                                             :outcome :failed
                                             :error e))
                       (throw e)))]
      (reset! token-cache (assoc fresh :oauth-token oauth-token))
      (oauth/log-refresh! (assoc entry :outcome :refreshed))
      {:token (:token fresh)
       :api-url (:api-url fresh)
       :account-type (:account-type fresh)
       :llm-headers COPILOT_HEADERS
       :cache-account (cache-account oauth-token)})))

(defn get-copilot-token!
  "Get a valid Copilot API token, refreshing if needed.
   Uses cached token if still valid, otherwise exchanges the OAuth token.
   Returns {:token str :api-url str :llm-headers map} or throws.

   Opts:
     :enterprise-domain - for GHE (e.g. \"github.mycompany.com\")"
  ([] (get-copilot-token! nil))
  ([opts]
   (let [cached
         @token-cache

         now
         (util/now-ms)]

     (if (cached-token-usable? cached now)
       ;; Cached token is still valid. Reuse the LLM base captured at exchange
       ;; (the token's authoritative `endpoints.api` + `/v1`). Only re-derive
       ;; when an older cache lacks it — and even then via `copilot-llm-base-url`
       ;; so the `/v1` segment is never dropped (bare host → `…/messages` 404)
       ;; and stale `proxy-ep` traffic is not re-introduced.
       {:token (:token cached)
        :api-url (or (ensure-api-version (:api-url cached))
                     (copilot-llm-base-url (:token cached) {} nil))
        :account-type (credential-account-type)
        :llm-headers COPILOT_HEADERS
        :cache-account (cache-account (:oauth-token cached))}
       (exchange-and-cache! cached opts :expired)))))

;; CLI helpers

(defn authenticated?
  "True if we have a usable OAuth token from any source."
  []
  (some? (detect-oauth-token)))

(defn status
  "Return a status map describing the current auth state.
   {:is-authenticated bool :source keyword :oauth-token-preview str
    :account-type keyword :copilot-token-valid? bool :expires-in-ms long}

   `:account-type` REPORTS the seat tier of the account that signed in; it is
   never asked for up front. One token file holds ONE Copilot account, so there
   is one sign-in to describe."
  []
  (let [detected
        (detect-oauth-token)

        cached
        @token-cache

        now
        (util/now-ms)]

    (cond-> {:is-authenticated (some? detected) :account-type (credential-account-type)}
      detected
      (assoc :source
        (:source detected) :oauth-token-preview
        (let [t (:oauth-token detected)]
          (str (subs t 0 (min 8 (count t))) "...")))

      (and detected cached (:token cached))
      (assoc :copilot-token-valid?
        (> (long (:expires-at-ms cached)) now) :expires-in-ms
        (- (long (:expires-at-ms cached)) now) :api-url
        (:api-url cached)))))

(defn logout!
  "Clear all cached and persisted tokens."
  []
  (reset! token-cache nil)
  (reset! keychain-cache nil)
  (delete-auth-file!)
  :logged-out)

;; Dynamic quota / limits

(defn- parse-epoch-ms
  [value]
  (cond (number? value) (long
                          (if (> (double value) 100000000000.0) value (* 1000.0 (double value))))
        (string? value) (try (.toEpochMilli (java.time.Instant/parse value))
                             (catch Throwable _
                               (try (.toEpochMilli (.toInstant (.atStartOfDay
                                                                 (java.time.LocalDate/parse value)
                                                                 java.time.ZoneOffset/UTC)))
                                    (catch Throwable _ nil))))
        :else nil))

(defn- quota-row
  "Normalize one `quota_snapshots` entry into a limit row.

   GitHub lies twice in this payload, and both lies used to reach the footer:

   1. UNLIMITED buckets (`unlimited true`, `entitlement 0`, `remaining 0`) are
      reported with `percent_remaining 100.0`. Rendering that verbatim claims a
      full tank on a bucket that has no tank at all — that is the \"shows 100,
      I really have 0\" report. Such a row is now flagged `:is-unlimited true`
      and carries NO numbers, so every renderer prints `unlimited`.
   2. A metered bucket goes NEGATIVE once overspent (`remaining -32` of
      `entitlement 1500`, `has_quota false`). `:remaining` is clamped at 0 and
      the row says it is exhausted, instead of quietly rendering `-32 left`.

   `:used` keeps the raw (unclamped) spend so overage stays visible."
  [reset-ms [quota-key quota]]
  (let [id
        (keyword (name quota-key))

        label
        (-> (name quota-key)
            (str/replace "_" " ")
            (str/replace "-" " ")
            str/capitalize)

        raw-remaining
        (:remaining quota)

        limit
        (or (:entitlement quota) (:limit quota))

        pct
        (:percent_remaining quota)

        unlimited?
        (true? (:unlimited quota))

        exhausted?
        (and (not unlimited?)
             (or (and (number? raw-remaining) (not (pos? (double raw-remaining))))
                 (false? (:has_quota quota))))

        overage?
        (and (number? raw-remaining) (neg? (double raw-remaining)))

        note
        (cond unlimited? "unlimited (token-based billing)"
              exhausted? (str (when (number? pct)
                                (String/format java.util.Locale/ROOT
                                               "%.1f%% remaining - "
                                               (object-array [(double pct)])))
                              "quota exhausted"
                              (when overage?
                                (String/format java.util.Locale/ROOT
                                               " (%.0f over)"
                                               (object-array [(- (double raw-remaining))])))
                              (if (true? (:overage_permitted quota))
                                "; overage billing applies"
                                "; requests are rejected until it resets"))
              (number? pct)
              (String/format java.util.Locale/ROOT "%.1f%% remaining" (object-array [(double pct)]))
              :else nil)]

    (cond-> {:id id
             :label label
             :scope :account
             :kind :requests
             :precision :exact
             :source :provider-api
             :is-unlimited unlimited?}
      (and (not unlimited?) (number? raw-remaining))
      (assoc :remaining (max 0.0 (double raw-remaining)))

      (and (not unlimited?) (number? limit))
      (assoc :limit (double limit))

      (and (not unlimited?) (number? raw-remaining) (number? limit))
      (assoc :used (double (- (double limit) (double raw-remaining))))

      note
      (assoc :note note)

      reset-ms
      (assoc :window {:kind :calendar :unit :month :resets-at-ms reset-ms}))))

(defn- quota-map-rows [reset-ms quotas] (if (map? quotas) (mapv #(quota-row reset-ms %) quotas) []))

(defn- limited-quota-rows
  [reset-ms usage]
  (let [remaining
        (:limited_user_quotas usage)

        monthly
        (:monthly_quotas usage)]

    (if (and (map? remaining) (map? monthly))
      (mapv (fn [[k rem]]
              (quota-row reset-ms [k {:remaining rem :entitlement (get monthly k)}]))
            remaining)
      [])))

(defn- fetch-user-usage!
  [oauth-token]
  (let [resp
        (http/get "https://api.github.com/copilot_internal/user"
                  {:headers (merge COPILOT_HEADERS
                                   {"Accept" "application/json"
                                    "Authorization" (str "Bearer " oauth-token)
                                    "X-GitHub-Api-Version" "2025-04-01"})
                   :timeout 30000
                   :throw false})

        status
        (:status resp)

        body
        (:body resp)]

    (if (<= 200 status 299)
      (json-body body)
      (throw (ex-info (str "GitHub Copilot usage request failed: HTTP " status)
                      {:type :provider/github-copilot-usage-error :status status :body body})))))

(def ^:private UNAUTHENTICATED_LIMITS
  {:status :unauthenticated
   :dynamic {:limits [] :note "Authenticate GitHub Copilot to fetch dynamic quota data."}})

(defn- dynamic-limits!
  []
  (if-let [{:keys [oauth-token]} (detect-oauth-token)]
    (let [usage (fetch-user-usage! oauth-token)
          reset-ms (or (parse-epoch-ms (:quota_reset_date usage))
                       (parse-epoch-ms (:limited_user_reset_date usage)))
          rows (let [snapshots (:quota_snapshots usage)]
                 (if (seq snapshots)
                   (quota-map-rows reset-ms snapshots)
                   (limited-quota-rows reset-ms usage)))]

      {:status :ok
       :dynamic {:limits rows
                 :note (str "Copilot plan: "
                            (or (:copilot_plan usage) (:access_type_sku usage) "unknown"))}})
    UNAUTHENTICATED_LIMITS))

(defn- observe-account-type!
  "Record the seat tier the ACCOUNT reports, so nobody has to tell Vis which
   Copilot they bought. Best-effort: an unreachable endpoint, or a plan name
   outside `COPILOT_ACCOUNT_TYPES`, leaves the recorded tier alone."
  []
  (try (when-let [{:keys [oauth-token]} (detect-oauth-token)]
         (let [usage (fetch-user-usage! oauth-token)]
           (remember-account-type! (normalize-account-type (or (:copilot_plan usage)
                                                               (:access_type_sku usage))))))
       (catch Exception e (cancellation/preserve-interrupt! e) nil)))

(defn- force-refresh-fn
  "Build the runtime 401-recovery hook.

   `get-copilot-token!` only re-exchanges when the cached Copilot API token
   is locally expired, so a token that is locally-valid but rejected
   server-side (revoked/rotated by another client) would never be replaced.
   This hook drops the in-process cache and forces a fresh OAuth-token ->
   Copilot-API-token exchange. Throws when no OAuth token is on file."
  []
  ;; Copilot's GitHub OAuth token is STABLE (no rotation, so no
  ;; invalid_grant), but a 401 storm would still stampede the
  ;; OAuth->Copilot exchange. One lock single-flights it: the first caller
  ;; exchanges, the rest reuse the now-valid cache.
  (let [lock
        (oauth/new-lock)

        ;; REUSE: a concurrent caller may have re-exchanged while this one
        ;; waited for the lock — if the cache is valid again, return it
        ;; (get-copilot-token! reads the cache without exchanging). `rejected`
        ;; is the token the server just 401'd: never reuse it — a still-cached
        ;; but revoked token would otherwise be handed straight back and 401 again.
        reuse
        (fn [rejected]
          (let [cached @token-cache]
            (when (and (cached-token-usable? cached (util/now-ms)) (not= rejected (:token cached)))
              (get-copilot-token!))))

        ;; REFRESH: drop the cache and force one fresh exchange.
        refresh!
        (fn [trigger]
          (reset! token-cache nil)
          (exchange-and-cache! nil nil trigger))]

    (fn ([] (oauth/single-flight! lock #(reuse nil) #(refresh! :expired)))
      ([rejected] (oauth/single-flight! lock #(reuse rejected) #(refresh! :rejected-token))))))

(defn- limits!
  "Quota for the signed-in Copilot account. `dynamic-limits!` already reports
   `:unauthenticated` when no credential is on file."
  []
  (assoc (dynamic-limits!)
    :provider-id COPILOT_PROVIDER_ID
    :static COPILOT_STATIC_LIMITS))

;; Provider registration
;;
;; Loading this namespace plugs the GitHub Copilot provider into the
;; generic registry. The CLI's `vis-agent providers` tree lists every registered
;; provider; the runtime's token-resolution path looks providers up
;; by id. Drop this jar (or pick another `vis-provider-*` package)
;; to swap providers without touching vis-runtime.
(require '[com.blockether.svar.core :as svar])

(defn- interactive-auth!
  "Wrap the multi-step device flow into one fn the CLI / TUI can
   call uniformly. `printer-fn` is invoked for every status line so
   the caller controls the output channel (stdout, TUI dialog, ...).

   Nothing is asked about the account: the device flow signs in, then the
   account itself tells us which seat tier it is."
  ([printer-fn] (interactive-auth! printer-fn nil))
  ([printer-fn opts]
   (let [print!
         (or printer-fn (constantly nil))

         credential
         (detect-oauth-token)]

     (if credential
       (do (print! "  Already authenticated with GitHub Copilot.")
           (print! (str "  Account type: " (name (credential-account-type))))
           (print! "  Run `vis-agent providers status github-copilot` for details.")
           (print! "  Run `vis-agent providers logout github-copilot` first to re-authenticate.")
           :already-authenticated)
       (let [{:keys [user-code verification-uri device-code interval expires-in]}
             (start-device-flow! opts)]
         (print! "")
         (print! (str "  1. Open: " verification-uri))
         (print! (str "  2. Enter code: " user-code))
         (print! "")
         (print! "  Waiting for authorization...")
         (poll-for-token! device-code interval expires-in opts)
         (observe-account-type!)
         (print! (str "  Account type: " (name (credential-account-type))))
         (let [{:keys [token api-url]} (get-copilot-token! opts)
               ;; Model-policy lives at the ROOT host (`{host}/models/.../policy`),
               ;; not under `/v1` - strip the LLM-base version segment.
               policy-root (str/replace (or api-url "") #"/v1/?$" "")
               {:keys [attempted enabled]} (enable-known-copilot-models! token policy-root)]

           (print! (str "  Enabled " enabled "/" attempted " known Copilot model policies.")))
         (print! "  ✓ Authenticated! GitHub Copilot is ready.")
         :ok)))))

(defn- auth-start
  "Headless leg 1 of GitHub Copilot device-flow OAuth - the wire-drivable twin
   of `interactive-auth!`. Starts the device flow and returns the fields a
   remote client SHOWS the user (`:user-code`, `:verification-uri`) plus the
   OPAQUE `:flow` the daemon hands back to `auth-await`.

   Device flow is the best remote UX of the three OAuth providers: nothing has
   to be pasted back, so a phone can complete it unaided."
  []
  (let [{:keys [user-code verification-uri device-code interval expires-in]} (start-device-flow!
                                                                               nil)]
    {:kind :device
     :url verification-uri
     :user-code user-code
     :verification-uri verification-uri
     :interval-ms (* 1000 (long (or interval 5)))
     :expires-in-ms (* 1000 (long (or expires-in 900)))
     :instructions ["Open the verification URL." "Enter the code shown above."
                    "This finishes on its own - nothing to paste back."]
     :flow {:device-code device-code :interval interval :expires-in expires-in}}))

(defn- auth-await
  "Headless leg 2: BLOCK until GitHub confirms the device authorization, then
   persist credentials and enable the known Copilot model policies — exactly
   what `interactive-auth!` does, minus the printing. Callers that must not
   block (the gateway) run this on their own thread."
  [{:keys [device-code interval expires-in]}]
  (poll-for-token! device-code interval expires-in)
  (observe-account-type!)
  (let [{:keys [token api-url]}
        (get-copilot-token!)

        policy-root
        (str/replace (or api-url "") #"/v1/?$" "")]

    (enable-known-copilot-models! token policy-root))
  {:status :ok})

(def ^:private routing-policy
  "Copilot's routing policy.

  `:initiator-header` is how Copilot bills: it charges a FULL premium
  interaction for every request it believes a person started, and a MISSING
  `X-Initiator` counts as `user`. Vis marks only a turn's first iteration as
  `user`; tool-call continuations and background calls are `agent`.

  `:adaptive-reasoning-models`: Claude on Copilot rides the native
  `/v1/messages` wire, where depth is `output_config.effort` and Claude's
  adaptive thinking decides for itself whether a casual message is worth
  thinking about, so casual chat carries no reasoning level."
  {:preset-rank 4
   ;; Flat-fee seat: the last titling choice, after the coding plans.
   :title-rank 4
   :initiator-header "X-Initiator"
   :adaptive-reasoning-models "(?i)claude"})

;; ONE transparent provider for the Copilot account, one OAuth login. Copilot
;; serves two cacheable wires behind that single token, BOTH under `/v1`:
;;   - Claude      -> native Anthropic `/v1/messages` (signed thinking + cache_control)
;;   - GPT / Codex -> OpenAI `/v1/responses`           (reasoning-item persistence + caching)
;; Because base-url is per-provider but api-style is per-MODEL (svar reads
;; `(or (:api-style model-map) (:api-style provider))` at request build), one
;; provider with base-url `…/v1` routes Claude to `/v1/messages` and GPT to
;; `/v1/responses` off the same root. svar's `:github-copilot` KNOWN overlay
;; supplies each model's wire (Claude→:anthropic, GPT→:openai-compatible-responses),
;; read straight off that single catalog entry.
;;
;; Gemini / Grok are intentionally dropped: their only Copilot surface is the
;; ROOT `/chat/completions` (404 under /v1), which does NOT cache the prompt
;; prefix — agent loops there re-read context every turn and repeat work.
;; default-models now come from svar (single source) via provider-default-models.

(defn- provider-entry
  "The ONE Copilot provider: both cacheable wires under a single `.../v1`
   base-url and a single token/auth/status/limits set. Claude models resolve to
   the Anthropic wire (`/v1/messages`) and GPT/Codex to the Responses wire
   (`/v1/responses`) via svar's per-model api-style overlay; `:responses-path`
   is provider-scoped but harmless to the Anthropic path (which appends
   `/messages` itself)."
  []
  {:provider/id COPILOT_PROVIDER_ID
   :provider/label COPILOT_PROVIDER_LABEL
   :provider/status-fn #'status
   :provider/logout-fn #'logout!
   :provider/detect-fn #'detect-oauth-token
   :provider/auth-fn #'interactive-auth!
   :provider/auth-start-fn #'auth-start
   :provider/auth-await-fn #'auth-await
   :provider/get-token-fn #'get-copilot-token!
   :provider/refresh-token-fn (force-refresh-fn)
   :provider/limits-fn #'limits!
   :provider/preset {;; Bootstrap host only: every call re-derives the base from
                     ;; the token's own `endpoints.api`, so a business or
                     ;; enterprise seat is never pinned to this default.
                     :base-url (str COPILOT_API_FALLBACK_URL "/v1")
                     :api-style :anthropic
                     :responses-path "/responses"
                     ;; sol may legitimately spend several minutes reasoning before its
                     ;; first byte. Keep the gateway backstop outside that measured
                     ;; prefill envelope; project config can still override every value.
                     :network {:timeout-ms 900000
                               :ttft-timeout-ms 240000
                               :first-byte-timeout-ms 240000
                               :idle-timeout-ms 120000
                               :semantic-timeout-ms 300000}
                     :default-models (svar/provider-default-models COPILOT_PROVIDER_ID)}
   :provider/policy routing-policy})

(defn register!
  []
  (extension/register-extension!
    (extension/extension
      {:ext/name "provider-github-copilot"
       :ext/description "GitHub Copilot OAuth/token-exchange provider (device flow, any seat tier)."
       :ext/version "0.4.1"
       :ext/author "Blockether"
       :ext/owner "vis"
       :ext/license "Apache-2.0"
       :ext/providers [(provider-entry)]})))
