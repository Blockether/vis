(ns com.blockether.vis.internal.extension.provider-callbacks
  "Build provider descriptors and convert callback results for extension SDKs."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.validation :as config-validation]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [taoensso.telemere :as tel]))

;; ── Providers: DECODED against a declared shape, never walked ────────────────
;; A typed `vis.Provider(...)` declaration -> a canonical provider descriptor entry, and a
;; provider CALLABLE's return -> the map the host schema behind it already
;; declares. There is ONE mechanism: `decode`, driven by a per-contract table of
;; engine key -> the coercion that key's spec demands (`token-fields`,
;; `status-fields`, `limits-fields`, `preset-fields`). A key the table does not
;; name keeps its Python spelling through `wire/engine-key` — the gateway's own
;; `wire-key` inverse, so this namespace owns no second spelling rule — and its
;; VALUE UNTOUCHED.
;;
;; Nothing recurses into data we did not declare. That is the whole point: an
;; author's `llm_headers` / `extra_body` reach svar exactly as written, in the
;; same string-keyed shape a Clojure provider returns
;; (`catalog/agent-initiator-headers` answers `{"X-Initiator" "agent"}`), and
;; a key nobody declared can never be re-typed behind the author's back — which
;; is how `is_unlimited` once became `:unlimited?` and made every Python limits
;; report fail `provider-limits/::limit-row`.
;;
;; base-url/api-style/default-models in `:preset` flow through
;; `catalog/base-url` into svar's router, so a pure-Python provider
;; actually serves model calls once the user configures it.

(defn- as-str [v] (when (some? v) (str v)))

(defn- as-kw [v] (when (some? v) (clojure.core/keyword (str v))))

(defn- as-bool [v] (when (some? v) (boolean v)))

(defn- as-flag
  "A DECLARED Python boolean: true only when the author actually wrote `True`.

   Never truthiness. The value arrives as JSON, so anything that is not a real
   boolean - a string, a dict, a sealed callable - declared nothing."
  [v]
  (boolean (and (boolean? v) v)))

(defn- as-long [v] (when (number? v) (long v)))

(defn- as-num [v] (when (number? v) v))

(defn- as-strs [v] (when (sequential? v) (mapv str v)))

(defn- decode
  "Decode ONE map against `fields` (engine key -> 1-arg coercion). Every key is
   named through `wire/engine-key`; a key `fields` declares is coerced, and every
   other entry's value passes through as-is. One level, by declaration — this is
   deliberately not a walker."
  [fields m]
  (when (map? m)
    (reduce-kv (fn [acc k v]
                 (let [kk
                       (wire/engine-key k)

                       f
                       (get fields kk)]

                   (assoc acc kk (if f (f v) v))))
               {}
               (into {} m))))

(defn- decoder
  "`fields` as a coercion, for a declared SUBMAP."
  [fields]
  (fn [v]
    (decode fields v)))

(defn- decoder-rows
  "`fields` as a coercion, for a declared vector of submaps."
  [fields]
  (fn [v]
    (when (sequential? v) (mapv (decoder fields) v))))

(defn- decoded-result
  "A provider callable's return: decoded when it is a map, untouched otherwise
   (`get_token_fn` may answer a bare token string, `detect_fn` a credential)."
  [fields v]
  (if (map? v) (decode fields v) v))

(defn- as-api-style
  "A provider's wire dialect - in a `preset`, or in the credential a
   `get_token_fn` issues - resolved through the ONE vocabulary
   (`config-validation/api-style-aliases`) and REFUSED when it names no dialect.

   svar `case`s the api-style and every value it does not recognise falls
   through to `/chat/completions`, so keywordizing the author's string verbatim
   made `\"openai_responses\"` mean chat completions — a Responses endpoint served
   on the wrong wire, silently. Forgiving on every accepted spelling, loud on
   anything else."
  [v]
  (when (some? v)
    (let [raw (str v)]
      (or (config-validation/normalize-api-style raw)
          (throw (ex-info (str "provider api_style " (wire/json-str raw)
                               " names no wire dialect - use one of "
                               (str/join ", " config-validation/api-style-values))
                          {:api-style raw :accepted config-validation/api-style-values}))))))

(def ^:private token-fields
  "`get_token_fn` / `refresh_token_fn` / `detect_fn` -> the credential map
   `config/->svar-provider` and `loop/hydrate-provider-credentials` destructure.
   `api-style` is the wire the ISSUED endpoint speaks, checked exactly like a
   preset's: an extension that mints its own `api_url` is the only thing that
   knows the dialect, and a config `api_style` still wins over it.
   `llm-headers` is deliberately NOT declared: a header map is string-keyed on
   the wire and stays exactly as the author wrote it."
  {:token as-str :api-url as-str :responses-path as-str :api-style as-api-style :source as-kw})

(def ^:private status-fields
  "`status_fn` -> the shared connection verdict (`providers/safe-provider-status`,
   the status dot, the status dialog, routing)."
  {:is-authenticated as-bool
   :error as-str
   :source as-kw
   :provider-id as-kw
   :status as-kw
   :base-url as-str
   :label as-str
   :config-path as-str})

(def ^:private window-fields
  "`provider-limits/::window`."
  {:kind as-kw :unit as-kw :size as-long :resets-at-ms as-long})

(def ^:private limit-row-fields
  "`provider-limits/::limit-row`, key for key."
  {:id as-kw
   :label as-str
   :scope as-kw
   :kind as-kw
   :precision as-kw
   :source as-kw
   :is-unlimited as-bool
   :subject (decoder {})
   :window (decoder window-fields)
   :used as-num
   :limit as-num
   :remaining as-num
   :note as-str})

(def ^:private limits-fields
  "`limits_fn` -> `provider-limits/::report`. The host backfills the rest."
  {:provider-id as-kw
   :status as-kw
   :fetched-at-ms as-long
   :static (decoder {:rpm as-long :tpm as-long})
   :dynamic (decoder {:limits (decoder-rows limit-row-fields) :note as-str})
   :error (decoder {:type as-kw :message as-str :data (decoder {})})})

(def ^:private preset-fields
  "The preset keys the host owns. ONE spelling per key: a Python author writes
   snake_case, the same as every other wire surface. Every OTHER preset key —
   `extra_body`, `responses_path`, `context`, `llm_headers` — is named and passed
   through verbatim, exactly the extra preset keys
   `catalog/template` merges over svar's catalog for a first-party
   provider."
  {:base-url as-str :api-style as-api-style :default-models as-strs :is-hidden as-bool})

(defn- provider-fn-adapter
  "Wrap an SDK provider callable as a Clojure provider fn. Args marshal in; the
   result is decoded against `fields`, the shape that slot's host
   schema declares. A callback error is logged and surfaces as nil so a
   broken provider fn never bricks router build / auth.

   A `credential?` callable that did not start gave no credential verdict. It throws
   `:provider/credential-unavailable`, so Vis does not start a sign-in for it (#445)."
  [ext-name call fields credential? {:keys [runtime call-not-started?]}]
  (fn [& args]
    (try (decoded-result fields (call (vec args)))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})
           (when (and credential? call-not-started? (call-not-started? t))
             (throw (ex-info (str runtime " extension `" ext-name
                                  "` could not read its provider credential: " (ex-message t))
                             {:type :provider/credential-unavailable :extension ext-name}
                             t)))
           nil))))

(def ^:private auth-success-results
  ;; The silent-success signals the TUI/CLI recognize (channel_tui provider.clj,
  ;; `auth-fn-success-results`): coerce a Python string return to its keyword so
  ;; the "success is silent" rule fires. Bounded map — no keyword minting from
  ;; arbitrary data.
  {"ok" :ok "already-authenticated" :already-authenticated "authenticated" :authenticated})

(defn- auth-fn-adapter
  "Wrap a Python `auth(printer)` callable as `:provider/auth-fn`. The host hands
   in a Clojure `print!` fn; it is marshalled INTO Python as a callable the
   extension invokes to emit one instruction line. The return coerces a
   success-signal string to its keyword (so the silent-success path matches),
   passes `True`/`None` through, and leaves anything else as-is. A raised Python
   error propagates — the caller (TUI/CLI) frames it as an auth failure."
  [call]
  (fn [print!]
    (let [printer
          (fn [line]
            (print! (str line))
            nil)

          r
          (call [printer])]

      (if (string? r) (get auth-success-results r r) r))))

(defn- auth-prompt-fn-adapter
  "Wrap a Python `auth_prompt()` callable as `:provider/auth-prompt-fn` —
   `() -> guidance lines` shown in the API-key dialog body. Result coerces to a
   vector of strings (a bare string becomes a one-line vector); anything else,
   or an error, yields nil so a broken prompt never blocks the dialog."
  [ext-name call]
  (fn []
    (try (let [r (call [])]
           (cond (sequential? r) (mapv str r)
                 (string? r) [r]
                 :else nil))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})
           nil))))

(defn- as-pricing
  "A model row's DECLARED `pricing`: rates in USD per 1M tokens, keyed like svar's
   price table (`input_over_100k` -> `:input-over-100k`). The nested keys take the same
   `wire/engine-key` inverse as the row, because `decode` walks one level only and
   svar's `tier-rate` reads keyword keys. A rate that is not a non-negative number is
   REFUSED: a price that silently reads as zero hides the real cost of every turn."
  [v]
  (when (some? v)
    (when-not (map? v)
      (throw (ex-info (str "provider model pricing must be a dict of rates, got " (wire/json-str v))
                      {:type ::invalid-pricing :pricing v})))
    (not-empty (reduce-kv (fn [acc k rate]
                            (if (and (number? rate) (not (neg? (double rate))))
                              (assoc acc (wire/engine-key k) (double rate))
                              (throw (ex-info (str "provider model pricing rate " (wire/json-str k)
                                                   " must be a non-negative number, got " (wire/json-str
                                                                                            rate))
                                              {:type ::invalid-pricing :key k :rate rate}))))
                          {}
                          v))))

(defn- ->svar-model
  "One enriched model row from Python -> the shape svar's router reads. Keys take
   the mechanical `wire/engine-key` inverse; the handful svar itself spells with a
   trailing `?` then move through `config/svar-wire->runtime`, svar's OWN named
   table (`is_tool_calls_supported` -> `:tool-call?`). A foreign contract gets an explicit
   table at one seam — it never gets a convention applied to every other key.

   A declared `pricing` is also kept as `:declared-pricing`. svar's catalog gives
   every row a `:pricing`, so only this key tells the cost path that the provider
   itself set the price."
  [row]
  (let [m (reduce-kv (fn [m wire-k runtime-k]
                       (let [mechanical (wire/engine-key wire-k)]
                         (if (contains? m mechanical)
                           (assoc (dissoc m mechanical) runtime-k (get m mechanical))
                           m)))
                     (config/canonical-wire-keys
                       (decode {:pricing as-pricing :api-style as-api-style} row)
                       wire/engine-key)
                     config/svar-wire->runtime)]
    (cond-> m
      ;; svar reads image input on a model as `:vision?`.
      (contains? m :image-input?)
      (-> (assoc :vision? (boolean (:image-input? m)))
          (dissoc :image-input?))

      (:pricing m)
      (assoc :declared-pricing (:pricing m))

      (not (:pricing m))
      (dissoc :pricing))))

(defn- enrich-models-fn-adapter
  "Wrap a Python `enrich_models(provider, router_opts)` callable as
   `:provider/enrich-models-fn`. The host hands the svar-shaped provider and
   the router opts INTO Python as plain string-keyed dicts (`callbacks/stringify-deep`);
   each returned model goes through `->svar-model`. A non-sequential return or
   any error yields nil, which the loop's `enrich-provider-models` treats as 'no
   enrichment' — the router still builds on svar's conservative defaults."
  [ext-name call]
  (fn [svar-provider router-opts]
    (try (let [r (call [(callbacks/stringify-deep svar-provider) (callbacks/stringify-deep router-opts)])]
           (when (sequential? r) (mapv ->svar-model r)))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})
           nil))))

(defn- on-selected-fn-adapter
  "Wrap a Python `on_selected(event)` callable as `:provider/on-selected-fn` —
   a side-effect hook run after the active provider changes and config is
   persisted. The event `{:previous-provider :provider :config :source}` crosses
   INTO Python as a plain string-keyed dict (`callbacks/stringify-deep`); the return is
   ignored (the contract is nil). Errors are logged and swallowed so a broken
   hook never blocks provider selection."
  [ext-name call]
  (fn [event]
    (try (call [(callbacks/stringify-deep event)])
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})))
    nil))

(defn provider-entry
  "Adapt each declared provider slot through its host field table. `find-call`
   resolves a slot to a function that takes ordered arguments, or nil."
  [ext-name spec find-call options]
  (let [adapt
        (fn [pk fields]
          (when-let [call (find-call pk)]
            (provider-fn-adapter ext-name call fields (= "get_token_fn" pk) options)))

        preset
        (decode preset-fields (get spec "preset"))]

    (cond-> {:provider/id (clojure.core/keyword (str (get spec "id")))
             :provider/label (str (get spec "label"))}
      (seq preset)
      (assoc :provider/preset preset)

      ;; MANAGED owns automatic binding/configuration. Authentication remains
      ;; independent: `auth-fn` may obtain the first credential on actual use.
      (as-flag (get spec "is_managed"))
      (assoc :provider/is-managed true)

      (adapt "get_token_fn" token-fields)
      (assoc :provider/get-token-fn (adapt "get_token_fn" token-fields))

      (adapt "detect_fn" token-fields)
      (assoc :provider/detect-fn (adapt "detect_fn" token-fields))

      (adapt "status_fn" status-fields)
      (assoc :provider/status-fn (adapt "status_fn" status-fields))

      (adapt "logout_fn" nil)
      (assoc :provider/logout-fn (adapt "logout_fn" nil))

      (adapt "limits_fn" limits-fields)
      (assoc :provider/limits-fn (adapt "limits_fn" limits-fields))

      (adapt "refresh_token_fn" token-fields)
      (assoc :provider/refresh-token-fn (adapt "refresh_token_fn" token-fields))

      (find-call "auth_fn")
      (assoc :provider/auth-fn (auth-fn-adapter (find-call "auth_fn")))

      (find-call "auth_prompt_fn")
      (assoc :provider/auth-prompt-fn
        (auth-prompt-fn-adapter ext-name (find-call "auth_prompt_fn")))

      (find-call "enrich_models_fn")
      (assoc :provider/enrich-models-fn
        (enrich-models-fn-adapter ext-name (find-call "enrich_models_fn")))

      (find-call "on_selected_fn")
      (assoc :provider/on-selected-fn
        (on-selected-fn-adapter ext-name (find-call "on_selected_fn"))))))
