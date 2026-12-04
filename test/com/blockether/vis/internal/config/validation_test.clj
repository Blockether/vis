(ns com.blockether.vis.internal.config.validation-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.config :as contract-config]
            [com.blockether.vis.internal.config.validation :as config-validation]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe mcp-oauth-client-name-test
             (it "accepts a nonblank OAuth client name and rejects invalid names"
                 (doseq [[client-name accepted?] [["Claude Code" true] ["vis MCP client" true]
                                                  ["" false] ["   " false] [42 false]]]
                   (expect (= accepted?
                              (config-validation/valid?
                                {"mcp" {"servers" {"figma" {"transport" "streamable_http"
                                                            "url" "https://mcp.figma.com/mcp"
                                                            "auth" {"client_name"
                                                                    client-name}}}}}))))))

(defdescribe mcp-client-metadata-url-test
             (it "accepts an HTTPS document URL or false, and rejects each other value"
                 (doseq [[url accepted?] [["https://id.example.com/vis.json" true] [false true]
                                          ["http://id.example.com/vis.json" false]
                                          ["https://id.example.com" false] [true false] ["" false]]]
                   (expect (= accepted?
                              (config-validation/valid?
                                {"mcp" {"servers" {"remote" {"transport" "streamable_http"
                                                             "url" "https://mcp.example.com/mcp"
                                                             "auth" {"client_metadata_url"
                                                                     url}}}}}))))))

(defdescribe
  mcp-machine-grant-test
  (it "accepts a grant with no person, and rejects a secret in plain text"
      (doseq [[auth accepted?]
              [[{"grant" "client_credentials"
                 "client_id" "vis"
                 "private_key_file" "/keys/vis.pem"
                 "signing_algorithm" "ES256"
                 "dpop" true} true]
               [{"grant" "client_credentials" "client_id" "vis" "client_secret" "${VIS_SECRET}"}
                true] [{"grant" "jwt_bearer" "assertion_file" "/run/secrets/workload-token"} true]
               [{"grant" "enterprise_managed"
                 "idp_issuer" "https://idp.example.com"
                 "idp_client_id" "vis"
                 "idp_client_secret" "${IDP_SECRET}"
                 "idp_id_token_file" "/run/secrets/id-token"} true]
               [{"grant" "client_credentials" "private_key" "-----BEGIN PRIVATE KEY-----"} false]
               [{"grant" "jwt_bearer" "assertion" "eyJhbGciOiJFUzI1NiJ9.e30.sig"} false]
               [{"grant" "password"} false]]]
        (expect (= accepted?
                   (config-validation/valid? {"mcp" {"servers" {"remote"
                                                                {"transport" "streamable_http"
                                                                 "url" "https://mcp.example.com/mcp"
                                                                 "auth" auth}}}}))))))

(defdescribe mcp-callback-port-test
             (it "accepts a port from 1 to 65535 only"
                 (doseq [[port accepted?] [[8080 true] [1 true] [65535 true] [0 false] [65536 false]
                                           ["8080" false]]]
                   (expect (= accepted?
                              (config-validation/valid?
                                {"mcp" {"servers" {"remote" {"transport" "streamable_http"
                                                             "url" "https://mcp.example.com/mcp"
                                                             "auth" {"callback_port" port}}}}}))))))

(defdescribe mcp-input-options-test
             (it "accepts roots and sampling as true or false only"
                 (doseq [[options accepted?] [[{"roots" false} true] [{"sampling" true} true]
                                              [{"roots" "workspace"} false] [{"sampling" 1} false]]]
                   (expect (= accepted?
                              (config-validation/valid? {"mcp" {"servers"
                                                                {"files" (merge {"transport" "stdio"
                                                                                 "command" "npx"}
                                                                                options)}}}))))))

(defdescribe
  mcp-legacy-transport-test
  (it "accepts an HTTP+SSE server at a URL and rejects one with a command"
      (doseq [[server accepted?] [[{"transport" "sse" "url" "https://mcp.example.com/sse"} true]
                                  [{"transport" "sse" "command" "npx"} false]
                                  [{"transport" "websocket" "url" "wss://mcp.example.com"} false]]]
        (expect (= accepted? (config-validation/valid? {"mcp" {"servers" {"old" server}}}))))))

(defdescribe workspace-python-name-test
             (it "accepts explicit snake_case Path names and rejects invalid Python identifiers"
                 (doseq [[alias accepted?] [["engine_path" true] ["library_v2_path" true]
                                            ["engine" false] ["1engine_path" false]
                                            ["engine-path" false] ["__internal_path" false]
                                            ["Engine_path" false] [false false]]]
                   (expect (= accepted?
                              (config-validation/valid?
                                {"workspace" {"filesystem" [{"id" "library"
                                                             "path" "/projects/library"
                                                             "python_name" alias}]}}))))))

;; User request 2026-10-31 (performance pass): each context render validated the
;; cached `~/.vis/state.yml` map again, about 50 ms per render in the native image.
(defdescribe valid-verdict-reuse-test
             (it "validates one map object once and a changed map again"
                 (let [calls
                       (atom 0)

                       real
                       contract-config/config-valid?

                       config
                       {"agent_name" "Ada"}]

                   (with-redefs [contract-config/config-valid? (fn [c]
                                                                 (swap! calls inc)
                                                                 (real c))]
                     (expect (true? (config-validation/valid? config)))
                     (expect (true? (config-validation/valid? config)))
                     (expect (= 1 @calls))
                     (expect (false? (config-validation/valid? (assoc config "agent_name" ""))))
                     (expect (= 2 @calls))))))

(def full-config
  {"default_provider" "anthropic"
   "default_model" "claude"
   "fallback_provider" "openai"
   "fallback_model" "gpt"
   ;; Provider ids the operator DELETED. Needed for a provider that never had a
   ;; `providers` entry to delete — one synthesized from an env var or a stored
   ;; credential — since absence from config cannot express "removed" for those.
   "removed_providers" ["removed-provider"]
   "providers" [{"id" "anthropic"
                 "api_key" "secret"
                 ;; Command-backed credential: argv whose trimmed stdout is the key.
                 "api_key_command" ["vault-token" "--env" "sbox"]
                 "models" [{"name" "claude"
                            "context" 200000
                            "output_limit" 8192
                            "is_tool_calls_supported" true
                            "api_style" "anthropic"}]
                 "base_url" "https://api.anthropic.com"
                 "compatibility" "anthropic"
                 "api_style" "anthropic"
                 "responses_path" "/v1/messages"
                 "llm_headers" {"X-Test" "yes"}
                 "extra_body" {"temperature" 0}
                 "is_stateless" true
                 ;; Provider-level veto: this endpoint refuses image content parts.
                 "is_vision_supported" false
                 ;; Per-provider transport budget, narrowing the root `network`
                 ;; block for this one endpoint.
                 "network" {"timeout_ms" 120000
                            "ttft_timeout_ms" 30000
                            "first_byte_timeout_ms" 30000
                            "idle_timeout_ms" 60000
                            "semantic_timeout_ms" 90000}}]
   "router" {"rate_limit" {"same_provider_delays_ms" [1000 2000]
                           "fallback_after_ms" 30000
                           "is_respect_retry_after" true
                           "is_fallback_provider" true}
             "network" {"timeout_ms" 300000
                        "ttft_timeout_ms" 30000
                        "first_byte_timeout_ms" 30000
                        "idle_timeout_ms" 45000
                        "semantic_timeout_ms" 120000
                        "max_retries" 5
                        "initial_delay_ms" 1000
                        "max_delay_ms" 60000
                        "multiplier" 2.0}
             "budget" {"max_tokens" 1000000 "max_cost" 5.0}
             "tokens" {"is_check_context" true
                       "pricing" {"claude" {"input" 1.0 "output" 2.0}}
                       "context_limits" {"claude" 200000}
                       "output_reserve" 8192}
             "failure_threshold" 5
             "recovery_ms" 60000
             "transient_status_codes" [429 500 503]
             "window_ms" 60000
             "cooldown_ms" 60000
             "max_wait_ms" 30000}
   "system_prompt" {"text" "Project rules" "is_replace" false}
   "workspace" {"filesystem"
                [{"id" "svar"
                  "path" "/opt/svar"
                  "description" "a sibling repo"
                  "access" "read-write"
                  "search" true
                  ;; #89: a root may be gated on the host OS and/or an existing path.
                  "when" {"os" ["macos" "linux" "wsl" "windows"] "exists" "/"}
                  "optional" false} {"id" "ref" "path" "~/reference" "access" "read-only"}
                 {"id" "gen" "path" "~/generated"}
                 {"id" "cache" "path" "~/.m2" "search" false "description" "maven cache"}]}
   "jail" {"enabled" true
           "filesystem" {"allow" ["svar" "ref" "gen" "cache"]}
           ;; #90: the OS credential store stays closed unless opted in.
           "keychain" false
           "deny_exec" ["definitely-not-a-real-binary-xyz"]
           "network" {"inbound_ports" [5273 8080]
                      "allowed_domains" ["github.com"]
                      "denied_domains" ["example.invalid"]
                      "exclude_domains" ["opaque.example"]
                      "allow_private" false
                      "rules" [{"host" "api.example.com"
                                "access" "read-only"
                                "methods" ["POST"]
                                "ports" [443]
                                "allow" [{"method" "POST" "path" "/v1/**"}]}]}}
   "environment" {"ANTHROPIC_API_KEY" {"env" "ANTHROPIC_API_KEY"}
                  "EXA_API_KEY" {"keychain" "vis-exa" "account" "alice"}
                  "GITHUB_TOKEN" {"command" ["gh" "auth" "token"]}}
   "db_spec" {"backend" "sqlite" "path" "/tmp/vis.db"}
   "grep" {"include_gitignored_paths" ["repositories/"] "always_exclude" ["target/"]}
   "toggles" {"reasoning_level" "deep"}
   "python" {"source_paths" ["src" "lib/vendor"]}
   "tui_settings" {"theme_name" "dark" "contributors_disabled" ["voice"]}
   "mcp" {"servers" {"local" {"transport" "stdio"
                              "command" "npx"
                              "args" ["-y" "server"]
                              "cwd" "/tmp"
                              "env" {"TOKEN" "secret"}
                              "enabled" true
                              "timeout_ms" 60000}
                     "remote" {"transport" "streamable_http"
                               "url" "https://mcp.example.com"
                               "headers" {"Authorization" "Bearer secret"}
                               "listen" true
                               "auth" {"client_id" "vis"
                                       "scope" "openid profile offline_access"
                                       "authorization_timeout_ms" 300000}}}}
   "titling" {"mode" "llm" "provider" "rbi_genai" "model" "gpt-5.4-mini"}
   ;; Machine-written, never hand-authored: what the wire itself answered about images,
   ;; each row stamped so it can expire.
   "vision_memory"
   {"blind_providers" {"console-go" {"learned_at" "2026-01-05T09:12:00Z"}}
    "blind_models" {"small-coder" {"learned_at" "2026-01-05T09:12:00Z" "providers" ["console-go"]}}
    "working_eye" {"provider" "seeing" "model" "mimo-v2.5" "learned_at" "2026-01-05T09:14:00Z"}}})

(defdescribe python-interpreter-config-test
             (it "rejects removed interpreter overrides instead of silently accepting them"
                 (doseq [interpreter ["python3" [".venv/bin/python"]]]
                   (let [data (try (config-validation/assert-config! {"python" {"interpreter"
                                                                                interpreter}}
                                                                     "vis.yml")
                                   nil
                                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]
                     (expect (= :vis/invalid-config (:type data)))))))

(defdescribe
  config-policy-test
  (it
    "derives process-jail and network maps from the same string contract"
    (let [{vis-home "path" description "description"} (config-validation/vis-home-entry)]
      (expect (= {:disabled? false
                  :allow-read-write ["/opt/svar" "~/generated" "~/.m2" vis-home]
                  :allow-read ["~/reference"]
                  :deny-read []
                  :deny-write []
                  :deny-exec []
                  :no-search ["~/.m2" vis-home]
                  :inbound-ports [5273 8080]
                  :keychain? false
                  :path-descriptions {"/opt/svar" "a sibling repo"
                                      "~/.m2" "maven cache"
                                      vis-home description}}
                 (config-validation/process-jail-config full-config))))
    (expect (true? (:disabled? (config-validation/process-jail-config
                                 (assoc-in full-config ["jail" "enabled"] false)))))
    (expect (false? (:disabled? (config-validation/process-jail-config
                                  (assoc-in full-config ["jail" "enabled"] true)))))
    ;; The jail is opt-in.
    (expect (true? (:disabled? (config-validation/process-jail-config
                                 (update full-config "jail" dissoc "enabled")))))
    (expect (= {:allowed-domains ["github.com"]
                :denied-domains ["example.invalid"]
                :exclude-domains ["opaque.example"]
                :allow-private false
                :rules [{:host "api.example.com"
                         :access "read-only"
                         :methods ["POST"]
                         :ports [443]
                         :allow [{:method "POST" :path "/v1/**"}]}]}
               (config-validation/network-config full-config)))
    ;; jail.enabled is the SINGLE gate: off => egress policy is empty (open).
    (expect (= {}
               (config-validation/network-config (assoc-in full-config ["jail" "enabled"] false))))
    (expect (= {} (config-validation/network-config (update full-config "jail" dissoc "enabled")))))
  (it
    "resolves jail.deny-exec into a separate deny-exec list (rooted passthrough, drops unresolvable)"
    (let [pol
          (config-validation/process-jail-config (assoc-in full-config
                                                   ["jail" "deny_exec"]
                                                   ["/opt/nope/curl"
                                                    "definitely-not-a-real-binary-xyz"]))

          denied
          (set (:deny-exec pol))]

      ;; absolute/home entries pass through verbatim (deny fails safe)
      (expect (contains? denied "/opt/nope/curl"))
      ;; an unresolvable bare name contributes nothing
      (expect (not (contains? denied "definitely-not-a-real-binary-xyz")))
      ;; deny-exec is exec-only; the filesystem deny-read list stays empty.
      (expect (= [] (:deny-read pol)))))
  (it "a disabled jail admits the catalog; an enabled jail admits named roots"
      ;; The disabled policy ignores the allow list.
      (let [with-ghost
            (assoc-in full-config ["jail" "filesystem" "allow"] ["svar" "ghost-id"])

            disabled
            (assoc-in with-ghost ["jail" "enabled"] false)

            enabled
            (assoc-in with-ghost ["jail" "enabled"] true)]

        ;; disabled => full catalog RW roots (svar, gen, cache), allow ignored.
        (expect (= ["/opt/svar" "~/generated" "~/.m2" "~/.vis"]
                   (:allow-read-write (config-validation/process-jail-config disabled))))
        (expect (= ["~/reference"] (:allow-read (config-validation/process-jail-config disabled))))
        ;; enabled => allow narrows the jail, and the ghost id is a hard error.
        (expect (= :vis/invalid-config
                   (try (config-validation/process-jail-config enabled)
                        nil
                        (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))
  (it "always grants Vis's own session folder (~/.vis), whatever the catalog and the jail say"
      ;; ENGINE-LEVEL, not a feature toggle: `~/.vis` holds state.yml, the session
      ;; DB, the gateway event journals and the logs, so Vis must reach its own
      ;; state even with an empty catalog or a live deny-by-omission jail.
      (let [vis-home
            (get (config-validation/vis-home-entry) "path")

            bare
            (config-validation/process-jail-config {})

            jailed
            (config-validation/process-jail-config (-> full-config
                                                       (assoc-in ["jail" "enabled"] true)
                                                       (assoc-in ["jail" "filesystem" "allow"]
                                                                 ["svar"])))

            explicit
            (config-validation/process-jail-config
              {"workspace" {"filesystem" [{"id" "vh" "path" "~/.vis/" "access" "read-only"}]}})]

        (expect (= [vis-home] (:allow-read-write bare)))
        ;; Explicit paths remain reachable, but default search excludes this root.
        (expect (= [vis-home] (:no-search bare)))
        (expect (contains? (:path-descriptions bare) vis-home))
        ;; A live jail narrows to `allow`, but never away from the session folder.
        (expect (= ["/opt/svar" vis-home] (:allow-read-write jailed)))
        ;; An explicit catalog entry for the same path wins (here: read-only).
        (expect (= [] (:allow-read-write explicit)))
        (expect (= ["~/.vis/"] (:allow-read explicit)))))
  (it "grants the state directory of this Vis, not the home directory of the operator"
      ;; #520: a benchmark trial ran with its own VIS_HOME and its agent still
      ;; listed the log names in the real `~/.vis`.
      (let [old
            (System/getProperty "vis.home")

            own
            (str (System/getProperty "java.io.tmpdir") "/own-vis-home")]

        (try (System/setProperty "vis.home" own)
             (let [policy (config-validation/process-jail-config {})]
               (expect (= [(.getAbsolutePath (java.io.File. own))] (:allow-read-write policy)))
               (expect (= (:allow-read-write policy) (:no-search policy))))
             (finally
               (if old (System/setProperty "vis.home" old) (System/clearProperty "vis.home"))))))
  (it "redacts credentials from validation failures"
      (let [bad
            (assoc-in full-config ["providers" 0 "unknown"] true)

            data
            (try (config-validation/assert-config! bad "vis.yml")
                 nil
                 (catch Exception e (ex-data e)))]

        (expect (= :vis/invalid-config (:type data)))
        (expect (not (.contains (pr-str data) "secret")))
        (expect (.contains (pr-str data) "<redacted>"))))
  (it "validates parser output before any runtime adaptation"
      (require 'com.blockether.vis.internal.config.core :reload)
      (let [file
            (io/file "target/invalid-vis-config.yml")

            read-yaml
            (var-get (ns-resolve 'com.blockether.vis.internal.config.core 'read-yaml-config-map))]

        (try (.mkdirs (.getParentFile file))
             (spit file "jail:\n  filesystem:\n    allow_reed:\n      - ../escape\n")
             (let [data (try (read-yaml (.getPath file)) nil (catch Exception e (ex-data e)))]
               (expect (= :vis/invalid-config (:type data)))
               (expect (= (.getPath file) (:source data))))
             (finally (io/delete-file file true)))))
  ;; A top-level `sandbox:` / `filesystem:` used to be REWRITTEN into `jail:`
  ;; before the schema ever saw the file, so an operator's key silently became a
  ;; different one — and `sandbox: false` next to `jail:` was quietly ignored.
  ;; The parser normalizes NOTHING now; the closed schema refuses both by name.
  (it "refuses a top-level sandbox: / filesystem: instead of folding it into jail:"
      (require 'com.blockether.vis.internal.config.core :reload)
      (let [file
            (io/file "target/invalid-key-vis-config.yml")

            read-yaml
            (var-get (ns-resolve 'com.blockether.vis.internal.config.core 'read-yaml-config-map))

            refused
            (fn [yaml]
              (spit file yaml)
              (try (read-yaml (.getPath file)) nil (catch Exception e (ex-data e))))]

        (try (.mkdirs (.getParentFile file))
             (expect (= :vis/invalid-config (:type (refused "sandbox: false\n"))))
             (expect (= :vis/invalid-config
                        (:type (refused "sandbox: true\njail:\n  enabled: false\n"))))
             (expect (= :vis/invalid-config (:type (refused "filesystem:\n  allow: [vis]\n"))))
             (finally (io/delete-file file true))))))

(defdescribe
  config-validation-adapter-test
  (it "explain-problems names each offending top-level key, [] when valid"
      (expect (= []
                 (config-validation/explain-problems {"providers" [{"id" "a"
                                                                    "models" [{"name" "m"}]}]})))
      (expect (= [] (config-validation/explain-problems nil)))
      (expect (= ["config: expected a YAML map with string keys"]
                 (config-validation/explain-problems 7)))
      (expect (= ["nope: unknown top-level config key (config is closed)"]
                 (config-validation/explain-problems {"nope" 1})))
      (expect (= ["jail: expected object, got integer"]
                 (config-validation/explain-problems {"jail" 5}))))
  (it "explain-problems pinpoints the nested field path, with a did-you-mean"
      (expect (= [(str "grep.include-gitignored-paths: unknown key (config is closed)"
                       " — did you mean \"grep.include_gitignored_paths\"?")]
                 (config-validation/explain-problems {"grep" {"include-gitignored-paths" ["a"]}})))
      (expect (= ["jail.filesystem.allow_reed: unknown key (config is closed)"]
                 (config-validation/explain-problems {"jail" {"filesystem" {"allow_reed" ["x"]}}})))
      (expect (= ["providers[0].models[0].context: -1 is less than the minimum 1"]
                 (config-validation/explain-problems
                   {"providers" [{"id" "p" "models" [{"name" "m" "context" -1}]}]})))
      (expect (= ["providers[0].id: required key is missing"]
                 (config-validation/explain-problems {"providers" [{"base_url" "https://x"}]})))
      (expect (= ["mcp.servers.docs.transport: the instance is not one of the enumerated values"]
                 (config-validation/explain-problems
                   {"mcp" {"servers" {"docs" {"transport" "stdioo" "command" "x"}}}}))))
  (it "assert-config! names the offending fields in the thrown message"
      (let [e (try (config-validation/assert-config! {"grep" {"include-gitignored-paths" ["a"]}}
                                                     "vis.yml")
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (expect (.contains (ex-message e) "grep.include-gitignored-paths"))
        (expect (.contains (ex-message e) "did you mean"))
        (expect (= ["vis.yml"] [(:source (ex-data e))]))
        (expect (seq (:fields (ex-data e))))
        ;; A mistyped key is a USER error: entry points print `:vis/panel` and
        ;; skip the fatal path, so no Java stack trace ever reaches the user.
        (expect (true? (:vis/user-error (ex-data e))))
        (let [panel (:vis/panel (ex-data e))]
          (expect (every? string? panel))
          (expect (some #(.contains ^String % "Invalid Vis configuration in vis.yml") panel))
          (expect (some #(.contains ^String % "grep.include-gitignored-paths") panel))))))

;; ── Provider wire dialect (#152) ─────────────────────────────────────────────
;; Regression, issue #152: `api_style` was typed as "any non-blank string", so a
;; near-miss like `openai_responses` validated and then reached svar as a dialect
;; its `case` does not know — which silently means `/chat/completions`. Forgiving
;; on every accepted spelling, refused with the vocabulary named otherwise.

(defdescribe
  provider-dialect-vocabulary-test
  (it "normalizes an accepted spelling onto svar's own api-style"
      (expect (= :openai-compatible-responses
                 (config-validation/normalize-api-style "openai_responses")))
      (expect (= :openai-compatible-chat (config-validation/normalize-api-style :openai)))
      (expect (= :anthropic (config-validation/normalize-api-style "anthropic")))
      (expect (nil? (config-validation/normalize-api-style "openai-responses-v2")))
      (expect (nil? (config-validation/normalize-api-style nil))))
  (it "refuses an unknown dialect and names the accepted vocabulary"
      (let [[problem :as problems] (config-validation/explain-problems
                                     {"providers" [{"id" "p" "api_style" "openai-responses-v2"}]})]
        (expect (= 1 (count problems)))
        (expect (str/starts-with? problem "providers[0].api_style: "))
        (doseq [v config-validation/api-style-values]
          (expect (str/includes? problem v) (str "the message must name " v))))))

;; ── Conditional mounts (#89) ─────────────────────────────────────────────────
;; One catalog is shared by every machine: a mac laptop, a Linux box, and a host
;; where half the sibling repos are simply not checked out.

(def ^:private cross-machine-config
  {"workspace" {"filesystem" [{"id" "here" "path" "/" "description" "always present"}
                              {"id" "mac-only" "path" "/opt/mac" "when" {"os" "macos"}}
                              {"id" "nix" "path" "/opt/nix" "when" {"os" ["linux" "windows"]}}
                              {"id" "gated" "path" "/opt/gated" "when" {"exists" "/opt/toolchain"}}
                              {"id" "maybe" "path" "/opt/maybe" "optional" true}
                              {"id" "stale" "path" "/opt/stale"}]}})

(def ^:private mac-env
  "A macOS host on which only `/` and `/opt/mac` exist."
  {:os "macos" :exists? #{"/" "/opt/mac"}})

(defdescribe
  workspace-conditional-mount-test
  (it "every mount status is decided against an explicit env, never this machine"
      (let [status #(config-validation/entry-mount-status % mac-env)]
        (expect (= :mounted (status {"id" "a" "path" "/" "when" {"os" "macos"}})))
        (expect (= :os-mismatch (status {"id" "a" "path" "/" "when" {"os" ["linux" "windows"]}})))
        (expect (= :when-absent (status {"id" "a" "path" "/" "when" {"exists" "/opt/nope"}})))
        (expect (= :optional-absent (status {"id" "a" "path" "/opt/nope" "optional" true})))
        ;; A missing unconditional root remains mounted and is reported.
        (expect (= :missing (status {"id" "a" "path" "/opt/nope"})))
        (expect (config-validation/entry-mounted? {"id" "a" "path" "/opt/nope"} mac-env))))
  (it "a linux clause covers WSL, but a wsl clause is not plain linux"
      (let [wsl
            {:os "wsl" :exists? #{"/"}}

            entry
            (fn [os]
              {"id" "a" "path" "/" "when" {"os" os}})]

        (expect (config-validation/entry-mounted? (entry "linux") wsl))
        (expect (config-validation/entry-mounted? (entry ["wsl" "macos"]) wsl))
        (expect (not (config-validation/entry-mounted? (entry "macos") wsl)))
        (expect (not (config-validation/entry-mounted? (entry "wsl")
                                                       {:os "linux" :exists? #{"/"}})))))
  (it "the jail catalog keeps declaration order and drops what this host lacks"
      (let [pol (config-validation/process-jail-config cross-machine-config mac-env)]
        (expect (= ["/" "/opt/mac" "/opt/stale" (get (config-validation/vis-home-entry) "path")]
                   (:allow-read-write pol)))
        (expect (= ["here" "mac-only" "stale"]
                   (mapv #(get % "id")
                         (config-validation/applicable-entries (get-in cross-machine-config
                                                                       ["workspace" "filesystem"])
                                                               mac-env))))))
  (it "an allow list may name a root this host does not mount, but never an unknown id"
      (let [jailed (assoc cross-machine-config
                     "jail" {"enabled" true "filesystem" {"allow" ["here" "nix" "maybe"]}})]
        ;; `nix`/`maybe` are declared but unmounted here: skipped, not fatal — the
        ;; same vis.yml has to work on every machine.
        (expect (= ["/" (get (config-validation/vis-home-entry) "path")]
                   (:allow-read-write (config-validation/process-jail-config jailed mac-env))))
        ;; An id NO entry ever declared is still a hard config error.
        (expect (= :vis/invalid-config
                   (try (config-validation/process-jail-config
                          (assoc-in jailed ["jail" "filesystem" "allow"] ["ghost"])
                          mac-env)
                        nil
                        (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))
  (it "diagnostics explain every root that did not mount, and stay empty when all do"
      (let [msgs
            (config-validation/workspace-mount-diagnostics cross-machine-config mac-env)

            by-id
            (into {} (map (juxt :id identity)) msgs)]

        (expect (= #{"nix" "gated" "maybe" "stale"} (set (keys by-id))))
        (expect (= :info (:level (by-id "nix"))))
        (expect (= :os-mismatch (:reason (by-id "nix"))))
        (expect (str/includes? (:message (by-id "nix")) "this host is macos"))
        (expect (= :when-absent (:reason (by-id "gated"))))
        (expect (str/includes? (:message (by-id "gated")) "/opt/toolchain"))
        (expect (= :optional-absent (:reason (by-id "maybe"))))
        (expect (= :info (:level (by-id "maybe"))))
        ;; Only a root that was NOT gated at all is a warning: dead grant.
        (expect (= :warn (:level (by-id "stale"))))
        (expect (str/includes? (:message (by-id "stale")) "/opt/stale"))
        (expect (every? #(seq (:remediation %)) msgs))
        (expect (= []
                   (config-validation/workspace-mount-diagnostics
                     {"workspace" {"filesystem" [{"id" "here" "path" "/"}]}}
                     mac-env))))))

;; ── The OS credential store (#90) ────────────────────────────────────────────
;; Vis carries ONE platform-neutral boolean; which services and databases that
;; opens is the runtime's business, so no service name or path appears here.

(defdescribe jail-keychain-test
             (it "keychain: true is the one opt-in and it adds nothing to the filesystem grants"
                 (let [pol (config-validation/process-jail-config
                             (assoc-in full-config ["jail" "keychain"] true))]
                   (expect (true? (:keychain? pol)))
                   (expect (= ["~/reference"] (:allow-read pol)))))
             (it "absent means closed"
                 (let [pol (config-validation/process-jail-config
                             (update full-config "jail" dissoc "keychain"))]
                   (expect (false? (:keychain? pol)))))
             (it "the old mach_services block is no longer a config key"
                 (expect (seq (config-validation/explain-problems (assoc-in full-config
                                                                    ["jail" "mach_services"]
                                                                    {"keychain" true}))))))

(defdescribe jail-filesystem-deny-test
             (it "vis.yml can declare read and write deny rules (#263)"
                 (expect (config-validation/valid? (assoc-in full-config
                                                     ["jail" "filesystem" "deny_read"]
                                                     [".env" "**/.env" "**/.env.*"])))
                 ;; The block stays closed: a misspelled key is a config error, not a silent gap.
                 (expect (seq (config-validation/explain-problems
                                (assoc-in full-config ["jail" "filesystem" "deny"] [".env"])))))
             (it "keeps each rule exactly as written, trimmed and deduped"
                 (let [policy (config-validation/process-jail-config
                                (assoc-in full-config
                                  ["jail" "filesystem"]
                                  {"allow" ["svar" "ref" "gen" "cache"]
                                   "deny_read" [".env" "  **/.env  " "**/.env" "~/secrets/prod.env"]
                                   "deny_write" ["vendor"]}))]
                   ;; Resolution against the workspace root and glob expansion belong to the
                   ;; policy snapshot; config validation must not guess a path here.
                   (expect (= [".env" "**/.env" "~/secrets/prod.env"] (:deny-read policy)))
                   (expect (= ["vendor"] (:deny-write policy)))))
             (it "keeps deny rules while jail.enabled is false"
                 ;; `jail.enabled` toggles the OS sandbox; the #263 deny rules are configuration of
                 ;; their own. The pair is valid, and the policy keeps every rule so the host file
                 ;; tools that match them live still refuse.
                 (let [config
                       (-> full-config
                           (assoc-in ["jail" "enabled"] false)
                           (assoc-in ["jail" "filesystem" "deny_read"] [".env"])
                           (assoc-in ["jail" "filesystem" "deny_write"] ["vendor"]))

                       policy
                       (config-validation/process-jail-config config)]

                   (expect (config-validation/valid? config))
                   (expect (true? (:disabled? policy)))
                   (expect (= [".env"] (:deny-read policy)))
                   (expect (= ["vendor"] (:deny-write policy))))))

(defdescribe
  provider-model-budget-schema-test
  (it "validates explicit limits and an isolated, credential-free learned snapshot"
      (let [model
            {"name" "m"
             "context" 100000
             "input_limit" 70000
             "output_limit" 20000
             "tokenizer" "cl100k_base"}

            config
            {"providers" [{"id" "custom"
                           "models" [model]
                           "model_metadata" {"identity" "digest" "models" [model]}}]}]

        (expect (config-validation/valid? config))
        (doseq [[field value] [["input_limit" 0] ["input_limit" -1] ["input_limit" "70000"]
                               ["tokenizer" ""]]]
          (expect (not (config-validation/valid?
                         (assoc-in config ["providers" 0 "models" 0 field] value)))))
        (expect (not (config-validation/valid?
                       (assoc-in config ["providers" 0 "model_metadata" "api_key"] "test")))))))

(defdescribe
  host-os-is-resolved-once
  ;; PM-11: every config validation and keychain resolution slurped /proc/version again.
  (it "names each platform from its os.name value"
      (doseq [[os-name token] [["Mac OS X" "macos"]
                               ["Windows 11" "windows"]
                               ["Linux" "linux"]
                               ["Plan 9" "unknown"]]]
        (expect (= token (#'config-validation/host-os-token (str/lower-case os-name))))))
  (it "answers the platform of this process"
      (expect (contains? #{"macos" "windows" "wsl" "linux" "unknown"}
                         (config-validation/host-os)))))
