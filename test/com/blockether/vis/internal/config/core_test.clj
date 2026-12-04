(ns com.blockether.vis.internal.config.core-test
  "Coverage for the Vis-side config helpers. Pure helpers (`router-opts`) plus a
   disk-isolated round-trip for `save-config!`/`load-config` — the persistence
   the first-run welcome and the provider manager both rely on (a connected
   provider must survive a restart)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.paths :as paths]
            [lazytest.core :refer [defdescribe it expect]]
            [taoensso.telemere :as tel]
            [taoensso.trove :as trove]
            [yamlstar.core :as yamlstar])
  (:import (java.nio.file Files LinkOption)
           (java.nio.file.attribute PosixFilePermissions)))

(defdescribe
  distribution-runtime-test
  (it "uses the distribution runtime below explicit config and flags"
      (let [flag (System/getProperty "vis.runtime")]
        (try (System/clearProperty "vis.runtime")
             (with-redefs [config/distribution-config (constantly {"runtime" "bundled-runtime"})]
               (when-not (System/getenv "VIS_RUNTIME")
                 (with-redefs [config/load-config-raw (constantly {})]
                   (expect (= {:id "bundled-runtime" :source :default} (config/runtime-setting))))
                 (with-redefs [config/load-config-raw (constantly {"runtime" "user-runtime"})]
                   (expect (= {:id "user-runtime" :source :config} (config/runtime-setting)))))
               (System/setProperty "vis.runtime" "flag-runtime")
               (expect (= {:id "flag-runtime" :source :flag} (config/runtime-setting))))
             (finally (if flag
                        (System/setProperty "vis.runtime" flag)
                        (System/clearProperty "vis.runtime")))))))

(defdescribe
  loaded-config-cache-test
  ;; Perf pass 2026-11: one context render derived the provider metadata again
  ;; on each of its config loads.
  (it "reuses the derived config until the provider registry changes"
      (let [raw
            {"providers" [{"id" "cache-fixture" "models" [{"name" "probe"}]}]}

            base-url
            #(:base-url (first (:providers (config/load-config))))]

        (with-redefs [config/load-config-raw (constantly raw)]
          (try (registry/register-provider! {:provider/id :cache-fixture
                                             :provider/label "Cache"
                                             :provider/preset {:base-url "http://a.test/v1"}})
               (expect (identical? (config/load-config) (config/load-config)))
               (expect (= "http://a.test/v1" (base-url)))
               (registry/register-provider! {:provider/id :cache-fixture
                                             :provider/label "Cache"
                                             :provider/preset {:base-url "http://b.test/v1"}})
               (expect (= "http://b.test/v1" (base-url)))
               (finally (registry/deregister-provider! :cache-fixture)))))))

(defdescribe
  providerless-runtime-config-test
  (it "preserves validated settings when runtime providers do not need saved entries"
      (let [raw {"providers" [] "default_provider" "sdk-fixture" "default_model" "sdk-test"}]
        (with-redefs [config/load-config-raw (constantly raw)]
          (expect (nil? (config/load-config)))
          (expect (= {:providers [] :default-provider "sdk-fixture" :default-model "sdk-test"}
                     (select-keys (config/load-config false)
                                  [:providers :default-provider :default-model])))))))

(defdescribe provider-model-order-test
             (it "loads each provider's models in svar's canonical order"
                 (config/invalidate-config-cache!)
                 (try (with-redefs [config/load-config-raw
                                    (constantly {"providers"
                                                 [{"id" "order-fixture"
                                                   "api_key" "test"
                                                   "models" [{"name" "zzz-local"} {"name" "glm-4.7"}
                                                             {"name" "gpt-4o-2024-08-06"}
                                                             {"name" "claude-opus-5-5"}]}]})]
                        (expect (= ["claude-opus-5-5" "glm-4.7" "zzz-local" "gpt-4o-2024-08-06"]
                                   (mapv :name
                                         (:models (first (:providers (config/load-config))))))))
                      (finally (config/invalidate-config-cache!)))))

(defdescribe
  managed-provider-models-follow-the-extension-declaration
  (it "removes undeclared saved models only for managed providers"
      (config/invalidate-config-cache!)
      (try (doseq [managed? [true false]]
             (with-redefs [registry/provider-by-id
                           {:managed-fixture
                            {:provider/is-managed managed?
                             :provider/preset
                             {:default-models ["corp-large" {:name "corp-small" :context 100000}]}}}
                           config/load-config-raw
                           (constantly {"providers" [{"id" "managed-fixture"
                                                      "api_key" "test"
                                                      "models" [{"name" "corp-large"
                                                                 "input_limit" 50000}
                                                                {"name" "cached-extra"}]}]})]

               (let [models (:models (first (:providers (config/load-config))))
                     by-name (into {} (map (juxt :name identity)) models)]

                 (expect (= (if managed?
                              #{"corp-large" "corp-small"}
                              #{"corp-large" "cached-extra" "corp-small"})
                            (set (map :name models))))
                 (expect (= 50000 (get-in by-name ["corp-large" :input-limit])))
                 (expect (= 100000 (get-in by-name ["corp-small" :context]))))))
           (finally (config/invalidate-config-cache!))))
  (it "clears stale models when the managed declaration is empty or absent"
      (config/invalidate-config-cache!)
      (try (doseq [defaults [nil []]]
             (with-redefs [registry/provider-by-id {:managed-fixture {:provider/is-managed true
                                                                      :provider/preset
                                                                      {:default-models defaults}}}
                           config/load-config-raw
                           (constantly {"providers" [{"id" "managed-fixture"
                                                      "api_key" "test"
                                                      "models" [{"name" "cached-extra"}]}]})]

               (expect (= [] (:models (first (:providers (config/load-config))))))))
           (finally (config/invalidate-config-cache!)))))

(defdescribe
  provider-preset-transport-test
  (it
    "uses preset transport defaults after credentials and explicit configuration"
    (let [preset
          {"X-Preset" "kept"}

          credential
          {"X-Credential" "kept"}

          explicit
          {"X-Configured" "kept"}]

      (doseq [[literal-key token-headers configured-headers expected expected-path]
              [["literal" nil nil preset "/preset-response"] [nil nil nil preset "/preset-response"]
               [nil credential nil credential "/credential-response"]
               [nil credential explicit explicit "/configured-response"]]]
        (with-redefs [registry/provider-by-id
                      (constantly
                        {:provider/preset {:llm-headers preset :responses-path "/preset-response"}
                         :provider/get-token-fn (fn []
                                                  {:token "fixture"
                                                   :llm-headers token-headers
                                                   :responses-path (when token-headers
                                                                     "/credential-response")})})]
          (expect (= {:llm-headers expected :responses-path expected-path}
                     (select-keys (config/->svar-provider
                                    (cond-> {:id :fixture :models [{:name "fixture-model"}]}
                                      literal-key
                                      (assoc :api-key literal-key)

                                      configured-headers
                                      (assoc :llm-headers
                                        configured-headers :responses-path
                                        "/configured-response")))
                                  [:llm-headers :responses-path]))))))))

(defdescribe
  custom-provider-preset-base-url-test
  ;; Regression #176: registered extension endpoints must reach Svar for custom ids.
  (it "retains the preset URL with a configured API key"
      (with-redefs [registry/provider-by-id {:custom-preset
                                             {:provider/preset
                                              {:base-url "https://gateway.example.com/preset/v1"}}}]
        (expect (= "https://gateway.example.com/preset/v1"
                   (:base-url (config/->svar-provider {:id :custom-preset
                                                       :api-key "fixture"
                                                       :models [{:name "fixture-model"}]}))))))
  (it "retains the preset URL when the credential callback supplies only a token"
      (with-redefs [registry/provider-by-id
                    {:custom-preset {:provider/preset {:base-url
                                                       "https://gateway.example.com/preset/v1"}
                                     :provider/get-token-fn (constantly {:token "fixture"})}}]
        (expect (= "https://gateway.example.com/preset/v1"
                   (:base-url (config/->svar-provider {:id :custom-preset
                                                       :models [{:name "fixture-model"}]})))))))

(defdescribe
  custom-provider-endpoint-precedence-test
  (it "preserves configured overrides and credential-supplied endpoints"
      (let [preset
            "https://gateway.example.com/preset/v1"

            configured
            "https://gateway.example.com/configured/v1"

            issued
            "https://gateway.example.com/issued/v1"]

        (doseq [[literal-key configured-url token-url expected]
                [["fixture" configured issued configured] [nil configured nil configured]
                 [nil nil issued issued] [nil configured issued configured]
                 [nil preset issued issued] [nil (str preset "/") issued issued]]]
          (with-redefs [registry/provider-by-id
                        {:custom-preset {:provider/preset {:base-url preset}
                                         :provider/get-token-fn (constantly {:token "fixture"
                                                                             :api-url token-url})}}]
            (expect (= expected
                       (:base-url (config/->svar-provider
                                    (cond-> {:id :custom-preset :models [{:name "fixture-model"}]}
                                      literal-key
                                      (assoc :api-key literal-key)

                                      configured-url
                                      (assoc :base-url configured-url)))))))))))

(defdescribe custom-provider-preset-router-test
             ;; Regression #176: a missing custom endpoint also aborts a mixed-provider router.
             (it "builds a router with a registered preset alongside a healthy built-in provider"
                 (with-redefs [registry/provider-registry (atom {})]
                   (registry/register-provider!
                     {:provider/id :custom-preset
                      :provider/label "Custom preset fixture"
                      :provider/preset {:base-url "https://gateway.example.com/preset/v1"
                                        :api-style :openai-compatible-chat}
                      :provider/get-token-fn (constantly {:token "fixture"})})
                   (let [healthy (config/->svar-provider {:id :openai
                                                          :api-key "fixture"
                                                          :models [{:name "fixture-model"}]})]
                     (expect (= :openai
                                (-> (svar/make-router [healthy])
                                    :providers
                                    first
                                    :id)))
                     (doseq [literal-key ["fixture" nil]]
                       (let [custom (config/->svar-provider
                                      (cond-> {:id :custom-preset :models [{:name "fixture-model"}]}
                                        literal-key
                                        (assoc :api-key literal-key)))
                             providers (:providers (svar/make-router [healthy custom]))]

                         (expect (= [:openai :custom-preset] (mapv :id providers)))
                         (expect (= "https://gateway.example.com/preset/v1"
                                    (:base-url (second providers))))))))))

(defdescribe
  router-opts-test
  "`router-opts` extracts the `:router` block from a Vis config map and
   trims it to the keys `svar/make-router`'s opts arity understands.
   Without this passthrough, every Vis-built router would silently fall
   back to svar defaults — the user's `:rate-limit` config block would
   be inert."
  (it "drops unknown keys so future config additions don't crash make-router"
      (let [cfg {:router {:rate-limit {:fallback-after-ms 1}
                          :totally-made-up-key :whatever
                          :another :nope}}]
        (expect (= {:rate-limit {:fallback-after-ms 1}} (config/router-opts cfg))))))

(defdescribe provider-network-config-test
             (it "round-trips the closed provider network timeout vocabulary"
                 (let [wire
                       {"providers" [{"id" "local"
                                      "network" {"timeout_ms" 1800000
                                                 "first_byte_timeout_ms" 600000
                                                 "idle_timeout_ms" 600000
                                                 "semantic_timeout_ms" 600000}}]}

                       runtime
                       (config/runtime-config wire)]

                   (expect (= {:timeout-ms 1800000
                               :first-byte-timeout-ms 600000
                               :idle-timeout-ms 600000
                               :semantic-timeout-ms 600000}
                              (get-in runtime [:providers 0 :network])))
                   (expect (= (get-in wire ["providers" 0 "network"])
                              (get-in (#'config/->yaml-safe runtime) ["providers" 0 "network"]))))))

(defdescribe
  ->svar-provider-test
  "`->svar-provider` coerces a vis provider map to svar-native shape. Local
   no-auth presets (ollama, lmstudio) carry no user credential, but svar's
   `models!` sends the catalog api-key as an HTTP header — a nil value throws
   a null-header NPE, which surfaced as empty LM Studio / Ollama model lists.
   So the coercion must forward svar's catalog dummy key for these presets."
  (it "forwards svar's catalog api-key for local no-auth presets (lmstudio/ollama)"
      (expect (= "lmstudio"
                 (:api-key (config/->svar-provider {:id :lmstudio
                                                    :base-url "http://localhost:1234/v1"
                                                    :models [{:name "probe"}]}))))
      (expect (= "ollama"
                 (:api-key (config/->svar-provider {:id :ollama
                                                    :base-url "http://localhost:11434/v1"
                                                    :models [{:name "probe"}]})))))
  (it "prefers an explicitly configured api-key over the catalog fallback"
      (expect (= "user-key"
                 (:api-key (config/->svar-provider
                             {:id :lmstudio :api-key "user-key" :models [{:name "probe"}]})))))
  (it "merges explicit provider network values over preset defaults"
      ;; The preset belongs to an extension. A focused run must not depend on
      ;; another test namespace having registered that extension first.
      (with-redefs [registry/provider-by-id (constantly {:provider/preset
                                                         {:network {:timeout-ms 1800000
                                                                    :first-byte-timeout-ms 600000
                                                                    :idle-timeout-ms 600000
                                                                    :semantic-timeout-ms 600000}}})]
        (expect (= {:timeout-ms 1800000
                    :first-byte-timeout-ms 700000
                    :idle-timeout-ms 600000
                    :semantic-timeout-ms 600000}
                   (:network (config/->svar-provider {:id :lmstudio
                                                      :models [{:name "probe"}]
                                                      :network {:first-byte-timeout-ms
                                                                700000}}))))))
  (it "lets configured extra_body members replace preset defaults"
      ;; #291: presets and vis.yml both spell request members as JSON names, so
      ;; the configured member replaces the preset's instead of joining it.
      (with-redefs [registry/provider-by-id
                    (constantly {:provider/preset {:extra-body {"temperature" 0.6 "top_p" 0.95}}})]
        (let [provider (first (:providers (config/runtime-config {"providers"
                                                                  [{"id" "lmstudio"
                                                                    "models" [{"name" "probe"}]
                                                                    "extra_body" {"temperature" 0.2
                                                                                  "seed" 7}}]})))]
          (expect (= {"temperature" 0.2 "top_p" 0.95 "seed" 7}
                     (:extra-body (config/->svar-provider provider)))))))
  (it "leaves cloud presets keyless when none is configured (no catalog dummy)"
      ;; Hermetic: a DEVELOPER machine may hold a real OpenRouter credential
      ;; (env/keychain), and the registry token fn would resolve it — the claim
      ;; under test is only that no CATALOG dummy key is invented for a cloud
      ;; preset, so the registry lookup is stubbed out.
      (with-redefs [registry/provider-by-id (constantly nil)]
        (expect (nil? (:api-key (config/->svar-provider {:id :openrouter
                                                         :models [{:name "probe"}]})))))))

(defdescribe svar-model-metadata-test
             (it "lets svar retain GLM-5.3's effort style and values"
                 (let [provider
                       (config/->svar-provider
                         {:id :zai-coding-plan :api-key "test" :models [{:name "glm-5.3"}]})

                       model
                       (-> (svar/make-router [provider])
                           :providers
                           first
                           :models
                           first)]

                   (expect (= :zai-effort (:reasoning-style model)))
                   (expect (= ["low" "high" "max"] (:reasoning-effort-options model))))))

(defn- rm-rf! [^java.io.File f] (when (.exists f) (run! rm-rf! (.listFiles f)) (.delete f)))

(defdescribe
  private-config-dir-test
  ;; Regression: d8164f4 dropped the chmod of an existing `~/.vis`, so an old 0755
  ;; install kept listing the secret files of state.yml to other local users.
  (it "tightens an existing shared config directory to owner-only on a state write"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-private-" (System/nanoTime))

            mode
            #(PosixFilePermissions/toString
               (Files/getPosixFilePermissions (.toPath (io/file tmp)) (make-array LinkOption 0)))]

        (try (.mkdirs (io/file tmp))
             (Files/setPosixFilePermissions (.toPath (io/file tmp))
                                            (PosixFilePermissions/fromString "rwxr-xr-x"))
             (with-redefs [config/config-dir
                           (constantly tmp)

                           config/state-path
                           (constantly (str tmp "/state.yml"))

                           config/project-config-yaml-paths
                           (constantly [(str tmp "/none/.vis/config.yml")])

                           config/project-root-yaml-paths
                           (constantly [])]

               (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}]}))
             (expect (= "rwx------" (mode)))
             (finally (rm-rf! (io/file tmp)))))))

(defdescribe
  retired-key-never-freezes-a-store-test
  "An older Vis version wrote `draft` on a `workspace.filesystem` entry from its own
   settings screens. The contract no longer has that key. Each writer of a store
   that Vis owns reads the whole map and the contract judges the whole map, so the
   stored key refused each later write until a person edited YAML."
  (it "drops the key from the machine store and lets the next write through"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-retired-" (System/nanoTime))

            path
            (str tmp "/state.yml")]

        (try (.mkdirs (io/file tmp))
             (spit path
                   (str "workspace:\n  filesystem:\n    - id: lib\n      path: /tmp\n"
                        "      description: Old root\n      access: read-write\n"
                        "      draft: copy-only\n"))
             (with-redefs [config/config-dir
                           (constantly tmp)

                           config/state-path
                           (constantly path)

                           config/project-config-yaml-paths
                           (constantly [(str tmp "/none/.vis/config.yml")])

                           config/project-root-yaml-paths
                           (constantly [])]

               (config/update-machine-config! #(assoc % "agent_name" "probe"))
               (expect (= "probe" (get (config/load-global-config-raw) "agent_name")))
               (expect (=
                         [{"id" "lib" "path" "/tmp" "description" "Old root" "access" "read-write"}]
                         (get-in (config/load-global-config-raw) ["workspace" "filesystem"])))
               (expect (not (str/includes? (slurp path) "draft"))))
             (finally (rm-rf! (io/file tmp))))))
  (it "drops the key from the project overlay and lets the next write through"
      (let [dir
            (.toFile (Files/createTempDirectory "vis-cfg-retired-project"
                                                (make-array java.nio.file.attribute.FileAttribute
                                                            0)))

            overlay
            (io/file dir ".vis" "config.yml")]

        (try (.mkdirs (.getParentFile overlay))
             (spit overlay
                   (str "workspace:\n  filesystem:\n    - id: lib\n      path: /tmp\n"
                        "      description: Old root\n      access: read-write\n"
                        "      draft: not-allowed\n"))
             (binding [workspace/*workspace-root* (.getCanonicalPath dir)]
               (config/update-project-config! #(assoc-in % ["toggles" "subagents"] false))
               (expect (= {"workspace" {"filesystem" [{"id" "lib"
                                                       "path" "/tmp"
                                                       "description" "Old root"
                                                       "access" "read-write"}]}
                           "toggles" {"subagents" false}}
                          (config/load-project-config-raw))))
             (finally (rm-rf! dir))))))

(defdescribe
  derived-memory-never-freezes-the-store-test
  "`vision_memory` is a cache Vis writes about its OWN fleet — which endpoint
   refused pixels, which pair answered. Every writer of the machine store
   read-modify-writes the whole map and the contract judges the whole map, so one
   malformed row inside that cache also refused the PERSON's next write: adding a
   provider, flipping a setting or picking a model, all denied, with the store
   read-only until somebody hand-edited YAML. A cache Vis can rebuild is
   discardable; a key a person authored is not."
  (it
    "drops a malformed memory block on read and lets the human's write through"
    (let [tmp
          (str (System/getProperty "java.io.tmpdir") "/vis-cfg-derived-" (System/nanoTime))

          path
          (str tmp "/state.yml")]

      (try (.mkdirs (io/file tmp))
           ;; `learned_at` is what makes a learned fact expire, so a row without
           ;; one is exactly the shape the contract refuses to write.
           (spit path
                 (str "providers:\n  - id: prov-a\n    api_key: key-a\n"
                      "vision_memory:\n  blind_providers:\n    console-go: {}\n"))
           (with-redefs [config/config-dir
                         (constantly tmp)

                         config/state-path
                         (constantly path)

                         config/project-config-yaml-paths
                         (constantly [(str tmp "/none/.vis/config.yml")])

                         config/project-root-yaml-paths
                         (constantly [])]

             (let [raw (config/load-global-config-raw)]
               (expect (nil? (get raw "vision_memory")))
               (expect (= ["prov-a"] (mapv #(get % "id") (get raw "providers"))))
               (config/save-config! (assoc raw
                                      "providers" (conj (vec (get raw "providers"))
                                                        {"id" "prov-b" "api_key" "key-b"})))
               (let [healed (config/load-global-config-raw)]
                 (expect (= ["prov-a" "prov-b"] (mapv #(get % "id") (get healed "providers"))))
                 (expect (not (str/includes? (slurp path) "vision_memory"))))))
           (finally (rm-rf! (io/file tmp))))))
  (it "keeps a memory block the contract accepts"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-derived-ok-" (System/nanoTime))

            path
            (str tmp "/state.yml")]

        (try (.mkdirs (io/file tmp))
             (spit path
                   (str "providers:\n  - id: prov-a\n    api_key: key-a\n"
                        "vision_memory:\n  blind_providers:\n"
                        "    console-go:\n      learned_at: '2026-08-17T18:00:00Z'\n"))
             (with-redefs [config/config-dir
                           (constantly tmp)

                           config/state-path
                           (constantly path)

                           config/project-config-yaml-paths
                           (constantly [(str tmp "/none/.vis/config.yml")])

                           config/project-root-yaml-paths
                           (constantly [])]

               (let [raw (config/load-global-config-raw)]
                 (expect (= {"console-go" {"learned_at" "2026-08-17T18:00:00Z"}}
                            (get-in raw ["vision_memory" "blind_providers"])))))
             (finally (rm-rf! (io/file tmp))))))
  (it "still refuses a write whose HUMAN keys are invalid"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-derived-loud-" (System/nanoTime))

            path
            (str tmp "/state.yml")]

        (try (.mkdirs (io/file tmp))
             (with-redefs [config/config-dir
                           (constantly tmp)

                           config/state-path
                           (constantly path)

                           config/project-config-yaml-paths
                           (constantly [(str tmp "/none/.vis/config.yml")])

                           config/project-root-yaml-paths
                           (constantly [])]

               (expect (= :refused
                          (try (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}]
                                                     "router" {"budget" {"max_cost" "free"}}})
                               :saved
                               (catch Throwable _ :refused)))))
             (finally (rm-rf! (io/file tmp)))))))

(defdescribe
  machine-store-does-not-import-project-config-test
  "Whole-store writers cannot promote merged project access to global settings."
  ;; Regression, user report: whole-store writers handed `save-config!` the MERGED
  ;; config, so filesystem grants, the jail and the environment of whichever
  ;; project happened to be open were copied into `~/.vis/state.yml` — from where
  ;; the machine tier outranked every project's own vis.yml, on every repository.
  (it
    "never copies project access or environment into the machine store"
    (let [tmp
          (str (System/getProperty "java.io.tmpdir") "/vis-cfg-project-scope-" (System/nanoTime))

          path
          (str tmp "/state.yml")

          project
          (str tmp "/vis.yml")]

      (try (.mkdirs (io/file tmp))
           (spit path "providers:\n  - id: prov-a\n    api_key: key-a\n")
           (spit project
                 (str "workspace:\n  filesystem:\n    - id: this-repo\n      path: /tmp/this-repo\n"
                      "jail:\n  enabled: false\nenvironment:\n  FROM_PROJECT: 'yes'\n"))
           (with-redefs [config/config-dir
                         (constantly tmp)

                         config/state-path
                         (constantly path)

                         config/global-config-yaml-paths
                         (constantly [])

                         config/project-root-yaml-paths
                         (constantly [project])

                         config/project-config-yaml-paths
                         (constantly [(str tmp "/none/.vis/config.yml")])]

             (config/invalidate-config-cache!)
             (let [store (config/load-global-config-raw)]
               (expect (nil? (get store "workspace")))
               (expect (nil? (get store "jail")))
               (expect (nil? (get store "environment")))
               (expect (= ["prov-a"] (mapv #(get % "id") (get store "providers")))))
             ;; the project's own file decides its grants again
             (expect (= ["this-repo"]
                        (mapv #(get % "id")
                              (get-in (config/load-config-raw) ["workspace" "filesystem"]))))
             ;; A whole-store write cannot promote the merged project configuration.
             (config/save-config! (config/load-config-raw))
             (config/invalidate-config-cache!)
             (let [written (slurp path)]
               (expect (not (str/includes? written "workspace")))
               (expect (not (str/includes? written "this-repo")))
               (expect (not (str/includes? written "jail")))
               (expect (not (str/includes? written "FROM_PROJECT")))
               (expect (str/includes? written "prov-a"))))
           (finally (rm-rf! (io/file tmp)))))))

(defdescribe
  provider-persistence-test
  "save-config! / load-config round-trip backing onboarding. The first-run
   welcome and the provider manager BOTH write ~/.vis/state.yml so a connected
   provider survives a restart; adding a second provider must preserve the first
   and any unrelated global keys (e.g. :router). Isolated to a temp config dir."
  (it
    "first-run connect persists; adding a second provider keeps both + globals"
    (let [tmp (str (System/getProperty "java.io.tmpdir") "/vis-cfg-test-" (System/nanoTime))]
      (try (with-redefs [config/config-dir (constantly tmp)
                         config/state-path (constantly (str tmp "/state.yml"))
                         ;; isolate from any real project-local overlay / root YAML
                         config/project-config-yaml-paths (constantly
                                                            [(str tmp "/none/.vis/config.yml")])
                         config/project-root-yaml-paths (constantly [])]

             ;; (0) genuine first run — nothing on disk
             (expect (config/first-run?))
             (expect (not (config/provider-configured?)))
             ;; (1) welcome connects provider A (mirrors show-welcome!'s persist:
             ;;     merge into raw global config, then save-config!)
             (config/save-config! (assoc (or (config/load-config-raw) {})
                                    "router" {"budget" {"max_cost" 5.0}}
                                    "providers" [{"id" "prov-a" "api_key" "key-a"}]))
             (expect (not (config/first-run?)))
             (expect (config/provider-configured?))
             (expect (= [:prov-a] (mapv :id (:providers (config/load-config)))))
             ;; (2) provider manager adds provider B (mirrors manage-providers:
             ;;     seed from existing config, append, save the full list)
             (let [raw (config/load-config-raw)]
               (config/save-config! (assoc raw
                                      "providers" (conj (vec (get raw "providers"))
                                                        {"id" "prov-b" "api_key" "key-b"}))))
             ;; (3) reload from disk: BOTH providers survive (in order) and the
             ;;     unrelated global :router key is preserved
             (let [loaded (config/load-config)]
               (expect (= [:prov-a :prov-b] (mapv :id (:providers loaded))))
               (expect (= 5.0 (get-in loaded [:router :budget :max-cost])))))
           (finally (rm-rf! (io/file tmp)))))))

(defdescribe
  config-source-tiers-test
  "A session started with --no-global, --no-project or --vanilla reads only the
   chosen tiers. Providers and sign-in data in `~/.vis/state.yml` load in every case."
  (it "loads only the always-loaded global keys without the global tier"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-tiers-" (System/nanoTime))

            path
            (str tmp "/state.yml")]

        (try (.mkdirs (io/file tmp))
             (spit path
                   (str "providers:\n  - id: prov-a\n    api_key: key-a\n"
                        "default_provider: prov-a\nrouter:\n  budget:\n    max_cost: 5.0\n"))
             (with-redefs [config/config-dir
                           (constantly tmp)

                           config/state-path
                           (constantly path)]

               (expect (= 5.0
                          (get-in (config/load-global-config-raw) ["router" "budget" "max_cost"])))
               (doseq [sources [#{"project"} #{}]]
                 (binding [sources/*config-sources* sources]
                   (let [raw (config/load-global-config-raw)]
                     (expect (= #{"providers" "default_provider"} (set (keys raw))))
                     (expect (= "prov-a" (get raw "default_provider")))))))
             (finally (rm-rf! (io/file tmp))))))
  (it "keeps the hidden global keys when a session without the global tier saves providers"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-tiers-" (System/nanoTime))

            path
            (str tmp "/state.yml")]

        (try (.mkdirs (io/file tmp))
             (spit path
                   (str "providers:\n  - id: prov-a\n    api_key: key-a\n"
                        "router:\n  budget:\n    max_cost: 5.0\n"))
             (with-redefs [config/config-dir
                           (constantly tmp)

                           config/state-path
                           (constantly path)]

               (binding [sources/*config-sources* #{"project"}]
                 (config/save-config! (update (config/load-global-config-raw)
                                              "providers"
                                              conj
                                              {"id" "prov-b" "api_key" "key-b"})))
               (let [raw (config/load-global-config-raw)]
                 (expect (= ["prov-a" "prov-b"] (mapv #(get % "id") (get raw "providers"))))
                 (expect (= 5.0 (get-in raw ["router" "budget" "max_cost"])))))
             (finally (rm-rf! (io/file tmp))))))
  (it "skips the project overlay without the project tier"
      (let [tmp
            (str (System/getProperty "java.io.tmpdir") "/vis-cfg-tiers-" (System/nanoTime))

            overlay
            (str tmp "/project/.vis/config.yml")]

        (try (.mkdirs (.getParentFile (io/file overlay)))
             (spit overlay "router:\n  budget:\n    max_cost: 2.0\n")
             (with-redefs [config/config-dir
                           (constantly (str tmp "/home"))

                           config/project-config-yaml-paths
                           (constantly [overlay])]

               (expect (some? (config/load-project-config-raw)))
               (binding [sources/*config-sources* #{"global"}]
                 (expect (nil? (config/load-project-config-raw)))))
             (finally (rm-rf! (io/file tmp))))))
  (it "refuses a write to a tier that the session does not read"
      (binding [sources/*config-sources* #{}]
        (let [e (try (config/assert-source-enabled! "project" "vis.yml")
                     nil
                     (catch clojure.lang.ExceptionInfo e e))]
          (expect (= {:status 409 :type :config/source-disabled :source "project"} (ex-data e)))))
      (binding [sources/*config-sources* #{"global"}]
        (expect (nil? (config/assert-source-enabled! "global" "state.yml"))))))

(defdescribe
  remove-config-provider-test
  "`remove-config-provider!` is the provider REMOVE write path (logout only clears
   the credential). Dropping the provider entry alone is not enough: a FALLBACK
   tag naming it would stay behind in
   state.yml. The read path hides such a tag (the provider is no longer in the
   fleet), so no UI can show or clear it — and it silently resurrects the moment
   that provider is authenticated again. The tag must go with the provider."
  (it "drops a flat `fallback_provider`/`fallback_model` tag naming the removal"
      (let [tmp (str (System/getProperty "java.io.tmpdir") "/vis-cfg-fb-" (System/nanoTime))]
        (try (with-redefs [config/config-dir (constantly tmp)
                           config/state-path (constantly (str tmp "/state.yml"))
                           config/project-config-yaml-paths (constantly
                                                              [(str tmp "/none/.vis/config.yml")])
                           config/project-root-yaml-paths (constantly [])]

               (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}
                                                  {"id" "prov-b" "api_key" "key-b"}]
                                     "default_provider" "prov-a"
                                     "fallback_provider" "prov-b"
                                     "fallback_model" "beta-1"})
               (expect (config/remove-config-provider! :prov-b))
               (let [raw (config/load-config-raw)]
                 (expect (= ["prov-a"] (mapv #(get % "id") (get raw "providers"))))
                 (expect (nil? (get raw "fallback_provider")))
                 (expect (nil? (get raw "fallback_model")))
                 ;; the PRIMARY tag is unrelated and must survive untouched
                 (expect (= "prov-a" (get raw "default_provider")))))
             (finally (rm-rf! (io/file tmp))))))
  (it "drops a qualified `provider/model` fallback tag with no `fallback_provider`"
      (let [tmp (str (System/getProperty "java.io.tmpdir") "/vis-cfg-fb-" (System/nanoTime))]
        (try (with-redefs [config/config-dir (constantly tmp)
                           config/state-path (constantly (str tmp "/state.yml"))
                           config/project-config-yaml-paths (constantly
                                                              [(str tmp "/none/.vis/config.yml")])
                           config/project-root-yaml-paths (constantly [])]

               (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}
                                                  {"id" "prov-b" "api_key" "key-b"}]
                                     "fallback_model" "prov-b/beta-1"})
               (expect (config/remove-config-provider! "prov-b"))
               (let [raw (config/load-config-raw)]
                 (expect (nil? (get raw "fallback_model")))))
             (finally (rm-rf! (io/file tmp))))))
  (it "keeps a fallback tag that names a DIFFERENT provider"
      (let [tmp (str (System/getProperty "java.io.tmpdir") "/vis-cfg-fb-" (System/nanoTime))]
        (try (with-redefs [config/config-dir (constantly tmp)
                           config/state-path (constantly (str tmp "/state.yml"))
                           config/project-config-yaml-paths (constantly
                                                              [(str tmp "/none/.vis/config.yml")])
                           config/project-root-yaml-paths (constantly [])]

               (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}
                                                  {"id" "prov-b" "api_key" "key-b"}
                                                  {"id" "prov-c" "api_key" "key-c"}]
                                     "fallback_provider" "prov-c"
                                     "fallback_model" "gamma-1"})
               (expect (config/remove-config-provider! :prov-b))
               (let [raw (config/load-config-raw)]
                 (expect (= ["prov-a" "prov-c"] (mapv #(get % "id") (get raw "providers"))))
                 (expect (= "prov-c" (get raw "fallback_provider")))
                 (expect (= "gamma-1" (get raw "fallback_model")))))
             (finally (rm-rf! (io/file tmp))))))
  (it "a slash INSIDE a fallback model id is not a provider tag"
      (let [tmp (str (System/getProperty "java.io.tmpdir") "/vis-cfg-fb-" (System/nanoTime))]
        (try (with-redefs [config/config-dir (constantly tmp)
                           config/state-path (constantly (str tmp "/state.yml"))
                           config/project-config-yaml-paths (constantly
                                                              [(str tmp "/none/.vis/config.yml")])
                           config/project-root-yaml-paths (constantly [])]

               (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}
                                                  {"id" "openrouter" "api_key" "key-b"}]
                                     "fallback_provider" "openrouter"
                                     "fallback_model" "z-ai/glm-4.6v"})
               ;; `z-ai` is a model-id prefix, NOT a configured provider: the tag
               ;; belongs to `openrouter` and must survive removing someone else
               (expect (config/remove-config-provider! :prov-a))
               (let [raw (config/load-config-raw)]
                 (expect (= "openrouter" (get raw "fallback_provider")))
                 (expect (= "z-ai/glm-4.6v" (get raw "fallback_model"))))
               ;; ...and must go when its real owner is removed
               (expect (config/remove-config-provider! :openrouter))
               (let [raw (config/load-config-raw)]
                 (expect (nil? (get raw "fallback_provider")))
                 (expect (nil? (get raw "fallback_model")))))
             (finally (rm-rf! (io/file tmp))))))
  (it "reports no change when the provider is absent and holds no tag"
      (let [tmp (str (System/getProperty "java.io.tmpdir") "/vis-cfg-fb-" (System/nanoTime))]
        (try (with-redefs [config/config-dir (constantly tmp)
                           config/state-path (constantly (str tmp "/state.yml"))
                           config/project-config-yaml-paths (constantly
                                                              [(str tmp "/none/.vis/config.yml")])
                           config/project-root-yaml-paths (constantly [])]

               (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}]
                                     "fallback_provider" "prov-a"
                                     "fallback_model" "alpha-1"})
               (expect (nil? (config/remove-config-provider! :prov-z)))
               (let [raw (config/load-config-raw)]
                 (expect (= "prov-a" (get raw "fallback_provider")))))
             (finally (rm-rf! (io/file tmp)))))))

(defdescribe
  yaml-config-test
  "YAML parsing keeps canonical keys and scalar values as strings; the finite
   internal adapter runs only after validation."
  (it "adapts only known schema keys while preserving user-owned keys"
      (let [wire
            {"environment" {"ANTHROPIC_API_KEY" "tok"}
             "providers"
             [{"id" "anthropic" "api_style" "anthropic" "llm_headers" {"X-Custom-Header" "v"}}]}

            runtime
            (config/runtime-config wire)]

        (expect (= {:environment {"ANTHROPIC_API_KEY" "tok"}
                    :providers
                    [{:id :anthropic :api-style :anthropic :llm-headers {"X-Custom-Header" "v"}}]}
                   runtime))))
  (it "maps svar's is_* YAML keys to their ?-suffixed keyword contracts both ways"
      (let [wire
            {"providers" [{"id" "p" "models" [{"name" "m" "is_tool_calls_supported" true}]}]
             "router" {"rate_limit" {"is_respect_retry_after" true "is_fallback_provider" false}
                       "tokens" {"is_check_context" true}}
             "system_prompt" {"text" "x" "is_replace" true}}

            runtime
            (config/runtime-config wire)]

        (expect (true? (get-in runtime [:providers 0 :models 0 :tool-call?])))
        (expect (true? (get-in runtime [:router :rate-limit :respect-retry-after?])))
        (expect (false? (get-in runtime [:router :rate-limit :fallback-provider?])))
        (expect (true? (get-in runtime [:router :tokens :check-context?])))
        (expect (true? (get-in runtime [:system-prompt :is-replace])))
        (expect (= "is_respect_retry_after"
                   (first (keys (#'config/->yaml-safe {:respect-retry-after? true})))))
        (expect (= "is_tool_calls_supported"
                   (first (keys (#'config/->yaml-safe {:tool-call? true})))))
        (expect (= "is_vision_supported"
                   (first (keys (#'config/->yaml-safe {:image-input? true})))))
        (expect (= "is_replace" (first (keys (#'config/->yaml-safe {:is-replace true})))))))
  (it "still reads the old names is_tool_call and is_image_input, and the new name wins"
      (let [runtime
            (config/runtime-config
              {"providers" [{"id" "p"
                             "is_image_input" false
                             "models" [{"name" "old" "is_tool_call" true "is_image_input" true}
                                       {"name" "both"
                                        "is_tool_call" false
                                        "is_tool_calls_supported" true
                                        "is_image_input" false
                                        "is_vision_supported" true}]}]})

            provider
            (get-in runtime [:providers 0])]

        (expect (false? (:image-input? provider)))
        (expect (= [{:name "old" :tool-call? true :image-input? true}
                    {:name "both" :tool-call? true :image-input? true}]
                   (:models provider)))
        (expect (= {"name" "m" "is_tool_calls_supported" true}
                   (config/canonical-wire-keys {"name" "m" "is_tool_call" true})))))
  (it "validates vis.yml in its original string-keyed JSON shape"
      (let [read-yaml
            @#'config/read-yaml-config-map

            dir
            (io/file "target/config-yaml-test")

            yml
            (io/file dir "vis.yml")]

        (try (.mkdirs dir)
             (spit yml
                   (str "system_prompt: Prefer RST.\n"
                        "grep:\n  include_gitignored_paths:\n    - repositories/\n"))
             (expect (= {"system_prompt" "Prefer RST."
                         "grep" {"include_gitignored_paths" ["repositories/"]}}
                        (read-yaml (.getPath yml))))
             (spit yml "{{{{: not yaml")
             (expect (nil? (read-yaml (.getPath yml))))
             (finally (rm-rf! dir)))))
  (it "search-overlay adapts the validated grep config block"
      (expect (nil? (with-redefs [config/load-config-raw (fn []
                                                           {})]
                      (config/search-overlay))))
      (let [overlay (with-redefs [config/load-config-raw (fn []
                                                           {"grep" {"include_gitignored_paths"
                                                                    ["repositories/"]}})]
                      (config/search-overlay))]
        (expect (= ["repositories/"] (:include-gitignored-paths overlay)))
        (expect (= config/default-search-always-exclude (:always-exclude overlay))))
      (expect (= ["*.log"]
                 (:always-exclude (with-redefs [config/load-config-raw
                                                (fn []
                                                  {"grep" {"include_gitignored_paths" ["r/"]
                                                           "always_exclude" ["*.log"]}})]
                                    (config/search-overlay)))))))

(defdescribe
  toggles-yaml-config-test
  "Feature toggles are plain snake_case string ids end to end: hand-written
   `vis.yml` preserves the keys verbatim, and the machine YAML writer emits
   the same strings without keyword or namespace conversion."
  (it "a hand-written vis.yml toggles block preserves plain string ids"
      (let [dir
            (io/file "target/toggles-yaml-read-test")

            root-yml
            (io/file dir "vis.yml")]

        (try (.mkdirs dir)
             (spit root-yml (str "toggles:\n" "  reasoning_level: deep\n" "  auto_commit: true\n"))
             (with-redefs [config/global-config-yaml-paths
                           (fn []
                             [])

                           config/state-path
                           (constantly "/nonexistent/state.yml")

                           config/project-root-yaml-paths
                           (fn []
                             [(.getPath root-yml)])

                           config/project-config-yaml-paths
                           (fn []
                             [])]

               (let [cfg (config/load-config-raw)]
                 (expect (= {"reasoning_level" "deep" "auto_commit" true} (get cfg "toggles")))
                 (expect (every? string? (keys (get cfg "toggles"))))))
             (finally (some-> root-yml
                              .delete)
                      (some-> dir
                              .delete)))))
  (it "->yaml-safe emits string toggle ids verbatim and keeps ordinary config keys"
      (let [safe
            (#'config/->yaml-safe
             {:toggles {"reasoning_level" :deep "auto_commit" true} :base-url "x" :providers []})]
        (expect (= {"reasoning_level" "deep" "auto_commit" true} (get safe "toggles")))
        (expect (contains? safe "base_url")))))

(defdescribe
  config-tier-precedence-test
  "`load-config-raw` deep-merges FOUR tiers, later wins: global `~/.vis` YAML
   base < global `~/.vis/state.yml` < root `vis.*` < nested `.vis/config.*`.
   Two contracts under test: the NESTED hidden overlay overrides the root
   file (personal beats committed), and the global `~/.vis` YAML tier loads
   UNDER the machine-written `state.yml` (state.yml wins per key, disjoint keys
   merge — the file Vis itself writes can never be shadowed by hand YAML)."
  (it
    "nested .vis/config.yml overrides root vis.yml; disjoint keys from every tier survive"
    (let [dir
          (io/file "target/config-precedence-test")

          gdir
          (io/file dir "global")

          gyml
          (io/file gdir "config.yml")

          gstate
          (io/file gdir "state.yml")

          root-yml
          (io/file dir "vis.yml")

          nested-yml
          (io/file dir ".vis" "config.yml")]

      (try (.mkdirs (io/file dir ".vis"))
           (.mkdirs gdir)
           (spit gyml
                 (str "system_prompt: FROM-GLOBAL-YAML\n"
                      "router:\n  budget:\n    max_cost: 1.0\n"))
           (spit gstate "providers:\n  - id: prov-a\n")
           (spit root-yml
                 (str "system_prompt: FROM-ROOT\n"
                      "grep:\n  include_gitignored_paths:\n    - repositories/\n"))
           (spit nested-yml "system_prompt: FROM-NESTED\n")
           (with-redefs [config/state-path
                         (constantly (.getPath gstate))

                         config/global-config-yaml-paths
                         (fn []
                           [(.getPath gyml)])

                         config/project-root-yaml-paths
                         (fn []
                           [(.getPath root-yml)])

                         config/project-config-yaml-paths
                         (fn []
                           [(.getPath nested-yml)])]

             (let [cfg (config/load-config-raw)]
               ;; the nested overlay wins the conflicting key
               (expect (= "FROM-NESTED" (get cfg "system_prompt")))
               ;; disjoint keys from every tier survive the merge
               (expect (= ["repositories/"] (get-in cfg ["grep" "include_gitignored_paths"])))
               (expect (= ["prov-a"] (mapv #(get % "id") (get cfg "providers"))))
               (expect (= 1.0 (get-in cfg ["router" "budget" "max_cost"]))))
             ;; drop the nested overlay entirely -> root wins
             (.delete nested-yml)
             (expect (= "FROM-ROOT" (get (config/load-config-raw) "system_prompt")))
             ;; drop root too -> the global YAML base shows through
             (.delete root-yml)
             (expect (= "FROM-GLOBAL-YAML" (get (config/load-config-raw) "system_prompt"))))
           (finally (rm-rf! dir)))))
  (it
    "global ~/.vis: hand-written YAML merges UNDER machine-written state.yml (state wins per key)"
    (let [dir
          (io/file "target/config-global-yaml-test")

          gyml
          (io/file dir "config.yml")

          gstate
          (io/file dir "state.yml")

          none
          (fn []
            [])]

      (try (.mkdirs dir)
           (spit gyml
                 (str "system_prompt: FROM-YAML\n"
                      "grep:\n  include_gitignored_paths:\n    - repositories/\n"))
           (spit gstate "system_prompt: FROM-STATE\n")
           (with-redefs [config/state-path
                         (constantly (.getPath gstate))

                         config/global-config-yaml-paths
                         (fn []
                           [(.getPath gyml)])

                         config/project-root-yaml-paths
                         none

                         config/project-config-yaml-paths
                         none]

             (let [cfg (config/load-config-raw)]
               ;; conflicting key: the machine-written state.yml wins
               (expect (= "FROM-STATE" (get cfg "system_prompt")))
               ;; YAML-only keys still land (merged, not ignored)
               (expect (= ["repositories/"] (get-in cfg ["grep" "include_gitignored_paths"])))))
           ;; ~/.vis accepts vis.yml / vis.yaml spellings as fallbacks
           (expect (= ["config.yml" "config.yaml" "vis.yml" "vis.yaml"]
                      (mapv #(.getName (io/file ^String %)) (@#'config/global-config-yaml-paths))))
           (finally (rm-rf! dir))))))

(defdescribe
  workspace-config-isolation-test
  ;; Regression: a gateway started in one project supplied its config to every session.
  (it
    "keeps all config tiers and search/dotenv values scoped to the session workspace"
    (let [dir
          (.toFile (Files/createTempDirectory "vis-workspace-config"
                                              (make-array java.nio.file.attribute.FileAttribute 0)))

          store
          (io/file dir "global")

          startup
          (io/file dir "startup")

          other
          (io/file dir "other")

          bare
          (io/file dir "bare")

          old-dir
          (System/getProperty "user.dir")]

      (try (doseq [project [store startup other bare]]
             (.mkdirs project))
           (spit (io/file store "config.yml") "system_prompt: global\n")
           (spit (io/file store "state.yml") "agent_name: Shared\n")
           (doseq [[project name suffix] [[startup "startup" "yml"] [other "other" "yaml"]]]
             (.mkdirs (io/file project ".vis"))
             (spit (io/file project (str "vis." suffix))
                   (str "system_prompt: " name "\ngrep:\n  always_exclude: [" name ".txt]\n"))
             (spit (io/file project ".vis" (str "config." suffix))
                   (str "system_prompt: " name "-overlay\n"))
             (spit (io/file project ".env") (str "VIS_PROJECT_FIXTURE=" name "\n")))
           (System/setProperty "user.dir" (.getCanonicalPath startup))
           (with-redefs [config/config-dir (constantly (.getPath store))]
             (config/invalidate-config-cache!)
             (doseq [[project name] [[startup "startup"] [other "other"] [startup "startup"]]]
               (binding [workspace/*workspace-root* (.getCanonicalPath project)]
                 (let [raw (config/load-config-raw)]
                   (expect (= (str name "-overlay") (get raw "system_prompt")))
                   (expect (= "Shared" (get raw "agent_name")))
                   (expect (= [(str name ".txt")] (:always-exclude (config/search-overlay)))))
                 (expect (= name
                            (get (config/workspace-environment-values) "VIS_PROJECT_FIXTURE")))))
             (binding [workspace/*workspace-root* (.getCanonicalPath bare)]
               (expect (= "global" (get (config/load-config-raw) "system_prompt")))
               (expect (nil? (config/search-overlay)))
               (expect (nil? (get (config/workspace-environment-values) "VIS_PROJECT_FIXTURE"))))
             ;; Futures inherit thread bindings; one project's read must not alter another's.
             (let [reads (mapv (fn [project]
                                 (binding [workspace/*workspace-root* (.getCanonicalPath project)]
                                   (future (get (config/load-config-raw) "system_prompt"))))
                               [startup other bare other startup])]
               (expect (= ["startup-overlay" "other-overlay" "global" "other-overlay"
                           "startup-overlay"]
                          (mapv deref reads))))
             (binding [workspace/*workspace-root* (.getCanonicalPath other)]
               (spit (io/file other ".vis/config.yaml") "system_prompt: edited-other\n")
               (expect (= "edited-other" (get (config/load-config-raw) "system_prompt"))))
             (binding [workspace/*workspace-root* (.getCanonicalPath startup)]
               (expect (= "startup-overlay" (get (config/load-config-raw) "system_prompt")))))
           (finally (System/setProperty "user.dir" old-dir)
                    (config/invalidate-config-cache!)
                    (rm-rf! dir))))))

(defdescribe
  load-config-raw-cache-test
  "`load-config-raw` parses four YAML tiers (~60ms) and is called on EVERY
   tool call — `search-overlay` alone made it the dominant cost of a warm
   grep. It is memoized against the sources' mtime+size, so the memo must be
   INVISIBLE: an edit, a delete, and a fresh file all still show through."
  (it
    "reuses the parsed value until a source changes, then reparses"
    (let [dir
          (io/file "target/config-cache-test")

          gstate
          (io/file dir "state.yml")

          none
          (fn []
            [])]

      (try (.mkdirs dir)
           (spit gstate "system_prompt: ONE\n")
           (with-redefs [config/state-path
                         (constantly (.getPath gstate))

                         config/global-config-yaml-paths
                         none

                         config/project-root-yaml-paths
                         none

                         config/project-config-yaml-paths
                         none]

             (config/invalidate-config-cache!)
             (let [a
                   (config/load-config-raw)

                   b
                   (config/load-config-raw)]

               ;; cache HIT: the very same parsed map, no re-read
               (expect (identical? a b))
               (expect (= "ONE" (get a "system_prompt")))
               ;; an edit is picked up live (no /reload needed)
               (spit gstate "system_prompt: TWO\n")
               (expect (= "TWO" (get (config/load-config-raw) "system_prompt")))
               ;; so is a delete
               (.delete gstate)
               (expect (nil? (config/load-config-raw)))
               ;; and an explicit invalidation never breaks the value
               (spit gstate "system_prompt: THREE\n")
               (config/invalidate-config-cache!)
               (expect (= "THREE" (get (config/load-config-raw) "system_prompt")))))
           (finally (config/invalidate-config-cache!) (rm-rf! dir))))))

(defdescribe
  env-interpolation-test
  "`${NAME}` references in config values. An UNSET var is deliberately NOT a load
   failure: Vis is a long-lived gateway whose config is re-read live and on
   `/reload`, so aborting would let one unused provider's missing key kill a
   session running on a healthy provider. The reference is left VERBATIM, which
   makes the resolved map self-describing — the provider verdict, `vis-agent doctor`,
   and the hard error on explicit selection all read it back."
  (it "reads distinct references out of strings only, and never sees bare $NAME"
      (expect (= ["HOME"] (config/env-refs "${HOME}")))
      (expect (= ["A" "B"] (config/env-refs "${A}/x/${B}/${A}")))
      (expect (= [] (config/env-refs "plain value")))
      (expect (= [] (config/env-refs "$HOME")))
      (expect (nil? (config/env-refs :not-a-string))))
  (it "resolves set vars, leaves unset ones verbatim, and never touches map keys"
      (let [home (System/getenv "HOME")]
        (expect (= home (config/interpolate-env "${HOME}")))
        (expect (= (str "https://" home "/v1") (config/interpolate-env "https://${HOME}/v1")))
        (expect (= "${VIS_TEST_UNSET_A}" (config/interpolate-env "${VIS_TEST_UNSET_A}")))
        (expect (= (str "a" home "b${VIS_TEST_UNSET_A}")
                   (config/interpolate-env "a${HOME}b${VIS_TEST_UNSET_A}")))
        ;; the key set is finite and snake_case, so a `${}` KEY is a typo
        (expect (= {"${HOME}" home} (config/interpolate-env {"${HOME}" "${HOME}"})))
        (expect (= {"a" [{"b" home}]} (config/interpolate-env {"a" [{"b" "${HOME}"}]})))
        (expect (= 7 (config/interpolate-env 7)))))
  (it "writes a whole-value reference back so a re-save cannot bake the secret in"
      (let [home
            (System/getenv "HOME")

            resolved
            (config/interpolate-env {"providers" [{"api_key" "${HOME}"
                                                   "base_url" "https://x/${HOME}/v1"}]})]

        (expect (= [{"api_key" home "base_url" (str "https://x/" home "/v1")}]
                   (get resolved "providers")))
        ;; only the WHOLE-value reference maps back unambiguously; an embedded one
        ;; stays resolved, which is why `${NAME}` belongs on the key itself
        (expect (= [{"api_key" "${HOME}" "base_url" (str "https://x/" home "/v1")}]
                   (get (config/restore-env-refs resolved) "providers")))))
  (it "reports, sorted, exactly the unset vars each provider still needs"
      (let [gapped
            {:id :gapped :api-key "${VIS_TEST_UNSET_B}"}

            two
            {:id :two :api-key "${VIS_TEST_UNSET_B}" :base-url "https://${VIS_TEST_UNSET_A}/v1"}

            fine
            {:id :fine :api-key "sk-literal"}]

        (expect (= ["VIS_TEST_UNSET_B"] (config/provider-env-gap gapped)))
        (expect (= ["VIS_TEST_UNSET_A" "VIS_TEST_UNSET_B"] (config/provider-env-gap two)))
        (expect (nil? (config/provider-env-gap fine)))
        (expect (= {:gapped ["VIS_TEST_UNSET_B"] :two ["VIS_TEST_UNSET_A" "VIS_TEST_UNSET_B"]}
                   (config/provider-env-gaps {:providers [gapped fine two]})))
        (expect (= {} (config/provider-env-gaps {:providers [fine]})))))
  (it "resolves through `load-config`, marking the gapped provider without failing"
      (try
        (config/invalidate-config-cache!)
        (with-redefs [config/load-config-raw
                      (constantly
                        {"providers"
                         [{"id" "gapped" "api_key" "${VIS_TEST_UNSET_A}" "models" [{"name" "m1"}]}
                          {"id" "fine" "api_key" "${HOME}" "models" [{"name" "m2"}]}]})]
          (let [cfg (config/load-config)
                [gapped fine] (:providers cfg)]

            (expect (= "${VIS_TEST_UNSET_A}" (:api-key gapped)))
            (expect (= (System/getenv "HOME") (:api-key fine)))
            (expect (= {:gapped ["VIS_TEST_UNSET_A"]} (config/provider-env-gaps cfg)))))
        (finally (config/invalidate-config-cache!)))))

(defdescribe
  provider-compatibility-test
  "`compatibility:` and `api_style:` use the exact spellings declared by the contract.
   Each resolves to the `:api-style` value used by svar."
  ;; Regression, issue #152: an unknown-to-svar spelling (`openai_responses`,
  ;; `responses`, `openai`) was keywordized verbatim and svar's `case` fell
  ;; through to `/chat/completions`, so an endpoint declared as Responses was
  ;; served on the chat wire without a word.
  (it "maps every accepted value onto an svar api-style"
      (expect (= :anthropic (config/compatibility-api-style :anthropic)))
      (expect (= :openai-compatible-chat (config/compatibility-api-style :openai)))
      (expect (= :openai-compatible-responses (config/compatibility-api-style :openai-responses)))
      (expect (= :openai-compatible-responses (config/compatibility-api-style :openai_responses))
              "underscore spelling from YAML keywordization resolves identically"))
  (it "resolves every alias declared by the contract"
      (expect (= [:anthropic :anthropic :anthropic]
                 (mapv config/compatibility-api-style ["anthropic" "claude" :anthropic-messages])))
      (expect (= [:openai-compatible-chat :openai-compatible-chat :openai-compatible-chat]
                 (mapv config/compatibility-api-style
                       ["openai" "chat_completions" :openai-compatible-chat])))
      (expect (= [:openai-compatible-responses :openai-compatible-responses]
                 (mapv config/compatibility-api-style ["responses" "openai_responses"])))
      (expect (= :gemini (config/compatibility-api-style "google-gemini"))))
  (it "forwards the implied api-style to svar"
      (expect (= :openai-compatible-chat
                 (:api-style (config/->svar-provider {:id :gw
                                                      :api-key "k"
                                                      :base-url "https://llm.internal/v1"
                                                      :compatibility :openai
                                                      :models [{:name "m"}]})))))
  (it
    "normalizes a raw `api_style` on its way to svar"
    (expect
      (= :openai-compatible-responses
         (:api-style (config/->svar-provider {:id :gw
                                              :api-key "k"
                                              :base-url "https://llm.internal/v1"
                                              :api-style :openai_responses
                                              :models [{:name "m"}]})))
      "the Responses dialect a user declared must never reach svar as a
               value its `case` falls through to chat completions"))
  (it "normalizes a per-model `api_style` override too"
      (expect (= [{:name "m" :api-style :openai-compatible-responses}]
                 (:models (config/->svar-provider {:id :gw
                                                   :api-key "k"
                                                   :base-url "https://llm.internal/v1"
                                                   :models [{:name "m" :api-style :responses}]})))))
  (it "lets an explicit api_style win over compatibility"
      (expect (= :gemini
                 (config/provider-api-style {:id :gw :compatibility :openai :api-style :gemini}
                                            nil))))
  (it "carries per-model context and output limits through to svar"
      (expect (= [{:name "m" :context 262144 :output-limit 32768 :tool-call? true}]
                 (:models (config/->svar-provider {:id :gw
                                                   :api-key "k"
                                                   :models [{:name "m"
                                                             :context 262144
                                                             :output-limit 32768
                                                             :tool-call? true}]})))))
  (it "carries `is_stateless` through to svar as :stateless-items?"
      ;; A gateway load-balancing several Azure OpenAI resources 400s on any
      ;; replayed server-minted item id (Blockether/vis#59); this flag is how a
      ;; user turns that replay off for one provider.
      (expect (true? (:stateless-items?
                       (config/->svar-provider
                         {:id :gw :api-key "k" :models [{:name "m"}] :stateless-items? true}))))
      (expect (true? (:stateless-items?
                       (first (:providers (config/runtime-config
                                            {"providers" [{"id" "gw" "is_stateless" true}]}))))))
      (expect (not (contains? (config/->svar-provider {:id :gw :api-key "k" :models [{:name "m"}]})
                              :stateless-items?))))
  (it "carries `is_vision_supported` through to svar as :image-input?"
      ;; A gateway can proxy multimodal models and still refuse an image content
      ;; part itself (HTTP 400 `unknown variant image_url, expected text`), so a
      ;; user must be able to veto image input for one provider.
      (expect (false? (:image-input?
                        (config/->svar-provider
                          {:id :gw :api-key "k" :models [{:name "m"}] :image-input? false}))))
      (expect (false? (:image-input? (first (:providers (config/runtime-config
                                                          {"providers" [{"id" "gw"
                                                                         "is_vision_supported"
                                                                         false}]}))))))
      (expect (not (contains? (config/->svar-provider {:id :gw :api-key "k" :models [{:name "m"}]})
                              :image-input?))))
  (it "turns `is_vision_supported` on a model into svar's image verdict for that model"
      ;; A local or private model is missing from the catalog, so only config knows
      ;; that it reads images. `false` also overrides a catalog that says yes.
      (let [models (:models (config/->svar-provider
                              (first (:providers
                                       (config/runtime-config
                                         {"providers"
                                          [{"id" "gw"
                                            "models" [{"name" "local-vl" "is_vision_supported" true}
                                                      {"name" "gpt-4o" "is_vision_supported" false}
                                                      {"name" "plain"}]}]})))))]
        (expect (= [{:name "local-vl" :vision? true} {:name "gpt-4o" :vision? false}
                    {:name "plain"}]
                   models))
        (expect (= [true false false]
                   (mapv #(contains? (:capabilities (svar/provider-model-metadata :gw %)) :vision)
                         models))))))

;; Regression, issue #152: a provider whose extension ISSUES the credential could
;; answer a `responses_path` but had no way to name the wire it speaks, so the
;; router built it as `/chat/completions` and replayed a Responses history onto
;; the chat wire.
(defdescribe
  provider-runtime-dialect-test
  "A `get-token-fn` may declare the wire dialect, and a responses path implies it."
  (it "adopts the dialect the credential declares, in any accepted spelling"
      (with-redefs [registry/provider-by-id (constantly {:provider/get-token-fn
                                                         (fn []
                                                           {:token "t"
                                                            :api-url "https://issued.example/v1"
                                                            :api-style "openai_responses"})})]
        (expect (= :openai-compatible-responses
                   (:api-style (config/->svar-provider {:id :gw :models [{:name "m"}]}))))))
  (it "keeps a dialect declared in the config above the runtime one"
      (with-redefs [registry/provider-by-id (constantly {:provider/get-token-fn
                                                         (fn []
                                                           {:token "t"
                                                            :api-style "openai-responses"})})]
        (expect (= :openai-compatible-chat
                   (:api-style (config/->svar-provider
                                 {:id :gw :compatibility :openai :models [{:name "m"}]}))))))
  (it "reads a responses path as the Responses wire when nothing declares one"
      (expect (= :openai-compatible-responses
                 (:api-style
                   (config/->svar-provider
                     {:id :gw :api-key "k" :responses-path "/responses" :models [{:name "m"}]}))))
      (with-redefs [registry/provider-by-id (constantly {:provider/get-token-fn (fn []
                                                                                  {:token "t"
                                                                                   :responses-path
                                                                                   "/responses"})})]
        (expect (= :openai-compatible-responses
                   (:api-style (config/->svar-provider {:id :gw :models [{:name "m"}]}))))))
  (it "never lets that implication override a declared chat dialect"
      (expect (= :openai-compatible-chat
                 (:api-style (config/->svar-provider {:id :gw
                                                      :api-key "k"
                                                      :api-style :openai
                                                      :responses-path "/responses"
                                                      :models [{:name "m"}]}))))))

(defn- with-declared-environment
  "Run `f` with `block` DECLARED as the active config's `environment:` block."
  [block f]
  (let [previous @config/active-config]
    (try (reset! config/active-config {:environment block})
         (f)
         (finally (reset! config/active-config previous)))))

(defn- with-dotenv
  "Write a temporary `.env` (and `.env.local`), bind both paths and call `f`."
  [env-text local-text f]
  (let [env-path
        (str (System/getProperty "java.io.tmpdir") "/vis-extension-env-" (System/nanoTime))

        local-path
        (str env-path ".local")]

    (try (spit env-path (or env-text ""))
         (when local-text (spit local-path local-text))
         (binding [config/*extension-dotenv-path*
                   env-path

                   config/*extension-dotenv-local-path*
                   (when local-text local-path)]

           (f))
         (finally (.delete (io/file env-path)) (.delete (io/file local-path))))))

(defdescribe
  dotenv-file-cache-test
  ;; Regression, gateway CPU audit: every variable lookup walked both dotenv
  ;; files, and a workspace with neither is the common case - the daemon opened
  ;; the two absent files over and over, each a FileNotFoundException with a full
  ;; stack trace, to learn again that nothing was there.
  (it "opens an absent file once and answers from the cache after that"
      (let [path
            (str (System/getProperty "java.io.tmpdir") "/vis-no-such-env-" (System/nanoTime))

            opens
            (atom 0)

            real
            io/reader]

        (binding [config/*extension-dotenv-path*
                  path

                  config/*extension-dotenv-local-path*
                  nil]

          (with-redefs [io/reader (fn [x & more]
                                    (when (= (str x) path) (swap! opens inc))
                                    (apply real x more))]
            (expect (nil? (#'config/dotenv-value "NOPE")))
            (expect (nil? (#'config/dotenv-value "NOPE")))
            (expect (nil? (#'config/dotenv-value "STILL_NOPE")))
            (expect (= 1 @opens))))))
  (it "re-reads a file that changed and keeps serving one that did not"
      (with-dotenv "A=one\n"
                   nil
                   (fn []
                     (let [path
                           config/*extension-dotenv-path*

                           opens
                           (atom 0)

                           real
                           io/reader]

                       (with-redefs [io/reader (fn [x & more]
                                                 (when (= (str x) path) (swap! opens inc))
                                                 (apply real x more))]
                         (expect (= "one" (#'config/dotenv-value "A")))
                         (expect (= "one" (#'config/dotenv-value "A")))
                         (expect (= 1 @opens))
                         (spit path "A=two-longer\n")
                         (expect (= "two-longer" (#'config/dotenv-value "A")))
                         (expect (= 2 @opens))))))))

(defn- dotenv-status
  "Status for `name` DECLARED as `dotenv:` — the RENAME form of the same file."
  [name]
  (with-declared-environment {name {"dotenv" name}}
                             (fn []
                               (config/extension-env-status name))))

(defdescribe
  workspace-dotenv-test
  "The workspace's `.env` is loaded by DEFAULT, whole, with nothing declared: the
   project file is part of the project, and a confined child can read it out of
   the workspace it was granted anyway."
  (it "answers an undeclared name from `.env`"
      (with-dotenv "# comment\nexport VIS_TEST_EXTENSION_TOKEN = quoted\nVIS_TEST_EMPTY=\n"
                   nil
                   (fn []
                     (expect (= {:name "VIS_TEST_EXTENSION_TOKEN" :source :dotenv :value "quoted"}
                                (config/extension-env-status "VIS_TEST_EXTENSION_TOKEN")))
                     ;; A blank assignment is no value: the name stays UNSET.
                     (expect (= {:name "VIS_TEST_EMPTY" :source :unset :value nil}
                                (config/extension-env-status "VIS_TEST_EMPTY")))
                     ;; …and the same file, as the whole map a child is handed.
                     (expect (= {"VIS_TEST_EXTENSION_TOKEN" "quoted"}
                                (config/workspace-environment-values))))))
  (it "uses the final .env assignment, including an explicit blank override"
      (with-dotenv (str "VIS_TEST_OVERRIDE=first\nVIS_TEST_OVERRIDE=second\n"
                        "VIS_TEST_BLANK=first\nVIS_TEST_BLANK=\n")
                   nil
                   (fn []
                     (expect (= {:name "VIS_TEST_OVERRIDE" :source :dotenv :value "second"}
                                (config/extension-env-status "VIS_TEST_OVERRIDE")))
                     (expect (= {:name "VIS_TEST_BLANK" :source :unset :value nil}
                                (config/extension-env-status "VIS_TEST_BLANK")))
                     (expect (= {"VIS_TEST_OVERRIDE" "second"}
                                (config/workspace-environment-values))))))
  (it ".env overrides .env.local, including with an explicit blank value"
      (with-dotenv (str "VIS_TEST_ENV_PRIORITY=from-env\n" "VIS_TEST_ENV_BLANK=\n")
                   (str "VIS_TEST_ENV_PRIORITY=from-local\n"
                        "VIS_TEST_ENV_BLANK=from-local\n"
                        "VIS_TEST_LOCAL_ONLY=from-local\n")
                   (fn []
                     (expect (= {"VIS_TEST_ENV_PRIORITY" "from-env"
                                 "VIS_TEST_LOCAL_ONLY" "from-local"}
                                (config/workspace-environment-values)))
                     (expect (= {:name "VIS_TEST_ENV_BLANK" :source :unset :value nil}
                                (config/extension-env-status "VIS_TEST_ENV_BLANK")))
                     (expect (= {:name "VIS_TEST_LOCAL_ONLY" :source :dotenv :value "from-local"}
                                (config/extension-env-status "VIS_TEST_LOCAL_ONLY"))))))
  (it "layers `.env` ON TOP of the ambient value, and a declaration on top of both"
      (binding [config/*extension-getenv* {"VIS_TEST_LAYER" "from-ambient"
                                           "VIS_TEST_OUTER" "from-outer"}]
        (with-dotenv "VIS_TEST_LAYER=from-dotenv\n"
                     nil
                     (fn []
                       (expect (= {:name "VIS_TEST_LAYER" :source :dotenv :value "from-dotenv"}
                                  (config/extension-env-status "VIS_TEST_LAYER")))
                       ;; A name no project file mentions still comes from the process.
                       (expect (= {:name "VIS_TEST_OUTER" :source :env :value "from-outer"}
                                  (config/extension-env-status "VIS_TEST_OUTER")))
                       ;; A declaration NAMES its source, so it beats the file.
                       (with-declared-environment
                         {"VIS_TEST_LAYER" {"env" "VIS_TEST_OUTER"}}
                         (fn []
                           (expect (= {:name "VIS_TEST_LAYER" :source :env :value "from-outer"}
                                      (config/extension-env-status "VIS_TEST_LAYER")))))
                       ;; …and `dotenv:` is now only worth writing for a RENAME.
                       (expect (= "from-dotenv" (:value (dotenv-status "VIS_TEST_LAYER"))))))))
  (it "handles a BOM, an inline comment and a quoted value"
      (with-dotenv (str "\uFEFFVIS_TEST_BOM=ok\r\n"
                        "VIS_TEST_INLINE=bare # comment\n"
                        "VIS_TEST_QUOTED=\"quoted # value\" # comment\n")
                   nil
                   (fn []
                     (expect (= {"VIS_TEST_BOM" "ok"
                                 "VIS_TEST_INLINE" "bare"
                                 "VIS_TEST_QUOTED" "quoted # value"}
                                (config/workspace-environment-values)))))))

(defdescribe
  declared-environment-test
  "`environment:` says WHERE each variable's value comes from, and every surface
   resolves it through `extension-env-status`. Every declaration names its source explicitly."
  (it "`env:` passes an outer variable through under a new name"
      (binding [config/*extension-getenv* {"WORK_OPENAI_KEY" "outer" "VIS_TEST_BLANK_OUTER" ""}]
        (with-declared-environment {"OPENAI_API_KEY" {"env" "WORK_OPENAI_KEY"}
                                    "VIS_TEST_BLANK" {"env" "VIS_TEST_BLANK_OUTER"}}
                                   (fn []
                                     (expect (= {:name "OPENAI_API_KEY" :source :env :value "outer"}
                                                (config/extension-env-status "OPENAI_API_KEY")))
                                     (expect (= {:name "VIS_TEST_BLANK" :source :unset :value nil}
                                                (config/extension-env-status "VIS_TEST_BLANK")))))))
  (it "resolves a helper command's stdout and names the source"
      (binding [config/*extension-getenv* (constantly nil)]
        (with-declared-environment
          {"VIS_TEST_DECLARED_CMD" {"command" ["/bin/echo" "token-from-helper"]}}
          (fn []
            (expect (= {:name "VIS_TEST_DECLARED_CMD" :source :command :value "token-from-helper"}
                       (config/extension-env-status "VIS_TEST_DECLARED_CMD")))
            (expect (= ["VIS_TEST_DECLARED_CMD"] (config/declared-environment-names)))))))
  ;; Regression, issue #156: a non-secret marker had no source spelling, forcing
  ;; operators to put a Vis-owned variable into `.env`.
  (it "a `literal:` declaration IS the value, and reaches every child"
      (binding [config/*extension-getenv* (constantly nil)]
        (with-declared-environment {"VIS_MANAGED" {"literal" "true"}
                                    "VIS_TEST_PORT" {"literal" 8080}}
                                   (fn []
                                     (expect (= {:name "VIS_MANAGED" :source :literal :value "true"}
                                                (config/extension-env-status "VIS_MANAGED")))
                                     (expect (= {"VIS_MANAGED" "true" "VIS_TEST_PORT" "8080"}
                                                (config/declared-environment-values)))))))
  (it "a declared source that produces nothing leaves the name unset"
      (binding [config/*extension-getenv* (constantly nil)]
        (with-declared-environment
          {"VIS_TEST_DECLARED_MISSING" {"env" "VIS_TEST_NEVER_SET_42"}}
          (fn []
            (expect (= {:name "VIS_TEST_DECLARED_MISSING" :source :unset :value nil}
                       (config/extension-env-status "VIS_TEST_DECLARED_MISSING")))))))
  ;; `jail.env` used to have to REPEAT every declared name before a confined child
  ;; saw one, and repeating a `dotenv:`/`keychain:` name there did nothing at all:
  ;; that list could only re-admit an AMBIENT variable. One resolution, one map.
  (it "resolves the whole block into resolved values"
      (binding [config/*extension-getenv* {"WORK_OPENAI_KEY" "outer" "VIS_TEST_BLANK_OUTER" ""}]
        (with-declared-environment {"OPENAI_API_KEY" {"env" "WORK_OPENAI_KEY"}
                                    "FROM_HELPER" {"command" ["/bin/echo" "helper-value"]}
                                    "VIS_TEST_BLANK" {"env" "VIS_TEST_BLANK_OUTER"}}
                                   (fn []
                                     ;; An unset name is ABSENT, never an empty string.
                                     (expect (= {"OPENAI_API_KEY" "outer"
                                                 "FROM_HELPER" "helper-value"}
                                                (config/declared-environment-values)))))))
  (it "hands a child the workspace `.env` with the declarations layered on top"
      (binding [config/*extension-getenv* {"WORK_OPENAI_KEY" "outer"}]
        (with-dotenv (str "FROM_DOTENV=file-value\n" "OPENAI_API_KEY=stale-file-value\n")
                     nil
                     (fn []
                       (with-declared-environment
                         {"OPENAI_API_KEY" {"env" "WORK_OPENAI_KEY"}}
                         (fn []
                           (expect (= {"FROM_DOTENV" "file-value" "OPENAI_API_KEY" "outer"}
                                      (config/child-environment-values)))))))))
  (it "never persists a value: the block survives the write round trip unchanged"
      (let [block {"environment" {"P" {"env" "PATH"} "Q" {"keychain" "vis-exa"}}}]
        (expect (= block (config/interpolate-env block)))
        (expect (= block (config/restore-env-refs (config/interpolate-env block)))))))

(defdescribe
  route-svar-logs-test
  "`route-svar-logs!` points svar's Trove facade at Telemere.

   Before this, Trove kept its default console backend, which writes to
   `*out*` — and `init!`/`init-cli!` rebind `*out*` to a BUFFERED writer
   over `vis.log` that is never flushed. Every svar log, including the
   `-Dsvar.stream.trace=true` SSE trace, was swallowed: `vis.log` held
   zero svar signals."
  (it "delivers a Trove signal to Telemere"
      ;; Trove's default: a console fn that never reaches Telemere.
      (expect (nil? (tel/with-signal (binding [trove/*log-fn*
                                               ((requiring-resolve
                                                  'taoensso.trove.console/get-log-fn))]
                                       (trove/log! {:level :info :id ::console :msg "sse line"})))))
      (config/route-svar-logs!)
      (let [signal (tel/with-signal (trove/log! {:level :info
                                                 :id ::stream-line-trace
                                                 :data {:reasoning-acc-len 13}
                                                 :msg "sse line"}))]
        (expect (some? signal))
        (expect (= "sse line" (force (:msg_ signal))))
        (expect (= 13
                   (-> signal
                       :data
                       :reasoning-acc-len))))))

;; Regression: the TUI and the gateway daemon both wrote `~/.vis/vis.log`, and
;; the Telemere rolling handler rotates by renaming — the process that did not
;; rotate kept appending into a deleted inode.

;; Regression: the Telemere file handler opened its file at installation, so every CLI
;; run that logged nothing left an empty `vis-*.log` and `.problems.jsonl` behind.
(defdescribe
  diagnostic-file-handler-test
  (it "creates its file only at the first signal and writes lines without the host name"
      (let [dir
            (Files/createTempDirectory "vis-log-handler"
                                       (make-array java.nio.file.attribute.FileAttribute 0))

            path
            (str (.resolve dir "process.log"))

            handler
            (config/diagnostic-file-handler {:path path})

            signal
            (tel/with-signal (tel/log! {:level :info :id ::handler-probe} "probe message"))

            host
            (get-in signal [:host :name])]

        (try (expect (not (.exists (io/file path))))
             (handler signal)
             (handler)
             (let [line (slurp path)]
               (expect (str/includes? line "probe message") line)
               (expect (str/includes? line "INFO") line)
               (expect (not (str/includes? line " LOG ")) line)
               (expect (or (nil? host) (not (str/includes? line (str host)))) line))
             (finally (doseq [f (reverse (file-seq (.toFile dir)))]
                        (io/delete-file f true))))))
  (it "stops without creating a file when no signal arrived"
      (let [dir
            (Files/createTempDirectory "vis-log-handler"
                                       (make-array java.nio.file.attribute.FileAttribute 0))

            path
            (str (.resolve dir "problems.jsonl"))]

        (try ((config/problem-log-handler path))
             (expect (not (.exists (io/file path))))
             (finally (doseq [f (reverse (file-seq (.toFile dir)))]
                        (io/delete-file f true)))))))

;; Regression: System/out and System/err kept one descriptor on the log file. A rotation
;; renamed and deleted that file, so every later print went to a deleted inode.
(defdescribe
  log-path-output-stream-test
  (it "appends to the new file at the path after a rotation renames the old one"
      (let [dir
            (Files/createTempDirectory "vis-log-stream"
                                       (make-array java.nio.file.attribute.FileAttribute 0))

            path
            (str (.resolve dir "process.log"))

            stream
            (config/log-path-output-stream path)

            out
            (java.io.PrintStream. ^java.io.OutputStream stream true "UTF-8")]

        (try (.println out "before")
             (expect (= "before\n" (slurp path)))
             (.renameTo (io/file path) (io/file (str path ".1")))
             (.println out "after")
             (expect (= "after\n" (slurp path)))
             (expect (= "before\n" (slurp (str path ".1"))))
             (finally (doseq [f (reverse (file-seq (.toFile dir)))]
                        (io/delete-file f true))))))
  (it "writes a large print without a flush"
      (let [dir
            (Files/createTempDirectory "vis-log-stream"
                                       (make-array java.nio.file.attribute.FileAttribute 0))

            path
            (str (.resolve dir "process.log"))

            stream
            (config/log-path-output-stream path)]

        (try (.write stream (byte-array 70000 (byte 65)))
             (expect (= 70000 (.length (io/file path))))
             (finally (doseq [f (reverse (file-seq (.toFile dir)))]
                        (io/delete-file f true)))))))

;; Regression, issue #140: `<cwd>/vis.yml` is the COMMITTED, team-shared project
;; file, yet it was deep-merged whole and merges over `~/.vis` — so one author's
;; `default_provider`/`default_model` was silently forced on every clone, a
;; teammate without that entitlement got a broken session, and validation
;; reported no problem at all.
(defdescribe
  project-root-user-only-keys-test
  "Provider and model selection is a per-user entitlement, so the VISIBLE project
   file cannot decide it: `load-project-root-config-raw` drops
   `config/user-only-config-keys` from `<cwd>/vis.yml` and warns once, naming the
   files a PERSON owns. Everything else in that file is untouched, and every
   file a PERSON owns still sets the pair: the hand-written
   `~/.vis/config.yml` and the gitignored `.vis/` overlay."
  (it
    "drops the routing keys from a committed vis.yml, keeps the rest, warns once"
    (let [dir
          (io/file
            (str (System/getProperty "java.io.tmpdir") "/vis-root-routing-" (System/nanoTime)))

          root-yml
          (io/file dir "vis.yml")]

      (try (.mkdirs dir)
           (spit root-yml
                 (str "default_provider: team-forced\n"
                      "default_model: team-model\n" "fallback_provider: team-backup\n"
                      "fallback_model: team-backup-model\n" "system_prompt: Prefer RST.\n"))
           (with-redefs [config/project-root-yaml-paths (fn []
                                                          [(.getPath root-yml)])]
             (let [signal (tel/with-signal (config/load-project-root-config-raw))
                   raw (config/load-project-root-config-raw)]

               ;; the project keeps its own config, and only its own
               (expect (= {"system_prompt" "Prefer RST."} raw))
               (expect (every? #(nil? (get raw %)) config/user-only-config-keys))
               ;; the developer is TOLD, by file and by key, and is not failed
               (expect (= :com.blockether.vis.internal.config.core/project-root-routing-keys-ignored
                          (:id signal)))
               (expect (= (.getPath root-yml)
                          (-> signal
                              :data
                              :source)))
               (expect (= ["default_model" "default_provider" "fallback_model" "fallback_provider"]
                          (-> signal
                              :data
                              :keys)))
               ;; once per file: the per-turn load path must not repeat it
               (expect (nil? (tel/with-signal (config/load-project-root-config-raw))))))
           (finally (rm-rf! dir)))))
  (it
    "a hand-written ~/.vis/config.yml still decides the pair"
    (let [dir
          (io/file
            (str (System/getProperty "java.io.tmpdir") "/vis-global-pair-" (System/nanoTime)))

          global-yml
          (io/file dir "config.yml")]

      (try (.mkdirs dir)
           (spit global-yml
                 (str "default_provider: mine\n"
                      "default_model: my-model\n"
                      "fallback_provider: my-backup\n"))
           (with-redefs [config/global-config-yaml-paths
                         (fn []
                           [(.getPath global-yml)])

                         config/state-path
                         (constantly (.getPath (io/file dir "absent-state.yml")))

                         config/project-root-yaml-paths
                         (fn []
                           [])

                         config/project-config-yaml-paths
                         (fn []
                           [])]

             ;; the personal hand-written tier is read WHOLE — the pair is the
             ;; selection the TUI, the gateway and the companion remember, and a
             ;; person may equally write their own
             (expect (= {"default_provider" "mine"
                         "default_model" "my-model"
                         "fallback_provider" "my-backup"}
                        (config/load-global-yaml-config-raw)))
             (config/invalidate-config-cache!)
             (let [merged (config/load-config-raw)]
               (expect (= "mine" (get merged "default_provider")))
               (expect (= "my-model" (get merged "default_model")))
               (expect (= "my-backup" (get merged "fallback_provider")))))
           (finally (config/invalidate-config-cache!) (rm-rf! dir)))))
  (it
    "the gitignored .vis/ overlay still decides the pair"
    (let [dir
          (io/file
            (str (System/getProperty "java.io.tmpdir") "/vis-root-overlay-" (System/nanoTime)))

          root-yml
          (io/file dir "vis.yml")

          overlay-yml
          (io/file dir ".vis" "config.yml")]

      (try (.mkdirs (io/file dir ".vis"))
           (spit root-yml (str "default_provider: team-forced\n" "system_prompt: Prefer RST.\n"))
           (spit overlay-yml (str "default_provider: mine\n" "default_model: my-model\n"))
           (with-redefs [config/global-config-yaml-paths
                         (fn []
                           [])

                         config/state-path
                         (constantly (.getPath (io/file dir "absent-state.yml")))

                         config/project-root-yaml-paths
                         (fn []
                           [(.getPath root-yml)])

                         config/project-config-yaml-paths
                         (fn []
                           [(.getPath overlay-yml)])]

             (config/invalidate-config-cache!)
             (let [merged (config/load-config-raw)]
               (expect (= "mine" (get merged "default_provider")))
               (expect (= "my-model" (get merged "default_model")))
               (expect (= "Prefer RST." (get merged "system_prompt")))))
           (finally (config/invalidate-config-cache!) (rm-rf! dir))))))

;; Regression, issue #146: only the OUTERMOST `(:type (ex-data t))` was ever
;; consulted, so a "no AI provider" verdict that had been wrapped — or had come
;; back from the gateway as `{"error" {"type" ...}}` with string keys — counted as
;; an ordinary crash and printed a 50-frame stack trace instead of opening the
;; provider manager.
(defdescribe
  no-provider-ex-test
  "`no-provider-ex` is the ONE classifier for \"no AI provider is usable\". Every
   caller that must offer the provider manager instead of a stack trace — the
   gateway's error wrapper, the TUI's startup retry, the CLI's last-resort exit —
   asks it, so all three spellings of that verdict stay ONE behaviour."
  (it "matches the marker `resolve-config` throws"
      (let [t (ex-info "No AI provider is configured yet." {:type :vis/no-provider})]
        (expect (identical? t (config/no-provider-ex t)))))
  (it "matches svar's :svar/no-providers — a config exists, nothing resolved"
      (let [t (ex-info "make-router requires at least one provider" {:type :svar/no-providers})]
        (expect (identical? t (config/no-provider-ex t)))))
  (it "matches the gateway payload the client rethrows: string keys, no :type"
      (let [t (ex-info "No AI provider is configured yet."
                       {"error" {"type" config/no-provider-error-type
                                 "message" "No AI provider is configured yet."}
                        :http-status 503})]
        (expect (identical? t (config/no-provider-ex t)))))
  (it "walks the cause chain and answers the throwable carrying the verdict"
      (let [cause
            (ex-info "No AI provider is configured yet." {:type :vis/no-provider})

            t
            (ex-info "session create failed" {} (RuntimeException. "wrapped" cause))]

        (expect (identical? cause (config/no-provider-ex t)))))
  (it "is nil for a failure adding a provider would not fix"
      (expect (nil? (config/no-provider-ex (ex-info "boom" {:type :engine-error}))))
      (expect (nil? (config/no-provider-ex (ex-info "gateway HTTP 500"
                                                    {"error" {"type" "engine-error"}
                                                     :http-status 500}))))
      (expect (nil? (config/no-provider-ex (RuntimeException. "boom"))))
      (expect (nil? (config/no-provider-ex nil)))))

;; Regression: one feature-toggle flip persisted the MERGED config, folding the
;; hand-written `~/.vis/config.yml` tier and the committed project `vis.yml` —
;; filesystem grants included — into the machine store, where the machine tier
;; then outranked the very files they came from.
(defdescribe
  save-toggles-writes-only-the-machine-tier-test
  (it
    "persists the toggle block without folding the other config tiers"
    (let [dir
          (.toFile (Files/createTempDirectory "vis-toggle-store"
                                              (make-array java.nio.file.attribute.FileAttribute 0)))

          home
          (io/file dir "home")

          store-dir
          (io/file home ".vis")

          project
          (io/file dir "project")

          old-home
          (System/getProperty "user.home")

          old-dir
          (System/getProperty "user.dir")]

      (try (.mkdirs store-dir)
           (.mkdirs project)
           (spit (io/file store-dir "config.yml") "default_model: hand-written-model\n")
           (spit (io/file store-dir "state.yml") "default_provider: machine-provider\n")
           (spit (io/file project "vis.yml")
                 (str "workspace:\n  filesystem:\n    - id: sibling\n"
                      "      path: ~/sibling-repo\n"
                      "toggles:\n  introspection: true\n"))
           (System/setProperty "user.home" (.getPath home))
           (System/setProperty "user.dir" (.getPath project))
           (config/invalidate-config-cache!)
           ;; The merged view legitimately carries every tier ...
           (expect (some? (get (config/load-config-raw) "workspace")))
           (expect (= "hand-written-model" (get (config/load-config-raw) "default_model")))
           (expect (true? (config/save-toggles! {"introspection" true})))
           (let [store (config/load-global-config-raw)]
             ;; ... the machine store keeps only what it owns.
             (expect (= {"introspection" true} (get store "toggles")))
             (expect (= "machine-provider" (get store "default_provider")))
             (expect (nil? (get store "workspace")))
             (expect (nil? (get store "default_model"))))
           ;; An identical block is not rewritten.
           (expect (false? (config/save-toggles! {"introspection" true})))
           (finally (System/setProperty "user.home" old-home)
                    (System/setProperty "user.dir" old-dir)
                    (config/invalidate-config-cache!))))))

;; Regression, issue: two writers of `~/.vis/state.yml` read the whole map,
;; changed one key and wrote it back. Nothing was ever corrupt — the second
;; write simply reinstated the block the first had just replaced, so adding a
;; provider quietly undid a toggle flip (and the reverse).
(defdescribe
  machine-store-writes-never-lose-each-other-test
  "`update-machine-config!` is the locked read-modify-write of the machine store."
  (it
    "keeps both blocks when providers and toggles are written concurrently"
    (let [dir
          (.toFile (Files/createTempDirectory "vis-store-race"
                                              (make-array java.nio.file.attribute.FileAttribute 0)))

          home
          (io/file dir "home")

          store-dir
          (io/file home ".vis")

          old-home
          (System/getProperty "user.home")]

      (try (.mkdirs store-dir)
           (System/setProperty "user.home" (.getPath home))
           (config/invalidate-config-cache!)
           (let [rounds
                 30

                 providers
                 (future (dotimes [i rounds]
                           (config/update-machine-config!
                             (fn [raw]
                               (assoc raw
                                 "providers" (conj (vec (get raw "providers"))
                                                   {"id" (str "p" i) "api_key" "k"})))
                             :test))
                         :done)

                 toggles
                 (future (dotimes [i rounds]
                           (config/save-toggles! {"introspection" (even? i)}))
                         :done)]

             (expect (= :done (deref providers 30000 :timeout)))
             (expect (= :done (deref toggles 30000 :timeout)))
             (let [store (config/load-global-config-raw)]
               ;; Every provider survived AND the last toggle write is still there.
               (expect (= rounds (count (get store "providers"))))
               (expect (some? (get store "toggles")))))
           (finally (System/setProperty "user.home" old-home) (config/invalidate-config-cache!)))))
  (it
    "answers nil and writes nothing when the update changes nothing"
    (let [dir
          (.toFile (Files/createTempDirectory "vis-store-noop"
                                              (make-array java.nio.file.attribute.FileAttribute 0)))

          home
          (io/file dir "home")

          store-dir
          (io/file home ".vis")

          old-home
          (System/getProperty "user.home")]

      (try (.mkdirs store-dir)
           (spit (io/file store-dir "state.yml") "default_provider: machine-provider\n")
           (System/setProperty "user.home" (.getPath home))
           (config/invalidate-config-cache!)
           (let [before (slurp (io/file store-dir "state.yml"))]
             (expect (nil? (config/update-machine-config! (fn [raw]
                                                            raw)
                                                          :test)))
             (expect (nil? (config/update-machine-config! (fn [_]
                                                            nil)
                                                          :test)))
             (expect (= before (slurp (io/file store-dir "state.yml")))))
           (finally (System/setProperty "user.home" old-home) (config/invalidate-config-cache!)))))
  (it
    "writes nothing when the update answers the same store with keyword keys"
    ;; Each gateway start refreshed the provider catalogs, and every refresh that
    ;; changed nothing rewrote state.yml and validated the whole config (perf goal).
    (let [dir
          (.toFile (Files/createTempDirectory "vis-store-keys"
                                              (make-array java.nio.file.attribute.FileAttribute 0)))

          home
          (io/file dir "home")

          store
          (io/file home ".vis" "state.yml")

          old-home
          (System/getProperty "user.home")]

      (try (io/make-parents store)
           (spit store "providers:\n- id: p1\n  api_key: k\n")
           (.setLastModified store 1000000)
           (System/setProperty "user.home" (.getPath home))
           (config/invalidate-config-cache!)
           (expect (nil? (config/update-machine-config! (fn [raw]
                                                          (assoc raw
                                                            "providers" [{:id :p1 :api-key "k"}]))
                                                        :test)))
           (expect (= 1000000 (.lastModified store)))
           (finally (System/setProperty "user.home" old-home) (config/invalidate-config-cache!))))))

(defdescribe
  model-budget-config-test
  (it
    "carries explicit input limits and tokenizer through the Svar boundary"
    (expect
      (= {:name "m" :context 100000 :input-limit 70000 :output-limit 20000 :tokenizer "cl100k_base"}
         (config/->svar-model {:name "m"
                               :context 100000
                               :input-limit 70000
                               :output-limit 20000
                               :tokenizer "cl100k_base"}))))
  (it "decodes learned metadata separately from explicit model configuration"
      (let [wire
            {"providers" [{"id" "custom"
                           "models" [{"name" "m" "input_limit" 50000}]
                           "model_metadata" {"identity" "account-digest"
                                             "models" [{"name" "m"
                                                        "input_limit" 70000
                                                        "tokenizer" "cl100k_base"}]}}]}

            provider
            (first (:providers (config/runtime-config wire)))]

        (expect (= 50000 (get-in provider [:models 0 :input-limit])))
        (expect (= 70000 (get-in provider [:model-metadata :models 0 :input-limit])))
        (expect (= "account-digest" (get-in provider [:model-metadata :identity]))))))

(defdescribe
  resolve-db-spec-test
  (it "prefers an explicit spec, then the JVM property, over a YAML db_spec"
      (let [prop (System/getProperty "vis.db.path")]
        (try
          (System/setProperty "vis.db.path" "/tmp/vis-property.mdb")
          (with-redefs [config/load-config-raw
                        (constantly {"db_spec" {"backend" "sqlite" "path" "/tmp/vis-yaml.mdb"}})]
            (expect (= {:backend :sqlite :path "/tmp/vis-explicit.mdb"}
                       (config/resolve-db-spec {:backend :sqlite :path "/tmp/vis-explicit.mdb"})))
            (expect (= {:backend :sqlite :path "/tmp/vis-property.mdb"} (config/resolve-db-spec))))
          (finally (if prop
                     (System/setProperty "vis.db.path" prop)
                     (System/clearProperty "vis.db.path"))))))
  (it "keeps the suite's default session DB out of the real Vis home"
      ;; deps.edn's :test alias sets -Dvis.db.path: a suite run must never write sessions
      ;; into, or migrate, the database a running gateway owns.
      (let [home
            (.getCanonicalPath (io/file (config/config-dir)))

            db
            (.getCanonicalPath (io/file (:path (config/resolve-db-spec))))]

        (expect (not (str/starts-with? db (str home "/")))))))

;; #455: a Vis that ran with its own VIS_HOME opened and migrated ~/.vis/vis.mdb.
(defdescribe
  vis-home-store-test
  (it "keeps the database and the machine store below an isolated Vis home"
      (let [old
            (System/getProperty "vis.home")

            home
            (.getAbsolutePath (io/file (System/getProperty "java.io.tmpdir") "vis-home-455"))]

        (try (System/setProperty "vis.home" home)
             (expect (= (str home "/vis.mdb") (config/db-path)))
             (expect (= (str home "/state.yml") (config/state-path)))
             (finally
               (if old (System/setProperty "vis.home" old) (System/clearProperty "vis.home")))))))

(defdescribe runtime-settings-migration-test
  (it "writes an old machine configuration in the new shape, without rewriting it again"
      (let [dir (.toFile (Files/createTempDirectory
                          "vis-runtime-config-" (make-array java.nio.file.attribute.FileAttribute 0)))
            store (io/file dir "state.yml")]
        (try
          (spit store (slurp (io/resource "resources/fixtures/runtime/legacy-settings.yml")))
          (with-redefs [config/config-dir (constantly (.getPath dir))]
            (binding [sources/*config-sources* #{"global"}]
              (let [raw (config/load-config-raw)
                    migrated (slurp store)]
                (expect (= raw (yamlstar/load migrated)))
                (expect (= {"python" {"tls_strict" false
                                      "index_url" "https://registry.example.org/new"}
                            "local-runtime" {"external_option" [1 false]}}
                           (get raw "runtime_settings")))
                (expect (not (contains? raw "python")))
                (expect (= [{"id" "notes" "path" "/example/notes"
                             "runtime_settings" {"local-runtime" {"root_alias" "notes"}
                                                 "python" {"root_alias" "notes_path"}}}
                            {"id" "library" "path" "/example/library"
                             "runtime_settings" {"python" {"root_alias" "library_path"}}}]
                           (get-in raw ["workspace" "filesystem"])))
                (with-redefs [paths/spit-private!
                              (fn [& _] (throw (ex-info "Unexpected migration write" {})))]
                  (config/invalidate-config-cache!)
                  (expect (= raw (config/load-config-raw)))))))
          (finally (config/invalidate-config-cache!)
                   (doseq [file (reverse (file-seq dir))]
                     (io/delete-file file true)))))))

(defdescribe runtime-settings-opacity-test
  (it "does not keywordize or resolve values inside runtime-owned settings"
      (let [opaque {"local-runtime" {"id" "${HOME}" "provider" {"models" ["one"]}}}
            config {"runtime_settings" opaque
                    "providers" [{"id" "test" "extra_body" {"runtime_settings" "${HOME}"}}]
                    "workspace" {"filesystem" [{"id" "notes" "path" "~/notes"
                                                 "runtime_settings" opaque}]}}]
        (with-redefs [config/load-config-raw (constantly config)]
          (let [loaded (config/load-config false)]
            (expect (= opaque (:runtime-settings loaded)))
            (expect (= opaque (get-in loaded [:workspace :filesystem 0 :runtime-settings])))
            (expect (= (System/getenv "HOME") (get-in loaded [:providers 0 :extra-body "runtime_settings"]))))))))
