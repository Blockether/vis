(ns com.blockether.vis.internal.doctor-test
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.doctor :as doctor]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.runtime.packages :as runtime]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.extension.loose-catalog :as loose]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.speech.cli :as speech-cli]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe doctor-run-checks-test
             (it "emits host system messages under vis before extension messages"
                 (with-redefs [speech-cli/doctor-fn
                               (fn [_]
                                 [{:level :info :check-id ::voice :message "ready"}])

                               extension/registered-extensions
                               (fn []
                                 [{:ext/name "sample"
                                   :ext/doctor-fn
                                   (fn [_]
                                     [{:level :info :check-id ::sample :message "ok"}])}])]

                   (let [msgs (doctor/run-checks {:db-info {:path "/tmp/test.db"}})]
                     (expect (= "vis" (:ext (first msgs))))
                     (expect (= ::doctor/system (:check-id (first msgs))))
                     (expect (= "vis" (:ext (first (filter #(= ::voice (:check-id %)) msgs)))))
                     (expect (= "sample" (:ext (last msgs))))
                     (expect (= ::sample (:check-id (last msgs))))))))

(defdescribe
  doctor-package-checks-test
  (it "reports package load results only for an explicit doctor check"
      (let [binds (atom [])]
        (with-redefs [config/effective-runtime (constantly "fixture")
                      config/extension-package-scopes (constantly [])
                      runtime/discover-installed! (constantly nil)
                      runtime/descriptor (constantly {"roles" ["extension"]})
                      loose/scan (constantly [])
                      loose/resolve-rows
                      (fn [_ _]
                        {:rows {"good" {:runtime-id "fixture" :source {:path "good.ext"}}
                                "bad" {:runtime-id "fixture" :source {:path "bad.ext"}}}
                         :failures [{:file "unreadable.ext" :error "Cannot read source."}]})
                      worker/register! (fn [_ {:keys [source]}]
                                         (let [path (:path source)]
                                           (swap! binds conj path)
                                           (if (= "bad.ext" path)
                                             (throw (ex-info "Cannot bind tool." {}))
                                             {:spec {:ext/name "good"}})))]

          (doctor/run-checks {})
          (expect (empty? @binds))
          (let [msgs (filter #(= "extensions" (:ext %))
                             (doctor/run-checks {:extension-checks? true}))]
            (expect (= #{"good.ext" "bad.ext"} (set @binds)))
            (expect (= #{[:info "Extension \"good\" loaded."]
                         [:warn "Extension \"unreadable.ext\" did not load: Cannot read source."]
                         [:warn "Extension \"bad\" did not load: Cannot bind tool."]}
                       (set (map (juxt :level :message) msgs)))))))))

(defdescribe
  doctor-sandbox-deps-test
  (it "errors on a shim whose Python source is not on the classpath"
      (with-redefs [extension/sandbox-shims (constantly [{:shim/name "ghost"
                                                          :shim/source "vis-host-python/nope.py"}])]
        (let [msgs (#'doctor/sandbox-shim-messages {})
              err (first (filterv #(= :error (:level %)) msgs))]

          (expect (some? err))
          (expect (str/includes? (:remediation err) "vis-host-python/nope.py"))
          (expect (= 2 (doctor/exit-code msgs))))))
  (it "errors on a shim whose host bindings cannot be realized"
      (with-redefs [extension/sandbox-shims
                    (constantly [{:shim/name "broken"
                                  :shim/source "vis-host-python/ls.py"
                                  :shim/bindings (fn []
                                                   (throw (ex-info "bridge unavailable" {})))}])]
        (let [msgs (#'doctor/sandbox-shim-messages {})
              err (first (filterv #(= :error (:level %)) msgs))]

          (expect (some? err)))))
  (it "warns on duplicate shim names, which shadow each other at install time"
      (with-redefs [extension/sandbox-shims
                    (constantly [{:shim/name "yaml" :shim/source "vis-host-python/yaml.py"}
                                 {:shim/name "yaml" :shim/source "vis-host-python/yaml.py"}])]
        (let [msgs (#'doctor/sandbox-shim-messages {})
              warn (first (filterv #(= :warn (:level %)) msgs))]

          (expect (some? warn)))))
  (it "warns when nothing registered a shim and never throws on a broken registry"
      (with-redefs [extension/sandbox-shims (constantly [])]
        (let [msgs (#'doctor/sandbox-shim-messages {})]
          (expect (= [:warn] (mapv :level msgs)))))
      (with-redefs [extension/sandbox-shims (fn []
                                              (throw (ex-info "registry exploded" {})))]
        (let [msgs (#'doctor/sandbox-shim-messages {})]
          (expect (= [:error] (mapv :level msgs)))))))

(defdescribe
  doctor-workspace-mount-test
  (it "reports a declared workspace root this host does not have (#89)"
      (let [msgs
            (#'doctor/workspace-mount-messages
             {:config {"workspace" {"filesystem" [{"id" "ghost"
                                                   "path" "/vis-doctor-no-such-root"}]}}})

            msg
            (first msgs)]

        (expect (= 1 (count msgs)))
        (expect (= :warn (:level msg)))
        (expect (= ::doctor/mounts (:check-id msg)))
        (expect (= "vis" (:ext msg)))
        (expect (str/includes? (:message msg) "/vis-doctor-no-such-root"))
        (expect (seq (:remediation msg)))
        ;; A warning is exactly what `doctor` exits 1 on.
        (expect (= 1 (doctor/exit-code msgs)))))
  (it "a gated root is INFO, a fully mounted catalog is silent, no config is silent"
      (let [gated (#'doctor/workspace-mount-messages
                   {:config {"workspace" {"filesystem" [{"id" "other-box"
                                                         "path" "/vis-doctor-no-such-root"
                                                         "optional" true}]}}})]
        (expect (= [:info] (mapv :level gated)))
        (expect (= 0 (doctor/exit-code gated)))
        (expect (= []
                   (#'doctor/workspace-mount-messages
                    {:config {"workspace" {"filesystem" [{"id" "root" "path" "/"}]}}})))
        (expect (= [] (#'doctor/workspace-mount-messages {:config {}}))))))

;; Regression, issue #111: a provider registered by an extension without
;; `:provider/detect-fn` is dropped from `providers/picker-fleet`, so
;; `default_provider` in vis.yml was ignored, the provider was absent from the
;; model picker and the router silently fell back — with no diagnostic anywhere.
(defdescribe
  doctor-provider-selection-test
  (it "errors when default_provider is registered without a detect-fn"
      (with-redefs [providers/picker-fleet
                    (constantly [{:id "github-copilot" :models [{:name "gpt-5"}]}])

                    registry/registered-providers
                    (constantly [{:provider/id "acme_genai" :provider/label "Acme GenAI"}])]

        (let [msgs
              (#'doctor/provider-selection-messages
               {:config {"default_provider" "acme_genai" "default_model" "acme-large"}})

              m
              (first msgs)]

          (expect (= 1 (count msgs)))
          (expect (= :error (:level m)))
          (expect (= ::doctor/providers (:check-id m)))
          (expect (str/includes? (:message m) ":provider/detect-fn"))
          (expect (str/includes? (:remediation m) "providers:"))
          (expect (= 2 (doctor/exit-code msgs))))))
  (it "warns when a registered provider's detect-fn finds no credential"
      (with-redefs [providers/picker-fleet
                    (constantly [])

                    registry/registered-providers
                    (constantly [{:provider/id "acme_genai"
                                  :provider/label "Acme GenAI"
                                  :provider/detect-fn (constantly nil)}])]

        (let [m (first (#'doctor/provider-selection-messages
                        {:config {"default_provider" "acme_genai"}}))]
          (expect (= :warn (:level m))))))
  (it "errors on an unknown provider id, and covers the fallback root too"
      (with-redefs [providers/picker-fleet
                    (constantly [])

                    registry/registered-providers
                    (constantly [])]

        (let [msgs (#'doctor/provider-selection-messages
                    {:config {"default_provider" "ghost" "fallback_provider" "phantom"}})]
          (expect (= [:error :error] (mapv :level msgs)))
          (expect (str/includes? (:message (first msgs)) "unknown")))))
  (it "warns when the default model is absent from the provider catalog"
      (with-redefs [providers/picker-fleet
                    (constantly [{:id "acme_genai" :models [{:name "gpt-5"}]}])

                    registry/registered-providers
                    (constantly [])]

        (let [m (first (#'doctor/provider-selection-messages
                        {:config {"default_provider" "acme_genai" "default_model" "acme-large"}}))]
          (expect (= :warn (:level m)))
          (expect (str/includes? (:message m) "acme-large"))))))
