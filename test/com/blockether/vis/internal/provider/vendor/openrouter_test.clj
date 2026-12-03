(ns com.blockether.vis.internal.provider.vendor.openrouter-test
  (:require [charred.api :as json]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.provider.limits :as provider-limits]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.provider.key-store :as key-store]
            [com.blockether.vis.internal.provider.vendor.openrouter :as openrouter]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe key-store-book-test
             ;; The lookup ORDER, the file layout and the token envelope belong to the
             ;; shared key store (`provider-key-store-test`); what this pack owns is the
             ;; book it declares.
             (it "detects the TUI/config API key used by runtime model calls"
                 (require 'com.blockether.vis.internal.provider.vendor.openrouter :reload)
                 (with-redefs-fn {#'config/current-config (constantly {:providers
                                                                       [{:id :openrouter
                                                                         :api-key "config-key"}]})}
                   (fn []
                     (expect (= {:api-key "config-key" :source :config}
                                ((:provider/detect-fn (registry/provider-by-id :openrouter)))))))))

(defdescribe get-token-test
             (it "answers the router token envelope from the resolved key"
                 (require 'com.blockether.vis.internal.provider.vendor.openrouter :reload)
                 (with-redefs-fn {#'config/current-config
                                  (constantly {:providers [{:id :openrouter :api-key "k"}]})}
                   (fn []
                     (expect (= {:token "k" :api-url (svar/provider-base-url :openrouter)}
                                ((:provider/get-token-fn (registry/provider-by-id
                                                           :openrouter)))))))))

(defdescribe
  limits-test
  (it "reports capped-key credit usage from /api/v1/key"
      (require 'com.blockether.vis.internal.provider.vendor.openrouter :reload)
      (with-redefs-fn {#'key-store/detect-key (constantly {:api-key "k" :source :auth-file})
                       #'openrouter/fetch-key-info!
                       (fn [api-key]
                         (expect (= "k" api-key))
                         {:data {:label "vis" :usage 2.5 :limit 10.0 :is_free_tier false}})}
        (fn []
          (let [report (provider-limits/provider-limits :openrouter)]
            (expect (= :openrouter (:provider-id report)))
            (expect (= :ok (:status report)))
            (expect (= [:openrouter-credits] (mapv :id (get-in report [:dynamic :limits]))))
            (expect (= 2.5 (get-in report [:dynamic :limits 0 :used])))
            (expect (= 10.0 (get-in report [:dynamic :limits 0 :limit])))
            (expect (= 7.5 (get-in report [:dynamic :limits 0 :remaining])))
            (expect (false? (get-in report [:dynamic :limits 0 :is-unlimited])))))))
  ;; Pure mapping assertion - `with-redefs` mutates a global Var and lazytest
  ;; runs `it` blocks in parallel, so the uncapped case must NOT race the
  ;; capped case above over `fetch-key-info!`.
  (it "marks an uncapped key unlimited and still reports usage"
      (require 'com.blockether.vis.internal.provider.vendor.openrouter :reload)
      (let [dynamic
            (#'openrouter/key-info->dynamic-limits {:data {:usage 1.25 :limit nil}})

            row
            (get-in dynamic [:limits 0])]

        (expect (true? (:is-unlimited row)))
        (expect (= 1.25 (:used row)))
        (expect (nil? (:limit row)))
        (expect (= :account (:scope row)))
        (expect (= :credits (:kind row)))))
  (it "reports :unauthenticated when no key is available"
      (require 'com.blockether.vis.internal.provider.vendor.openrouter :reload)
      (with-redefs-fn {#'key-store/detect-key (constantly nil)}
        (fn []
          (let [report ((:provider/limits-fn (registry/provider-by-id :openrouter)))]
            (expect (= :openrouter (:provider-id report)))
            (expect (= :unauthenticated (:status report)))
            (expect (= [] (get-in report [:dynamic :limits]))))))))

(defdescribe
  catalog-cache-test
  ;; Each config reload rebuilt every project router, and each build fetched the
  ;; catalog over the network inside the request that caused it.
  (it "shares one catalog fetch between router builds and retries an empty one"
      (let [fetches
            (atom 0)

            answer
            (atom {})

            catalog
            #(#'openrouter/cached-catalog! %)]

        (reset! @#'openrouter/catalog-cache nil)
        (binding [openrouter/*catalog-file* (java.io.File. (System/getProperty "java.io.tmpdir")
                                                           (str (random-uuid) ".json"))]
          (with-redefs-fn {#'openrouter/fetch-catalog! (fn []
                                                         (swap! fetches inc)
                                                         @answer)}
            (fn []
              (expect (= [{:name "a/m"}] (#'openrouter/enrich-models {:models [{:name "a/m"}]} {}))
                      "an unreachable catalog leaves the models")
              (reset! @#'openrouter/catalog-cache nil)
              (reset! fetches 0)
              (catalog 0)
              (catalog 1000)
              (expect (= 1 @fetches) "an empty catalog waits before the next fetch")
              (reset! answer {"a/m" {:context 64000}})
              (expect (= {"a/m" {:context 64000}} (catalog 61000)))
              (catalog 91000)
              (expect (= 2 @fetches) "a fetched catalog serves later builds")
              (catalog 3700000)
              (loop [n 0]
                (when (and (< n 200) (< @fetches 3)) (Thread/sleep 10) (recur (inc n))))
              (expect (= 3 @fetches) "an hour old catalog is fetched again"))))))
  ;; User request 2026-11-01: every CLI and gateway start waited 260-400 ms
  ;; on this fetch in its first router build, even for a fresh copy.
  (it "reads the catalog that an earlier process saved, without a fetch"
      (let [file
            (java.io.File/createTempFile "openrouter-models" ".json")

            fetches
            (atom 0)]

        (try (spit file (wire/json-str {"a/m" {:context 64000}}))
             (reset! @#'openrouter/catalog-cache nil)
             (binding [openrouter/*catalog-file* file]
               (with-redefs-fn {#'openrouter/fetch-catalog! (fn []
                                                              (swap! fetches inc)
                                                              {})}
                 (fn []
                   (expect (= {"a/m" {:context 64000}}
                              (#'openrouter/cached-catalog! (.lastModified file))))
                   (expect (zero? @fetches) "a fresh saved catalog needs no fetch"))))
             (finally (reset! @#'openrouter/catalog-cache nil) (.delete file)))))
  (it
    "serves an old catalog at once and saves the one that it fetches in the background"
    (let [file
          (java.io.File/createTempFile "openrouter-models" ".json")

          fetched
          (promise)

          fresh
          {"a/m" {:context 128000} "b/m" {:context 1 :tool-call? false :reasoning? true} "c/m" {:context 2}}]

      (try (spit file (wire/json-str {"a/m" {:context 64000}}))
           (reset! @#'openrouter/catalog-cache nil)
           (binding [openrouter/*catalog-file*
                     file

                     ;; A process that prints short collections saved a cut catalog.
                     *print-length*
                     2]

             (with-redefs-fn {#'openrouter/fetch-catalog! (fn []
                                                            (deref fetched 5000 nil)
                                                            fresh)}
               (fn []
                 (let [later (+ (.lastModified file) 3700000)]
                   (expect (= {"a/m" {:context 64000}} (#'openrouter/cached-catalog! later))
                           "an old catalog is served while the fetch runs")
                   (deliver fetched true)
                   (loop [n 0]
                     (when (and (< n 200) (not= fresh (#'openrouter/cached-catalog! (inc later))))
                       (Thread/sleep 10)
                       (recur (inc n))))
                   (expect (= fresh (#'openrouter/cached-catalog! (inc later))))
                   (expect (= (wire/->wire fresh) (json/read-json (slurp file)))
                           "the next process reads the new catalog")
                   (expect (document/valid-json? "state" "openrouter_catalog" (json/read-json (slurp file))))
                   (reset! @#'openrouter/catalog-cache nil)
                   (expect (= fresh (#'openrouter/cached-catalog! (.lastModified file))))))))
           (finally (reset! @#'openrouter/catalog-cache nil) (.delete file))))))
