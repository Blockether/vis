(ns com.blockether.vis.contract.sdk-recording-cases
  "Request real gateway exchanges using a test store and no outside services."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.transcript-export :as transcript]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as store]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.speech.core :as speech]
            [ring.core.protocols :as ring])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream File]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(defn- call
  [app method uri & [body headers]]
  (let [[path query]
        (str/split uri #"\?" 2)

        content-type
        (if (bytes? body) "application/octet-stream" "application/json")

        data
        (when (some? body)
          (if (bytes? body) body (.getBytes ^String (wire/json-str body) StandardCharsets/UTF_8)))

        request
        (cond-> {:request-method method
                 :uri path
                 :query-string query
                 :headers (merge {"x-vis-client-id" "fixture"
                                  "x-vis-protocol" (str gateway/protocol-version)
                                  "x-vis-min-gateway-protocol" (str
                                                                 gateway/minimum-gateway-protocol)}
                                 (when data {"content-type" content-type})
                                 headers)}
          data
          (assoc :body (ByteArrayInputStream. data)))

        response
        (app request)

        out
        (ByteArrayOutputStream.)]

    (ring/write-body-to-stream (:body response) response out)
    (assoc response
      :body (if (str/includes? (get-in response [:headers "Content-Type"] "") "application/json")
              (wire/parse-json (.toString out StandardCharsets/UTF_8))
              (.toByteArray out)))))

(defn- session-traces!
  [app sid]
  (let [base (str "/v1/sessions/" sid)]
    (doseq [suffix ["" "/turns" "/transcript" "/transcript.html" "/transcript.md" "/workspace"
                    "/artifacts" "/inspect?view=index" "/council" "/council/entries"
                    "/council/members" "/council/threads" "/model" "/keybindings" "/views/input"
                    "/views/live" "/events-since"]]
      (call app :get (str base suffix)))
    (call app :patch base {"is_favorite" true})
    (call app :patch (str base "/model") {})
    (call app
          :post
          (str base "/attachments?filename=note.txt&media_type=text%2Fplain")
          (.getBytes "Test attachment" StandardCharsets/UTF_8))
    (with-redefs [extension/find-keybinding-fn (constantly (constantly {"status" "ok"}))]
      (call app :post (str base "/keybindings/run") {"extension" "fixture" "key" "a"}))
    (call app :post (str base "/council/changed") {})
    (when-let [entry-id (get-in (call app :post (str base "/council/entries") {"content" "Ready."})
                                [:body "entry_id"])]
      (call app :get (str base "/council/entries/" entry-id)))
    (call app :post (str base "/cancel-current") {"idempotency_key" "owner"})
    (when-let [archive (let [{:keys [status body]} (call app :get (str base "/snapshot"))]
                         (when (= 200 status) body))]
      (call app :post "/v1/sessions/actions/import" archive))))

(defn- team-cases!
  [app conn sid tid]
  (let [base
        (str "/v1/sessions/" sid "/agents")

        child
        (store/fork-session-at-turn! conn
                                     sid
                                     {:through-turn-id tid
                                      :agent {:parent_id sid
                                              :leader_id sid
                                              :team_id tid
                                              :task "Check the result."
                                              :status "waiting"
                                              :iteration_budget 4
                                              :spawn_key "sample"
                                              :spawn_fingerprint "sample"}})]

    (call app :get (str base "/" child "/timeline"))
    (with-redefs [loop-router/get-router (constantly {:providers [{:id :demo
                                                                   :models [{:name "small"}]}]})]
      (call app :post (str base "/route") {"provider" "demo" "model" "small"}))))

(defn- cases!
  [app conn home]
  (let [root
        (.getCanonicalPath ^File home)

        sid
        (store/store-session! conn {:channel :api :title "SDK fixture" :runtime-id "sample"})

        base
        (str "/v1/sessions/" sid)

        tid
        (sqlite/db-store-session-turn! conn
                                       {:parent-session-id sid :user-request "Show the result."})]

    (sqlite/db-update-session-turn! conn
                                    tid
                                    {:status :success
                                     :content [{"type" "prose" "markdown" "Ready."}]})
    (with-redefs [loop/create! (fn [channel opts]
                                 (loop/by-id (store/store-session! conn
                                                                   (assoc opts :channel channel))))]
      (call app :post "/v1/sessions" {"title" "First session" "runtime_id" "sample" "root" root}))
    (call app :get "/healthz")
    (call app :get "/v1/providers/fixture/limits")
    (let [page (call app :get "/v1/sessions?include_empty=true")]
      (when-let [tag (get-in page [:headers "ETag"])]
        (call app :get "/v1/sessions?include_empty=true" nil {"if-none-match" tag})))
    (doseq [path ["/v1/sessions/actions/search?q=fixture" "/v1/runtimes" "/v1/apps" "/v1/models"
                  "/v1/settings" "/v1/settings/machine_name" "/v1/web/brand"]]
      (call app :get path))
    (call app :post "/v1/settings" {"id" "machine_name" "action" "value" "value" "Fixture"})
    (let [spec toggles/toggle-spec]
      (with-redefs [toggles/toggle-spec
                    (fn [id]
                      (if (= id "fixture") {:preview-fn (constantly false)} (spec id)))]
        (call app :post "/v1/settings/fixture/preview" {"slot" "done" "value" "none"})))
    (call app :put "/v1/web/brand" {"name" "Fixture"})
    (call app :get "/v1/web/brand")
    (call app :delete "/v1/web/brand")
    (let [project-id
          (get-in (call app :post "/v1/projects/actions/ensure" {"root" root}) [:body "id"])

          group-id
          (get-in (call app :post "/v1/session-groups" {"project_id" project-id "name" "Example"})
                  [:body "id"])

          group
          (str "/v1/session-groups/" group-id)]

      (call app :get (str "/v1/session-groups?project=" project-id))
      (call app :patch group {"name" "Updated"})
      (call app :put (str base "/group") {"group_id" group-id})
      (session-traces! app sid)
      (call app :delete group))
    (team-cases! app conn sid tid)
    (call app :get (str base "/turns/" tid))
    (call app :delete base)
    (call app :get base)))

(defn- wav
  ^bytes []
  (byte-array (concat (map int "RIFF")
                      [38 0 0 0]
                      (map int "WAVEfmt ")
                      [16 0 0 0 1 0 1 0 64 31 0 0 -128 62 0 0 2 0 16 0]
                      (map int "data")
                      [2 0 0 0 0 0])))

(defn- speech-cases!
  [app conn home]
  (let [speaker
        {:id :sample-speech
         :label "Sample speech"
         :voices (constantly [{:id :reed :label "Reed"}])
         :synthesize (fn [_]
                       (let [f (File/createTempFile "sound" ".wav" home)]
                         (io/copy (wav) f)
                         {:audio-path (str f) :sample-rate 8000}))
         :import-voice (constantly {:id :clip :label "Clip"})
         :update-voice (constantly {:id :clip :label "New label"})
         :forget-voice (constantly true)
         :voice-sample (fn [_]
                         (let [f (io/file home "sample.wav")]
                           (io/copy (wav) f)
                           {:audio-path (str f) :media-type "audio/wav"}))}

        listener
        {:id :sample-voice :label "Sample voice" :transcribe (constantly "Ready.")}

        sid
        (store/store-session! conn {:channel :api :runtime-id "sample"})

        base
        (str "/v1/sessions/" sid)]

    (with-redefs [speech/engines
                  (fn [direction]
                    [(if (= direction :synthesize) speaker listener)])

                  speech/env-engine-id
                  (constantly nil)]

      (doseq [method [:get :post]]
        (call app method "/v1/speech/model"))
      (call app :get "/v1/voice/model")
      (call app :get "/v1/speech/voices")
      (call app :post "/v1/speech/voices?name=Clip" (wav))
      (call app :patch "/v1/speech/voices/clip" {"name" "New label"})
      (call app :get "/v1/speech/voices/clip/sample")
      (call app :delete "/v1/speech/voices/clip")
      (call app :post "/v1/speech" {"text" "Ready."})
      (let [voice-id
            (get-in (call app :post "/v1/voice" (wav)) [:body "id"])

            speech-id
            (get-in (call app :post "/v1/speech" {"text" (apply str (repeat 50 "Ready. "))})
                    [:body "id"])]

        (doseq [[job-id direction]
                [[voice-id "voice"] [speech-id "speech"]]

                :when job-id]

          (let [path (str "/v1/" direction "/jobs/" job-id)]
            (call app :get (str path "/events"))
            (call app :get (str base (subs path 3) "/events"))
            (call app :get path)))
        (when speech-id (call app :get (str "/v1/speech/jobs/" speech-id "/audio")))))))

(defn record!
  [home]
  (let [conn
        (sqlite/db-open! :memory)

        lease
        {:name "fixture" :last-seen-at (System/currentTimeMillis)}

        app
        (#'server/app "" [])

        descriptor
        {:id "sample"
         :display-name "Sample"
         :available true
         :version "1.0.0"
         :language "Sample"
         :guest-protocol 1
         :tool-name "sample"
         :persistence "ephemeral"}]

    (wiring/install!)
    (try (with-redefs [loop/db-info
                       (constantly conn)

                       instance/server-state
                       (atom {:clients {"fixture" lease}})

                       config/distribution-config
                       (constantly {"runtime" "sample"})

                       transcript/template-file
                       (constantly (io/file "apps/vis-companion/transcript-export.html"))

                       runtime/descriptors
                       (constantly [descriptor])]

           (cases! app conn home)
           (speech-cases! app conn home))
         (finally (speech/reset-jobs!) (sqlite/db-close! conn)))))
