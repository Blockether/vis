(ns com.blockether.vis.internal.gateway.session-runtime-package-test
  (:require [com.blockether.vis.internal.gateway.replay-helpers :as replay]
            [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as persistence]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.runtime.process-package-test :as real]
            [com.blockether.vis.internal.runtime.state-transfer :as state-transfer]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [reitit.ring :as ring]
            [ring.core.protocols :as body]
            [ring.middleware.params :as params])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.util.zip ZipInputStream]))

(set! *warn-on-reflection* true)

(set-ns-context! [(around-each [run] (event-check/checked run))])

(defn- call
  [handler method uri & [request]]
  (let [[path query]
        (str/split uri #"\?" 2)

        response
        (handler (cond-> (params/assoc-query-params
                           {:request-method method :uri path :query-string query}
                           "UTF-8")
                   request
                   (assoc :body
                     (ByteArrayInputStream. (if (bytes? request)
                                              request
                                              (.getBytes ^String (wire/json-str request)
                                                         StandardCharsets/UTF_8))))))

        output
        (ByteArrayOutputStream.)]

    (body/write-body-to-stream (:body response) response output)
    {:status (:status response)
     :body (when (pos? (.size output))
             (wire/parse-json (.toString output StandardCharsets/UTF_8)))}))

(defn- response!
  [status schema response]
  (let [{actual :status result :body} response]
    (when-not (= status actual)
      (throw (ex-info "Unexpected gateway status" {:expected status :response response})))
    (when-let [errors (document/explain-json "gateway" schema result)]
      (throw (ex-info "Gateway response does not match the schema"
                      {:schema schema :errors (take 5 (:errors errors))})))
    result))

(defn- await-terminal!
  [sid tid]
  (let [deadline (+ (System/nanoTime) 30000000000)]
    (loop []

      (or (some #(when (and (= tid (get % "turn_id"))
                            (#{"turn.completed" "turn.failed" "turn.cancelled"} (get % "type")))
                   %)
                (replay/events-since sid 0))
          (when (< (System/nanoTime) deadline) (Thread/sleep 30) (recur))))))

(def ^:private fixture-path
  "packages/vis-contract/resources/vis-contract/fixtures/runtime-block.json")

(defn- check-transcript-fixture!
  [block]
  (let [row (select-keys block ["src" "stdout" "tool_name" "block_kind" "display_language"])
        fixture {"iterations" [{"forms" [row]}]}]
    (if-let [path (System/getenv "VIS_WRITE_RUNTIME_BLOCK_FIXTURE")]
      (spit path (str (wire/json-str fixture) "\n"))
      (expect (= fixture (wire/parse-json (slurp fixture-path)))))))

(defn- run-session!
  [handler created tool-name source-parameter]
  (let [sid
        (get created "id")

        uri
        (str "/v1/sessions/" sid)

        requests
        (atom [])]

    (with-redefs [svar/ask-code! (fn [_ opts]
                                   (if (= 1 (count (swap! requests conj opts)))
                                     {:stop-reason :tool-calls
                                      :tool-calls [{:id "fixture-call"
                                                    :name tool-name
                                                    :input {source-parameter "set"}}]}
                                     {:stop-reason :end :content "Done"}))]
      (let [submitted (response! 202
                                 "turn"
                                 (call handler :post (str uri "/turns") {:request "Save a value."}))
            tid (get submitted "turn_id")
            terminal (await-terminal! sid tid)]

        (expect (= "turn.completed" (get terminal "type")))
        (expect (= [tool-name] (mapv :name (:tools (first @requests)))))
        (expect (= [source-parameter] (get-in (first @requests) [:tools 0 :schema :required])))
        (expect (str/includes? (pr-str (:messages (first @requests))) "Use the Toy rules."))
        (expect (str/includes? (pr-str (:messages (first @requests))) "Live capabilities"))
        (let [transcript (response! 200 "transcript" (call handler :get (str uri "/transcript")))
              events (replay/events-since sid 0)
              started (some #(when (= "block.started" (get % "type")) %) events)
              output (some #(when (= "block.output" (get % "type")) %) events)
              block (get-in transcript ["turns" 0 "iterations" 0 "forms" 0])]

          (expect (= ["set" "hello" tool-name] (mapv #(get block %) ["src" "stdout" "tool_name"]))
                  (pr-str block))
          (expect (document/valid-json? "gateway" "session_event" output))
          (expect (= [tid "set" "hello"] (mapv output ["turn_id" "code" "stdout"])))
          (doseq [row [started output block]]
            (expect (= ["code" (get toy/descriptor "language")] (mapv row ["block_kind" "display_language"]))))
          (check-transcript-fixture! block))))
    (expect (= 204 (:status (call handler :post (str uri "/release")))))
    (expect (nil? (loop/live-env-for sid)))
    (expect (= (get created "runtime_id")
               (get (response! 200 "session" (call handler :get uri)) "runtime_id")))
    (expect (= "restored:ChQe"
               (get
                 (response! 200 "session_block" (call handler :post (str uri "/run") {:code "get"}))
                 "result")))))

(defn- with-runtime-package!
  [descriptor install! run]
  (let [home
        (fs/create-temp-dir {:prefix "vis-runtime-gateway-"})

        root
        (str (fs/create-dir (fs/path home "workspace")))

        store
        (sqlite/db-open! (str (fs/path home "test.db")))

        {:strs [id version language]}
        descriptor

        tool-name
        (get-in descriptor ["session" "tool" "name"])

        router
        (svar/make-router [{:id :lmstudio
                            :api-key "test"
                            :base-url "http://127.0.0.1:1234/v1"
                            :models [{:name "fixture"}]}])

        sessions
        (atom [])]

    (try
      (install! (io/file (str home) "runtimes" id version))
      (wiring/install!)
      (with-redefs-fn {#'paths/vis-home (constantly (str home))
                       #'config/resolve-db-spec (constantly {:backend :sqlite
                                                             :datasource (:datasource store)})
                       #'persistence/db-shared-connection! (constantly store)
                       #'loop-router/get-router (constantly router)
                       #'activation/*boot-view* (atom nil)
                       #'runtime/*adapters* (atom {})
                       #'packages/*registry* (atom {})}
        (fn []
          (#'activation/load-boot-catalog!)
          (let [handler
                (ring/ring-handler (#'server/router "token" []))

                listing
                (get (response! 200 "runtime_list" (call handler :get "/v1/runtimes")) "runtimes")

                create!
                (fn [body]
                  (let [row (response! 201
                                       "session_created"
                                       (call handler :post "/v1/sessions" (assoc body :root root)))]
                    (swap! sessions conj (get row "id"))
                    (expect (= id (get row "runtime_id")))
                    row))]

            (if (packages/operation-unavailable? descriptor :session)
              (expect (not-any? #(= id (get % "id")) listing))
              (expect (some #(= [id language tool-name] (mapv % ["id" "language" "tool_name"]))
                            listing)))
            (run handler root create!))))
      (finally (doseq [sid @sessions]
                 (loop/close! sid))
               (sqlite/db-close! store)
               (fs/delete-tree home)))))

(defdescribe
  distribution-session-package
  (it
    "pins the installed distribution package and resumes on that package"
    {:skip (when (fs/windows?) "The staged session package does not support Windows.")}
    (let [descriptor (wire/parse-json (slurp (io/resource "vis-session-package/vis-runtime.json")))
          id (get descriptor "id")]
      (with-runtime-package!
        descriptor
        real/stage!
        (fn [handler _ create!]
          (with-redefs [config/distribution-config (constantly {"runtime" id})]
            (let [sid (get (create! {}) "id")
                  uri (str "/v1/sessions/" sid)
                  pin (:runtime-artifact-digest (persistence/db-get-session (loop/db-info) sid))]
              (expect (= (str (get descriptor "version") "/" (:digest (packages/descriptor id))) pin))
              (expect (= "42"
                         (get-in (call handler :post (str uri "/run") {:code "answer = 42\nprint(answer)"})
                                 [:body "result"])))
              (expect (= 204 (:status (call handler :post (str uri "/release")))))
              (expect (= "42"
                         (get-in (call handler :post (str uri "/run") {:code "print(answer)"})
                                 [:body "result"]))))))))))

(defdescribe reload-runtime-package
  (it "closes an idle stale worker and restores its state on the next block"
      ;; Keep other worker retirement paths out of this reload check.
      (binding [lifecycle/*rss-limit-bytes* 0]
        (with-redefs [environment/reap-idle-envs! (constantly 0)]
          (with-runtime-package!
            toy/descriptor
            toy/install!
            (fn [handler _ create!]
              (let [sid (get (create! {:runtime_id (get toy/descriptor "id")}) "id")
                    uri (str "/v1/sessions/" sid "/run")]
                (let [answer (response! 200 "session_block" (call handler :post uri {:code "set"}))]
                  (expect (false? (get answer "is_error"))))
                (let [k (environment/cache-key sid)
                      {:keys [environment policy-epoch]} (get @environment/cache k)
                      ^Process process (:process (runtime/context-if-built environment))]
                  (expect (some? process) "The worker must still be live before the reload.")
                  (expect (.isAlive process))
                  (.set ^java.util.concurrent.atomic.AtomicLong policy-epoch -1)
                  (environment/dispose-reloaded-sandbox! k)
                  (expect (not (.isAlive process)))
                  (expect (= "restored:ChQe"
                             (get-in (call handler :post uri {:code "get"}) [:body "result"])))))))))))

(defdescribe
  user-runtime-package
  (it
    "starts and resumes sessions with a runtime installed in the package store"
    (with-runtime-package!
      toy/descriptor
      toy/install!
      (fn [handler root create!]
        (let [id
              (get toy/descriptor "id")

              {:strs [name source_parameter]}
              (get-in toy/descriptor ["session" "tool"])

              create-and-run!
              #(run-session! handler (create! %) name source_parameter)]

          (spit (io/file root "vis.yml") "runtime: not-installed\n")
          (create-and-run! {:runtime_id id})
          (spit (io/file root "vis.yml") (str "runtime: " id "\n"))
          (create-and-run! {})
          (let [error
                (get (response!
                       400
                       "error_response"
                       (call handler :post "/v1/sessions" {:runtime_id "not-installed" :root root}))
                     "error")]
            (expect (= ["unknown-runtime" "not-installed"] (mapv error ["type" "runtime_id"])))
            (expect (str/includes? (get error "message") "GET /v1/runtimes")))
          (let [error (get
                        (response!
                          400
                          "error_response"
                          (call handler :post "/v1/sessions" {:runtime_id "Not_Valid" :root root}))
                        "error")]
            (expect (str/includes? (get error "message") "Start with a letter."))))))))

(defdescribe
  package-platform-support
  (it
    "refuses a session before launch and still runs the package tool"
    (let [platform
          (#'packages/platform-token)

          command
          (if (fs/windows?) ["ToyWorker.exe"] ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker"])

          descriptor
          (assoc toy/descriptor
            "roles" ["session" "extension"]
            "commands" {"session" ["not-in-this-package" "${control_socket}"]
                        "extension" (into command
                                          ["${control_socket}" "${scratch_dir}" "${runtime_dir}"])
                        "package" (into command ["${runtime_dir}" "${scratch_dir}"])}
            "platforms" {platform {"unavailable" ["session"]}})]

      (with-runtime-package!
        descriptor
        (fn [dir]
          (toy/install! dir)
          (spit (io/file dir "vis-runtime.json") (wire/json-str descriptor)))
        (fn [handler root _]
          (let [request
                {:runtime_id "toy" :root root}

                error
                (get (response! 409 "error_response" (call handler :post "/v1/sessions" request))
                     "error")]

            (expect (= ["runtime-unsupported-platform" "toy" true]
                       (mapv error ["type" "runtime_id" "is_public"])))
            (expect (str/includes? (get error "message") (str "session on " platform))))
          (expect (= {"ok" true "request" {"value" 42}}
                     (packages/tool! "toy" :echo {"value" 42} {}))))))))

(defn- package-release!
  [dir version]
  (spit (io/file (str dir) "version.txt") version)
  (spit (io/file (str dir) "vis-runtime.json")
        (wire/json-str (assoc toy/descriptor "version" version))))

(defn- restart-catalog!
  []
  (reset! activation/*boot-view* nil)
  (reset! runtime/*adapters* {})
  (reset! (var-get #'packages/*registry*) {})
  (#'activation/load-boot-catalog!))

(defn- run-release!
  [handler uri]
  (get
    (response! 200 "session_block" (call handler :post (str uri "/run") {:code "package-version"}))
    "result"))

(defn- snapshot-bytes!
  [handler uri]
  (let [response
        (handler {:request-method :get :uri (str uri "/snapshot")})

        output
        (ByteArrayOutputStream.)]

    (expect (= 200 (:status response)))
    (body/write-body-to-stream (:body response) response output)
    (.toByteArray output)))

(defn- expect-package-unavailable!
  ([response digest] (expect-package-unavailable! response "toy" digest))
  ([response id digest]
   (let [error (get (response! 409 "error_response" response) "error")]
     (expect (= "runtime-package-unavailable" (get error "type")))
     (expect (= id (get error "runtime_id")))
     (expect (str/includes? (get error "message") digest)))))

(defn- stage-old-checkpoint!
  [sid]
  (let [format
        {"runtime_id" "toy" "format_id" "old-toy" "format_version" 1}

        rev
        (get (checkpoint/stage! sid
                                nil
                                format
                                "helpers.old"
                                100
                                (util/utf8 "bWlncmF0ZWQ=")
                                (fn [_ _ _]
                                  {"inventory" {} "omissions" {}}))
             "revision")]

    (checkpoint/write-catalog! sid {"schema" 1 "epoch" 0 "live" rev})
    rev))

(defdescribe
  session-pin-migration
  (it
    "migrates a reviewed exact pin on open and retains an old pin on refusal"
    (with-runtime-package!
      toy/descriptor
      toy/install!
      (fn [handler _ create!]
        (let [{:keys [runtime-dir digest]}
              (packages/descriptor "toy")

              old-dir
              (fs/path (fs/parent runtime-dir) "0.9.0")

              _
              (fs/copy-tree runtime-dir old-dir {:copy-attributes true})

              _
              (package-release! old-dir "0.9.0")

              old-package
              (packages/register! old-dir)

              old-pin
              (str "0.9.0/" (:digest old-package))

              target-pin
              (str "1.0.0/" digest)

              archive
              (io/file (paths/vis-home) "legacy.tar.gz")

              raw-pin
              (util/sha256-hex (util/utf8 "old executable bytes"))

              calls
              (atom [])

              migrate!
              state-transfer/migrate!

              db
              (loop/db-info)]

          (spit archive "old executable bytes")
          (let [store
                (artifact/root)

                ref
                (artifact/claim! store "toy" raw-pin archive)]

            (try (artifact/pin! store ref) (finally (artifact/release! store ref))))
          (with-redefs [config/distribution-config
                        (constantly {"runtime_migrations" {"toy" {old-pin target-pin
                                                                  raw-pin target-pin}}})

                        state-transfer/migrate!
                        (fn [context request from raw]
                          (swap! calls conj from)
                          (migrate! context request from raw))]

            (doseq [[pin refuse?] [[old-pin false] [raw-pin true]]]
              (let [sid (get (create! {:runtime_id "toy"}) "id")
                    uri (str "/v1/sessions/" sid)
                    pin! #(-> (persistence/db-get-session db sid)
                              :runtime-artifact-digest)
                    run! #(call handler :post (str uri "/run") {:code "get"})
                    rev (stage-old-checkpoint! sid)
                    dir (checkpoint/revision-dir sid rev)
                    before (checkpoint/read-catalog sid)
                    original (slurp (io/file dir "manifest.json"))
                    extra (io/file dir "extra.txt")]

                (expect (= 204 (:status (call handler :post (str uri "/release")))))
                (expect (persistence/db-compare-session-runtime-pin! db sid target-pin pin))
                (if refuse?
                  (do (spit extra "Old artifact")
                      (expect (= ["runtime-state-migration" "toy" true]
                                 (mapv (get (response! 409 "error_response" (run!)) "error")
                                       ["type" "runtime_id" "is_public"])))
                      (expect (= pin (pin!)))
                      (expect (= before (checkpoint/read-catalog sid)))
                      (expect (= "Old artifact" (slurp extra))))
                  (do (expect (= "restored:bWlncmF0ZWQ="
                                 (get (response! 200 "session_block" (run!)) "result")))
                      (expect (= target-pin (pin!)))
                      (expect (= [rev] (get (checkpoint/read-catalog sid) "migration_backups")))
                      (expect (= 204 (:status (call handler :post (str uri "/release")))))
                      (expect (str/ends-with? (get (response! 200 "session_block" (run!)) "result")
                                              "bWlncmF0ZWQ="))
                      (expect (= 1 (count @calls)))))
                (expect (= original (slurp (io/file dir "manifest.json"))))
                (expect (= "bWlncmF0ZWQ=" (slurp (io/file dir "helpers.old"))))))
            (expect (= 2 (count @calls)))))))))

(def ^:private released-archive-pin
  "03c7dce53470bf8f819020784b50193ad81f558b4fa459a141a7dcf4e56926ee")

(defn- install-recorded-checkpoint!
  [sid]
  (let [root (checkpoint/snapshot-dir sid)
        fixture (runtime-fixture/pinned-source "test/fixtures/legacy-snapshot/checkpoint.zip")]
    (with-open [zip (ZipInputStream. (io/input-stream fixture))]
      (loop []
        (when-let [entry (.getNextEntry zip)]
          (let [target (io/file root (.getName entry))]
            (io/make-parents target)
            (with-open [out (io/output-stream target)]
              (.transferTo zip out)))
          (recur))))
    (get (checkpoint/read-catalog sid) "live")))

(defn- save-fixture-turn!
  [handler uri sid]
  (with-redefs [svar/ask-code! (constantly {:stop-reason :end :content "Done"})]
    (let [turn (response! 202 "turn" (call handler :post (str uri "/turns") {:request "Save a turn."}))]
      (expect (= "turn.completed" (get (await-terminal! sid (get turn "turn_id")) "type"))))))

(defn- with-recorded-session!
  [archive pin run]
  (let [{:strs [id] :as descriptor} (runtime-fixture/pinned-descriptor)]
    (with-runtime-package!
      descriptor
      (fn [directory]
        (runtime-fixture/unpack! archive directory)
        ;; The previous package can convert this checkpoint, but does not declare its source pin.
        (let [file (io/file directory "vis-runtime.json")]
          (when-not (get-in descriptor ["session" "state" "migrates_from"])
            (spit file (wire/json-str (assoc-in descriptor ["session" "state" "migrates_from"]
                                               [released-archive-pin]))))))
      (fn [handler _ create!]
        (let [db (loop/db-info)
              sid (get (create! {:runtime_id id}) "id")
              uri (str "/v1/sessions/" sid)
              current (:runtime-artifact-digest (persistence/db-get-session db sid))]
          (save-fixture-turn! handler uri sid)
          (expect (= 204 (:status (call handler :post (str uri "/release")))))
          (expect (nil? (loop/live-env-for sid)))
          (let [revision (install-recorded-checkpoint! sid)]
            (expect (persistence/db-compare-session-runtime-pin! db sid current pin))
            (run handler uri sid current revision)))))))

(defn- expect-recorded-values!
  [handler uri]
  (let [source "(println (greet \"vis\") (count large) (= nested {:items [(list 1 2) #{:a :b}]}))"
        result (response! 200 "session_block" (call handler :post (str uri "/run") {:code source}))]
    (expect (= "VIS 800000 true" (str/trim (get result "result"))))))

(defdescribe
  declared-session-pin-migration
  (when-let [archive (runtime-fixture/pinned-archive)]
    (it "opens an old pin with the installed converter but without the old archive"
        (with-recorded-session!
          archive released-archive-pin
          (fn [handler uri sid current revision]
            (let [id (runtime-fixture/pinned-id)
                  missing (str/join (repeat 64 "a"))
                  old (io/file (artifact/root) (str id "." released-archive-pin) "package.tar.gz")
                  run! #(call handler :post (str uri "/run") {:code "nested"})]
              (with-redefs [config/distribution-config
                            (constantly {"runtime_migrations" {id {released-archive-pin (str "0.0.0/" missing)}}})]
                (expect-package-unavailable! (run!) id missing))
              (io/make-parents old)
              (spit old "Changed archive")
              (expect-package-unavailable! (run!) id released-archive-pin)
              (io/delete-file old))
            (expect-recorded-values! handler uri)
            (expect (= current (:runtime-artifact-digest (persistence/db-get-session (loop/db-info) sid))))
            (expect (= [revision] (get (checkpoint/read-catalog sid) "migration_backups"))))))
    (it "migrates the parent before forking an old pin that no worker opened"
        (with-recorded-session!
          archive released-archive-pin
          (fn [handler uri sid current _]
            (let [{:keys [status body]} (call handler :post (str uri "/forks") {})
                  child (get-in body ["session" "id"])
                  pin #(:runtime-artifact-digest (persistence/db-get-session (loop/db-info) %))]
              (expect (= 200 status) (pr-str body))
              (try
                (expect (= current (pin sid) (pin child)))
                (expect-recorded-values! handler (str "/v1/sessions/" child))
                (finally (when child (loop/close! child))))))))
    (it "refuses unlisted archive pins on open, fork and import"
        (let [pin "34acec8599ee91d48fd2a3415dd44f0b46a11922627348e7656e85a0b54d5c78"]
          (with-recorded-session!
            archive pin
            (fn [handler uri sid _ revision]
              (doseq [result [(call handler :post (str uri "/run") {:code "nested"})
                              (call handler :post (str uri "/turns") {:request "Continue"})
                              (call handler :post (str uri "/forks") {})
                              (call handler :post "/v1/sessions/actions/import" (snapshot-bytes! handler uri))]]
                (expect-package-unavailable! result (runtime-fixture/pinned-id) pin))
              (expect (= pin (:runtime-artifact-digest (persistence/db-get-session (loop/db-info) sid))))
              (expect (= revision (get (checkpoint/read-catalog sid) "live")))))))))

(defdescribe
  session-release-pins
  (it
    "resumes and forks from the exact release, including after registry restart"
    (with-runtime-package!
      toy/descriptor
      (fn [dir]
        (toy/install! dir)
        (package-release! dir "1.0.0"))
      (fn [handler root create!]
        (let [v1
              (packages/descriptor "toy")

              digest
              (:digest v1)

              dir
              (:runtime-dir v1)

              newer
              (fs/path (fs/parent dir) "2.0.0")

              first-session
              (create! {:runtime_id "toy"})

              uri
              (str "/v1/sessions/" (get first-session "id"))

              snapshot
              (delay (snapshot-bytes! handler uri))]

          (run-session! handler first-session "toy_block" "source")
          (expect (= "1.0.0" (run-release! handler uri)))
          (expect (= 204 (:status (call handler :post (str uri "/release")))))
          (let [sid
                (get first-session "id")

                catalog
                (checkpoint/read-catalog sid)

                prior
                (get catalog "live")

                format
                {"runtime_id" "toy" "format_id" "old-toy" "format_version" 1}

                rev
                (get (checkpoint/stage! sid
                                        nil
                                        format
                                        "helpers.old"
                                        100
                                        (util/utf8 "bWlncmF0ZWQ=")
                                        (fn [_ _ _]
                                          {"inventory" {} "omissions" {}}))
                     "revision")]

            (checkpoint/write-catalog! sid
                                       (-> catalog
                                           (assoc "live" rev)
                                           (update "turns" #(update-vals % (constantly rev)))
                                           (update "receipts"
                                                   #(mapv (fn [row]
                                                            (if (= prior (get row "revision"))
                                                              (assoc row "revision" rev)
                                                              row))
                                                          %))))
            (expect (= "restored:bWlncmF0ZWQ="
                       (get (response! 200
                                       "session_block"
                                       (call handler :post (str uri "/run") {:code "get"}))
                            "result")))
            (expect (= [rev] (get (checkpoint/read-catalog sid) "migration_backups"))))
          (expect (= 204 (:status (call handler :post (str uri "/release")))))
          (fs/copy-tree dir newer {:copy-attributes true})
          (package-release! newer "2.0.0")
          (restart-catalog!)
          (expect (= "1.0.0" (run-release! handler uri)))
          (expect (= "2.0.0"
                     (run-release! handler
                                   (str "/v1/sessions/" (get (create! {:runtime_id "toy"}) "id")))))
          (let [response
                (call handler :post (str uri "/forks") {})

                child
                (get-in response [:body "session" "id"])]

            (expect (= 200 (:status response)) (pr-str response))
            (try (let [fork-uri (str "/v1/sessions/" child)]
                   (expect (= "restored:bWlncmF0ZWQ="
                              (get (response! 200 "session_block"
                                              (call handler :post (str fork-uri "/run") {:code "get"})) "result")))
                   (expect (= "1.0.0" (run-release! handler fork-uri))))
                 (finally (when child (loop/close! child)))))
          (let [restored
                (response! 201
                           "session"
                           (call handler :post
                      (str "/v1/sessions/actions/import?root=" (java.net.URLEncoder/encode ^String root "UTF-8"))
                      @snapshot))

                child
                (get restored "id")]

            (try
              (let [import-uri
                    (str "/v1/sessions/" child)

                    db
                    (loop/db-info)

                    old
                    (persistence/db-get-session db (get first-session "id"))

                    new
                    (persistence/db-get-session db child)

                    original
                    (response! 200 "transcript" (call handler :get (str uri "/transcript")))

                    transcript
                    (response! 200 "transcript" (call handler :get (str import-uri "/transcript")))]

                (expect (= ["toy" (str "1.0.0/" digest)]
                           ((juxt :runtime-id :runtime-artifact-digest) new)))
                (expect (= (str (:id old)) (get (:imported-from new) "session_id")))
                (expect (= (get-in original ["turns" 0 "iterations" 0 "forms" 0 "src"])
                           (get-in transcript ["turns" 0 "iterations" 0 "forms" 0 "src"])
                           "set"))
                (expect (nil? (get (checkpoint/read-catalog child) "live")))
                (expect (= "restored:AAEC/w=="
                           (get (response!
                                  200
                                  "session_block"
                                  (call handler :post (str import-uri "/run") {:code "get"}))
                                "result")))
                (expect (= "1.0.0" (run-release! handler import-uri))))
              (finally (when child (loop/close! child)))))
          (spit (io/file (str dir) "version.txt") "tampered")
          (expect-package-unavailable!
            (call handler :post (str uri "/run") {:code "package-version"})
            digest)
          (expect (= 204 (:status (call handler :post (str uri "/release")))))
          (restart-catalog!)
          (expect (nil? (packages/descriptor "toy" "1.0.0" digest)))
          (expect-package-unavailable!
            (call handler :post (str uri "/run") {:code "package-version"})
            digest)
          (fs/delete-tree dir)
          (restart-catalog!)
          (expect-package-unavailable!
            (call handler :post (str uri "/run") {:code "package-version"})
            digest)
          (expect-package-unavailable! (call handler :post (str uri "/turns") {:request "Continue"})
                                       digest)
          (expect-package-unavailable! (call handler :post (str uri "/forks") {}) digest)
          (expect-package-unavailable!
            (call handler :post "/v1/sessions/actions/import" @snapshot)
            digest)
          (let [latest-digest (:digest (packages/descriptor "toy"))]
            (spit (io/file (str newer) "version.txt") "tampered")
            (packages/discover! (fs/parent (fs/parent newer)))
            (expect-package-unavailable!
              (call handler :post "/v1/sessions" {:runtime_id "toy" :root root})
              latest-digest)))))))

(def ^:private echo-package (io/file "examples/runtime-echo"))

(defn- install-echo!
  [dir]
  (fs/copy-tree echo-package dir)
  (#'toy/jdk-tool!
   "jlink"
   ["--disable-plugin" "dedup-legal-notices" "--add-modules" "java.base" "--output"
    (str (io/file dir "jre"))])
  (#'toy/jdk-tool! "javac" ["-d" (str dir) (str (io/file dir "EchoWorker.java"))]))

(defn- echo-turn!
  [handler uri]
  (let [source
        "tool echo_text Hello, Vis!"

        sid
        (last (str/split uri #"/"))

        requests
        (atom [])]

    (with-redefs [svar/ask-code!
                  (fn [_ opts]
                    (if (= 1 (count (swap! requests conj opts)))
                      {:stop-reason :tool-calls
                       :tool-calls [{:id "echo-call" :name "echo_block" :input {"source" source}}]}
                      {:stop-reason :end :content "Done"}))]
      (let [tid (get (response!
                       202
                       "turn"
                       (call handler :post (str uri "/turns") {:request "Echo with a tool."}))
                     "turn_id")]
        (expect (= "turn.completed" (get (await-terminal! sid tid) "type")))
        (expect (= ["echo_block"] (mapv :name (:tools (first @requests)))))
        (let [transcript (response! 200 "transcript" (call handler :get (str uri "/transcript")))
              form (get-in transcript ["turns" 0 "iterations" 0 "forms" 0])]

          (expect (= [source "Hello, Vis!" "echo_block"] (mapv form ["src" "stdout" "tool_name"]))
                  (pr-str form)))))))

(defn- run-echo-example!
  [handler create-uri!]
  (let [calls (atom [])]
    (with-redefs [extension/builtin-package-tool-bindings
                  (constantly [{:id "echo_text"
                                :handler (fn [text]
                                           (swap! calls conj text)
                                           (str "Host: " text))}])]

      (let [uri (create-uri! {:runtime_id "runtime-echo"})]
        (echo-turn! handler uri)
        (expect (= ["Hello, Vis!"] @calls))
        (expect (= 204 (:status (call handler :post (str uri "/release")))))))))

(defn- cancel-echo!
  []
  (let [adapter
        (runtime/adapter {:runtime-id "runtime-echo"})

        context
        (runtime/start! adapter {})

        environment
        {:runtime/guest (atom context)}

        waiting
        (promise)

        worker
        (cancellation/worker-future "echo-example-cancel"
                                    #(runtime/eval-block! adapter
                                                          environment
                                                          "wait"
                                                          {:runtime/context context
                                                           :timeout-ms 300000
                                                           :output-fn (fn [_]
                                                                        (deliver waiting true))}))]

    (try (expect (true? (deref waiting 5000 false)))
         (runtime/cancel! adapter context false)
         (expect (= :vis/interrupted (get-in (deref worker 5000 nil) [:error :type])))
         (finally (runtime/close! adapter environment)))))

(defn- worker-frames
  [frames source]
  (let [socket (some (fn [[socket frame]]
                       (when (= source (get frame "source")) socket))
                     frames)]
    (into []
          (keep (fn [[owner frame]]
                  (when (identical? owner socket) frame)))
          frames)))

(defn- fixed-block-id
  [frames fixed-id]
  (mapv (fn [frame]
          (cond-> frame
            (contains? frame "block")
            (assoc "block" fixed-id)

            (contains? frame "call")
            (assoc "call" fixed-id)))
        frames))

(defn- documented-frames
  []
  (into []
        (map (fn [[_ lines]]
               (mapv wire/parse-json (str/split-lines lines))))
        (re-seq #"(?ms)^```json\n(.+?)^```$" (slurp "resources/vis-docs/write-runtime.md"))))

(defdescribe
  documented-runtime-package
  (it "validates the example descriptor against the package contract"
      (expect (document/valid? "runtime-package"
                               (wire/parse-json (slurp (io/file echo-package
                                                                "vis-runtime.json"))))))
  (it
    "runs the documented worker through gateway routes and checks the frames in the manual"
    {:skip (when (fs/windows?) "The documented worker uses a POSIX launcher.")}
    (let [descriptor
          (wire/parse-json (slurp (io/file echo-package "vis-runtime.json")))

          frames
          (atom [])

          sends
          @#'process/send!

          reads
          @#'process/read-frame!]

      (with-redefs-fn {#'process/send! (fn [context definition frame]
                                         (sends context definition frame)
                                         ;; Launch sends hello after the worker's input stream is open.
                                         (swap! frames conj [(:in context) frame]))
                       #'process/read-frame! (fn [in]
                                               (let [frame (reads in)]
                                                 (swap! frames conj [in frame])
                                                 frame))}
        (fn []
          (with-runtime-package!
            descriptor
            install-echo!
            (fn [handler root create!]
              (let [create-uri! #(str "/v1/sessions/" (get (create! %) "id"))]
                (run-echo-example! handler create-uri!)
                (spit (io/file root "vis.yml") "runtime: runtime-echo\n")
                (let [uri (create-uri! {})
                      answer (response!
                               200
                               "session_block"
                               (call handler :post (str uri "/run") {:code "Hello, Vis!"}))]

                  (expect (= {"result" "Hello, Vis!" "is_error" false} answer)))
                (cancel-echo!))))))
      (let [run
            (worker-frames @frames "tool echo_text Hello, Vis!")

            cancelled
            (worker-frames @frames "wait")

            evaluation
            (drop-while #(not= "eval" (get % "op")) run)

            stop
            (last run)

            cancel
            (drop-while #(not= "eval" (get % "op")) cancelled)]

        (expect (= (documented-frames)
                   [(update-in (vec (take 4 run)) [0 "limits"] dissoc "filesystem" "proxy")
                    (fixed-block-id (butlast evaluation) "block-1")
                    (into [stop] (fixed-block-id cancel "block-2"))]))))))


(def ^:private council-leader-source
  (str
    "import asyncio\n"
    "one, two = await council.run(['Fixture child asks.', 'Fixture child ends.'])\n"
    "assert [one.id, two.id] == ['a1', 'a2']\n"
    "assert len({one.session_id, two.session_id, one.task_id, two.task_id}) == 4\n"
    "assert {one, two}.issubset(asyncio.all_tasks())\n"
    "watch = council.changed()\n"
    "cancelled, = await council.run([{'task': 'Fixture child stays queued.', 'after': [one]}])\n"
    "assert cancelled.cancel()\n" "try:\n"
    "    await cancelled\n" "except asyncio.CancelledError:\n"
    "    assert cancelled.record().status == 'cancelled'\n" "else:\n"
    "    raise AssertionError('The attempt did not cancel.')\n"
    "done, pending = await asyncio.wait([watch], timeout=15, return_when=asyncio.FIRST_COMPLETED)\n"
    "assert done == {watch} and not pending\n" "batch = watch.result()\n"
    "request, = batch['requests']\n"
    "assert request['session_id'] == one.session_id and one.record().status == 'asking'\n"
    "assert (await one) is one\n" "later = council.changed(after=batch['cursor'])\n"
    "assert later.cancel() and one.record().status == 'asking'\n"
    "await council.publish('Use the short answer.', reply_to=request['entry_id'])\n"
    "assert (await one).status == 'completed' and one.record().answer == 'Question answered.'\n"
    "assert (await two).status == 'completed' and two.record().answer == 'Second child done.'\n"
    "assert (await council.changed(after=batch['cursor']))['requests'] == []\n"
    "print('Both children completed.')"))

(defn- fake-council-model
  [tool source-parameter]
  (let [seen (atom {})]
    (fn [_ {:keys [messages]}]
      (let [match (some (fn [{:keys [role content]}]
                          (when (#{:user "user"} role)
                            (let [text (str content)]
                              (cond (str/includes? text "Fixture child asks.") :ask
                                    (str/includes? text "Fixture child ends.") :end
                                    (str/includes? text "Run the Council fixture.") :leader))))
                        (rseq (vec messages)))
            step (get (swap! seen update match (fnil inc 0)) match)
            block (fn [code]
                    {:stop-reason :tool-calls
                     :tool-calls [{:id (str "fixture-" (name match))
                                   :name tool
                                   :input {source-parameter code}}]})]

        (case match
          :leader
          (if (= step 1) (block council-leader-source) {:stop-reason :end :content "Leader done."})

          :ask
          (if (= step 1)
            (block
              "assert await council.ask('Which answer?', reply_timeout_s=20) == 'Use the short answer.'")
            {:stop-reason :end :content "Question answered."})

          :end
          {:stop-reason :end :content "Second child done."}

          (throw (ex-info "The fixture did not recognize the model request."
                          {:messages messages})))))))

(defdescribe
  package-council-task-test
  (it
    "runs two children, answers a request and cancels one queued attempt"
    (when-not (fs/windows?)
      (let [descriptor
            (assoc (wire/parse-json (slurp (io/resource "vis-session-package/vis-runtime.json")))
              "id" "council-fixture")

            {:strs [name source_parameter]}
            (get-in descriptor ["session" "tool"])

            enabled?
            toggles/enabled?]

        (with-redefs [toggles/enabled?
                      #(or (#{"council" "subagents"} %) (enabled? %))

                      svar/ask-code!
                      (fake-council-model name source_parameter)]

          (with-runtime-package!
            descriptor
            (fn [root]
              (real/stage! root)
              (spit (io/file root "vis-runtime.json") (wire/json-str descriptor)))
            (fn [handler _ create!]
              (let [sid
                    (get (create! {:runtime_id "council-fixture"}) "id")

                    uri
                    (str "/v1/sessions/" sid)

                    tid
                    (get (response! 202
                                    "turn"
                                    (call handler
                                          :post
                                          (str uri "/turns")
                                          {:request "Run the Council fixture."}))
                         "turn_id")]

                (expect (= "turn.completed" (get (await-terminal! sid tid) "type")))
                (let [transcript
                      (response! 200 "transcript" (call handler :get (str uri "/transcript")))

                      block
                      (get-in transcript ["turns" 0 "iterations" 0 "forms" 0])]

                  (expect (= "Both children completed." (str/trim (get block "stdout" "")))
                          (pr-str block)))))))))))
