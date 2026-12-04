(ns com.blockether.vis.internal.gateway.session-runtime-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as persistence]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [reitit.ring :as ring]
            [ring.core.protocols :as body]
            [ring.middleware.params :as params])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]))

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
                     (ByteArrayInputStream. (.getBytes ^String (wire/json-str request)
                                                       StandardCharsets/UTF_8)))))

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
                (state/events-since sid 0))
          (when (< (System/nanoTime) deadline) (Thread/sleep 30) (recur))))))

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
        (let [transcript (response! 200 "transcript" (call handler :get (str uri "/transcript")))
              events (state/events-since sid 0)
              output (some #(when (= "block.output" (get % "type")) %) events)
              block (get-in transcript ["turns" 0 "iterations" 0 "forms" 0])]

          (expect (= ["set" "hello" tool-name] (mapv #(get block %) ["src" "stdout" "tool_name"]))
                  (pr-str block))
          (expect (document/valid-json? "gateway" "session_event" output))
          (expect (= [tid "set" "hello"] (mapv output ["turn_id" "code" "stdout"]))))))
    (expect (= 204 (:status (call handler :post (str uri "/release")))))
    (expect (nil? (loop/live-env-for sid)))
    (expect (= (get created "runtime_id")
               (get (response! 200 "session" (call handler :get uri)) "runtime_id")))
    (expect (= "restored:ChQe"
               (get
                 (response! 200 "session_block" (call handler :post (str uri "/run") {:code "get"}))
                 "result")))))

(defdescribe
  user-runtime-package
  (it
    "starts and resumes sessions with a runtime installed in the package store"
    (when-not (fs/windows?)
      (let [home
            (fs/create-temp-dir {:prefix "vis-runtime-gateway-"})

            root
            (str (fs/create-dir (fs/path home "workspace")))

            db-path
            (str (fs/path home "test.db"))

            store
            (sqlite/db-open! db-path)

            package
            toy/descriptor

            id
            (get package "id")

            tool-name
            (get-in package ["session" "tool" "name"])

            source-parameter
            (get-in package ["session" "tool" "source_parameter"])

            router
            (svar/make-router [{:id :lmstudio
                                :api-key "test"
                                :base-url "http://127.0.0.1:1234/v1"
                                :models [{:name "fixture"}]}])

            sessions
            (atom [])]

        (try (toy/install! (io/file (str home) "runtimes" id (get package "version")))
             (wiring/install!)
             (with-redefs-fn {#'paths/vis-home (constantly (str home))
                              #'config/resolve-db-spec
                              (constantly {:backend :sqlite :datasource (:datasource store)})
                              #'persistence/db-shared-connection! (constantly store)
                              #'loop-router/get-router (constantly router)
                              #'activation/*boot-view* (atom nil)
                              #'runtime/*adapters* (atom {})
                              #'packages/*registry* (atom {})}
               (fn []
                 (#'activation/load-boot-catalog!)
                 (let [handler
                       (ring/ring-handler (#'server/router "token" []))

                       catalog
                       (get (response! 200 "runtime_list" (call handler :get "/v1/runtimes"))
                            "runtimes")

                       create!
                       (fn [body]
                         (let [row (response!
                                     201
                                     "session_created"
                                     (call handler :post "/v1/sessions" (assoc body :root root)))]
                           (swap! sessions conj (get row "id"))
                           (expect (= id (get row "runtime_id")))
                           (run-session! handler row tool-name source-parameter)))]

                   (expect (some #(= [id (get package "language") tool-name]
                                     (mapv % ["id" "language" "tool_name"]))
                                 catalog))
                   (spit (io/file root "vis.yml") "runtime: not-installed\n")
                   (create! {:runtime_id id})
                   (spit (io/file root "vis.yml") (str "runtime: " id "\n"))
                   (create! {})
                   (let [error (get (response! 400
                                               "error_response"
                                               (call handler
                                                     :post
                                                     "/v1/sessions"
                                                     {:runtime_id "not-installed" :root root}))
                                    "error")]
                     (expect (= ["unknown-runtime" "not-installed"]
                                (mapv error ["type" "runtime_id"])))
                     (expect (str/includes? (get error "message") "GET /v1/runtimes")))
                   (let [error (get (response! 400
                                               "error_response"
                                               (call handler
                                                     :post
                                                     "/v1/sessions"
                                                     {:runtime_id "Not_Valid" :root root}))
                                    "error")]
                     (expect (str/includes? (get error "message") "Start with a letter."))))))
             (finally (doseq [sid @sessions]
                        (loop/close! sid))
                      (sqlite/db-close! store)
                      (fs/delete-tree home)))))))
