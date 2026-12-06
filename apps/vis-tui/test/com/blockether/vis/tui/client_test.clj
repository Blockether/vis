(ns com.blockether.vis.tui.client-test
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.client :as client]
            [com.blockether.vis.tui.notifications :as notifications]
            [com.blockether.vis.tui.paths :as paths]
            [taoensso.telemere :as tel]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe session-runtime-catalog-test
  (it "reads the gateway catalog and keeps only runtimes that can start"
      (let [python (get-in (wire/parse-json (slurp (io/resource "vis-contract/fixtures/gateway-answers.json")))
                           ["answers" "GET /v1/runtimes" "runtimes" 0])
            fixture (assoc python "id" "fixture" "display_name" "Fixture"
                           "language" "example" "tool_name" "fixture_eval")
            answer {"runtimes" [fixture (assoc python "available" false)]}]
        (expect (document/valid-json? "gateway" "runtime_list" answer))
        (with-redefs [client/request! (fn [method path _opts]
                                        (expect (= [:get "/v1/runtimes"] [method path]))
                                        {:status 200 :body (wire/json-str answer)})]
          (expect (= [(first (get answer "runtimes"))] (client/available-runtimes))))))
  (it "leaves the gateway default in place when there is no catalog"
      (with-redefs [client/request! (constantly {:status 404 :body "{}"})]
        (expect (nil? (client/available-runtimes))))))

(defdescribe full-turn-trace-test
  (it "reads the full trace without a transcript window"
      (let [answer {"iterations" [{"position" 1} {"position" 2}]}]
        (expect (document/valid-json? "gateway" "turn_trace" answer))
        (with-redefs-fn {#'client/send-json! (fn [method path]
                                             (expect (= ["GET" "/v1/sessions/s1/turns/t1/trace"] [method path]))
                                             answer)}
          #(expect (= (get answer "iterations") (client/turn-trace "s1" "t1")))))))

(defdescribe move-queued-turn-test
  (it "patches the queued turn with a 1-based position"
      (with-redefs-fn {#'client/send-json! vector}
        (fn []
          (let [[method path body] (client/gateway-move-queued-turn! "s1" "q1" 2)
                payload (wire/->wire body)]
            (expect (= ["PATCH" "/v1/sessions/s1/turns/q1"] [method path]))
            (expect (= {"queue_position" 2} payload))
            (expect (document/valid-json? "gateway" "turn_queue_edit" payload)))))))

;; Read the list without app bodies. Read a body only when the tab needs it.
(defdescribe view-list-has-no-app-body
             (it "asks the gateway for each app without its body"
                 (let [app
                       {"id" "a1" "placement" "attachment" "seq" 3}

                       gateway
                       (fn [_method path]
                         {"views" [(if (re-find #"summary=true" path)
                                     (assoc app "is_summary" true)
                                     (assoc app
                                       "nodes" [{"id" "n" "type" "paragraph" "text" "body"}]))]})]

                   (with-redefs-fn {#'client/send-json! gateway}
                     (fn []
                       (expect (= [(assoc app "is_summary" true)] (client/live-views "s1"))))))))

(defdescribe
  search-scopes-cross-the-transport
  (it
    "sends project and group unions, preserving explicit empty scopes"
    (let [asked (atom [])]
      (with-redefs-fn {#'client/send-json! (fn [_method path]
                                             (swap! asked conj path)
                                             {"sessions" [] "total" 0})}
        (fn []
          (client/search-sessions
            "needle"
            {:project-id "p/one" :group-ids #{"g2" "g1"} :limit 1 :after "next"})
          (client/search-sessions "" {:root "" :group-ids #{}})
          (client/search-sessions "")))
      (expect
        (=
          ["/v1/sessions/actions/search?q=needle&limit=1&after=next&project_id=p%2Fone&group_ids=g1%2Cg2"
           "/v1/sessions/actions/search?q=&root=&group_ids=" "/v1/sessions/actions/search?q="]
          @asked)))))

(defdescribe
  local-client-leases-and-streams-carry-the-process-id
  (it "local client leases and streams carry the process id"
      ;; A killed TUI must not leave a pidless lease or SSE stream pinning the daemon.
      (doseq [local? [true false]]
        (let [requests (atom [])
              entry {:base-url "http://127.0.0.1:7890" :local? local?}]

          (with-redefs-fn {#'client/client-id (atom nil)
                           #'client/ensure-release-hook! (constantly nil)
                           #'http/request (fn [request]
                                            (swap! requests conj request)
                                            {:status 200 :body "{\"client_id\":\"test-lease\"}"})}
            (fn []
              (#'client/ensure-client! entry)
              (#'client/gw-send! entry "GET" "/v1/attach?fleet=true" {:as :stream})
              (expect (= local? (boolean (re-find #"\"pid\"" (:body (first @requests))))))
              (expect (= (when local? (str (.pid (java.lang.ProcessHandle/current))))
                         (get-in (last @requests) [:headers "X-Vis-Client-Pid"])))))))))

(defdescribe shutdown-stops-the-attach-reader
             (it "shutdown stops the attach reader"
                 (let [closed
                       (atom false)

                       pending
                       (java.util.concurrent.FutureTask. ^java.util.concurrent.Callable
                                                         (fn []
                                                           nil))

                       stream
                       (reify
                         java.io.Closeable
                           (close [_] (reset! closed true)))]

                   (with-redefs-fn {#'client/attach-hub
                                    (atom {:sessions {} :future pending :stream stream})}
                     (fn []
                       (#'client/shutdown-subscriptions!)
                       (expect @closed)
                       (expect (.isCancelled pending)))))))

(defdescribe default-gateway-infers-local-bearer-token
             (it "default gateway infers local bearer token"
                 ;; Regression: bare `vis-agent tui` must authenticate to a local --pair gateway.
                 (let [token-file
                       (java.io.File/createTempFile "vis-tui-token-" ".txt")

                       target-entry
                       #'client/target-entry

                       requests
                       (atom [])]

                   (try (spit token-file "local-test-token\n")
                        (with-redefs [io/file
                                      (fn [& _]
                                        token-file)

                                      http/request
                                      (fn [request]
                                        (swap! requests conj request)
                                        {:status 200 :body "{}"})]

                          (let [entry (target-entry nil nil)]
                            (expect (= "http://127.0.0.1:7890" (:base-url entry)))
                            (expect (= "local-test-token" (:secret entry)))
                            (#'client/gw-send! entry "POST" "/v1/clients" {:body {:kind "tui"}})
                            (expect (= "Bearer local-test-token"
                                       (get-in (first @requests) [:headers "Authorization"]))))
                          ;; explicit credentials win
                          (expect (= "provided" (:secret (target-entry nil " provided ")))))
                        (finally (.delete token-file))))))

(defdescribe explicit-gateways-never-read-local-credentials
             (it "explicit gateways never read local credentials"
                 (with-redefs [io/file (fn [& _]
                                         (throw (ex-info "must not read local token" {})))]
                   (doseq [url ["gateway.example.com" "127.0.0.1:7899" "http://127.0.0.1:7890"]]
                     (expect (nil? (:secret (#'client/target-entry url nil)))))
                   (expect (= "provided" (:secret (#'client/target-entry nil "provided")))))))

(defdescribe absent-or-empty-local-token-stays-tokenless
             (it "absent or empty local token stays tokenless"
                 (let [token-file (java.io.File/createTempFile "vis-tui-token-" ".txt")]
                   (try (with-redefs [io/file (fn [& _]
                                                token-file)]
                          (spit token-file " \n")
                          (expect (nil? (:secret (#'client/target-entry nil nil))))
                          (.delete token-file)
                          (expect (nil? (:secret (#'client/target-entry nil nil)))))
                        (finally (.delete token-file))))))

(defn- failed-health-check
  [entry cause]
  (let [failure
        (atom nil)

        signal
        (tel/with-signal (with-redefs-fn {#'http/request (fn [_]
                                                           (throw cause))
                                          #'client/target-checked? (atom false)}
                           #(reset! failure (try (#'client/check-target! entry)
                                                 (catch Exception e e)))))]

    {:failure @failure
     :log (str (some-> signal
                       :msg_
                       force)
               (some-> signal
                       :data))}))

(defdescribe
  connection-failure-is-an-actionable-user-error
  (it "connection failure is an actionable user error"
      ;; Regression: startup health checks leaked a bare ConnectException to the terminal.
      (let [cause
            (doto (java.net.ConnectException.)
              (.initCause (java.nio.channels.ClosedChannelException.)))

            entry
            (#'client/target-entry
             "http://user:password@gateway.example.com:7890/private?token=query-secret#fragment"
             "bearer-secret")

            {:keys [failure log]}
            (failed-health-check entry cause)]

        (expect (true? (:vis/user-error (ex-data failure))))
        (expect (= :gateway/connection-failed (:type (ex-data failure))))
        (expect (identical? cause (ex-cause failure)))
        (expect (re-find #"java.net.ConnectException" log))
        (expect (re-find #"java.nio.channels.ClosedChannelException" log))
        (doseq [secret ["password" "query-secret" "bearer-secret" "private" "fragment"]]
          (expect (not (.contains (str (ex-message failure) (ex-data failure) log) secret)))))))

(defdescribe
  transport-errors-have-specific-safe-reasons
  (it "transport errors have specific safe reasons"
      (let [entry (#'client/target-entry "https://gateway.example.com" "bearer-secret")]
        (doseq [[cause reason]
                [[(java.net.UnknownHostException. "bearer-secret")
                  #"hostname could not be resolved"]
                 [(doto (java.net.ConnectException.)
                    (.initCause (java.nio.channels.UnresolvedAddressException.)))
                  #"hostname could not be resolved"]
                 [(java.net.http.HttpConnectTimeoutException. "bearer-secret") #"timed out"]
                 [(java.net.http.HttpTimeoutException. "bearer-secret") #"timed out"]
                 [(java.net.SocketTimeoutException. "bearer-secret") #"timed out"]
                 [(javax.net.ssl.SSLHandshakeException. "bearer-secret") #"TLS certificate"]
                 [(java.io.IOException. "bearer-secret") #"Network I/O failed"]]]
          (let [{:keys [failure log]} (failed-health-check entry cause)]
            (expect (true? (:vis/user-error (ex-data failure))))
            (expect (re-find reason (ex-message failure)))
            (expect (= "https://gateway.example.com:443" (:endpoint (ex-data failure))))
            (expect (identical? cause (ex-cause failure)))
            (expect (not (.contains (str failure log) "bearer-secret"))))))))

(defdescribe
  non-transport-errors-are-not-disguised-as-connection-failures
  (it "non transport errors are not disguised as connection failures"
      (let [entry (#'client/target-entry "gateway.example.com" nil)]
        (doseq [cause [(IllegalStateException. "bug") (InterruptedException. "cancelled")]]
          (let [{:keys [failure log]} (failed-health-check entry cause)]
            (expect (identical? cause failure))
            (expect (= "" log))))
        (doseq [status [200 401 403 503]]
          (with-redefs [http/request (fn [_]
                                       {:status status :body "{}"})]
            (expect (= status (:status (#'client/gw-send! entry "GET" "/healthz" {})))))))))

(defdescribe standalone-tui-installs-diagnostic-file-handler
             (it "standalone tui installs diagnostic file handler"
                 ;; The standalone client's no-op init left slow-frame signals with no file sink.
                 (let [calls (atom [])]
                   (with-redefs [paths/log-file (constantly "tui-test.log")
                                 tel/handler:file (fn [opts]
                                                    (swap! calls conj [:file opts])
                                                    identity)
                                 tel/add-handler! (fn [id _ opts]
                                                    (swap! calls conj [:add id opts]))]

                     (client/init!))
                   (expect (= [:file :add] (mapv first @calls)))
                   (expect (= "tui-test.log" (get-in @calls [0 1 :path])))
                   (expect (= :info (get-in @calls [1 2 :min-level])))
                   (expect (= :dropping (get-in @calls [1 2 :async :mode]))))))

(defdescribe standalone-diagnostics-reach-a-real-file-and-flush-on-shutdown
             (it "standalone diagnostics reach a real file and flush on shutdown"
                 (let [dir
                       (.toFile (java.nio.file.Files/createTempDirectory
                                  "vis-tui-diagnostics-"
                                  (make-array java.nio.file.attribute.FileAttribute 0)))

                       log
                       (io/file dir "tui.log")]

                   (try (with-redefs-fn {#'paths/log-file (constantly (.getPath log))
                                         #'client/shutdown-subscriptions! (fn []
                                                                            nil)
                                         #'client/release-client! (fn []
                                                                    nil)
                                         #'client/client-finalizing? (atom false)}
                          #(do (client/init!)
                               (tel/log!
                                 {:level :warn :id ::diagnostic-probe :msg "diagnostic-probe"})
                               (client/shutdown!)))
                        (expect (.exists log))
                        (expect (.contains (slurp log) "diagnostics-ready"))
                        (expect (.contains (slurp log) "diagnostic-probe"))
                        (finally (tel/remove-handler! :file/tui)
                                 (doseq [f (reverse (file-seq dir))]
                                   (.delete ^java.io.File f)))))))

(defdescribe debug-logs-keep-debug-signals-in-the-file
             (it "writes a debug signal to the file only after debug-logs!"
                 (let [dir
                       (.toFile (java.nio.file.Files/createTempDirectory
                                  "vis-tui-debug-logs-"
                                  (make-array java.nio.file.attribute.FileAttribute 0)))

                       log
                       (io/file dir "tui.log")]

                   (try (with-redefs-fn {#'paths/log-file (constantly (.getPath log))
                                         #'client/shutdown-subscriptions! (fn []
                                                                            nil)
                                         #'client/release-client! (fn []
                                                                    nil)
                                         #'client/client-finalizing? (atom false)}
                          #(do (client/init!)
                               (tel/log! {:level :debug :id ::dropped-probe :msg "dropped-probe"})
                               (client/debug-logs!)
                               (tel/log! {:level :debug :id ::debug-probe :msg "debug-probe"})
                               (client/shutdown!)))
                        (expect (.contains (slurp log) "debug-probe"))
                        (expect (not (.contains (slurp log) "dropped-probe")))
                        (finally (tel/set-min-level! :info)
                                 (tel/remove-handler! :file/tui)
                                 (doseq [f (reverse (file-seq dir))]
                                   (.delete ^java.io.File f)))))))

(defdescribe
  provider-quota-wire-test
  (it "reads each footer cell in gateway rank order with its own reset time"
      (let [decode
            @#'client/provider-limits<-wire

            report
            (decode {"dynamic" {"limits" [{"presentation" {"footer" {"rank" 1 "text" "7d 0%"}}
                                           "window" {"resets_at_ms" 72}}
                                          {"presentation" {"footer" {"rank" 0 "text" "5h"}}}
                                          {"label" "Not in the footer"}]}})]

        (expect (= [["5h" nil] ["7d 0%" 72]]
                   (mapv (juxt :text :resets-at-ms) (get-in report [:dynamic :footer-cells])))))))

(defdescribe
  provider-requests-carry-the-open-session
  ;; #410: the gateway resolves a provider that several projects register through this session.
  (it
    "adds context_session_id to provider routes and probes the bare route"
    (let [sent
          (atom [])

          probed
          (atom [])]

      (with-redefs-fn {#'client/context-session* (atom nil)
                       #'client/router-cache* (atom {:at 1 :rows []})
                       #'client/ensure-gateway-serving! (fn [path]
                                                          (swap! probed conj path)
                                                          {})
                       #'client/ensure-client! (fn [_]
                                                 nil)
                       #'client/send-json-with-entry! (fn [_ verb path & _]
                                                        (swap! sent conj [verb path])
                                                        {})
                       #'client/send-json! (fn [verb path & _]
                                             (swap! sent conj [verb path])
                                             {})}
        (fn []
          (client/router)
          (expect (= [["GET" "/v1/router"]] @sent) "Without a session the route stays machine-wide")
          (reset! sent [])
          (client/set-context-session! "s 1")
          (expect (nil? (:at @@#'client/router-cache*))
                  "A session change refreshes the router rows")
          (client/router)
          (client/provider-status :acme)
          (client/provider-limits :acme)
          (client/provider-models :acme true)
          (client/provider-auth-start! :acme)
          (client/provider-logout! :acme)
          (expect (= [["GET" "/v1/router?context_session_id=s+1"]
                      ["GET" "/v1/providers/acme/status?context_session_id=s+1"]
                      ["GET" "/v1/providers/acme/limits?context_session_id=s+1"]
                      ["GET" "/v1/providers/acme/models?show_all=true&context_session_id=s+1"]
                      ["POST" "/v1/providers/acme/auth/start?context_session_id=s+1"]
                      ["POST" "/v1/providers/acme/logout?context_session_id=s+1"]]
                     @sent))
          (expect (not-any? #(re-find #"context_session_id" %) @probed))
          (client/set-context-session! nil)
          (reset! sent [])
          (client/provider-status :acme)
          (expect (= [["GET" "/v1/providers/acme/status"]] @sent)))))))

(defn- with-recorded-requests
  "Run `f` against a gateway stub that records each request and answers an empty fleet."
  [sent f]
  (with-redefs-fn {#'client/context-session* (atom nil)
                   #'client/router-cache* (atom {:at 1 :rows []})
                   #'client/target! (fn []
                                      {})
                   #'client/ensure-client! (fn [_]
                                             nil)
                   #'client/gw-send! (fn [_ verb path _]
                                       (swap! sent conj [verb path])
                                       {:status 200 :body "{\"providers\":[]}"})}
    f))

(defdescribe provider-reads-send-one-request
             ;; A probe GET went before each provider read. `GET /v1/router` asks every provider live,
             ;; so a TUI start after an idle gateway waited ~0.8 s for that probe and its twin.
             (it "sends one request for a router read"
                 (let [sent (atom [])]
                   (with-recorded-requests sent #(client/router))
                   (expect (= [["GET" "/v1/router"]] @sent))))
             (it "asks only the changed providers when startup loads the config"
                 (let [sent (atom [])]
                   (with-recorded-requests sent #(client/load-config {:probe :changed}))
                   (expect (= [["GET" "/v1/router?probe=changed"]] @sent)))))

(defn- with-router-cache
  "Run a cache scenario with a controllable clock and queued background work."
  [cached f]
  (let [cache
        (atom cached)

        pending
        (atom [])

        now
        (atom 60000)

        calls
        (atom 0)

        response
        (atom [{"id" "test-provider" "default_model" "new-model"}])]

    (with-redefs-fn {#'client/router-cache* cache
                     #'client/now-ms (fn ^long []
                                       (long @now))
                     #'client/router (fn [& _]
                                       (swap! calls inc)
                                       (let [value @response]
                                         (if (instance? Throwable value) (throw value) value)))
                     #'clojure.core/future-call (fn [task]
                                                  (swap! pending conj task)
                                                  nil)}
      #(f {:cache cache :pending pending :now now :calls calls :response response}))))

(defn- run-router-refresh!
  [pending]
  (let [[tasks _] (swap-vals! pending #(vec (rest %)))]
    (when-let [task (first tasks)]
      (task))))

(defdescribe
  footer-router-cache-never-fetches-on-the-render-thread
  (it "footer router cache never fetches on the render thread"
      ;; Typing and scrolling paused together when the footer's 30s cache expired.
      (doseq [cached [nil {:at 0 :rows [{"id" "test-provider" "default_model" "old-model"}]}]]
        (with-router-cache
          cached
          (fn [{:keys [pending calls response]}]
            (expect (= (:rows cached) (#'client/router-cached)))
            (expect (zero? @calls) "A cold or stale read must not call the gateway inline")
            (dotimes [_ 20]
              (#'client/router-cached))
            (expect (= 1 (count @pending)) "Render-frequency misses share one refresh")
            (run-router-refresh! pending)
            (expect (= @response (#'client/router-cached)))
            (expect (= 1 @calls))
            (expect (empty? @pending)))))))

(defdescribe background-router-refresh-asks-only-changed-providers
             ;; The 30 s render refresh sent a full `GET /v1/router`, which asks every provider live.
             (it "refreshes the footer rows with probe=changed"
                 (let [asked (atom [])]
                   (with-router-cache nil
                                      (fn [{:keys [pending]}]
                                        (with-redefs-fn {#'client/router (fn [& [opts]]
                                                                           (swap! asked conj opts)
                                                                           [])}
                                          #(do (#'client/router-cached)
                                               (run-router-refresh! pending)))))
                   (expect (= [{:probe :changed}] @asked)))))

(defdescribe
  footer-model-read-sends-no-request
  ;; The footer read refreshed the model pref from paint every 750 ms, about 72
  ;; `GET /v1/sessions/:sid/model` a minute while a turn streamed.
  (it
    "answers from the cache and never starts a read"
    (let [sent (atom 0)]
      (with-redefs-fn {#'client/session-model-cache (atom {"s1" {:val {:provider "p" :model "m"}}})
                       #'client/send-json! (fn [& _]
                                             (swap! sent inc)
                                             {})
                       #'clojure.core/future-call (fn [task]
                                                    (task)
                                                    nil)}
        #(dotimes [_ 50] (expect (= {:provider "p" :model "m"} (client/session-model-cached "s1")))
           (expect (nil? (client/session-model-cached "cold")))))
      (expect (zero? @sent))))
  (it "takes a model change from the stream without a read"
      (with-redefs-fn {#'client/session-model-cache (atom {"s1" {:val {:provider "p" :model "m"}
                                                                 :default {:provider "d"
                                                                           :model "x"}}})}
        #(do (client/note-session-model! "s1" {:provider "q" :model "n"})
             (expect (= {:provider "q" :model "n"} (client/session-model-cached "s1")))
             (expect (= {:provider "d" :model "x"} (client/session-default-model-cached "s1")))
             (client/note-session-model! "s1" nil)
             (expect (nil? (client/session-model-cached "s1")))))))

(defdescribe
  list-reads-revalidate-with-the-kept-etag
  ;; The sidebar read the full session page and project overview every 8 s. The gateway
  ;; answers 304 to a matching `If-None-Match`, but the TUI never sent one.
  (it "sends the kept ETag and answers a 304 with the kept body"
      (let [sent
            (atom [])

            answers
            (atom [{:status 200
                    :headers {"etag" "W/\"a\""}
                    :body "{\"sessions\":[{\"id\":\"s1\"}],\"total\":1,\"session_group_page\":{\"groups\":[{\"id\":\"g1\"}],\"total\":1,\"session_total\":2,\"has_more\":false}}"}
                   {:status 304 :headers {"etag" "W/\"a\""} :body ""}])]

        (with-redefs-fn {#'client/etag-cache* (atom {})
                         #'client/target! (fn []
                                            {})
                         #'client/ensure-client! (fn [_]
                                                   nil)
                         #'client/gw-send! (fn [_ _ path opts]
                                             (swap! sent conj
                                               [path (get-in opts [:headers "If-None-Match"])])
                                             (let [[a] (swap-vals! answers #(vec (rest %)))]
                                               (first a)))}
          #(let [opts {:limit 5 :project-id "p1" :grouped :aside}
                 first-page (client/list-sessions-page opts)
                 second-page (client/list-sessions-page opts)]
             (expect (= [{"id" "s1"}] (:sessions first-page)))
             (expect (= {:groups [{"id" "g1"}] :total 1 :session-total 2 :has-more false}
                        (:session-group-page second-page)))
             (expect (= first-page second-page))))
        (expect (= [nil "W/\"a\""] (mapv second @sent))))))

(defdescribe session-group-archive-read
             (it "finds archived groups when it reads a project's groups"
                 (with-redefs-fn
                   {#'client/send-json! (fn [_ path]
                                         {"groups" (when (str/includes? path "archived=include")
                                                     [{"id" "g1" "archived_at" "today"}])})}
                   #(expect (= ["g1"]
                               (mapv (fn [group] (get group "id"))
                                     (client/list-session-groups {:project-id "p1"
                                                                  :archived :include})))))))

(defdescribe
  session-export-test
  ;; The export menu saves what this call gives. A refusal must come back as its
  ;; message, or the TUI would save the JSON error body as the export file.
  (it "reads each format from its route and throws the gateway's message on a refusal"
      (let [asked
            (atom [])

            answer
            (atom {:status 200 :body (.getBytes "page" "UTF-8")})]

        (with-redefs-fn {#'client/target! (fn []
                                            {})
                         #'client/ensure-client! (fn [_]
                                                   nil)
                         #'client/gw-send! (fn [_ verb path opts]
                                             (swap! asked conj [verb path (:as opts)])
                                             @answer)}
          #(do (expect (= "page" (String. (client/session-export "s1" :html) "UTF-8")))
               (client/session-export "s1" :md)
               (client/session-export "s1" :snapshot)
               (client/session-export "s1" :atif)
               (expect (= [["GET" "/v1/sessions/s1/transcript.html" :bytes]
                           ["GET" "/v1/sessions/s1/transcript.md" :bytes]
                           ["GET" "/v1/sessions/s1/snapshot" :bytes]
                           ["GET" "/v1/sessions/s1/trajectory.json" :bytes]]
                          @asked))
               (reset! answer
                 {:status 503
                  :body
                  (.getBytes
                    "{\"error\":{\"code\":\"web_app_missing\",\"message\":\"No web bundle.\"}}"
                    "UTF-8")})
               (expect (= "No web bundle."
                          (try (client/session-export "s1" :html)
                               (catch clojure.lang.ExceptionInfo e (ex-message e))))))))))

(defdescribe
  session-import-test
  ;; The gateway files an import by its query. A refusal must come back as its
  ;; message, so the person reads why the file did not become a session.
  (it
    "sends the snapshot and ATIF bytes to the place and shows the gateway error"
    (let [file
          (doto (java.io.File/createTempFile "vis-import" ".vissnap") (spit "VISSNAP-bytes"))

          atif
          "  {\"schema_version\": \"ATIF-v1.8\"}\n"

          json-file
          (doto (java.io.File/createTempFile "vis-import" ".json") (spit atif))

          asked
          (atom [])

          answer
          (atom {:status 201 :body "{\"id\":\"n1\",\"title\":\"Shop\"}"})]

      (try
        (with-redefs-fn {#'client/target! (fn []
                                            {})
                         #'client/ensure-client! (fn [_]
                                                   nil)
                         #'client/gw-send! (fn [_ verb path opts]
                                             (swap! asked conj
                                               [verb path (slurp (:body opts)) (:raw-body? opts)])
                                             @answer)}
          #(do
             (expect (= "n1" (get (client/import-session! file {:group-id "g 1"}) "id")))
             (client/import-session! json-file {:root "/code/my shop" :key "k1"})
             (expect (= [["POST" "/v1/sessions/actions/import?group_id=g+1" "VISSNAP-bytes" true]
                         ["POST" "/v1/sessions/actions/import?root=%2Fcode%2Fmy+shop&key=k1" atif
                          true]]
                        @asked))
             (reset! answer
               {:status 400
                :body
                "{\"error\":{\"code\":\"session/invalid-snapshot\",\"message\":\"Not a snapshot.\"}}"})
             (expect (= "Not a snapshot."
                        (try (client/import-session! file {:root "/code"})
                             (catch clojure.lang.ExceptionInfo e (ex-message e)))))))
        (finally (.delete file) (.delete json-file))))))

(defdescribe router-refresh-failure-keeps-data-and-backs-off
             (it "router refresh failure keeps data and backs off"
                 (let [rows [{"id" "test-provider" "default_model" "old-model"}]]
                   (with-router-cache
                     {:at 0 :rows rows}
                     (fn [{:keys [pending calls response now]}]
                       (reset! response (ex-info "test gateway unavailable" {}))
                       (expect (= rows (#'client/router-cached)))
                       (run-router-refresh! pending)
                       (dotimes [_ 20]
                         (expect (= rows (#'client/router-cached))))
                       (expect (= 1 @calls) "A failing gateway must not be retried every frame")
                       (expect (empty? @pending))
                       (swap! now + 30000)
                       (reset! response [{"id" "test-provider" "default_model" "recovered-model"}])
                       (expect (= rows (#'client/router-cached)))
                       (run-router-refresh! pending)
                       (expect (= @response (#'client/router-cached)))
                       (expect (= 2 @calls)))))))

(defdescribe
  router-invalidation-does-not-publish-an-obsolete-in-flight-response
  (it "router invalidation does not publish an obsolete in flight response"
      (let [rows [{"id" "test-provider" "default_model" "old-model"}]]
        (with-router-cache
          {:at 0 :rows rows}
          (fn [{:keys [pending response calls]}]
            (#'client/router-cached)
            (client/refresh-cached-routers!)
            (expect (= rows (#'client/router-cached)) "Invalidation keeps the displayed snapshot")
            (expect (= 1 (count @pending)) "Invalidation must not overlap requests")
            (run-router-refresh! pending)
            (expect (= rows (#'client/router-cached)) "The pre-invalidation request cannot win")
            (expect (= 1 (count @pending)))
            (reset! response [{"id" "test-provider" "default_model" "latest-model"}])
            (run-router-refresh! pending)
            (expect (= @response (#'client/router-cached)))
            (expect (= 2 @calls)))))))

(defdescribe router-refresh-notifies-only-when-displayed-data-changes
             (it "router refresh notifies only when displayed data changes"
                 (with-router-cache
                   nil
                   (fn [{:keys [pending now response]}]
                     (let [wakes (atom 0)]
                       (client/watch-router! ::test #(swap! wakes inc))
                       (try (#'client/router-cached)
                            (expect (zero? @wakes))
                            (run-router-refresh! pending)
                            (expect (= 1 @wakes))
                            (swap! now + 30000)
                            (#'client/router-cached)
                            (run-router-refresh! pending)
                            (expect (= 1 @wakes) "Unchanged metadata does not force extra frames")
                            (client/unwatch-router! ::test)
                            (reset! response [{"id" "test-provider"
                                               "default_model" "another-model"}])
                            (swap! now + 30000)
                            (#'client/router-cached)
                            (run-router-refresh! pending)
                            (expect (= 1 @wakes))
                            (finally (client/unwatch-router! ::test))))))))

(defdescribe
  explicit-config-load-primes-the-nonblocking-footer-cache
  (it "explicit config load primes the nonblocking footer cache"
      (with-router-cache
        nil
        (fn [{:keys [pending calls]}]
          (expect (false? (client/router-initialized?)))
          (expect (= "new-model" (:default-model (client/load-config))))
          (expect (true? (client/router-initialized?)))
          (expect (= "new-model" (get-in (client/get-router) [:providers 0 :default-model])))
          (expect (= 1 @calls))
          (expect (empty? @pending))
          (client/reload-config!)
          (expect (false? (client/router-initialized?)))
          (expect (= "new-model" (get-in (client/get-router) [:providers 0 :default-model])))
          (expect (= 1 @calls))))))

(defdescribe explicit-config-load-wins-over-an-older-background-refresh
             (it "explicit config load wins over an older background refresh"
                 (with-router-cache
                   nil
                   (fn [{:keys [pending response]}]
                     (#'client/router-cached)
                     (client/load-config)
                     (reset! response [{"id" "test-provider" "default_model" "obsolete-model"}])
                     (run-router-refresh! pending)
                     (expect (= "new-model"
                                (get-in (client/get-router) [:providers 0 :default-model])))
                     (expect (empty? @pending))))))

(defdescribe
  activity-history-reads-are-whole-or-nothing
  (it "activity history reads are whole or nothing"
      ;; Issue #212. A window is only worth showing when it continues the revision
      ;; already on screen, and an export is only worth copying when it is the WHOLE
      ;; history — the gateway marks a truncated one in the body it already sent.
      (let [asked
            (atom [])

            answer
            (atom nil)]

        (with-redefs-fn {#'client/request! (fn [method path _opts]
                                             (swap! asked conj [method path])
                                             @answer)}
          (fn []
            ;; a page carries the cursor, the page size, the search and the revision
            (reset! answer {:status 200 :body "{\"rows\":[]}"})
            (expect
              (= {"rows" []}
                 (client/activity-page "s1" "a1" {:after 32 :limit 32 :query "patch" :revision 4})))
            (expect (= "/v1/sessions/s1/activity/a1?after=32&limit=32&q=patch&revision=4"
                       (second (last @asked))))
            ;; a record that moved on is not a page, and not an export either
            (reset! answer {:status 409 :body "{\"error\":\"activity_changed\"}"})
            (expect (= :activity-changed (client/activity-page "s1" "a1" {:after 32 :revision 4})))
            (expect (= :activity-changed (client/activity-export "s1" "a1" 4)))
            ;; an export ENDING in the gateway's marker is refused, never handed on
            (reset! answer {:status 200
                            :body
                            (str "ACTIVITY\n1. Search files"
                                 "\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n")})
            (expect (= :activity-changed (client/activity-export "s1" "a1" 4)))
            ;; an operation whose own text quotes that sentence is ordinary history
            (let [quoted (str
                           "ACTIVITY\n1. Search files\n"
                           "   reported: INCOMPLETE EXPORT: Activity changed. Reload and retry.\n"
                           "2. Run tests\n")]
              (reset! answer {:status 200 :body quoted})
              (expect (= quoted (client/activity-export "s1" "a1" 4))))
            ;; a complete export is its body, pinned to the revision when one is given
            (reset! answer {:status 200 :body "ACTIVITY\n1. Search files"})
            (expect (= "ACTIVITY\n1. Search files" (client/activity-export "s1" "a1" 4)))
            (expect (= "/v1/sessions/s1/activity/a1/export?revision=4" (second (last @asked))))
            (expect (= "ACTIVITY\n1. Search files" (client/activity-export "s1" "a1")))
            (expect (= "/v1/sessions/s1/activity/a1/export" (second (last @asked))))
            ;; an unavailable daemon is not an empty record
            (reset! answer {:status 500 :body ""})
            (expect (nil? (client/activity-page "s1" "a1" {:after 0})))
            (expect (nil? (client/activity-export "s1" "a1"))))))))

(defdescribe
  human-artifact-revisions-use-the-existing-route
  (it "human artifact revisions use the existing route"
      (let [calls
            (atom [])

            answer
            (atom {"version" 4})]

        (with-redefs-fn {#'client/send-json! (fn [& args]
                                               (swap! calls conj args)
                                               @answer)}
          (fn []
            (expect
              (= {"version" 4}
                 (client/save-artifact-text! "s1" "i1" "PLAN-search.md" "text/markdown" "Zażółć")))
            (let [[method path body] (first @calls)]
              (expect (= "POST" method))
              (expect (= "/v1/sessions/s1/iterations/i1/attachments" path))
              (expect (= "PLAN-search.md" (:filename body)))
              (expect (= "text/markdown" (:media_type body)))
              (expect (= "Zażółć"
                         (String. (.decode (java.util.Base64/getDecoder) ^String (:base64 body))
                                  "UTF-8"))))
            (doseq [invalid [nil {} {"version" 0} {"version" "4"} {"error" "unavailable"}]]
              (reset! answer invalid)
              (expect (= :failed
                         (try (client/save-artifact-text! "s1"
                                                          "i1" "PLAN-search.md"
                                                          "text/markdown" "text")
                              :saved
                              (catch clojure.lang.ExceptionInfo _ :failed))))))))))

(defdescribe
  saved-session-page-query-omits-absent-filters-test
  (it "saved session page query omits absent filters"
      ;; A nil cursor or filter must not become the literal string "nil" on the wire.
      (expect (= "/v1/sessions?limit=10&project_id=a&grouped=aside"
                 (#'client/session-window-path {:limit 10 :project-id "a" :grouped :aside})))
      (expect (= "/v1/sessions?ids=saved" (#'client/session-window-path {:ids ["saved"]})))
      (expect (= "/v1/sessions?limit=1&project_id=a&grouped=aside&shelf_limit=30"
                 (#'client/session-window-path {:limit 1 :project-id "a" :grouped :aside
                                                :shelf-limit 30})))))

(defdescribe
  saved-session-rename-uses-the-gateway-patch-test
  (it "saved session rename uses the gateway patch"
      (let [requests (atom [])]
        (with-redefs-fn {#'client/send-json! (fn [verb path body]
                                               (swap! requests conj [verb path body])
                                               {"id" "sid" "title" (get body :title)})}
          (fn []
            (expect (= "New name" (get (client/set-session-title! "sid" "New name") "title")))
            (expect (= [["PATCH" "/v1/sessions/sid" {:title "New name"}]] @requests)))))))

(defdescribe
  saved-session-archive-uses-the-gateway-patch-test
  (it "saved session archive uses the gateway patch"
      (let [requests (atom [])]
        (with-redefs [client/send-json! (fn [verb path body]
                                          (swap! requests conj [verb path body])
                                          {"id" "sid" "archived_at" (when (:archived body) "now")})]
          (expect (= "now" (get (client/set-session-archived! "sid" true) "archived_at")))
          (expect (nil? (get (client/set-session-archived! "sid" false) "archived_at")))
          (expect (= [["PATCH" "/v1/sessions/sid" {:archived true}]
                      ["PATCH" "/v1/sessions/sid" {:archived false}]]
                     @requests))))))

(defdescribe saved-session-tools-use-the-gateway-patch-test
             (it "saved session tools use the gateway patch"
                 (let [requests (atom [])]
                   (with-redefs [client/send-json! (fn [verb path body]
                                                     (swap! requests conj [verb path body])
                                                     {"id" "sid"})]
                     (client/set-session-tools! "sid" '("-py.repl_stop"))
                     (expect (= [["PATCH" "/v1/sessions/sid" {:tools ["-py.repl_stop"]}]]
                                @requests))))))

(defdescribe session-group-archive-and-delete-use-distinct-gateway-requests-test
             (it "session group archive and delete use distinct gateway requests"
                 (let [requests (atom [])]
                   (with-redefs-fn {#'client/send-json! (fn [& args]
                                                          (swap! requests conj (vec args))
                                                          {"id" "group-1"
                                                           "archived_at"
                                                           (when (:archived (last args)) "now")})}
                     (fn []
                       (expect (= "now"
                                  (get (client/update-session-group! "group-1" {:archived true})
                                       "archived_at")))
                       (expect (nil? (get (client/update-session-group! "group-1" {:archived false})
                                          "archived_at")))
                       (client/delete-session-group! "group-1" :detach)
                       (client/delete-session-group! "group-1" :with-sessions)
                       (expect (= [["PATCH" "/v1/session-groups/group-1" {:archived true}]
                                   ["PATCH" "/v1/session-groups/group-1" {:archived false}]
                                   ["DELETE" "/v1/session-groups/group-1"]
                                   ["DELETE" "/v1/session-groups/group-1?sessions=delete"]]
                                  @requests)))))))

(defdescribe project-folder-and-removal-use-gateway-test
             (it "project folder and removal use gateway"
                 (let [requests (atom [])]
                   (with-redefs [client/send-json! (fn [& args]
                                                     (swap! requests conj (vec args))
                                                     {"path" "/work/new"
                                                      "deleted_session_ids" ["saved"]})]
                     (expect (= "/work/new" (get (client/create-directory! "/work" "new") "path")))
                     (expect (= ["saved"]
                                (get (client/delete-project! "a" {:is-recursive? true})
                                     "deleted_session_ids")))
                     (expect (= [["POST" "/v1/fs/actions/mkdir" {:path "/work" :name "new"}]
                                 ["DELETE" "/v1/projects/a?is_recursive=true"]]
                                @requests))))))

(defdescribe project-folder-refusal-from-an-older-gateway
  (it "shows the folder error without a public marker"
      (with-redefs-fn {#'client/target! (constantly {})
                       #'client/ensure-client! (constantly nil)
                       #'client/gw-send! (fn [_ method path _]
                                           (expect (= ["POST" "/v1/fs/actions/mkdir"] [method path]))
                                           {:status 404
                                            :body (wire/json-str
                                                    {"error" {"type" "not-a-directory"
                                                              "message" "no such directory"}})})}
        #(expect (= "no such directory"
                    (try (client/create-directory! "/gone" "new")
                         (catch clojure.lang.ExceptionInfo e (ex-message e))))))))

;; Regression: speech and voice refusals answered a bare `{"error": "..."}` body that only
;; the speech readers understood; they now carry the gateway's canonical error envelope.
(defdescribe
  speech-refusals-surface-the-canonical-error-message
  (it "speech refusals surface the canonical error message"
      (with-redefs [client/request!
                    (fn [method path _opts]
                      (expect (= [:post "/v1/voice/model?engine=parakeet"] [method path]))
                      {:status 501
                       :body (str "{\"error\":{\"type\":\"engine-unavailable\","
                                  "\"message\":\"no transcription engine is registered\"}}")})]
        (let [failure (try (client/prepare-speech-model! :transcribe {:engine-id "parakeet"})
                           nil
                           (catch clojure.lang.ExceptionInfo e e))]
          (expect (= "no transcription engine is registered" (ex-message failure)))
          (expect (= 501 (:http-status (ex-data failure))))))
      ;; a refusal without the canonical message still names its HTTP status
      (with-redefs [client/request! (fn [& _]
                                      {:status 502 :body "{\"error\":\"legacy\"}"})]
        (expect (= "gateway HTTP 502"
                   (try (client/prepare-speech-model! :synthesize {:engine-id "pocket"})
                        nil
                        (catch clojure.lang.ExceptionInfo e (ex-message e))))))))

(defdescribe
  scoped-settings-routing-test
  (it "keeps targets on reads, explicit false writes, inheritance and MCP mutations"
      (let [asked
            (atom [])

            target
            {:scope "session" :target-id "a/b"}]

        (with-redefs-fn {#'client/send-json! (fn [& args]
                                               (swap! asked conj (vec args))
                                               {})}
          (fn []
            (client/settings :tui target)
            (client/setting "subagents" target)
            (client/set-setting-value! "subagents" false target)
            (client/inherit-setting! "subagents" target)
            (client/mcp-servers target)
            (client/mcp-save-server! "docs" {"command" "echo"} target)
            (client/mcp-set-server-enabled! "docs" false target)
            (client/mcp-delete-server! "docs" target)
            (client/mcp-test-server! "docs" {"command" "echo"} target)
            (client/mcp-auth-start! "docs" target)
            (client/mcp-auth-logout! "docs" target)))
        (expect
          (= [["GET" "/v1/settings?channel=tui&scope=session&target_id=a%2Fb"]
              ["GET" "/v1/settings/subagents?scope=session&target_id=a%2Fb"]
              ["POST" "/v1/settings" (merge target {:id "subagents" :action "value" :value false})]
              ["POST" "/v1/settings" (merge target {:id "subagents" :action "inherit"})]
              ["GET" "/v1/mcp/servers?scope=session&target_id=a%2Fb"]
              ["POST" "/v1/mcp/servers" (merge target {:name "docs" :server {"command" "echo"}})]
              ["POST" "/v1/mcp/servers/docs/actions/enable" (merge target {:enabled false})]
              ["DELETE" "/v1/mcp/servers/docs?scope=session&target_id=a%2Fb"]
              ["POST" "/v1/mcp/servers/actions/test" (merge target {:name "docs" :server {"command" "echo"}})]
              ["POST" "/v1/mcp/servers/docs/auth/start" target]
              ["POST" "/v1/mcp/servers/docs/auth/logout" target]]
             @asked)))))

(defdescribe submit-turn-refusal-test
  (it "submit turn sync reads a rejected body under json names"
      ;; Issue #291: read the message and preserve the error code from the JSON body.
      (let [message "Session is busy."
            body (gateway/error-body :turn-in-progress message {})]
        (with-redefs-fn {#'client/target! (constantly {})
                         #'client/ensure-client! (constantly nil)
                         #'client/gw-send! (fn [_ method path _]
                                             (expect (= ["POST" "/v1/sessions/sid/turns"] [method path]))
                                             {:status 409 :body (wire/json-str body)})}
          (fn []
            (let [failure (try (client/submit-turn! "sid" {:request "Review"})
                               nil
                               (catch clojure.lang.ExceptionInfo e e))]
              (expect (= message (ex-message failure)))
              (expect (= (get body "error") (get (ex-data failure) "error")))
              (expect (= 409 (:http-status (ex-data failure))))))))))

(defn- rv
  "Resolve a (possibly private) var in the client namespace for with-redefs-fn."
  [sym]
  (ns-resolve 'com.blockether.vis.tui.client sym))

(defn- sse-body
  [events]
  (let [body (apply str (map #(str "data: " (wire/json-str %) "\n\n") events))]
    (java.io.ByteArrayInputStream. (.getBytes ^String body "UTF-8"))))

(defdescribe speech-elision-recovers-the-job
  (it "reads the full job before checking whether it completed"
      (doseq [[direction kind] [[:transcribe "voice"] [:synthesize "speech"]]]
        (let [path (str "/v1/sessions/s/" kind "/jobs/job")
              job {"id" "job" "is_done" true "text" "Recovered"}
              progress (atom [])]
          (with-redefs [client/request! (fn [_ resource & _]
                                          (cond (= resource (str path "/events"))
                                                {:status 200 :body (sse-body [{"id" "job" "is_elided" true}])}
                                                (= resource path)
                                                {:status 200 :body (wire/json-str job)}))]
            (expect (= job (#'client/await-speech-job! "s" direction "job" #(swap! progress conj %))))
            (expect (= [job] @progress)))))))

(defn- attach-hub
  [sinks]
  (atom {:sessions (into {} (map-indexed (fn [recent [sid sink]]
                                          [sid {:sink sink :recent recent :token (Object.)}])) sinks)
         :remote {} :next-id 0 :max-sessions 2 :fleet {} :foreground "a"}))

(defn- plan!
  [hub]
  (let [[next request] (#'client/attach-plan @hub)]
    (reset! hub next)
    request))

(defn- snapshot
  [sid id seq reset?]
  (cond-> {"type" "session.attached" "session_id" sid "attach_id" id "epoch" "e1"
           "seq" seq "reset" reset? "turn" nil}
    (not reset?) (assoc "missed" [])))

(defdescribe attach-generations
  (it "drops stale generations and events until their snapshot has applied"
      (let [seen (atom [])
            hub (attach-hub [["a" #(swap! seen conj %)]])
            forms (volatile! {})
            read! #(#'client/apply-attach-frame! hub forms %)
            live {"type" "turn.started" "session_id" "a" "seq" 12}]
        (expect (= {:attach [{:session_id "a" :attach_id 1}] :detach []} (plan! hub)))
        (read! live)
        (read! (snapshot "a" 99 5 true))
        (expect (empty? @seen))
        (read! (snapshot "a" 1 11 true))
        (read! (assoc live "seq" 11))
        (read! live)
        (read! {"type" "session.detail" "session_id" "a" "attach_id" 99})
        (read! {"type" "session.detail" "session_id" "a" "attach_id" 1})
        (expect (= ["session.attached" "turn.started" "session.detail"] (mapv #(get % "type") @seen)))
        (expect (= 12 (get-in @hub [:sessions "a" :applied-seq])))
        ;; Closing and reopening the same tab gives it new state, even in one control.
        (swap! hub assoc-in [:sessions "a" :token] (Object.))
        (swap! hub update-in [:sessions "a"] dissoc :epoch :applied-seq)
        (expect (= {:attach [{:session_id "a" :attach_id 2}] :detach []} (plan! hub)))
        (read! live)
        (read! (snapshot "a" 1 20 true))
        (expect (= 3 (count @seen)))
        (read! (snapshot "a" 2 20 false))
        (expect (= false (get (last @seen) "reset")))
        (#'client/attach-stream-lost! hub)
        (swap! hub assoc :remote {} :next-id 0)
        (expect (= {:attach [{:session_id "a" :attach_id 1 :after 20 :epoch "e1"}] :detach []}
                   (plan! hub)))
        (read! (assoc (snapshot "a" 1 2 true) "epoch" "e2"))
        (expect (= {"epoch" "e2" "seq" 2} (select-keys (last @seen) ["epoch" "seq"]))))))

(defdescribe attach-in-place-replacement
  (it "sends a higher attach ID without detaching the replaced tab"
      (let [hub (attach-hub [["a" identity] ["b" identity]])
            changes (java.util.concurrent.Semaphore. 1)
            sent (atom [])]
        (plan! hub)
        (swap! hub assoc :changes changes
               :sessions {"a" {:sink identity :recent 2 :token (Object.)}})
        (with-redefs-fn {#'client/send-attach-control!
                         (fn [_ body]
                           (swap! sent conj body)
                           (swap! hub dissoc :changes)
                           (.release changes)
                           {"attached" [{"session_id" "a" "attach_id" 3}]
                            "detached" ["b"] "missing" []})}
          #(#'client/run-attach-controls! hub changes nil "stream"))
        (expect (= [{:attach [{:session_id "a" :attach_id 3}] :detach ["b"]}] @sent)))))

(defdescribe attach-generation-boundary
  (it "applies missed frames once after a superseded snapshot"
    (let [seen (atom [])
          hub (attach-hub [["a" #(swap! seen conj %)]])
          forms (volatile! {})
          clock (atom 0)
          needed? (atom true)
          read! #(#'client/apply-attach-frame! hub forms %)
          frame (fn [seq] {"type" "session.title_updated" "session_id" "a" "seq" seq})]
      (plan! hub)
      (read! (snapshot "a" 1 10 false))
      (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? #(deref needed?)})
      (with-redefs-fn {#'client/now-ms (fn ^long [] (long @clock))}
        (fn []
          (let [before @hub control (plan! hub)]
            (expect (= 2 (get-in control [:attach 0 :attach_id])))
            (locking hub
              (#'client/finish-attach-control! hub before control (java.io.IOException. "Response lost"))))
          (reset! needed? false)
          (reset! clock 251)
          (expect (= {:session_id "a" :attach_id 3 :after 10 :epoch "e1"}
                     (get-in (plan! hub) [:attach 0])))
          (read! (snapshot "a" 2 11 true))
          (read! (frame 12))
          (expect (= 10 (get-in @hub [:sessions "a" :applied-seq])))
          (expect (get-in @hub [:sessions "a" :attach-not-live?]))
          (read! (assoc (snapshot "a" 3 12 false) "missed" [(frame 11) (frame 12)]))
          (read! (frame 12))
          (read! (frame 13))
          (expect (= [10 12 13] (into [] (keep #(get % "seq")) @seen)))
          (expect (= [11 12] (mapv #(get % "seq") (get (nth @seen 2) "missed"))))
          (expect (= 13 (get-in @hub [:sessions "a" :applied-seq])))
          (expect (not (get-in @hub [:sessions "a" :attach-not-live?]))))))))

(defdescribe attach-control-deadlines
  (it "keeps slow serialized registrations valid after the HTTP limit"
    (let [clock (atom 0)
          tail (atom 0)
          jobs (atom [])
          posts (atom [])
          hub (attach-hub [["a" identity] ["b" identity] ["c" identity]])
          changes (java.util.concurrent.Semaphore. 1)
          forms (volatile! {})
          tick! (fn [deadline]
                  (doseq [[at sid id] (take-while #(<= (first %) deadline) @jobs)]
                    (swap! jobs subvec 1)
                    (reset! clock at)
                    (#'client/apply-attach-frame! hub forms (snapshot sid id 10 false)))
                  (reset! clock deadline))]
      (swap! hub assoc :changes changes :max-sessions 3)
      (with-redefs-fn {#'client/now-ms (fn ^long [] (long @clock))
                       #'client/target! (constantly {:base-url "http://127.0.0.1:17939"
                                                      :host "127.0.0.1" :port 17939})
                       #'client/ensure-client! (constantly nil)
                       #'http/request
                       (fn [{:keys [body timeout]}]
                         (let [deadline (+ @clock timeout)]
                           (expect (>= timeout 30000))
                           (swap! posts conj (get (wire/parse-json body) "attach"))
                           (doseq [{sid "session_id" id "attach_id"} (peek @posts)]
                             (let [ready (swap! tail #(-> (max % @clock) (+ 25500)))]
                               (swap! jobs conj [ready sid id])))
                           (tick! (min deadline @tail))
                           (when (< deadline @tail)
                             (throw (java.net.http.HttpTimeoutException. "Control timed out")))
                           {:status 200 :body "{}"}))
                       #'client/await-attach-control-slot!
                       (fn [_ _]
                         (when (seq @posts)
                           (when (or (>= @clock 120000) (not-any? :pending-attach (vals (:sessions @hub))))
                             (throw (InterruptedException.)))
                           (tick! (min (or (ffirst @jobs) 120000)
                                       (or (#'client/next-attach-due @hub) 120000)))))}
        #(#'client/run-attach-controls! hub changes nil "stream"))
      (expect (= 1 (count @posts)))
      (expect (= 76500 @clock))
      (expect (every? #(= :attached (:phase %)) (vals (:sessions @hub))))))
  (it "doubles the snapshot deadline up to the cap and resets it on proof"
    (let [hub (attach-hub [["a" identity]])
          clock (atom 0)
          forms (volatile! {})
          post! (fn [response]
                  (let [before @hub body (plan! hub) tab (get-in @hub [:sessions "a"])]
                    (locking hub (#'client/finish-attach-control! hub before body response))
                    (- (get-in tab [:pending-attach :due]) @clock)))]
      (with-redefs-fn {#'client/now-ms (fn ^long [] (long @clock))
                       #'client/attach-snapshot-timeout-ms 30000}
        (fn []
          (doseq [wait [30000 60000 120000 120000]]
            (expect (= wait (post! (java.io.IOException. "Response lost"))))
            (reset! clock (get-in @hub [:sessions "a" :attach-retry-at])))
          (#'client/apply-attach-frame! hub forms (snapshot "a" 4 10 false))
          (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
          (expect (= 30000 (post! {}))))))))

(defdescribe attach-control-failure
  (it "retries an unknown detach but does not retry proved attaches"
    (doseq [all-proved? [true false]]
      (let [hub (attach-hub [["a" identity] ["c" identity]])
            changes (proxy [java.util.concurrent.Semaphore] [1]
                      (acquire [] (when-not (.tryAcquire ^java.util.concurrent.Semaphore this)
                                    (throw (InterruptedException.)))))
            forms (volatile! {})
            posts (atom [])
            closed? (atom false)
            in (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
                 (close [] (reset! closed? true)))
            read! #(#'client/apply-attach-frame! hub forms %)]
        (plan! hub)
        (read! (snapshot "a" 1 10 true))
        (read! (snapshot "c" 2 10 true))
        (swap! hub assoc :changes changes)
        (swap! hub assoc-in [:sessions "b"] {:token (Object.) :recent 3 :sink identity})
        (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
        (with-redefs-fn {#'client/send-attach-control!
                         (fn [_ body]
                           (if (= 1 (count (swap! posts conj body)))
                             (do (read! (snapshot "a" 3 12 true))
                                 (when all-proved? (read! (snapshot "b" 4 12 true)))
                                 (throw (java.io.IOException. "Response lost")))
                             (do (when-let [id (get-in body [:attach 0 :attach_id])]
                                   (read! (snapshot "b" id 12 true)))
                                 {})))
                         #'client/sse-reconnect-backoff-ms 0}
          #(#'client/run-attach-controls! hub changes in "stream"))
        (expect (= (cond-> [{:attach [{:session_id "a" :attach_id 3} {:session_id "b" :attach_id 4}]
                             :detach ["c"]}
                            {:attach [] :detach ["c"]}]
                     (not all-proved?) (conj {:attach [{:session_id "b" :attach_id 5}] :detach []}))
                   @posts))
        (expect (not @closed?))
        (expect (= [:attached :attached nil] (mapv #(get-in @hub [:sessions % :phase]) ["a" "b" "c"]))))))
  (it "keeps the prior registration live and retries an unknown control result"
    (let [failure (java.io.IOException. "Request did not arrive")]
      (let [seen (atom [])
            hub (attach-hub [["a" #(swap! seen conj %)]])
            forms (volatile! {})
            changes (java.util.concurrent.Semaphore. 1)
            posted (atom [])
            read! #(#'client/apply-attach-frame! hub forms %)]
        (plan! hub)
        (read! (snapshot "a" 1 10 true))
        (swap! hub assoc :changes changes)
        (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
        (with-redefs-fn {#'client/send-attach-control!
                         (fn [_ body]
                           (let [id (get-in body [:attach 0 :attach_id])]
                             (if (= 1 (count (swap! posted conj id)))
                               (do (read! {"type" "session.detail" "session_id" "a" "attach_id" 1})
                                   (read! {"type" "turn.started" "session_id" "a" "seq" 11})
                                   (throw failure))
                               (do (read! (snapshot "a" id 12 true))
                                   (swap! hub dissoc :changes)
                                   (.release changes)
                                   {"attached" [{"session_id" "a" "attach_id" id}]}))))}
          #(#'client/run-attach-controls! hub changes nil "stream"))
        (expect (= ["session.attached" "session.detail" "turn.started" "gateway.disconnected" "session.attached"]
                   (mapv #(get % "type") @seen)))
        (expect (= [2 3] @posted))
        (expect (= :attached (get-in @hub [:sessions "a" :phase]))))))
  (it "retains the active registration when the control is rejected"
    (let [seen (atom [])
          hub (attach-hub [["a" #(swap! seen conj %)]])
          forms (volatile! {})
          changes (java.util.concurrent.Semaphore. 1)
          posts (atom 0)
          read! #(#'client/apply-attach-frame! hub forms %)]
      (plan! hub)
      (read! (snapshot "a" 1 10 true))
      (swap! hub assoc :changes changes)
      (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
      (with-redefs-fn {#'client/send-attach-control!
                       (fn [_ _]
                         (swap! posts inc)
                         (throw (ex-info "Control rejected" {:http-status 409})))
                       #'client/await-attach-control-slot!
                       (let [wait! @#'client/await-attach-control-slot!]
                         (fn [hub changes]
                           (if (zero? @posts) (wait! hub changes) (throw (InterruptedException.)))))}
        #(#'client/run-attach-controls! hub changes nil "stream"))
      (read! {"type" "session.detail" "session_id" "a" "attach_id" 1})
      (expect (= 1 @posts))
      (expect (nil? (get-in @hub [:sessions "a" :pending-attach])))
      (expect (= ["session.attached" "session.detail"] (mapv #(get % "type") @seen)))))
  (it "keeps an evicted registration live until its detach succeeds"
    (let [seen (atom [])
          hub (attach-hub [["a" identity] ["b" #(swap! seen conj %)]])
          forms (volatile! {})
          changes (java.util.concurrent.Semaphore. 1)
          posts (atom [])
          read! #(#'client/apply-attach-frame! hub forms %)]
      (plan! hub)
      (read! (snapshot "b" 2 10 true))
      (swap! hub assoc :changes changes :max-sessions 1)
      (with-redefs-fn {#'client/send-attach-control!
                       (fn [_ body]
                         (swap! posts conj body)
                         (read! {"type" "session.detail" "session_id" "b" "attach_id" 2})
                         (if (= 1 (count @posts))
                           (do (.release changes)
                               (throw (ex-info "Control rejected" {:http-status 409})))
                           {"detached" ["b"]}))
                       #'client/await-attach-control-slot!
                       (let [wait! @#'client/await-attach-control-slot!]
                         (fn [hub changes]
                           (if (< (count @posts) 2) (wait! hub changes) (throw (InterruptedException.)))))}
        #(#'client/run-attach-controls! hub changes nil "stream"))
      (read! {"type" "session.detail" "session_id" "b" "attach_id" 2})
      (expect (= (repeat 2 {:attach [] :detach ["b"]}) @posts))
      (expect (= ["session.attached" "session.detail" "session.detail"] (mapv #(get % "type") @seen)))
      (expect (nil? (get-in @hub [:sessions "b" :phase])))))
  (it "opens a fresh stream only after three accepted controls without a snapshot"
    (let [hub (attach-hub [["a" identity]])
          changes (java.util.concurrent.Semaphore. 1)
          posts (atom [])
          closed? (atom false)
          in (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
               (close [] (reset! closed? true)))]
      (swap! hub assoc :changes changes)
      (with-redefs-fn {#'client/send-attach-control! (fn [_ body] (swap! posts conj (get-in body [:attach 0 :attach_id])) {})
                       #'client/attach-snapshot-timeout-ms 0
                       #'client/sse-reconnect-backoff-ms 0}
        #(#'client/run-attach-controls! hub changes in "stream"))
      (expect (= [[1 2 3] true] [@posts @closed?]))))
  (it "keeps reconnect backoff until wanted tabs have their snapshots"
    (let [hub (attach-hub [["a" identity] ["b" identity]])
          forms (volatile! {})]
      (swap! hub assoc :reconnect-failures 5)
      (plan! hub)
      (#'client/apply-attach-frame! hub forms (snapshot "b" 2 10 true))
      (expect (= 5 (:reconnect-failures @hub)))
      (#'client/apply-attach-frame! hub forms (snapshot "a" 1 11 true))
      (expect (nil? (:reconnect-failures @hub)))))
  (it "keeps the prior registration live until the snapshot deadline"
    (let [seen (atom [])
          hub (attach-hub [["a" #(swap! seen conj (get % "type"))]])
          clock (atom 0)
          forms (volatile! {})]
      (plan! hub)
      (#'client/apply-attach-frame! hub forms (snapshot "a" 1 10 true))
      (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
      (with-redefs-fn {#'client/now-ms (fn ^long [] (long @clock))
                       #'client/attach-snapshot-timeout-ms 1000}
        (fn []
          (let [before @hub
                body (plan! hub)]
            (locking hub
              (#'client/finish-attach-control! hub before body {"attached" [{"session_id" "a" "attach_id" 2}]}))
            (expect (= ["session.attached"] @seen))
            (reset! clock 1000)
            (#'client/expire-attach-controls! hub)
            (expect (= ["session.attached" "gateway.disconnected"] @seen))
            (expect (get-in @hub [:sessions "a" :attach-unknown?])))))))
  (it "does not retry a deadline when the matching snapshot applies"
    (let [hub (attach-hub [["a" identity]])
          changes (java.util.concurrent.Semaphore. 1)
          forms (volatile! {})
          posts (atom [])
          waits (atom 0)]
      (swap! hub assoc :changes changes)
      (with-redefs-fn {#'client/send-attach-control! (fn [_ body] (swap! posts conj body) {})
                       #'client/attach-snapshot-timeout-ms 0
                       #'client/await-attach-control-slot!
                       (fn [_ _]
                         (case (swap! waits inc)
                           1 nil
                           2 (#'client/apply-attach-frame! hub forms (snapshot "a" 1 11 true))
                           (throw (InterruptedException.))))}
        #(#'client/run-attach-controls! hub changes nil "stream"))
      (expect (= [{:attach [{:session_id "a" :attach_id 1}] :detach []}] @posts))
      (expect (= :attached (get-in @hub [:sessions "a" :phase])))))
  (it "does not retry a missing session on the first use of an attach ID"
    (let [hub (attach-hub [["a" identity]])
          changes (java.util.concurrent.Semaphore. 1)
          posts (atom 0)
          closed? (atom false)
          in (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
               (close [] (reset! closed? true)))]
      (swap! hub assoc :changes changes)
      (with-redefs-fn {#'client/send-attach-control! (fn [_ _] (swap! posts inc) {"missing" ["a"]})
                       #'client/await-attach-control-slot!
                       (fn [_ _] (when (pos? @posts) (throw (InterruptedException.))))}
        #(#'client/run-attach-controls! hub changes in "stream"))
      (expect (= [1 false true] [@posts @closed? (get-in @hub [:sessions "a" :missing?])]))
      (expect (empty? (:attach (plan! hub))))))
  (it "does not replay a missed event already applied by the prior registration"
    (let [seen (atom [])
          hub (attach-hub [["a" #(swap! seen conj %)]])
          forms (volatile! {})
          read! #(#'client/apply-attach-frame! hub forms %)
          live {"type" "turn.started" "session_id" "a" "seq" 11}]
      (plan! hub)
      (read! (snapshot "a" 1 10 true))
      (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
      (plan! hub)
      (read! live)
      (read! (assoc (snapshot "a" 2 12 false) "missed" [live (assoc live "seq" 12)]))
      (expect (= [10 11 12] (mapv #(get % "seq") @seen)))
      (expect (= [12] (mapv #(get % "seq") (get (last @seen) "missed")))))))

(defn- attach-failure-run
  "Run the control and reconnect loops with a test clock."
  [prior? failure failures]
  (let [clock (atom 0)
        failed (atom 0)
        stopped? (atom false)
        opened (atom 0)
        posted (atom [])
        seen (atom [])
        live-seqs (atom [])
        notices (atom [])
        closed? (atom false)
        hub (attach-hub [["a" #(swap! seen conj %)]])
        forms (volatile! {})
        read! #(#'client/apply-attach-frame! hub forms %)
        pause! (fn [ms]
                 (when (>= (swap! clock + ms) 120000)
                   (reset! stopped? true)
                   (throw (InterruptedException.))))
        changes! (fn [] (proxy [java.util.concurrent.Semaphore] [1]
                          (acquire [] (when-not (.tryAcquire ^java.util.concurrent.Semaphore this)
                                        (reset! stopped? true)
                                        (throw (InterruptedException.))))
                          (tryAcquire
                            ([] (proxy-super tryAcquire))
                            ([ms _unit] (if (proxy-super tryAcquire) true (do (pause! ms) false))))))
        open! (fn [_]
                (let [n (swap! opened inc)
                      changes (changes!)
                      in (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
                           (close [] (reset! closed? true)))]
                  (reset! closed? false)
                  (when (and prior? (= 1 n))
                    (plan! hub)
                    (read! (snapshot "a" 1 10 true))
                    (swap! hub assoc-in [:sessions "a" :requested-recovery]
                           {:token (Object.) :needed? (constantly true)}))
                  (swap! hub assoc :changes changes :remote (:remote @hub {}) :next-id (:next-id @hub))
                  (when-not (= 1 n) (swap! hub assoc :next-id 0))
                  (#'client/run-attach-controls! hub changes in "stream")
                  (when-not @closed? (reset! stopped? true))))
        post! (fn [_ body]
                (let [id (get-in body [:attach 0 :attach_id])
                      stream @opened
                      retry? (= [stream id] (peek @posted))]
                  (when (> (count (swap! posted conj [stream id])) 130)
                    (reset! stopped? true)
                    (throw (InterruptedException.)))
                  (when (and prior? (#{400 409 413} failure) (< @failed failures))
                    (let [seq (+ 11 @failed)]
                      (swap! live-seqs conj seq)
                      (read! {"type" "turn.started" "session_id" "a" "seq" seq})))
                  (cond
                    (and (#{500 504} failure) retry?) {"missing" ["a"]}
                    (>= @failed failures)
                    (do (read! (snapshot "a" id 99 true)) (reset! stopped? true) {})
                    (= :missing failure)
                    (do (swap! failed inc) {"missing" ["a"]})
                    :else
                    (do (swap! failed inc)
                        (cond (integer? failure) (throw (ex-info "Control failed" {:http-status failure}))
                              (= :lost failure) (throw (java.io.IOException. "Response lost"))
                              :else {})))))]
    (with-redefs-fn {#'client/client-finalizing? stopped?
                     #'client/now-ms (fn ^long [] (long @clock))
                     #'client/attach-snapshot-timeout-ms 1000
                     #'client/read-attach-stream! open!
                     #'client/send-attach-control! post!
                     #'client/attach-pause! pause!
                     #'notifications/notify! (fn [text & _] (swap! notices conj text))}
      #(try (#'client/run-attach-stream! hub) (catch InterruptedException _ nil)))
    {:seen @seen :posts @posted :opens @opened :live-seqs @live-seqs :failed @failed
     :elapsed @clock :blocked (:attach-blocked @hub) :notices @notices}))

(defn- attach-failure-batch
  "Reserve all IDs before installing watches in order."
  [scenario]
  (let [lose-response? (= :lost scenario)
        live-sibling? (= :live-sibling scenario)
        clock (atom 0)
        last-id (atom 0)
        watches (atom {})
        posts (atom [])
        failures (atom 0)
        seen (atom [])
        live-seq (atom (if live-sibling? 10 20))
        hub (attach-hub [["a" identity] ["b" #(swap! seen conj %)]])
        forms (volatile! {})
        closed? (atom false)
        changes (proxy [java.util.concurrent.Semaphore] [1]
                  (acquire [] (when-not (.tryAcquire ^java.util.concurrent.Semaphore this)
                                (throw (InterruptedException.))))
                  (tryAcquire
                    ([] (proxy-super tryAcquire))
                    ([ms _] (if (proxy-super tryAcquire) true (do (swap! clock + ms) false)))))
        in (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
             (close [] (reset! closed? true)))
        emit! (fn []
                (when (get @watches "b")
                  (#'client/apply-attach-frame! hub forms {"type" "turn.started" "session_id" "b"
                                                          "seq" (swap! live-seq inc)})))
        register! (fn [sid id seq]
                    (swap! watches assoc sid id)
                    (#'client/apply-attach-frame! hub forms (snapshot sid id seq true))
                    (when (= "b" sid) ((:complete-reset! (meta (peek @seen))))))
        post! (fn [_ {:keys [attach detach]}]
                (swap! posts conj (mapv (juxt :session_id :attach_id) attach))
                (when (some (fn [{:keys [session_id attach_id]}]
                              (and (<= attach_id @last-id) (not= attach_id (get @watches session_id)))) attach)
                  (throw (ex-info "Old ID" {:http-status 400})))
                (swap! last-id #(reduce max % (map :attach_id attach)))
                (swap! watches #(apply dissoc % detach))
                (doseq [{:keys [session_id attach_id]} attach]
                  (swap! watches dissoc session_id)
                  (when (and (= "a" session_id) (or (not lose-response?) (zero? @failures)))
                    (swap! failures inc)
                    (emit!)
                    (if lose-response? (throw (java.io.IOException. "Response lost"))
                        (throw (ex-info "Watch was removed" {:http-status 500}))))
                  (register! session_id attach_id 20))
                {})]
    (when-not live-sibling?
      (swap! hub assoc-in [:sessions "b" :recent] -1)
      (swap! hub assoc :max-sessions 1))
    (plan! hub)
    (register! "a" 1 10)
    (when live-sibling? (register! "b" 2 10))
    (reset! last-id (if live-sibling? 2 1))
    (swap! hub assoc :max-sessions 2)
    (swap! hub assoc-in [:sessions "a" :requested-recovery] {:token (Object.) :needed? (constantly true)})
    (swap! hub assoc :changes changes)
    (with-redefs-fn {#'client/now-ms (fn ^long [] (long @clock))
                     #'client/await-attach-control-slot!
                     (let [wait! @#'client/await-attach-control-slot!]
                       (fn [hub changes]
                         (if (> (count @posts) 6) (throw (InterruptedException.)) (wait! hub changes))))
                     #'client/send-attach-control! post!}
      #(#'client/run-attach-controls! hub changes in "stream"))
    {:hub hub :seen @seen :posts @posts :watches @watches :closed? @closed?}))

(defdescribe attach-recent-recovery
  (it "services a retained watch after focus changes, or detaches it when the slot is full"
    (doseq [limit [2 1]]
      (let [clock (atom 0)
            seen (atom [])
            hub (attach-hub [["a" #(swap! seen conj %)] ["b" identity]])
            forms (volatile! {})
            read! #(#'client/apply-attach-frame! hub forms %)
            frame {"type" "session.title_updated" "session_id" "a" "seq" 11}]
        (swap! hub assoc :max-sessions limit :clock 0)
        (doseq [{:keys [session_id attach_id]} (:attach (plan! hub))]
          (read! (snapshot session_id attach_id 10 false)))
        (with-redefs-fn {#'client/attach-hub hub
                         #'client/now-ms (fn ^long [] (long @clock))}
          (fn []
            (let [needed? (atom true)]
              (client/refresh-tab-attach! "a" (Object.) #(deref needed?))
              (let [before @hub control (plan! hub)]
                (expect (= ["a"] (mapv :session_id (:attach control))))
                (locking hub
                  (#'client/finish-attach-control! hub before control (ex-info "Watch was removed" {:http-status 500}))))
              (reset! needed? false))
            (client/focus-session! "b")
            (if (= 1 limit)
              (let [before @hub control (plan! hub)]
                (expect (= ["a"] (:detach control)))
                (doseq [{:keys [session_id attach_id]} (:attach control)]
                  (read! (snapshot session_id attach_id 10 false)))
                (locking hub (#'client/finish-attach-control! hub before control {"detached" ["a"]}))
                (expect (nil? (get-in @hub [:sessions "a" :attach-retry-at])))
                (client/focus-session! "a"))
              (do (expect (empty? (:attach (plan! hub))))
                  (reset! clock (get-in @hub [:sessions "a" :attach-retry-at]))))
            (let [control (plan! hub)
                  [{:keys [session_id attach_id after]}] (:attach control)]
              (expect (= ["a" 10] [session_id after]))
              (read! (assoc (snapshot "a" attach_id 11 false) "missed" [frame]))
              (client/focus-session! "a")
              (expect (empty? (:attach (plan! hub)))))))
        (expect (= :attached (get-in @hub [:sessions "a" :phase])))
        (expect (= [11] (mapv #(get % "seq") (get (peek @seen) "missed"))))))))

(defdescribe attach-control-isolation
  (it "keeps a healthy sibling live during repeated failures of the first watch"
    (let [{:keys [hub seen watches posts closed?]} (attach-failure-batch :live-sibling)]
      (expect (not closed?))
      (expect (= 2 (get watches "b")))
      (expect (every? #(= ["a"] (mapv first %)) posts))
      (expect (= (vec (range 10 (+ 10 (count seen)))) (mapv #(get % "seq") seen)))
      (#'client/attach-stream-lost! hub)
      (swap! hub assoc :remote {} :next-id 0)
      (expect (= (get (last seen) "seq") (some #(when (= "b" (:session_id %)) (:after %)) (:attach (plan! hub)))))))
  (it "attaches a new sibling despite permanent failure of the first batch entry"
    (let [{:keys [hub seen watches posts closed?]} (attach-failure-batch :new-sibling)]
      (expect (not closed?))
      (expect (= [["a" 2] ["b" 3]] (first posts)))
      (expect (every? #(= 1 (count %)) (rest posts)))
      (expect (= 5 (get watches "b")))
      (expect (= [20 21 22 23 24] (into [] (keep #(get % "seq")) seen)))
      (expect (get-in @hub [:sessions "a" :attach-retry-at]))
      (expect (not (get-in @hub [:sessions "b" :attach-not-live?])))
      (#'client/attach-stream-lost! hub)
      (swap! hub assoc :remote {} :next-id 0)
      (expect (= 24 (some #(when (= "b" (:session_id %)) (:after %)) (:attach (plan! hub)))))))
  (it "recovers both watches when the partial batch failure response is lost"
    (let [{:keys [hub watches posts closed?]} (attach-failure-batch :lost)]
      (expect (not closed?))
      (expect (= [["a" 2] ["b" 3]] (first posts)))
      (expect (= 3 (count posts)))
      (expect (every? #(= 1 (count %)) (rest posts)))
      (expect (= ["a" "b"] (sort (keys watches))))
      (expect (= watches (update-vals (:sessions @hub) :attach-id))))))

(defdescribe attach-control-reconnect
  (it "recovers every attach failure without user action"
    (doseq [prior? [false true]
            failure [400 409 413 404 500 504 :lost :no-snapshot]
            failures [1 3 6]]
      (let [{:keys [seen posts opens live-seqs failed]} (attach-failure-run prior? failure failures)
            label (str [prior? failure failures])]
        (expect (= failures failed) label)
        (expect (some #(= 99 (get % "seq")) seen) label)
        (let [n (inc failures)
              expected (case failure
                         404 [n n]
                         :no-snapshot [n (inc (quot failures 3))]
                         [n 1])]
          (expect (= expected [(count posts) opens]) label))
        (when (and prior? (#{400 409 413} failure))
          (expect (= live-seqs (into [] (keep #(when (= "turn.started" (get % "type")) (get % "seq"))) seen)) label)
          (expect (= 1 opens) label))
        (expect (= (count posts) (count (distinct posts))) label)
        (when (#{500 504 :lost :no-snapshot} failure)
          (expect (some #(= "gateway.disconnected" (get % "type")) seen) label))
        (when (and (not prior?) (#{400 409 413} failure))
          (expect (= (mapv #(vector 1 %) (range 1 (+ 2 failures))) posts) label)))))
  (it "limits control and stream attempts during a permanent failure"
    (doseq [prior? [false true]
            failure [400 409 413 404 500 504 :lost :no-snapshot]]
      (let [{:keys [posts opens seen elapsed]} (attach-failure-run prior? failure Long/MAX_VALUE)
            label (str [prior? failure])]
        (expect (>= elapsed 120000) label)
        (expect (<= 1 opens 28) label)
        (expect (<= 1 (count posts) 84) label)
        (when-not (and prior? (#{400 409 413} failure))
          (expect (some #(= "gateway.disconnected" (get % "type")) seen) label)))))
  (it "stops missing sessions and access or upgrade refusals"
    (doseq [prior? [false true] status [:missing 401 403 426] failures [1 3 6 Long/MAX_VALUE]]
      (let [{:keys [posts opens seen blocked notices]} (attach-failure-run prior? status failures)]
        (expect (= [1 1] [(count posts) opens]) (str [prior? status failures]))
        (expect (not-any? #(= 99 (get % "seq")) seen))
        (if (= :missing status)
          (expect (nil? blocked))
          (do (expect (str/includes? blocked (if (= status 426) "Update" "authentication")))
              (expect (= [blocked] notices)))))))
  (it "clears the access stop on explicit resync and attaches again"
    (let [hub (attach-hub [["a" identity]])
          starts (atom 0)
          consulted? (atom true)
          client-id (atom "client")]
      (swap! hub assoc :attach-blocked "Authentication failed")
      (with-redefs-fn {#'client/attach-hub hub
                       #'client/target-checked? consulted?
                       #'client/client-id client-id
                       #'client/ensure-attach-stream! (fn [] (swap! starts inc))}
        (fn [] (client/resync-attach!) (client/resync-attach!)))
      (expect (= [nil false nil 1] [(:attach-blocked @hub) @consulted? @client-id @starts]))
      (plan! hub)
      (#'client/apply-attach-frame! hub (volatile! {}) (snapshot "a" 1 11 true))
      (expect (= :attached (get-in @hub [:sessions "a" :phase]))))))

(defdescribe attach-cold-cursor
  (it "omits an incomplete cursor and ignores completion of an old attach"
      (let [seen (atom [])
            hub (attach-hub [["a" #(swap! seen conj %)]])
            forms (volatile! {})
            read! #(#'client/apply-attach-frame! hub forms %)
            reconnect! (fn []
                         (#'client/attach-stream-lost! hub)
                         (swap! hub assoc :remote {} :next-id 0)
                         (plan! hub))]
        (plan! hub)
        (read! (snapshot "a" 1 11 true))
        (let [stale! (:complete-reset! (meta (last @seen)))]
          (expect (= [{:session_id "a" :attach_id 1}] (:attach (reconnect!))))
          (read! (snapshot "a" 1 13 true))
          (stale!)
          (expect (false? (get-in @hub [:sessions "a" :can-resume?])))
          ((:complete-reset! (meta (last @seen))))
          (expect (= [{:session_id "a" :attach_id 1 :after 13 :epoch "e1"}]
                     (:attach (reconnect!))))))))

(defdescribe attach-foreground-and-sibling
  (it "opens and closes another tab without disturbing live frames of the first tab"
      (let [seen (atom [])
            hub (attach-hub [["a" #(swap! seen conj %)]])
            forms (volatile! {})
            read! #(#'client/apply-attach-frame! hub forms %)
            live {"type" "turn.started" "session_id" "a" "seq" 12}]
        (plan! hub)
        (read! (snapshot "a" 1 10 true))
        (swap! hub assoc-in [:sessions "b"] {:sink identity :recent 1 :token (Object.)})
        (expect (= {:attach [{:session_id "b" :attach_id 2}] :detach []} (plan! hub)))
        (read! live)
        (read! (snapshot "b" 2 30 true))
        (swap! hub update :sessions dissoc "b")
        (expect (= {:attach [] :detach ["b"]} (plan! hub)))
        (read! (assoc live "seq" 13))
        (expect (= [10 12 13] (mapv #(get % "seq") @seen)))
        (expect (= 1 (get-in @hub [:sessions "a" :attach-id])))))
  (it "keeps the active tab and the most recent tabs within the server limit"
      (let [hub (attach-hub [["a" identity] ["b" identity] ["c" identity]])]
        (expect (= ["a" "c"] (mapv :session_id (:attach (plan! hub)))))
        (swap! hub assoc :foreground "b")
        (expect (= {:attach [{:session_id "b" :attach_id 3}] :detach ["a"]} (plan! hub))))))

(defdescribe attach-delivery-before-ack
  (it "keeps the last applied sequence when delivery fails"
      (let [fail (ex-info "Sink failed" {})
            hub (attach-hub [["a" #(when (= 12 (get % "seq")) (throw fail))]])
            forms (volatile! {})]
        (plan! hub)
        (#'client/apply-attach-frame! hub forms (snapshot "a" 1 11 true))
        (expect (identical? fail
                            (try (#'client/apply-attach-frame! hub forms {"session_id" "a" "seq" 12})
                                 (catch Exception e e))))
        (expect (= 11 (get-in @hub [:sessions "a" :applied-seq]))))))

(defdescribe stored-turn-result
  (it "reads a completed or sent row without a second stream"
      (doseq [[row result] [[{"turn_id" "t" "status" "completed" "content" [{"type" "prose" "markdown" "Done."}]}
                             {"content" [{"type" "prose" "markdown" "Done."}]}]
                            [{"turn_id" "t" "status" "sent" "iteration" 3 "into_turn_id" "other"}
                             {"status" "sent" "iteration" 3 "into_turn_id" "other"}]]]
        (let [reads (atom [])]
          (with-redefs [client/get-turn (fn [sid tid] (swap! reads conj [sid tid]) row)
                        client/request! (fn [& _] (throw (ex-info "Unexpected request" {})))]
            (expect (= result (select-keys (client/await-turn-result! "s" "t") (keys result))))
            (expect (= [["s" "t"]] @reads))))))
  (it "settles a deleted queued turn without another stream"
      (with-redefs [client/get-turn (constantly nil)]
        (expect (= {"status" "deleted" "session_turn_id" "t"}
                   (client/await-turn-result! "s" "t"))))))

(defdescribe compact-activity-frames-arrive-whole
  (it "rebuilds the shared stream fixture frames into whole events"
      (let [{:strs [events frames]} (wire/parse-json (slurp (io/resource "vis-contract/fixtures/activity-stream.json")))
            forms (volatile! {})
            seen (atom [])]
        ((rv 'read-sse-frames!) (sse-body frames)
         (fn [event]
           (swap! seen conj (#'client/decode-activity! forms event))
           nil) nil)
        (expect (= events @seen)))))

(defdescribe compressed-stream-frames-arrive-at-once
             ;; Report: over a gzip stream the TUI got each small frame late, and the idle
             ;; watchdog then dropped the stream. A gzip stream always says that a byte waits.
             (it "gives a frame of a gzip stream before the stream has more data"
                 (let [source
                       (java.io.PipedOutputStream.)

                       sink
                       (java.io.PipedInputStream. source 65536)

                       out
                       (java.util.zip.GZIPOutputStream. source true)

                       seen
                       (promise)]

                   (.write out (.getBytes "data: {\"type\":\"view.patch\",\"seq\":7}\n\n" "UTF-8"))
                   (.flush out)
                   (let [reader (future ((rv 'read-sse-frames!)
                                          (java.util.zip.GZIPInputStream. sink)
                                          (fn [event]
                                            (deliver seen event)
                                            nil)
                                          nil))]
                     (expect (= 7 (get (deref seen 3000 nil) "seq")))
                     (.close out)
                     (expect (= [:closed] (deref reader 5000 nil)))))))

(defdescribe provider-entries-cache-test
             ;; Footer painters read the providers five times in each full frame. Each read converted
             ;; every router row and model again: 73 us a read with a 450-model catalog.
             (it "converts the router rows once until new rows land"
                 (let [calls
                       (atom 0)

                       entry
                       @#'client/provider-entry

                       cache
                       (atom {:at 1 :rows [{"id" "a" "models" ["m"]}]})]

                   (with-redefs-fn {#'client/router-cache* cache
                                    #'client/provider-entries* (atom nil)
                                    #'client/now-ms (fn ^long []
                                                      1)
                                    #'client/provider-entry (fn [row]
                                                              (swap! calls inc)
                                                              (entry row))}
                     (fn []
                       (expect (= [:a] (mapv :id (client/configured-providers-cached))))
                       (expect (= [:a] (mapv :id (:providers (client/get-router)))))
                       (expect (= 1 @calls) "A second read reuses the converted rows")
                       (swap! cache assoc :rows [{"id" "b"}])
                       (expect (= [:b] (mapv :id (client/configured-providers-cached))))
                       (expect (= 2 @calls) "New rows are converted once"))))))

;; #493: the gateway answered a create after the TUI stopped its wait. The retry made a
;; second session, and the first session stayed without an owner.
(defdescribe
  create-session-retry
  (it "sends the key of a create that got no answer again, and a new key after an answer"
      (let [keys-sent
            (atom [])

            answers
            (atom [#(throw (java.net.http.HttpTimeoutException. "request timed out"))
                   (constantly {:status 201 :body "{\"id\":\"s1\"}"})
                   (constantly {:status 201 :body "{\"id\":\"s2\"}"})])]

        (with-redefs-fn {#'client/target! (constantly {:host "127.0.0.1" :port 1 :local? true})
                         #'client/ensure-client! (constantly nil)
                         #'http/request (fn [{:keys [body]}]
                                          (swap! keys-sent conj
                                            (get (wire/parse-json body) "idempotency_key"))
                                          ((first (first (swap-vals! answers rest)))))}
          (fn []
            (let [opts {:channel :tui :root "/project"}]
              (expect (= :no-answer
                         (try (client/create-session! opts) (catch Exception _ :no-answer))))
              (expect (= {"id" "s1"} (client/create-session! opts)))
              (expect (= {"id" "s2"} (client/create-session! opts)))
              (let [[first-key retry-key next-key] @keys-sent]
                (expect (string? first-key))
                (expect (= first-key retry-key) "the retry is the same create")
                (expect (not= retry-key next-key) "the next create is a new session"))))))))

;; An MCP App cannot render in a terminal. The TUI opens it in the browser, and the
;; web app must connect with the launch code and open that one app.
(defdescribe mcp-app-opens-in-the-browser
             (it "gives the browser a launch that opens the app of the attachment"
                 (with-redefs-fn {#'client/target! (constantly {:base-url "http://127.0.0.1:7890"})
                                  #'client/send-json! (fn [method path]
                                                        (expect (= ["POST" "/v1/web/launches"]
                                                                   [method path]))
                                                        {"code" "c/1" "gateway_id" "g1"})}
                   (fn []
                     (let [url
                           (client/mcp-app-url "s 1" "iter-1" 2)

                           [address fragment]
                           (str/split url #"#" 2)

                           params
                           (into {}
                                 (for [pair
                                       (str/split fragment #"&")

                                       :let [[k v]
                                             (str/split pair #"=" 2)]]

                                   [k (java.net.URLDecoder/decode ^String v "UTF-8")]))

                           [route query]
                           (str/split (get params "open") #"\?" 2)]

                       (expect (= "http://127.0.0.1:7890/" address))
                       (expect (= {"launch" "c/1" "gw" "g1"} (dissoc params "open")))
                       (expect (= "#/s/s%201" route))
                       (expect (= "app=iter-1%2F2" query)))))))
