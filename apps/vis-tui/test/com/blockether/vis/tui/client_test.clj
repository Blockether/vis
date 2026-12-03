(ns com.blockether.vis.tui.client-test
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.client :as client]
            [com.blockether.vis.tui.paths :as paths]
            [taoensso.telemere :as tel]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe
  wait-for-store-update
  (it
    "reports how many rows the gateway updated and continues when it is ready"
    (let [health
          {:status "migrating" :migration {:rows_done 3 :rows_total 12}}

          raw
          (atom [health {:status "ok"}])

          reports
          (atom [])]

      (expect (document/valid-json? "gateway" "store_migration" (wire/->wire (:migration health))))
      (with-redefs-fn {#'client/target* (atom {:base-url "http://127.0.0.1:7890"})
                       #'client/gw-send!
                       (fn [_ method path _]
                         (expect (= ["GET" "/healthz"] [method path]))
                         {:status 200 :body (wire/json-str (first (first (swap-vals! raw rest))))})}
        #(client/await-store! (fn [line]
                                (swap! reports conj line))))
      (expect (= ["Updating the gateway store: 3/12 rows."] @reports))))
  (it "validates a healthy response once for both the store and the handshake"
      (let [checks (atom 0)
            target {:base-url "http://127.0.0.1:7890"}]
        (with-redefs-fn {#'client/target* (atom target)
                         #'client/target-checked? (atom false)
                         #'client/gw-send! (fn [& _]
                                             (swap! checks inc)
                                             {:status 200 :body (wire/json-str {:status "ok"})})
                         #'com.blockether.vis.contract.gateway/verdict (constantly {:is-compatible true})}
          (fn []
            (client/await-store! identity)
            (expect (= target (#'client/target!)))
            (expect (= 1 @checks)))))))

(defdescribe session-runtime-catalog-test
  (it "reads the gateway catalog and keeps only runtimes that can start"
      (let [python (get-in (wire/parse-json (slurp (io/resource "vis-contract/fixtures/gateway-answers.json")))
                           ["answers" "GET /v1/runtimes" "runtimes" 0])
            babashka (assoc python "id" "babashka" "display_name" "Babashka"
                            "language" "clojure" "tool_name" "bb")
            answer {"runtimes" [babashka (assoc python "available" false)]}]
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

;; Review: a tab that opened read each app body two times: in the replay list of
;; the session and in the read of the app.
(defdescribe replay-list-has-no-app-body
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
              (#'client/gw-send! entry "GET" "/v1/events" {:as :stream})
              (expect (= local? (boolean (re-find #"\"pid\"" (:body (first @requests))))))
              (expect (= (when local? (str (.pid (java.lang.ProcessHandle/current))))
                         (get-in (last @requests) [:headers "X-Vis-Client-Pid"])))))))))

(defdescribe multiplexed-listeners-share-the-session-subscription
             (it "multiplexed listeners share the session subscription"
                 (let [state
                       (atom {:subs {} :epoch 0 :future nil :stream nil})

                       restarts
                       (atom 0)]

                   (with-redefs-fn {#'client/mux state
                                    #'client/client-finalizing? (atom false)
                                    #'client/ensure-release-hook! (fn []
                                                                    nil)
                                    #'client/restart-mux! #(swap! restarts inc)}
                     (fn []
                       (let [stop-a
                             (client/mux-subscribe! "sid"
                                                    (fn [_])
                                                    10)

                             stop-b
                             (client/mux-subscribe! "sid"
                                                    (fn [_])
                                                    10)]

                         (expect (= 1 @restarts))
                         (expect (= 2 (count (get-in @state [:subs "sid" :sinks]))))
                         (stop-a)
                         (expect (= 1 @restarts))
                         (stop-b)
                         (expect (= 2 @restarts))
                         (expect (empty? (:subs @state)))))))))

(defdescribe shutdown-stops-the-multiplexed-reader
             (it "shutdown stops the multiplexed reader"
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

                   (with-redefs-fn {#'client/mux
                                    (atom {:subs {} :epoch 0 :future pending :stream stream})}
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

(defdescribe submit-turn-sync-reads-a-rejected-body-under-json-names
             (it "submit turn sync reads a rejected body under json names"
                 ;; Issue #291: a gateway body arrives JSON-keyed, so a rejected submission is
                 ;; read under "error" and "message" only.
                 (with-redefs-fn {#'client/submit-turn! (fn [_ _]
                                                          {"error" "busy"
                                                           "message" "Session is busy."})}
                   (fn []
                     (let [failure (try (client/submit-turn-sync! "sid" {})
                                        nil
                                        (catch clojure.lang.ExceptionInfo e e))]
                       (expect (= "Session is busy." (ex-message failure)))
                       (expect (= "busy" (get (ex-data failure) "error"))))))))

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

(defn- rv
  "Resolve a (possibly private) var in the client namespace for with-redefs-fn."
  [sym]
  (ns-resolve 'com.blockether.vis.tui.client sym))

(defdescribe
  sse-event-action-test
  (it "own turn terminal returns the event"
      (expect (= [:terminal {"type" "turn.completed" "turn_id" "t1"}]
                 (client/sse-event-action {"type" "turn.completed" "turn_id" "t1"} "t1"))))
  (it "ends the wait on deletion without inventing an execution event"
      (let [event {"type" "turn.queued.deleted" "turn_id" "t1"}]
        (expect (= [:terminal event] (client/sse-event-action event "t1")))))
  (it "own queued record sent into the running turn synthesizes a sent terminal (no hang)"
      ;; `→ Send now`: the running turn takes the queued message at its next
      ;; step, so the queued turn never starts. The waiter ends with a receipt
      ;; that names where the message went instead of blocking forever.
      (let [[action event']
            (client/sse-event-action
              {"type" "turn.queued.sent" "turn_id" "t1" "into_turn_id" "r0" "iteration" 2}
              "t1")]
        (expect (= :terminal action))
        (expect (= "turn.completed" (get event' "type")))
        (expect (= "sent" (get event' "status")))
        (expect (= "r0" (get event' "into_turn_id")))
        (expect (= 2 (get event' "iteration")))))
  (it "a SIBLING turn's queue lifecycle events forward (cross-TUI queue mirror)"
      (doseq [type ["turn.queued" "turn.queued.updated" "turn.queued.deleted" "turn.queued.drained"
                    "turn.queued.sent" "turn.queued.moved"]]
        (expect (= :forward (first (client/sse-event-action {"type" type "turn_id" "OTHER"} "t1")))
                type)))
  (it "a sibling turn's non-queue events are dropped"
      (expect (= :skip
                 (first (client/sse-event-action {"type" "block.output" "turn_id" "OTHER"}
                                                 "t1"))))))

(defdescribe
  read-sse-stream!-recovers-a-sent-receipt
  (it "a queued turn the running turn already took ends on subscription.ready from the stored row"
      ;; `turn.queued.sent` is live-only: a reader that subscribes after it fired
      ;; never sees it in the replay. The stored row says `sent`, and the daemon
      ;; registers the subscription before `subscription.ready`, so one lookup on
      ;; that frame recovers the receipt without a race.
      (let [looked-up
            (atom [])

            forwarded
            (atom [])]

        (with-redefs-fn {(rv 'open-sse-events!)
                         (fn [_sid _cursor _cursor* handle]
                           (or (handle {"type" "subscription.ready" "current_turn_id" "r0"})
                               (handle {"type" "block.output" "turn_id" "r0"})
                               [:closed]))
                         #'client/get-turn
                         (fn [sid tid]
                           (swap! looked-up conj [sid tid])
                           {"turn_id" tid "status" "sent" "into_turn_id" "r0" "iteration" 2})}
          (fn []
            (expect (= [:terminal
                        {"type" "turn.completed"
                         "turn_id" "q1"
                         "status" "sent"
                         "into_turn_id" "r0"
                         "iteration" 2}]
                       ((rv 'read-sse-stream!) "s" 0 "q1" #(swap! forwarded conj %) (atom 0))))
            (expect (= [["s" "q1"]] @looked-up))
            (expect (= [] @forwarded) "nothing to repaint: the queued turn never ran")))))
  (it "a completed row recovers the blocking result with one lookup"
      (let [looked-up (atom [])
            blocks [{"type" "prose" "markdown" "Done."}]]
        (with-redefs-fn {(rv 'open-sse-events!)
                         (fn [_sid _cursor _cursor* handle]
                           (or (handle {"type" "subscription.ready" "current_turn_id" "r0"})
                               [:closed]))
                         #'client/get-turn
                         (fn [sid tid]
                           (swap! looked-up conj [sid tid])
                           {"turn_id" tid "status" "completed" "content" blocks})}
          (fn []
            (expect (= blocks (get (client/attach-turn-sync! "s" "t" {}) "content")))
            (expect (= [["s" "t"]] @looked-up))))))
  (it "the daemon's current turn is never looked up and a waiting row keeps reading"
      (let [looked-up
            (atom 0)

            ready-then-eof
            (fn [current-turn-id]
              (fn [_sid _cursor _cursor* handle]
                (or (handle {"type" "subscription.ready" "current_turn_id" current-turn-id})
                    [:closed])))]

        (with-redefs-fn {(rv 'open-sse-events!) (ready-then-eof "q1")
                         #'client/get-turn (fn [_ _]
                                             (swap! looked-up inc)
                                             nil)}
          (fn []
            (expect (= [:closed] ((rv 'read-sse-stream!) "s" 0 "q1" nil (atom 0))))
            (expect (= 0 @looked-up) "the running turn cannot be a sent queued row")))
        (with-redefs-fn {(rv 'open-sse-events!) (ready-then-eof "r0")
                         #'client/get-turn (fn [_ _]
                                             (swap! looked-up inc)
                                             {"turn_id" "q1" "status" "queued"})}
          (fn []
            (expect (= [:closed] ((rv 'read-sse-stream!) "s" 0 "q1" nil (atom 0))))
            (expect (= 1 @looked-up)))))))

(defn- sse-body
  [events]
  (let [body (apply str (map #(str "data: " (wire/json-str %) "\n\n") events))]
    (java.io.ByteArrayInputStream. (.getBytes ^String body "UTF-8"))))

(defdescribe session-cursor-after-delivery
  (it "does not acknowledge or read past a failed blocking handler"
      (let [cursor (atom 3)
            seen (atom [])
            failure (ex-info "handler failed" {})
            events [{"session_id" "s" "seq" 4} {"session_id" "s" "seq" 5}]]
        (with-redefs-fn {(rv 'sse-response!) (fn [_ _] {:status 200 :body (sse-body events)})}
          (fn []
            (expect (identical? failure
                                (try ((rv 'open-sse-events!) "s" @cursor cursor
                                      (fn [event]
                                        (swap! seen conj (get event "seq"))
                                        (throw failure)))
                                     (catch Exception e e))))
            (expect (= [4] @seen))
            (expect (= 3 @cursor))))))
  (it "reconnects the mux before a later frame can skip a failed sink"
      (let [cursor (atom 3)
            seen (atom [])
            paths (atom [])
            failed? (atom false)
            failure (ex-info "sink failed" {})
            sink (fn [event]
                   (when-let [seq (get event "seq")]
                     (when (compare-and-set! failed? false true) (throw failure))
                     (swap! seen conj seq)))
            mux (atom {:epoch 1 :subs {"s" {:cursor-atom cursor :sinks {:listener sink}}}})]
        (with-redefs-fn {(rv 'mux) mux
                         (rv 'target!) (constantly nil)
                         (rv 'ensure-client!) (constantly nil)
                         (rv 'gw-send!) (fn [_ _ path _]
                                          (swap! paths conj path)
                                          (let [requested (parse-long (second (re-find #"sids=s:(\d+)" path)))
                                                events (mapv (fn [seq] {"session_id" "s" "seq" seq})
                                                             (filter #(< requested %) [4 5]))]
                                            {:status 200 :body (sse-body events)}))}
          (fn []
            (expect (identical? failure
                                (try ((rv 'open-mux-events!) 1)
                                     (catch Exception e e))))
            (expect (empty? @seen))
            (expect (= 3 @cursor))
            (expect (= [:closed] ((rv 'open-mux-events!) 1)))
            (expect (= [4 5] @seen))
            (expect (= 5 @cursor))
            (expect (= ["3" "3"] (mapv #(second (re-find #"sids=s:(\d+)" %)) @paths))))))))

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

(defdescribe blocking-stream-recovers-cursor-rewinds
  (it "reconnects after the new cursor and reports the gap"
      (doseq [reset [{"type" "event.elided" "reason" "replay_unavailable" "cursor" 5}
                     {"type" "subscription.ready" "current_turn_id" "t" "cursor" 5
                      "audit_after_ms" (get-in (document/schema-document "gateway")
                                              ["$defs" "subscription_ready_payload" "properties" "audit_after_ms" "const"])}]]
        (let [cursors (atom [])
              seen (atom [])
              end {"type" "turn.completed" "turn_id" "t" "seq" 7}]
          (with-redefs-fn {#'client/sse-response!
                           (fn [_ cursor]
                             (swap! cursors conj cursor)
                             {:status 200
                              :body (sse-body (if (= 1 (count @cursors))
                                                [reset {"type" "block.output" "turn_id" "t" "seq" 6}]
                                                [end]))})
                           #'client/sse-reconnect-backoff-ms 0
                           #'client/get-turn (constantly nil)}
            (fn []
              (expect (= end (#'client/read-events-until! "s" 40 "t" #(swap! seen conj %))))
              (expect (= [40 6] @cursors))
              (expect (or (= "event.elided" (get (first @seen) "type"))
                          (true? (get (first @seen) "is_repair"))))))))))

(defdescribe compact-activity-frames-arrive-whole
             (it "rebuilds the shared stream fixture frames into whole events"
                 (let [{:strs [events frames]}
                       (wire/parse-json (slurp (io/resource
                                                 "vis-contract/fixtures/activity-stream.json")))

                       body
                       (apply str (map #(str "data: " (wire/json-str %) "\n\n") frames))

                       seen
                       (atom [])]

                   ((rv 'read-sse-frames!)
                     (java.io.ByteArrayInputStream. (.getBytes ^String body "UTF-8"))
                     (fn [event]
                       (swap! seen conj event)
                       nil)
                     nil)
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
