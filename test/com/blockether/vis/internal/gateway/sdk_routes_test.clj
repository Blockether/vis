(ns com.blockether.vis.internal.gateway.sdk-routes-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.client :as client]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.stdio :as stdio]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gateway-view]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.persistance.sqlite.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as helpers]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.paths :as paths]
            [lazytest.core :refer [defdescribe expect it]]
            [reitit.core :as reitit]
            [ring.core.protocols :as ring])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream IOException OutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]))

(defn- request [method uri client body query]
  {:request-method method :uri uri :query-string query
   :headers {"content-type" "application/json" "x-vis-client-id" client
             "x-vis-protocol" (str contract/protocol-version)
             "x-vis-min-gateway-protocol" (str contract/minimum-gateway-protocol)}
   :body (when body (ByteArrayInputStream. (.getBytes ^String (wire/json-str body) StandardCharsets/UTF_8)))})

(defn- call!
  [app method uri client body & [query]]
  (let [[{:keys [operations]}] (contract/match-route uri)
        {:keys [request-schema response-schema] :strs [statuses]} (get operations method)
        response (app (request method uri client body query))
        status (:status response)
        response-schema (or (get-in statuses [(str status) "schema"]) response-schema)
        body-out (some-> (:body response) wire/parse-json)]
    (when (and body request-schema (keyword? request-schema))
      (expect (document/valid? "gateway" (name request-schema) body) (pr-str [method uri :request])))
    (when (and (< status 300) (not= status 204) response-schema)
      (expect (document/valid? "gateway" (name response-schema) body-out) (pr-str [method uri body-out])))
    (when (>= status 400)
      (expect (document/valid? "gateway" "error_response" body-out) (pr-str [method uri body-out])))
    [status body-out]))

(defn- stdio-get [app uri query]
  (let [{:keys [status content]} (stdio/dispatch app {"method" "GET" "route" uri "query" query
                                                     "headers" {"x-vis-client-id" "a"}})]
    [status (when (seq content)
              (wire/parse-json (String. (.decode (Base64/getDecoder) ^String content)
                                        StandardCharsets/UTF_8)))]))

(defn- stream-frame
  [response event on-ready & [decode]]
  (let [text (ByteArrayOutputStream.)
        marker (str "event: " event "\n")
        out (proxy [OutputStream] []
              (write
                ([value] (if (number? value)
                           (.write text (int value))
                           (.write text ^bytes value 0 (alength ^bytes value))))
                ([data offset size] (.write text ^bytes data (int offset) (int size))))
              (flush []
                (let [written (.toString text "UTF-8")]
                  (when (str/includes? written ": ready") (on-ready))
                  (when (or (str/includes? written marker) (str/includes? written ": ping"))
                    (throw (IOException. "end test stream"))))))]
    (expect (= 200 (:status response)))
    (ring/write-body-to-stream (:body response) response out)
    (some-> (second (str/split (.toString text "UTF-8") (re-pattern (java.util.regex.Pattern/quote marker)) 2))
            str/split-lines first (subs 6) ((or decode wire/parse-json)))))

(defn- with-gateway [f]
  (let [store (ps/db-open! :memory)
        dir (.toFile (Files/createTempDirectory "vis-sdk-routes" (make-array FileAttribute 0)))
        root (.getCanonicalPath dir)
        sid (helpers/store-session! store {:channel :api :title "SDK route test"})
        prior @instance/server-state
        now (System/currentTimeMillis)]
    (reset! instance/server-state {:clients {"a" {:name "alpha" :last-seen-at now}
                                             "b" {:name "beta" :last-seen-at now}}})
    (try
      (with-redefs-fn {#'lp/db-info (constantly store)
                       #'lp/env-for (constantly {:session-id sid :workspace {:root root}})
                       (requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                       (constantly (io/file dir "views"))}
        #(f (#'server/app "" []) (str "/v1/sessions/" sid) root))
      (finally
        (reset! instance/server-state prior)
        (ps/db-close! store)
        (doseq [file (reverse (file-seq dir))] (io/delete-file file true))))))

(defdescribe sdk-state-routes
  (it "keeps durable values separate by lease name and rejects a foreign owner"
      (with-gateway
        (fn [app _ _]
          (let [a #(apply call! app %1 %2 "a" %&)
                b #(apply call! app %1 %2 "b" %&)]
            (expect (= 403 (first (b :get "/v1/state/alpha/key" nil))))
            (expect (= [200 {"value" nil}] (a :put "/v1/state/alpha/key" {"value" {"fun-name" 42}})))
            (expect (= [200 {"found" true "value" {"fun-name" 42}}] (a :get "/v1/state/alpha/key" nil)))
            (expect (= [200 {"found" false "value" nil}] (a :get "/v1/state/alpha/null" nil)))
            (expect (= [200 {"value" nil}] (a :put "/v1/state/alpha/null" {"value" nil})))
            (expect (= [200 {"found" true "value" nil}] (a :get "/v1/state/alpha/null" nil)))
            (expect (= [200 {"value" nil}] (a :post "/v1/state/alpha/actions/pop" {"key" "null" "default" 1})))
            (expect (= [200 {"value" {}}] (b :get "/v1/state/beta" nil)))
            (expect (= [200 {"value" nil}] (a :post "/v1/state/alpha/actions/update" {"values" {"next" true}})))
            (let [[status body] (a :get "/v1/state/alpha" nil)]
              (expect (= 200 status))
              (expect (= {"value" {"key" {"fun-name" 42} "next" true}} body))
              (expect (document/valid-json? "gateway" "sdk_state_entries" body)))
            (expect (= [200 {"value" true}] (a :post "/v1/state/alpha/actions/pop" {"key" "next"})))
            (expect (= [200 {"value" nil}] (a :delete "/v1/state/alpha/key" nil)))
            (expect (= [200 {"value" nil}] (a :post "/v1/state/alpha/actions/clear" {})))
            (expect (= [200 {"value" {}}] (a :get "/v1/state/alpha" nil))))))))

(defdescribe sdk-fs-routes
  (it "reads and writes in the workspace and refuses a path outside it"
      (with-gateway
        (fn [app base _]
          (let [fs #(call! app :post (str base "/fs/actions/" %1) "a" %2)]
            (expect (= [200 {"value" true}] (fs "mkdir" {"path" "nested"})))
            (expect (= [200 {"value" 3}] (fs "write" {"path" "nested/file" "data" "abc"})))
            (expect (= [200 {"value" "YWJj"}] (fs "read" {"path" "nested/file"})))
            (expect (= [200 {"value" "abc"}] (fs "read_text" {"path" "nested/file"})))
            (expect (= [200 {"value" ["file"]}] (fs "list" {"path" "nested"})))
            (expect (= [200 {"value" 3}] (fs "copy" {"src" "nested/file" "dst" "copy"})))
            (expect (= [200 {"value" nil}] (fs "move" {"src" "copy" "dst" "moved"})))
            (expect (= 3 (get-in (fs "stat" {"path" "moved"}) [1 "value" "size"])))
            (expect (= [200 {"value" true}] (fs "remove" {"path" "moved"})))
            (expect (= [200 {"value" false}] (fs "exists" {"path" "moved"})))
            (expect (= 403 (first (fs "write" {"path" "../outside" "data" "no"})))))))))

(defdescribe sdk-shell-routes
  (it "runs, waits, tails, types, and stops only the caller's shell generation"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                start (fn [cmd & [stdin]]
                        (call! app :post route "a" (cond-> {"command" cmd "cwd" root} stdin (assoc "stdin" stdin))))
                [status shell] (start "printf sdk-test")
                shell-path (str route "/" (get shell "id"))]
            (expect (= 200 status))
            (let [[status {error "error"}] (call! app :post route "a"
                                                  {"command" "true" "cwd" (str root "/not-found")})]
              (expect (= 400 status))
              (expect (= {"type" "bash-cwd-not-found"
                          "message" "Bash cwd does not exist."
                          "is_public" true}
                         error)))
            (expect (= 404 (first (call! app :get shell-path "b" nil))))
            (expect (some #(= (get shell "id") (get % "id")) (get-in (call! app :get route "a" nil) [1 "bash"])))
            (expect (= "sdk-test" (get-in (call! app :get shell-path "a" nil "wait_ms=5000") [1 "out"])))
            (expect (= "sdk-test" (get-in (call! app :get (str shell-path "/log") "a" nil "start=0") [1 "out"])))
            (let [[status running] (start "read -r line; sleep 10" "tty")
                  running-path (str route "/" (get running "id"))]
              (expect (= 200 status))
              (try (expect (= 200 (first (call! app :post (str running-path "/input") "a" {"text" "hello\n"}))))
                   (finally (expect (= 200 (first (call! app :post (str running-path "/stop") "a" {}))))))))))))

(defdescribe sdk-shell-name-and-tail
  (it "attaches by name and reads the last line without sharing the handle"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                command "printf 'first\\nlast\\n'"
                [created shell] (call! app :post route "a" {"command" command "cwd" root "id" "test-repl"})
                named (str route "/test-repl")
                opaque (str route "/" (get shell "id"))]
            (expect (= 200 created))
            (expect (not= "test-repl" (get shell "id")))
            (expect (= 404 (first (call! app :get named "b" nil))))
            (let [[status result] (call! app :get named "a" nil "wait_ms=5000")]
              (expect (= 200 status))
              (expect (= (get shell "id") (get result "id")))
              (expect (= command (get result "command")))
              (expect (= root (get result "cwd")))
              (expect (integer? (get result "pid"))))
            (let [logs (fn [query] (call! app :get (str opaque "/log") "a" nil query))]
              (expect (= "last\n" (get-in (logs "start=-1") [1 "out"])))
              (let [[status first-page] (logs "start=0&lines=1&max_pages=1")]
                (expect (= 200 status))
                (expect (= "first\n" (get first-page "out")))
                (doseq [count ["all" "2"]]
                  (let [[status result] (logs (str "start=0&lines=1&max_pages=" count))]
                    (expect (= 200 status))
                    (expect (= {"out" "first\nlast\n" "offset" (get first-page "next_offset")
                                "is_eof" true}
                               (select-keys result ["out" "offset" "is_eof"]))))))
              (expect (= 400 (first (logs "start=0&max_pages=0")))))
            (expect (= 403 (first (call! app :post route "a"
                                    {"command" "true" "is_jailed" true "allow_read_write" [root]})))))))))

(defdescribe sdk-shell-host-write-paths
  (it "accepts a scratch directory only for the extension's authenticated session"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                sid (last (str/split base #"/"))
                {scratch :path release! :release!} (paths/claim-session-scratch! (parse-uuid sid) nil)
                host #(app (assoc % :vis.host/exchange true :vis.host/owner "language"
                                    :vis.host/session sid))]
            (try
              (with-redefs [lp/env-for (constantly {:session-id (parse-uuid sid) :workspace/root root
                                                   :session/scratch scratch})]
                (expect (= 403 (first (call! host :post route "a"
                                        {"command" "true" "is_jailed" true "allow_read_write" [root]}))))
                (let [[status shell] (call! host :post route "a"
                                       {"command" "printf ready > \"$TEST_SCRATCH/ready\"" "cwd" root
                                        "env" {"TEST_SCRATCH" scratch}
                                        "is_jailed" true "allow_read_write" [scratch]})]
                  (expect (= 200 status) (pr-str shell))
                  (expect (= 0 (get-in (call! host :get (str route "/" (get shell "id"))
                                          "a" nil "wait_ms=5000") [1 "exit"])))
                  (expect (= "ready" (slurp (io/file scratch "ready"))))))
              (finally (release!))))))))

(defdescribe sdk-shell-worker-write-paths
  (it "gives a package shell access only to its own worker scratch"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                sid (last (str/split base #"/"))
                scratch (doto (io/file root "worker" "scratch") .mkdirs)
                path (.getCanonicalPath scratch)
                host #(app (assoc % :vis.host/exchange true :vis.host/owner "language"
                                    :vis.host/session sid :vis.host/worker-scratch path))
                opts {"command" "printf ready > ready" "cwd" path
                      "is_jailed" true "allow_read_write" [path]}]
            (expect (= 403 (first (call! app :post route "a" opts))))
            (expect (= 403 (first (call! host :post route "a"
                                        (assoc opts "allow_read_write" [(.getParent scratch)])))))
            (let [[status shell] (call! host :post route "a" opts)]
              (expect (= 200 status) (pr-str shell))
              (expect (= 0 (get-in (call! host :get (str route "/" (get shell "id"))
                                      "a" nil "wait_ms=5000") [1 "exit"]))))
            (expect (= "ready" (slurp (io/file scratch "ready")))))))))

(defdescribe sdk-shell-deadline
  (it "stops a running shell at its deadline without waiting for the caller"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                [created shell] (call! app :post route "a" {"command" "sleep 2; printf late"
                                                           "cwd" root "timeout" 0.1})
                path (str route "/" (get shell "id"))]
            (expect (= 200 created))
            (let [[status result] (call! app :get path "a" nil "wait_ms=5000")]
              (expect (= 200 status))
              (expect (= "stopped" (get result "status")))
              (expect (true? (get result "timed_out")))
              (expect (= 0.1 (get result "timeout_secs")))
              (expect (not (str/includes? (get result "out" "") "late")))))))))

(defdescribe sdk-live-routes
  (it "retains one router operation for each operation in the SDK table"
      (let [sdk (some-> (io/resource "vis-contract/schema/sdk.json") slurp wire/parse-json)
            routes (into #{} (for [[path methods] (reitit/routes (#'server/router "" []))
                                  [method data] methods :when (:handler data)]
                              (str (str/upper-case (name method)) " " path)))]
        (when sdk
          (doseq [row (get-in sdk ["x-vis-sdk" "operations"])
                  route (cons (get row "route") (get row "related_routes"))
                  :when route]
            (expect (contains? routes route) route)))))
  (it "rejects a named HTTP lease without a token even on a local gateway"
      (with-gateway
        (fn [app _ _]
          (expect (= 403 (first (call! app :post "/v1/clients" nil {"name" "alpha"})))))))
  (it "accepts a notification and gives no value for an unknown secret handle"
      (with-gateway
        (fn [app _ _]
          (expect (= [200 {}] (call! app :post "/v1/notifications" "a" {"text" "ready" "level" "info"})))
          (expect (= [200 {"value" nil}] (call! app :post "/v1/secrets/not-a-handle/reveal" "a" {})))
          (expect (= [200 {"value" false}] (call! app :delete "/v1/secrets/not-a-handle/cache" "a" nil)))))))

(defdescribe sdk-signal-route
  (it "delivers only the matching subscription's signal through the SSE route"
      (with-gateway
        (fn [app base _]
          (let [sid (last (str/split base #"/"))
                response (app (request :get "/v1/events" "a" nil (str "topic=sdk.*&scope=session&session=" sid)))
                signal (stream-frame
                         response "signal"
                         (fn []
                           (let [publish (fn [client topic]
                                           (call! app :post "/v1/events" client
                                                  {"topic" topic "scope" "session" "session" sid
                                                   "data" {"count" 7}}))]
                             (expect (= [200 {"delivered" 0}] (publish "a" "other.topic")))
                             (expect (= [200 {"delivered" 0}] (publish "b" "sdk.test")))
                             (expect (= [200 {"delivered" 1}] (publish "a" "sdk.test"))))))]
            (expect (document/valid? "gateway" "bus_signal" signal))
            (expect (= {"count" 7} (get signal "data"))))))))

(defdescribe sdk-signal-order
  (it "keeps the order of published object keys over SSE and stdio"
      (with-gateway
        (fn [app _ _]
          (let [keys-json (str "{" (str/join "," (map #(str "\"k" % "\":" %) (range 10))) "}")
                payload (str "{\"topic\":\"sdk.ordered\",\"scope\":\"global\",\"data\":" keys-json "}")
                response (app (request :get "/v1/events" "a" nil "topic=sdk.ordered&scope=global"))
                raw (stream-frame response "signal"
                                  #(let [body (ByteArrayInputStream. (.getBytes payload StandardCharsets/UTF_8))]
                                     (expect (= 200 (:status (app (assoc (request :post "/v1/events" "a" nil nil)
                                                                       :body body))))))
                                  identity)]
            (expect (str/includes? raw keys-json) raw)
            (let [[status receipt] (call! app :post "/v1/events/subscriptions" "a"
                                          {"topic" "sdk.ordered" "scope" "global"})
                  route (str "/v1/events/subscriptions/" (get receipt "subscription_id"))
                  dispatch (fn [method uri extra]
                             (stdio/dispatch app (merge {"method" method "route" uri
                                                         "headers" {"x-vis-client-id" "a"}}
                                                        extra)))]
              (expect (= 201 status))
              (try
                (expect (= 200 (:status (dispatch "POST" "/v1/events" {"body_json" payload}))))
                (let [{:keys [status content]} (dispatch "GET" route {"query" "wait_ms=2000"})
                      body (String. (.decode (Base64/getDecoder) ^String content) StandardCharsets/UTF_8)]
                  (expect (= 200 status))
                  (expect (str/includes? body keys-json) body))
                (finally (call! app :delete route "a" nil)))))))))

(defdescribe sdk-input-route
  (it "returns the answer of the existing operator action and allows its owner to cancel"
      (with-gateway
        (fn [app base _]
          (gateway-view/install!)
          (try
            (let [route (str base "/views/input")
                  make-form #(call! app :post route "a" {"title" "Name" "timeout_ms" 5000
                                                         "nodes" [{"id" "name" "name" "name" "type" "plaintext" "label" "Name"
                                                                   "is_required" true}]})
                  [status created] (make-form)
                  id (get created "request_id")
                  form (str route "/" id)]
              (expect (= 201 status))
              (expect (= [200 {"answer" nil}] (call! app :get form "a" nil)))
              (expect (= 404 (first (call! app :get form "b" nil))))
              (let [[status answer] (call! app :post (str base "/views/" id "/actions") "a"
                                           {"action" "submit" "values" {"name" "Robin"}})]
                (expect (= 200 status))
                (expect (true? (get answer "is_accepted"))))
              (let [[status result] (call! app :get form "a" nil "wait_ms=50")]
                (expect (= 200 status))
                (expect (= "Robin" (get-in result ["answer" "values" "name"]))))
              (let [cancel (str route "/" (get (second (make-form)) "request_id"))]
                (expect (= 404 (first (call! app :delete cancel "b" nil))))
                (expect (= [200 {}] (call! app :delete cancel "a" nil)))
                (expect (= "interrupted" (get-in (call! app :get cancel "a" nil) [1 "answer" "reason"])))))
            (finally (gateway-view/uninstall!)))))))

(defdescribe sdk-producer-routes
  (it "lets a lease open, patch, observe operator actions, and close its own session and global views"
      (with-gateway
        (fn [app base _]
          (doseq [[root open-status action-root] [[(str base "/views/live") 200 (str base "/views")]
                                                 ["/v1/apps" 201 "/v1/apps"]]]
            (let [nodes [{"id" "go" "type" "button" "label" "Go" "action" "activate" "is_disabled" false}]
                  [status opened] (call! app :post root "a" {"title" "SDK view" "nodes" nodes})
                  id (get opened "view_id")
                  route (str root "/" id)]
              (expect (= open-status status))
              (try
                (expect (= 404 (first (call! app :patch route "b" {"nodes" nodes}))))
                (let [[status patched] (call! app :patch route "a" {"nodes" [(assoc (first nodes) "label" "Run")]})]
                  (expect (= 200 status))
                  (expect (true? (get patched "is_open"))))
                (expect (= "Run" (get-in (call! app :get route "a" nil) [1 "view" "nodes" 0 "label"])))
                (let [ops [{"op" "set" "node_id" "go" "label" "Again"}]]
                  (expect (= 400 (:status (app (request :patch route "a" {"nodes" nodes "ops" ops} nil)))))
                  (expect (= 200 (first (call! app :patch route "a" {"ops" ops}))))
                  (expect (= "Again" (get-in (call! app :get (str route "/state") "a" nil)
                                              [1 "view" "nodes" 0 "label"]))))
                (let [[status answer] (call! app :post (str action-root "/" id "/actions") "a"
                                             {"action" "activate" "node_id" "go"})]
                  (expect (= 200 status))
                  (expect (true? (get answer "is_accepted"))))
                (expect (= 400 (:status (app (request :get (str route "/events") "a" nil "after=bad")))))
                (let [events-route (str route "/events")
                      [status page] (call! app :get events-route "a" nil "after=0&wait_ms=10")
                      event (stream-frame (app (assoc-in (request :get events-route "a" nil "after=0")
                                                        [:headers "accept"] "text/event-stream"))
                                          "view.event" (constantly nil))]
                  (expect (= 200 status))
                  (expect (= [event] (get page "events")))
                  (expect (= [status page] (stdio-get app events-route "after=0")))
                  (expect (= "activate" (get event "type")))
                  (expect (= "go" (get event "node_id")))
                  (let [[status drained] (call! app :get events-route "a" nil (str "after=" (get page "cursor")))]
                    (expect (= [200 [] (get page "cursor") true]
                               [status (get drained "events") (get drained "cursor") (get drained "is_open")]))))
                (let [close (str route "/close")
                      [status closed] (call! app :post close "a" {"summary" "Finished"})]
                  (expect (= 200 status))
                  (expect (false? (get closed "is_open")))
                  (expect (= "Finished" (get-in closed ["result" "summary"])))
                  (expect (= closed (second (call! app :post close "a" {"summary" "Different"}))))
                  (expect (= 404 (first (call! app :get (str route "/state") "b" nil)))))
                (finally
                  (call! app :delete route "a" nil)))))))))

(defdescribe sdk-client-extension-errors
  (it "displays the known manifest field without the private declaration value"
      (with-gateway
        (fn [app base _]
          (with-redefs [lp/register-client-extensions!
                        (fn [sid owner body live?] (client/register! sid owner body live? nil))]
            (let [response (app (request :put (str base "/client-extensions") "a"
                                         {"extensions" [{"env" "private declaration value"}]} nil))
                  body (wire/parse-json (:body response))]
              (expect (= 400 (:status response)))
              (expect (document/valid-json? "gateway" "error_response" body))
              (expect (= {"type" "invalid_client_extension"
                          "manifest_field" "env"
                          "message" "A client extension cannot declare env."
                          "is_public" true}
                         (get body "error")))))))))

(defdescribe sdk-producer-errors
  (it "reports field paths at view open and in public patch refusals"
      (with-gateway
        (fn [app base _]
          (let [root (str base "/views/live")
                bad [[{"id" "bad" "type" "canvas" "flow" "back" "cards" []} "/flow"]
                     [{"id" "bad" "type" "table" "columns" [{"id" "a"}] "rows" []} "/columns/0"]
                     [{"id" "bad" "type" "timeline"
                       "lanes" [{"id" "a" "label" "A" "start" 9 "end" 3}]} "/lanes/0"]]]
            ;; Like the SDK's outside host, the engine opens with an error card.
            (doseq [[node path] bad]
              (let [[status opened] (call! app :post root "a" {"title" "Cards" "nodes" [node]})
                    route (str root "/" (get opened "view_id"))]
                (try
                  (expect (= 200 status))
                  (let [card (get-in opened ["view" "nodes" 0])]
                    (expect (= "status" (get card "type")))
                    (expect (str/includes? (get card "text") path)))
                  (finally (call! app :delete route "a" nil)))))
            (let [[status opened] (call! app :post root "a"
                                         {"title" "Patches" "nodes" [{"id" "board" "type" "canvas" "cards" []}]})
                  route (str root "/" (get opened "view_id"))]
              (try
                (expect (= 200 status))
                (doseq [[node path] bad]
                  (let [[status {error "error"}] (call! app :patch route "a"
                                                        {"ops" [{"op" "add-node" "node_spec" node}]})]
                    (expect (= 400 status))
                    (expect (true? (get error "is_public")))
                    (expect (str/includes? (get error "message") path))))
                (let [response (app (request :patch route "a" {"ops" [{"op" "set" "node_id" "board" "flow" "back"}]} nil))
                      {error "error" :as body} (wire/parse-json (:body response))]
                  (expect (= 400 (:status response)))
                  (expect (document/valid-json? "gateway" "error_response" body))
                  (expect (true? (get error "is_public")))
                  (expect (str/includes? (get error "message") "/ops/0/flow")))
                (expect (= "board" (get-in (call! app :get (str route "/state") "a" nil)
                                           [1 "view" "nodes" 0 "id"])))
                (finally (call! app :delete route "a" nil)))))))))

(defdescribe sdk-producer-watch
  (it "returns the first transition and lets only the view owner cancel a watch"
      (with-gateway
        (fn [app base _]
          (doseq [root [(str base "/views/live") "/v1/apps"]]
            (let [nodes [{"id" "status" "type" "status" "text" "Ready"}]
                  [_ opened] (call! app :post root "a" {"title" "Watch" "nodes" nodes})
                  route (str root "/" (get opened "view_id"))
                  bind-watch (fn [seq]
                               (let [[status body] (call! app :post (str route "/watch") "a"
                                                           {"after" 0 "after_seq" seq})]
                                 (expect (= 200 status))
                                 (expect (string? (get body "watch_id")))
                                 (str route "/watch/" (get body "watch_id"))))]
              (try
                (let [path (bind-watch (get-in opened ["view" "seq"]))]
                  (expect (= [200 {}] (call! app :get path "a" nil)))
                  (expect (= 404 (first (call! app :delete path "b" nil))))
                  (expect (= [200 {"readiness" "cancelled"}] (call! app :delete path "a" nil))))
                (let [changed-path (bind-watch (get-in opened ["view" "seq"]))
                      [status patched] (call! app :patch route "a" {"nodes" [(assoc (first nodes) "text" "Changed")]})
                      closed-path (bind-watch (get patched "seq"))
                      [close-status closed] (call! app :post (str route "/close") "a" {"summary" "Finished"})]
                  (expect (= [200 200] [status close-status]))
                  (expect (= [200 {"readiness" "changed"}] (call! app :get changed-path "a" nil)))
                  (expect (= [200 {"readiness" "closed" "result" (get closed "result")}]
                             (call! app :get closed-path "a" nil))))
                (finally (call! app :delete route "a" nil)))))))))

(defdescribe sdk-producer-validation
  (it "lets the owner judge private input, answer a submission, and archive the app"
      (with-gateway
        (fn [app base _]
          (doseq [[root action-root open-status] [[(str base "/views/live") (str base "/views") 200]
                                                 ["/v1/apps" "/v1/apps" 201]]]
            (let [[status opened] (call! app :post root "a"
                                        {"title" "Ports" "placement" "attachment" "validators" ["port"]
                                         "nodes" [{"id" "port" "type" "plaintext" "label" "Port"}
                                                  {"id" "send" "type" "button" "label" "Send" "action" "submit"}
                                                  {"id" "general" "type" "thread" "messages" []}]})
                  id (get opened "view_id")
                  route (str root "/" id)
                  events (str route "/events")
                  verdict (str route "/validated")
                  submit! (fn [port key]
                            (future (call! app :post (str action-root "/" id "/actions") "a"
                                           {"action" "submit" "node_id" "send" "values" {"port" port}
                                            "idempotency_key" key})))
                  validation! (fn [after]
                                (let [[status page] (call! app :get events "a" nil
                                                           (str "after=" after "&wait_ms=2000&include_validations=true"))
                                      event (first (get page "events"))]
                                  (expect (= [200 "validate"] [status (get event "type")]))
                                  [event (get page "cursor")]))]
              (expect (= open-status status))
              (try
                (let [submit (submit! "abc" "invalid-port")
                      [event cursor] (validation! 0)
                      answer {"request_id" (get event "request_id") "errors" {"port" "Use digits"}}]
                  (expect (= {"port" "abc"} (get event "values")))
                  (expect (= [] (get (second (call! app :get events "a" nil "after=0")) "events")))
                  (expect (= 404 (first (call! app :post verdict "b" answer))))
                  (expect (= [200 true] ((juxt first #(get-in % [1 "is_accepted"]))
                                         (call! app :post verdict "a" answer))))
                  (expect (= {"port" "Use digits"} (get (second (deref submit 3000 nil)) "errors")))
                  (let [submit (submit! "80" "valid-port")
                        [event _] (validation! cursor)
                        _ (expect (= 200 (first (call! app :post verdict "a" {"request_id" (get event "request_id")
                                                                             "errors" {}}))))
                        [status accepted] (deref submit 3000 nil)
                        submission-id (get-in accepted ["submission" "id"])]
                    (expect (= [200 true] [status (get accepted "is_accepted")]))
                    (let [[status answer] (call! app :post (str route "/submission") "a"
                                                 {"submission_id" submission-id "status" "delivered"})]
                      (expect (= [200 "delivered"] [status (get-in answer ["submission" "status"])])))
                    (let [[status answer] (call! app :post (str route "/reply") "a"
                                                 {"node_id" "general" "body" "Accepted." "submission_id" submission-id})]
                      (expect (= 200 status))
                      (expect (string? (get answer "message_id"))))
                    (let [[status archived] (call! app :post (str route "/archive") "a" nil)]
                      (expect (= [200 false true] [status (get archived "is_open") (get archived "is_archived")])))))
                (finally (call! app :delete route "a" nil)))))))))

(defdescribe sdk-pull-subscription-routes
  (it "keeps ordered signals between polls and ends the subscription with its lease"
      (with-gateway
        (fn [app base _]
          (let [sid (last (str/split base #"/"))
                [status receipt] (call! app :post "/v1/events/subscriptions" "a"
                                        {"topic" "sample.*" "scope" "session" "session_id" sid})
                route (str "/v1/events/subscriptions/" (get receipt "subscription_id"))
                publish #(call! app :post "/v1/events" "a"
                                {"topic" "sample.count" "scope" "session" "session" sid "data" %})]
            (expect (= 201 status))
            (try
              (expect (= 404 (first (call! app :get route "b" nil))))
              (expect (= [200 {"events" [] "dropped" 0}] (stdio-get app route nil)))
              (expect (= [200 {"delivered" 1}] (publish 1)))
              (expect (= [200 {"delivered" 1}] (publish 2)))
              (let [[status page] (call! app :get route "a" nil "wait_ms=2000")
                    batches (loop [events (get page "events")]
                              (if (>= (count events) 2) events
                                  (let [[_ next] (call! app :get route "a" nil "wait_ms=2000")]
                                    (if (seq (get next "events")) (recur (into events (get next "events"))) events))))]
                (expect (= 200 status))
                (expect (= [1 2] (mapv #(get % "data") batches))))
              (expect (= [200 {}] (call! app :delete route "a" nil)))
              (expect (= 404 (first (call! app :get route "a" nil))))
              (let [[status receipt] (call! app :post "/v1/events/subscriptions" "a" {"topic" "sample.*"})
                    retained (str "/v1/events/subscriptions/" (get receipt "subscription_id"))
                    lease (get-in @instance/server-state [:clients "a"])]
                (expect (= 201 status))
                (with-redefs-fn {#'server/ensure-idle-reaper! (constantly nil)}
                  #(expect (= 200 (first (call! app :delete "/v1/clients/a" "a" nil)))))
                (swap! instance/server-state assoc-in [:clients "a"] lease)
                (expect (= 404 (first (call! app :get retained "a" nil)))))
              (finally (call! app :delete route "a" nil))))))))

(def ^:private lookup-declaration
  (let [tool {"name" "lookup" "tag" "observation" "hidden" false "doc" "Return a file."
          "params" [] "varargs" true
          "contract" {"version" 1 "name" "lookup" "tag" "observation"
                      "description" "Return a file." "signature" "(*args, **kwargs)"
                      "parameters" [] "returns" {"kind" "any" "name" "Any"}}
          "activity" {"presenter" "observation" "label" "Read file" "show_start" false}}]
    {"extensions" [{"name" "application" "description" "Application tools"
                                 "alias" "app" "version" "1" "kind" "python"
                                 "prompt" "Use application data." "symbols" [tool]}]}))

(defdescribe sdk-client-call-attachments
  (it "publishes the call's staged attachment once and rejects uploads from another session"
      (with-gateway
        (fn [app base _]
          (let [sid (parse-uuid (last (str/split base #"/")))
                other (random-uuid)
                calls (str base "/client-calls")
                bytes (.getBytes "tool artifact" StandardCharsets/UTF_8)
                upload (fn [root]
                         (let [response (app (-> (request :post (str root "/attachments") "a" nil
                                                         "filename=tool.txt&media_type=text%2Fplain")
                                                 (assoc-in [:headers "content-type"] "application/octet-stream")
                                                 (assoc :body (ByteArrayInputStream. bytes))))]
                           (expect (= 201 (:status response)))
                           (get (wire/parse-json (:body response)) "upload_id")))
                entries (client/register! sid "a" lookup-declaration (constantly true) {:extensions (atom [])})
                invoke (:ext.symbol/fn (first (extension/ext-symbols (first entries))))
                artifacts (atom [])]
            (with-redefs [state/soul (constantly {})]
              (try
                (let [local (upload base)
                      foreign (upload (str "/v1/sessions/" other))
                      work (future (binding [capture/*attachment-sink* artifacts]
                                     (invoke)))
                      id (loop [attempt 0]
                           (or (get-in (client/pending sid "a") [:calls 0 :id])
                               (when (< attempt 200)
                                 (Thread/sleep 5)
                                 (recur (inc attempt)))))
                      route (str calls "/" id "/result")
                      payload {"status" "success" "result" "ready" "attachments" [local]}]
                  (expect (some? id))
                  (expect (= 404 (first (call! app :post route "a" (assoc payload "attachments" [foreign])))))
                  (expect (= [200 {}] (call! app :post route "a" payload)))
                  (expect (= "ready" (:result (deref work 2000 nil))))
                  (expect (= [200 {}] (call! app :post route "a" payload)))
                  (expect (= [{:filename "tool.txt" :media-type "text/plain" :kind "file"
                                :base64 (.encodeToString (Base64/getEncoder) bytes)}]
                             (mapv #(select-keys % [:filename :media-type :kind :base64]) @artifacts))))
                (finally (client/detach! sid)))))))))

(defdescribe sdk-shell-wait-end
  (it "answers the current state when the host call that waits is interrupted"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                [_ shell] (call! app :post route "a" {"command" "sleep 10" "cwd" root})
                path (str route "/" (get shell "id"))
                waiter (promise)
                read (future (deliver waiter (Thread/currentThread))
                             (let [response (app (request :get path "a" nil "wait_ms=10000"))]
                               [(:status response) (wire/parse-json (:body response)) (Thread/interrupted)]))]
            (try
              (Thread/sleep 300)
              (.interrupt ^Thread @waiter)
              (let [[status body interrupted?] (deref read 5000 nil)]
                (expect (= 200 status) (pr-str body))
                (expect (= "running" (get body "status")))
                (expect (true? interrupted?)))
              (finally (call! app :post (str path "/stop") "a" {})))))))
  (it "answers not found when a sweep removes the Task during the wait"
      (with-gateway
        (fn [app base root]
          (let [route (str base "/bash")
                sid (last (str/split base #"/"))
                [_ shell] (call! app :post route "a" {"command" "sleep 10" "cwd" root})
                read (future (call! app :get (str route "/" (get shell "id")) "a" nil "wait_ms=10000"))]
            (Thread/sleep 300)
            (task/sweep! (parse-uuid sid) :worker-death)
            (let [[status body] (deref read 5000 nil)]
              (expect (= 404 status) (pr-str body))
              (expect (= "bash-not-found" (get-in body ["error" "type"])))))))))

(defdescribe sdk-owner-turn-wait
  (it "wakes on a pending call and settlement and requires the live owner"
      (with-gateway
        (fn [app base _]
          (let [sid (parse-uuid (last (str/split base #"/")))
                route (str base "/turns/one")
                calls (str base "/client-calls")
                query "owner_wait_ms=2000"
                row {"turn_id" "one" "session_id" (str sid) "status" "running"
                     "request_kind" "message" "created_at" 0}
                turn (atom row)
                sink (atom nil)
                listening (atom (promise))
                entries (client/register! sid "a" lookup-declaration (constantly true)
                                          {:extensions (atom [])})
                invoke (:ext.symbol/fn (first (extension/ext-symbols (first entries))))]
            (with-redefs [state/soul (constantly {})
                          state/get-turn (fn [_ _] @turn)
                          state/current-seq (constantly 6)
                          state/subscribe-live! (fn [_ _ notify]
                                             (reset! sink notify)
                                             (deliver @listening true))
                          state/unsubscribe! (fn [_ _] (reset! sink nil))]
              (try
                (expect (= 403 (first (call! app :get route "missing" nil query))))
                (expect (= 403 (first (call! app :get route "b" nil query))))
                (expect (= 400 (first (call! app :get route "a" nil "owner_wait_ms=-1"))))
                (expect (= [204 nil] (call! app :get route "a" nil "owner_wait_ms=5")))
                (expect (nil? @sink))
                (reset! listening (promise))
                (let [pending (future (call! app :get route "a" nil query))
                      _ (expect (true? (deref @listening 1000 false)))
                      work (future (invoke))
                      [status result] (deref pending 1000 nil)
                      id (get-in result ["calls" 0 "id"])]
                  (expect (= [202 nil] [status (get result "error")]))
                  (expect (= "lookup" (get-in result ["calls" 0 "name"])))
                  (expect (= [202 result] (call! app :get route "a" nil query)))
                  (expect (= [200 {}] (call! app :post (str calls "/" id "/result") "a"
                                             {"status" "success" "result" "ready"})))
                  (expect (= "ready" (:result (deref work 1000 nil)))))
                (reset! listening (promise))
                (let [settled (future (call! app :get route "a" nil query))]
                  (expect (true? (deref @listening 1000 false)))
                  (swap! turn assoc "status" "completed")
                  (@sink {"type" "turn.completed" "turn_id" "one" "seq" 7})
                  (expect (= [200 @turn] (deref settled 1000 nil)))
                  (expect (nil? @sink)))
                (finally (client/detach! sid)))))))))
