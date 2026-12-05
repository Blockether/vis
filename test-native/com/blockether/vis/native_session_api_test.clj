(ns com.blockether.vis.native-session-api-test
  "Phase 8 of #405 in the linked gateway image: extension calls into `vis.council`, the host
   refusals and a snapshot round trip across a gateway restart."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.native-binary-test :as binary]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io File]
           [java.lang ProcessHandle]
           [java.net InetSocketAddress ServerSocket URLEncoder]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.util.concurrent TimeUnit TimeoutException]))

(def ^:private parent-code
  "E3 spawns one child twice with the same input; E7 spawns from a thread of the extension."
  (str "first = await e2e.spawn('child-' + 'e3', repeat=2)\n"
       "second = await e2e.run_child('child-' + 'e12', first['ids'][0])\n"
       "refused = await e2e.thread_spawn('child-' + 'e7')\n"
       "print('E3', len(set(first['ids'])), first['child_count'])\n"
       "print('E12', second['child_count'], second['statuses'])\n"
       "print('E7', refused['refused'], refused['code'], refused['child_count'])\n"))

(def ^:private child-code
  "A child answers each Council request of its parent before its turn can end."
  (str "for item in session['council']['pending_replies']:\n"
       "    await council.publish('sub-answer', "
       "reply_to=item['entry_id'])\n" "print('child-replied')\n"))

(def ^:private probe-code
  "E8: a model block has no host door, so both session calls fail before any write."
  (str "from blockether import vis\n"
       "def probe(call):\n" "    try:\n"
       "        call()\n" "    except Exception as error:\n"
       "        return type(error).__name__\n" "    return 'allowed'\n"
       "print('E8', probe(lambda: vis.Session.create()), "
       "probe(vis.Session.list))\n"))

(defn- tool-result?
  [{:strs [role content]}]
  (or (= "tool" role)
      (and (= "user" role) (string? content) (boolean (re-find #"^# t\d+/i\d+\n" content)))))

(defn- reply
  "The scripted model. A tool result ends the turn; otherwise the last request picks the step."
  [body]
  (let [messages
        (get (json/read-json body) "messages")

        last-message
        (peek (vec messages))

        request
        (str (get last-message "content"))

        ;; The Council ping of a child's task follows the task and omits its text.
        asked-text
        (str/join "\n"
                  (for [message
                        messages

                        :when (and (= "user" (get message "role")) (not (tool-result? message)))]

                    (str (get message "content"))))

        stream?
        (str/includes? (str/replace body " " "") "\"stream\":true")

        text
        (fn [answer]
          ((if stream? @#'binary/stream-body @#'binary/whole-body) answer))]

    (cond (tool-result? last-message) (text "block-done")
          (str/includes? request "e2e-follow-up") (text "follow-up-done")
          (re-find #"child-e\d+" asked-text) (#'binary/python-tool-body child-code 3 stream?)
          (str/includes? request "e2e-parent") (#'binary/python-tool-body parent-code 1 stream?)
          (str/includes? request "e2e-probe") (#'binary/python-tool-body probe-code 2 stream?)
          :else (text "idle"))))

(defn- start-provider!
  "An OpenAI-dialect stub that answers from the request body and records each inference body."
  [respond]
  (let [asked
        (atom [])

        server
        (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]

    (.createContext server
                    "/"
                    (reify
                      HttpHandler
                        (handle [_ exchange]
                          (let [^HttpExchange exchange
                                exchange

                                body
                                (slurp (.getRequestBody exchange))

                                catalog?
                                (and (= "GET" (.getRequestMethod exchange))
                                     (str/ends-with? (.getPath (.getRequestURI exchange))
                                                     "/models"))

                                payload
                                (.getBytes ^String (if catalog? "{\"data\":[]}" (respond body))
                                           StandardCharsets/UTF_8)]

                            (when-not catalog? (swap! asked conj body))
                            (.add (.getResponseHeaders exchange)
                                  "Content-Type"
                                  (if (str/includes? (str/replace body " " "") "\"stream\":true")
                                    "text/event-stream"
                                    "application/json"))
                            (.sendResponseHeaders exchange 200 (alength payload))
                            (with-open [out (.getResponseBody exchange)]
                              (.write out payload))))))
    (.setExecutor server nil)
    (.start server)
    {:server server :asked asked :port (.getPort (.getAddress server))}))

(defn- request-json!
  [method path opts]
  (let [{:keys [status body]} (gateway-client/request! method path opts)]
    (when-not (<= 200 status 299)
      (throw (ex-info "Owned gateway request failed" {:status status :path path :body body})))
    (json/read-json body)))

(defn- await-value!
  "Call `f` every 100 ms until it returns a truthy value. Throw `message` after 240 s."
  [message f]
  (let [deadline (+ (System/nanoTime) 240000000000)]
    (loop []

      (or (f)
          (if (< (System/nanoTime) deadline)
            (do (Thread/sleep 100) (recur))
            (throw (ex-info message {})))))))

(defn- await-ready!
  [^Process process]
  (await-value!
    "Owned native gateway did not become ready"
    #(or (try (= 200 (:status (gateway-client/request! :get "/readyz" {:timeout-ms 1000})))
              (catch Exception _ false))
         (when-not (.isAlive process) (throw (ex-info "Owned native gateway exited" {}))))))

(defn- start-gateway!
  [^File bin ^File dir port & [wrapper?]]
  (let [^java.util.List argv
        (into (if wrapper?
                [(.getAbsolutePath bin)]
                [(.getAbsolutePath bin) (str "-Duser.home=" (.getAbsolutePath dir))
                 (str "-Djava.io.tmpdir=" (.getAbsolutePath dir))])
              ["gateway" "start" "--host" "127.0.0.1" "--port" (str port)
               "--db" (.getAbsolutePath (io/file dir "sessions"))])

        pb
        (doto (ProcessBuilder. argv)
          (.directory dir)
          (.redirectErrorStream true)
          (.redirectOutput (java.lang.ProcessBuilder$Redirect/appendTo (io/file dir
                                                                                "gateway.log"))))

        environment
        (.environment pb)]

    (if wrapper?
      (.remove environment "VIS_PYTHON_NATIVE_PATH")
      (.putAll environment (#'binary/native-environment)))
    (when wrapper?
      (.put environment "HOME" (.getAbsolutePath dir))
      (.put environment "VIS_HOME" (.getAbsolutePath (io/file dir ".vis")))
      (.put environment "TMPDIR" (.getAbsolutePath dir))
      (.put environment "VIS_WEB_DIR" (.getAbsolutePath (io/file dir "web"))))
    (doseq [key ["VIS_GATEWAY_URL" "VIS_GATEWAY_TOKEN" "VIS_GATEWAY_MANAGED"]]
      (.remove environment key))
    (.start pb)))

(defn- stop-gateway!
  [^Process process]
  (let [children (with-open [descendants (.descendants (.toHandle process))]
                   (.toList descendants))]
    (.destroy process)
    (when-not (.waitFor process 30 TimeUnit/SECONDS) (#'binary/kill-tree! process))
    ;; An early stop can leave a worker behind after its gateway exits.
    (doseq [^ProcessHandle child children
            :when (.isAlive child)]

      (.destroyForcibly child)
      (try (.get (.onExit child) 10 TimeUnit/SECONDS)
           (catch TimeoutException e
             (throw (ex-info "Owned native gateway worker did not stop" {:pid (.pid child)} e)))))))

(defn- run-turn!
  "Submit `text` to `sid`, wait for a terminal status and return the turn record."
  [sid text]
  (let [turns
        (str "/v1/sessions/" sid "/turns")

        tid
        (get (request-json!
               :post
               turns
               {:body
                {:request text :provider "stub-local" :model "stub-model" :idempotency_key text}})
             "turn_id")]

    (await-value!
      (str "Owned native turn did not finish: " tid)
      #(let [record (request-json! :get (str turns "/" tid) {})] (when (contains?
                                                                         #{"completed" "failed"
                                                                           "cancelled" "suspended"}
                                                                         (get record "status"))
                                                                   record)))))

(defn- tool-output
  "The tool results that the stub received, joined, so a marker line can be matched."
  [asked]
  (str/join "\n"
            (for [body
                  @asked

                  message
                  (get (json/read-json body) "messages")

                  :when (tool-result? message)]

              (str (get message "content")))))

(defn- session-ids
  []
  (set (map #(get % "id") (get (request-json! :get "/v1/sessions" {}) "sessions"))))

(defn- children
  "Session ids of the managed children of `sid`."
  [sid]
  (into #{}
        (comp (mapcat #(get % "agents")) (map #(get % "session_id")))
        (get (request-json! :get (str "/v1/sessions/" sid "/transcript") {}) "turns")))

(defn- install-fixtures!
  [^File dir]
  (let [extensions (doto (io/file dir ".vis" "extensions") .mkdirs)]
    (doseq [name ["e2e_sessions.py" "e2e_other.py"]]
      (io/copy (io/file "test-native/com/blockether/vis/fixtures" name)
               (io/file extensions name)))))

(defn- release-launcher
  ^File []
  (.getCanonicalFile (io/file (or (System/getenv "VIS_NATIVE_RELEASE_BUNDLE") "target/release-bundle")
                             "vis-agent")))

(defdescribe
  native-package-session-test
  (when (or (.canExecute (release-launcher)) (runtime-fixture/required?))
    (it
      "runs a jailed package block through the native gateway"
      (expect (runtime-fixture/pinned-id)
              "Stage runtime fixtures before the native session test.")
      (let [bin (release-launcher)
            ^File dir (#'binary/temp-dir "vis-native-package-")
            allowed (io/file dir "open.txt")
            denied (io/file dir "closed.txt")
            descriptor (runtime-fixture/pinned-descriptor)
            id (get descriptor "id")
            tool (get-in descriptor ["session" "tool" "name"])
            read-source (fn [^File file]
                          (runtime-fixture/source-text "session/denied-read.txt"
                                                       {"form-1" (pr-str (.getCanonicalPath file))}))
            code (str (read-source allowed) "\n" (read-source denied))
            respond (fn [body]
                      (let [request (json/read-json body)
                            stream? (true? (get request "stream"))]
                        (if (some tool-result? (get request "messages"))
                          ((if stream? @#'binary/stream-body @#'binary/whole-body) "Done")
                          (#'binary/tool-body tool code 1 stream?))))
            {:keys [server asked port]} (start-provider! respond)
            gateway-port (with-open [socket (ServerSocket. 0)] (.getLocalPort socket))
            process (atom nil)]
        (try
          (expect (.canExecute bin) "Stage a release bundle before the native session test.")
          (spit allowed "native-package-open-text")
          (spit denied "native-package-closed-text")
          (#'binary/overlay! dir port)
          (spit (io/file dir ".vis/config.yml")
                "titling:\n  mode: disabled\njail:\n  enabled: true\n  filesystem:\n    deny_read: [closed.txt]\n"
                :append true)
          (reset! process (start-gateway! bin dir gateway-port true))
          (with-redefs-fn {#'gateway-client/ensure-gateway!
                           (constantly {:host "127.0.0.1" :port gateway-port :remote? true})
                           #'gateway-client/client-id (atom nil)
                           #'gateway-client/release-hook-installed? (atom true)}
            (fn []
              (await-ready! @process)
              (let [runtimes (get (request-json! :get "/v1/runtimes" {}) "runtimes")
                    session (request-json! :post "/v1/sessions"
                                           {:body {:channel "api"
                                                   :root (.getCanonicalPath dir)
                                                   :runtime_id id}})
                    turn (run-turn! (get session "id") "native package smoke test")
                    output (tool-output asked)]
                (expect (some #(and (= id (get % "id")) (true? (get % "available")))
                              runtimes)
                        (pr-str runtimes))
                (expect (= id (get session "runtime_id")))
                (expect (= "completed" (get turn "status")) (pr-str turn))
                (expect (str/includes? output "native-package-open-text") output)
                (expect (str/includes? output ":denied") output)
                (expect (not (str/includes? output "native-package-closed-text")) output))))
          (finally
            (try (when @process (stop-gateway! @process))
                 (finally (.stop ^HttpServer server 0) (#'binary/delete-tree! dir)))))))))

(defdescribe
  native-session-api-test
  (it
    "keeps spawn idempotent, refuses foreign callers and restores a snapshot after a restart"
    (let [^File dir
          (#'binary/temp-dir "vis-native-session-api-")

          ^File bin
          (#'binary/require-binary)

          {:keys [server asked port]}
          (start-provider! reply)

          gateway-port
          (with-open [socket (ServerSocket. 0)]
            (.getLocalPort socket))

          process
          (atom nil)

          client-id
          (atom nil)]

      (try
        (#'binary/overlay! dir port)
        (spit (io/file dir ".vis" "config.yml")
              "titling:\n  mode: disabled\ntoggles:\n  subagents: true\n"
              :append
              true)
        (install-fixtures! dir)
        (reset! process (start-gateway! bin dir gateway-port))
        (with-redefs-fn {#'gateway-client/ensure-gateway!
                         (constantly {:host "127.0.0.1" :port gateway-port :remote? true})
                         #'gateway-client/client-id client-id
                         #'gateway-client/release-hook-installed? (atom true)}
          (fn []
            (await-ready! @process)
            (let [sid
                  (get (request-json! :post
                                      "/v1/sessions"
                                      {:body {:channel "api" :root (.getAbsolutePath dir)}})
                       "id")

                  parent
                  (run-turn! sid "e2e-parent turn; remember the word ZEBRA-4127")

                  output
                  (tool-output asked)

                  log
                  (str output "\n--- gateway.log ---\n" (slurp (io/file dir "gateway.log")))]

              (expect (= "completed" (get parent "status")) log)
              ;; E3: two spawns with one input in one tool call give one child.
              (expect (str/includes? output "E3 1 1") log)
              ;; E12 needs two finished children; E7 adds none.
              (expect (str/includes? output "E12 2 ['completed', 'completed']") output)
              (expect (str/includes? output "E7 True PermissionDenied 2") output)
              (expect (= 2 (count (children sid))))
              ;; E8: a model block cannot create or list a session through the SDK.
              (let [before
                    (session-ids)

                    probe
                    (run-turn! sid "e2e-probe the host door")

                    probed
                    (tool-output asked)

                    line
                    (re-find #"E8 \S+ \S+" probed)]

                (expect (= "completed" (get probe "status")) probed)
                (expect (some? line) probed)
                (expect (not (str/includes? line "allowed")) line)
                (expect (= before (session-ids))))
              ;; E12: export, restart the gateway on the same database, restore and continue.
              (let [{:keys [status body]}
                    (gateway-client/request! :get
                                             (str "/v1/sessions/" sid "/snapshot")
                                             {:as :bytes :timeout-ms 60000})

                    snapshot
                    (io/file dir "parent.vissnap")

                    original
                    (conj (children sid) sid)]

                (expect
                  (= 200 status)
                  (str (String. ^bytes body "UTF-8") "\n" (slurp (io/file dir "gateway.log"))))
                (Files/write (.toPath snapshot) ^bytes body (make-array java.nio.file.OpenOption 0))
                (stop-gateway! @process)
                (reset! client-id nil)
                (reset! process (start-gateway! bin dir gateway-port))
                (await-ready! @process)
                (let [query
                      (str "?root=" (URLEncoder/encode (.getAbsolutePath dir) "UTF-8"))

                      restored
                      (get (request-json! :post
                                          (str "/v1/sessions/actions/import" query)
                                          {:body (Files/readAllBytes (.toPath snapshot))
                                           :raw-body? true
                                           :headers {"content-type" "application/octet-stream"}})
                           "id")

                      restored-children
                      (children restored)

                      asked-before
                      (count @asked)

                      follow-up
                      (run-turn! restored "e2e-follow-up: which word did I ask you to remember?")

                      follow-up-body
                      (first (filter #(str/includes? % "e2e-follow-up")
                                     (drop asked-before @asked)))]

                  (expect (= 2 (count restored-children)))
                  (expect (empty? (filter original (conj restored-children restored))))
                  (expect (= "completed" (get follow-up "status")))
                  (expect (some-> follow-up-body
                                  (str/includes? "ZEBRA-4127"))
                          "The restored session must send the earlier context to the model"))))))
        (finally (when-let [p @process]
                   (stop-gateway! p))
                 (.stop ^HttpServer server 0)
                 (#'binary/delete-tree! dir))))))

(defdescribe
  native-thread-dump-test
  (it
    "prints native thread stacks and keeps the gateway healthy"
    (let [^File dir
          (#'binary/temp-dir "vis-native-thread-dump-")

          port
          (with-open [socket (ServerSocket. 0)]
            (.getLocalPort socket))

          process
          (start-gateway! (#'binary/require-binary) dir port)]

      (try
        (with-redefs-fn {#'gateway-client/ensure-gateway!
                         (constantly {:host "127.0.0.1" :port port :remote? true})
                         #'gateway-client/client-id (atom nil)
                         #'gateway-client/release-hook-installed? (atom true)}
          (fn []
            (await-ready! process)
            (let [dump-file
                  (io/file dir "threads.txt")

                  ^java.util.List command
                  [(.getAbsolutePath (io/file (System/getProperty "java.home") "bin" "jcmd"))
                   (str (.pid process)) "Thread.print"]

                  diagnostic
                  (.start (doto (ProcessBuilder. command)
                            (.redirectErrorStream true)
                            (.redirectOutput dump-file)))]

              (try (let [finished? (.waitFor diagnostic 30 java.util.concurrent.TimeUnit/SECONDS)]
                     (expect finished?)
                     (when finished?
                       ;; Native Image writes stacks to the target process log, not the attach response.
                       (let [dump (str (slurp dump-file) (slurp (io/file dir "gateway.log")))]
                         (expect (zero? (.exitValue diagnostic)) dump)
                         (expect (re-find #"\"main\" #[0-9]+ thread=.* state=" dump) dump)
                         (expect (str/includes?
                                   dump
                                   "com.blockether.vis.internal.gateway.server$serve_main_BANG_")
                                 dump))))
                   (finally (when (.isAlive diagnostic) (#'binary/kill-tree! diagnostic))))
              (expect (.isAlive process))
              (expect (= 200 (:status (gateway-client/request! :get "/healthz")))))))
        (finally (stop-gateway! process) (#'binary/delete-tree! dir))))))
