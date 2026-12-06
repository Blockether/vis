(ns com.blockether.vis.native-tui-resize-test
  "Real PTY resize, input and clipboard coverage for the standalone native TUI."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [charred.api :as json]
            [com.blockether.imaging :as img]
            [com.blockether.vis.contract.attach :as attach]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
           (java.io IOException)
           (java.net InetSocketAddress)
           (java.lang ProcessBuilder$Redirect ProcessHandle)
           (java.util UUID)
           (java.util.concurrent CountDownLatch LinkedBlockingQueue TimeUnit)))

(defn- image-attachments
  []
  (mapv (fn [[id width height color]]
          (with-open [image (img/blank width height color)]
            {"id" id
             "source" "user"
             "media_type" "image/png"
             "filename" (str id ".png")
             "base64" (.encodeToString (java.util.Base64/getEncoder)
                                       ^bytes (img/encode image :png))}))
        [["first" 1358 1030 "red"] ["second" 702 648 "blue"]]))

(def ^:private native-prose
  (str "A quiet paragraph can become much more comfortable when its lines share "
       "a reasonably even rhythm of spaces instead of alternating between very tight "
       "and very loose arrangements."))

(def ^:private stub-epoch "resize-test")

(defn- stream-attach!
  [^HttpExchange exchange streams]
  (let [stream-id
        (str (UUID/randomUUID))

        path
        (str "/v1/attach/" stream-id)

        queue
        (LinkedBlockingQueue.)

        out
        (.getResponseBody exchange)]

    (swap! streams assoc path queue)
    (try (.set (.getResponseHeaders exchange) "Content-Type" "text/event-stream")
         (.sendResponseHeaders exchange 200 0)
         (loop [frame {"type" "stream.ready"
                       "stream_id" stream-id
                       "epoch" stub-epoch
                       "server_time_ms" (System/currentTimeMillis)
                       "max_sessions" (:max-sessions attach/limits)}]
           (let [text (if frame (str "data: " (wire/json-str frame) "\n\n") ": ping\n\n")]
             (.write out (.getBytes ^String text "UTF-8"))
             (.flush out))
           (recur (.poll queue 5 TimeUnit/SECONDS)))
         (catch IOException _ nil)
         (catch InterruptedException _ nil)
         (finally (swap! streams dissoc path)))))

(defn- control-attach!
  [^LinkedBlockingQueue queue request]
  (let [{:strs [attach detach]}
        (json/read-json request)

        attached
        (mapv #(select-keys % ["session_id" "attach_id"]) attach)]

    (doseq [entry attached]
      (.add queue
            (assoc entry
              "type" "session.attached"
              "epoch" stub-epoch
              "seq" 0
              "reset" true
              "is_live" true
              "server_time_ms" (System/currentTimeMillis)
              "turn" nil)))
    {"attached" attached "detached" (vec detach) "missing" []}))

(defn- start-gateway-stub!
  [& [model-gate requests clipboard? images prose?]]
  (let [server
        (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)

        streams
        (atom {})]

    (.createContext
      server
      "/"
      (reify
        HttpHandler
          (handle [_ exchange]
            (with-open [^HttpExchange exchange exchange]
              (let [path (.getPath (.getRequestURI exchange))
                    method (.getRequestMethod exchange)
                    request (when (or requests (= "POST" method))
                              (slurp (.getRequestBody exchange)))]

                (when requests (swap! requests conj [method path request]))
                (when (and model-gate (= "PATCH" method) (str/ends-with? path "/model"))
                  (.countDown ^CountDownLatch (:started model-gate))
                  (.await ^CountDownLatch (:finished model-gate) 20 TimeUnit/SECONDS))
                (cond
                  (and model-gate (= "GET" method) (= "/test/model-patch" path))
                  (.sendResponseHeaders exchange
                                        (if (.await ^CountDownLatch (:started model-gate)
                                                    8 TimeUnit/SECONDS)
                                          204
                                          504)
                                        -1)

                  (and (= "GET" method) (= "/v1/attach" path))
                  (stream-attach! exchange streams)

                  (and (= "GET" method) (str/includes? path "/turns/native-images/attachments/"))
                  (if-let [row (some #(when (str/ends-with? path (str "/" (get % "id"))) %) images)]
                    (let [data (.decode (java.util.Base64/getDecoder) ^String (get row "base64"))]
                      (.set (.getResponseHeaders exchange) "Content-Type" "image/png")
                      (.sendResponseHeaders exchange 200 (alength data))
                      (.write (.getResponseBody exchange) data))
                    (.sendResponseHeaders exchange 404 -1))

                  :else
                  (let [body
                        (case path
                          "/healthz"
                          {"status" "ok"
                           "id" stub-epoch
                           "protocol" (wire/->wire (gateway/handshake {:version "resize-test"}))}

                          "/v1/clients"
                          {"client_id" "resize-test" "status" {"status" "running"}}

                          "/v1/router"
                          {"providers" [{"id" "openai"
                                         "label" "OpenAI"
                                         "is_default" true
                                         "default_model" "model-a"
                                         "models" ["model-a" "model-b"]}]}

                          "/v1/sessions"
                          {"id" "00000000-0000-0000-0000-000000000001"}

                          "/v1/sessions/00000000-0000-0000-0000-000000000001"
                          {"id" "00000000-0000-0000-0000-000000000001"
                           "status" "idle" "live" false
                           "agent_name" "Vis" "turn_count" 1}

                          "/v1/sessions/00000000-0000-0000-0000-000000000001/model"
                          {"model" {"provider" "openai" "model" "model-a"}}

                          "/v1/sessions/00000000-0000-0000-0000-000000000001/transcript"
                          {"offset" 0
                           "total" 1
                           "has_more" false
                           "turns" [(if images
                                      {"turn_id" "native-images"
                                       "status" "completed"
                                       "request" "Inspect both images."
                                       "attachments" (mapv #(dissoc % "base64") images)
                                       "content" []}
                                      {"turn_id" "native-highlighting"
                                       "status" "completed"
                                       "request" (cond clipboard? "Copy: Zażółć gęślą jaźń 中文 😀"
                                                       prose? "Show beautiful prose."
                                                       :else "Show Python syntax.")
                                       "content"
                                       [{"id" "code"
                                         "type" "prose"
                                         "markdown"
                                         (if prose?
                                           native-prose
                                           (str "```python\n"
                                                "vis_identifier_marker = \"vis_string_marker\"\n"
                                                "```"))}]})]}

                          (cond
                            (and (= "DELETE" method) (= "/v1/clients/resize-test" path))
                            {"released" true}

                            (and (= "POST" method) (get @streams path))
                            (control-attach! (get @streams path) request)

                            :else {}))
                        data (.getBytes ^String (json/write-json-str body) "UTF-8")]

                    (.sendResponseHeaders exchange 200 (alength data))
                    (.write (.getResponseBody exchange) data))))))))
    (.setExecutor server (java.util.concurrent.Executors/newVirtualThreadPerTaskExecutor))
    (.start server)
    server))

(defn- check-native-tui!
  [mode]
  (let [model-key
        (when (#{"c" "m"} mode) mode)

        newline-request
        (get {"newline" "kitty-line\nxterm-line\nkonsole-line\nalt-line\nsent-line"
              "newline-wt" "wtfirst\nwtsecond"}
             mode)

        clipboard?
        (contains? #{"osc52" "clip.exe"} mode)

        binary
        (io/file (or (System/getenv "VIS_TUI_NATIVE_BIN") "apps/vis-tui-rs/target/release/vis-tui"))]

    (expect (.canExecute binary) "Build vis-tui with cargo build --locked --release -p vis-tui first")
    (when (.canExecute binary)
      (let [requests
            (atom [])

            model-gate
            (when model-key {:started (CountDownLatch. 1) :finished (CountDownLatch. 1)})

            server
            (start-gateway-stub! model-gate
                                 requests
                                 clipboard?
                                 (when (= "images" mode) (image-attachments))
                                 (= "prose" mode))]

        (try
          (let [process (.start
                          (doto (ProcessBuilder.
                                  ^java.util.List
                                  ["python3" "test-native/com/blockether/vis/fixtures/tui_resize.py"
                                   (.getAbsolutePath binary)
                                   (str "127.0.0.1:" (.getPort (.getAddress server))) (or mode "")])
                            (.redirectErrorStream true)
                            (.redirectOutput ProcessBuilder$Redirect/PIPE)))]
            (try
              (let [finished? (.waitFor process (if (= "theme" mode) 190 55) TimeUnit/SECONDS)]
                (expect finished? "Native TUI PTY fixture timed out")
                (when finished?
                  (let [output (slurp (.getInputStream process))]
                    (expect (zero? (.exitValue process)) output)
                    (expect (str/includes?
                              output
                              (cond (= "theme" mode) "native theme restored after restart"
                                    (= "images" mode) "native Kitty image scrolling verified"
                                    (= "prose" mode) "native Justice prose reflow and copy verified"
                                    clipboard? "native clipboard verified"
                                    newline-request "native Shift+Enter newline verified"
                                    model-key "input responsive during slow model HTTP"
                                    :else "resized to 100x35"))
                            output)
                    (when model-key
                      (expect (some (fn [[method path]]
                                      (and (= "PATCH" method) (str/ends-with? path "/model")))
                                    @requests)))
                    ;; One message, its lines joined by the Shift+Enter breaks.
                    (when newline-request
                      (expect (= [newline-request]
                                 (keep (fn [[method path body]]
                                         (when (and (= "POST" method)
                                                    (str/ends-with? path "/turns"))
                                           (get (json/read-json body) "request")))
                                       @requests))
                              (pr-str @requests))))))
              (finally (when (.isAlive process)
                         (with-open [children (.descendants process)]
                           (doseq [^ProcessHandle child (iterator-seq (.iterator children))]
                             (.destroyForcibly child)))
                         (.destroyForcibly process)
                         (.waitFor process 5 TimeUnit/SECONDS)))))
          (finally (when model-gate (.countDown ^CountDownLatch (:finished model-gate)))
                   (.stop server 0)
                   (.shutdownNow ^java.util.concurrent.ExecutorService (.getExecutor server))))))))

(defdescribe native-tui-resize-test
             ;; Regression: Lanterna silently discarded native WINCH handler registration.
             (it "resizes and syntax-highlights persisted Python in the native terminal"
                 (check-native-tui! nil)))

(defdescribe native-tui-prose-test
             (it
               "reflows Justice paragraphs and copies original words after native viewport resizes"
               (check-native-tui! "prose")))

(defdescribe
  native-tui-model-shortcuts-test
  ;; Model HTTP must never block the keyboard thread, including in native-image.
  (it "opens C-x m c and accepts input while its model PATCH waits" (check-native-tui! "c"))
  (it "cycles C-x m m and accepts input while its model HTTP waits" (check-native-tui! "m")))

(defdescribe native-tui-newline-test
             ;; Regression: Shift+Enter sent the draft. Lanterna decoded the terminal's report as
             ;; Alt+[ followed by typed text, so no terminal could break a line with Shift+Enter.
             (it "breaks the draft on Shift+Enter in every terminal encoding and sends it on Enter"
                 (check-native-tui! "newline"))
             (it "breaks the draft on Shift+Enter in Windows Terminal's win32-input-mode"
                 (check-native-tui! "newline-wt")))

(defdescribe native-tui-clipboard-test
             ;; Regression: lazy System/out resolved after log redirection, so the native
             ;; app showed Copied without ever sending OSC 52 to its controlling terminal.
             (it "copies bubbles and selections to the PTY, never the log, with no helpers"
                 (check-native-tui! "osc52"))
             (it "copies Unicode bubbles and selections through WSL clip.exe with UTF-16LE"
                 (check-native-tui! "clip.exe")))

(defdescribe native-tui-theme-persistence-test
             (it
               "keeps a selected theme in the runtime user's home through idle, repaint and restart"
               (check-native-tui! "theme")))

(defdescribe native-tui-image-scrolling-test
             ;; #257: exercise persisted attachments, viewport clipping and the Rust encoder
             ;; through the built native executable, not just isolated escape builders.
             (it "places both images while scrolling and removes only departed placements"
                 (check-native-tui! "images")))
