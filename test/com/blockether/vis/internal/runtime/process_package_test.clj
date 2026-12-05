(ns com.blockether.vis.internal.runtime.process-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.python.env :as legacy-state]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.packages-test :as package-fixtures]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
            [com.blockether.vis.internal.sandbox.policy :as policy]
            [com.blockether.vis.internal.sandbox.scoped-policy :as scoped-policy]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.goals :as goals]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.test-direct-runtime :as compiled-runtime]
            [lazytest.core :refer [around defdescribe expect it set-ns-context!]])
  (:import (com.blockether.vispython Native Worker)
           (java.lang ProcessHandle)
           (java.nio.file CopyOption FileVisitOption Files LinkOption Path StandardCopyOption)
           (java.util Base64)
           (java.util.spi ToolProvider)))

(set! *warn-on-reflection* true)

(defn- jdk-tool!
  [name & args]
  (let [^ToolProvider tool
        (.orElseThrow (ToolProvider/findFirst name))

        exit
        (.run tool System/out System/err ^"[Ljava.lang.String;" (into-array String args))]

    (when-not (zero? exit) (throw (ex-info (str name " failed") {:exit exit})))))

(defn- stage-interpreter!
  [root]
  (let [override
        (some-> (System/getenv Native/NATIVE_PATH_ENV)
                io/file)

        library
        (cond (nil? override) (io/file (python-runtime/ensure-library!))
              (.isDirectory override) (io/file override (Native/libraryName))
              :else override)

        dir
        (io/file (.getParentFile library) "python")

        source
        (.toRealPath (.toPath dir) (make-array LinkOption 0))

        target
        (.toPath (io/file root "native" "python"))

        ^"[Ljava.nio.file.CopyOption;" copy-attrs
        (into-array CopyOption [StandardCopyOption/COPY_ATTRIBUTES])]

    (fs/create-dirs (io/file root "native"))
    (Files/copy (.toPath library) (.toPath (io/file root "native" (Native/libraryName))) copy-attrs)
    (with-open [tree (Files/walk source (make-array FileVisitOption 0))]
      (doseq [^Path path (iterator-seq (.iterator tree))]
        (let [dest (.resolve target (.relativize source path))
              real (.toRealPath path (make-array LinkOption 0))]

          ;; Copy files behind internal links, but never copy a link out of the interpreter tree.
          (cond (not (.startsWith real source))
                (throw (ex-info "The interpreter link leaves its root." {:path path}))
                (fs/regular-file? real) (Files/copy real dest copy-attrs)
                (and (fs/directory? real) (= path real)) (fs/create-dirs dest)
                :else (throw (ex-info "The interpreter entry is not a directory or a regular file."
                                      {:path path}))))))))

(defn stage!
  "Stage the real interpreter package in a fresh directory."
  [root]
  (jdk-tool! "jlink"
             "--disable-plugin" "dedup-legal-notices"
             "--add-modules" "java.base"
             "--output" (str (io/file root "jre")))
  (let [classes
        (-> Worker
            .getProtectionDomain
            .getCodeSource
            .getLocation
            .toURI
            io/file)

        jar
        (io/file root "worker.jar")]

    (if (.isDirectory classes)
      (jdk-tool! "jar" "--create" "--file" (str jar) "-C" (str classes) ".")
      (io/copy classes jar)))
  (stage-interpreter! root)
  (doseq [path (str/split-lines (slurp (io/resource "vis-python-runtime/SOURCES")))]
    (let [target (io/file root path)]
      (io/make-parents target)
      (with-open [in (io/input-stream (io/resource path))]
        (io/copy in target))))
  (doseq [name ["vis-runtime.json" "vis_extension_peer.py"]]
    (spit (io/file root name)
          (slurp (io/resource (str "vis-session-package/" name)) :encoding "UTF-8")
          :encoding
          "UTF-8"))
  (when-let [dependencies (io/resource "vis-session-package/vis_extension_dependencies.py")]
    (with-open [in (io/input-stream dependencies)]
      (io/copy in (io/file root "vis_extension_dependencies.py"))))
  (doseq [path (str/split-lines (slurp (io/resource "vis-session-package/sdk-files.txt")))]
    (let [target (io/file root path)]
      (io/make-parents target)
      (with-open [in (io/input-stream (io/resource (str "vis-session-package/" path)))]
        (io/copy in target)))))

(def ^:dynamic ^:private *adapter* nil)

(def ^:private compiled-id (:id (runtime/descriptor compiled-runtime/adapter)))

(defn- run-with-package
  [run root]
  (binding [packages/*registry* (atom {})]
    (binding [*adapter* (process/make-adapter (packages/register! root))]
      (run))))

(set-ns-context! [(around [run]
                          (if (fs/windows?)
                            (if-let [root (System/getenv "VIS_WINDOWS_TEST_PACKAGE")]
                              (run-with-package run (io/file root))
                              (run))
                            (let [root (fs/file (fs/create-temp-dir {:prefix "vis-real-runtime-"}))]
                              (try (stage! root)
                                   (expect (= "python" (get (packages/read-descriptor! root) "id")))
                                   (let [file (io/file root "vis-runtime.json")]
                                     (spit file
                                           (wire/json-str (assoc (wire/parse-json (slurp file))
                                                            "id" "n5-package"))))
                                   (run-with-package run root)
                                   (finally (fs/delete-tree root))))))])

(defn- environment!
  [sid]
  (let [adapter *adapter*]
    {:runtime-id (:id (runtime/descriptor adapter))
     :session-id sid
     :environment-id (str (random-uuid))
     :runtime/adapter adapter
     :runtime/retired? (atom false)
     :runtime/guest (atom nil)
     :runtime/guest-factory
     (fn []
       (let [context (runtime/start! adapter {})]
         (try (runtime/restore! adapter context sid)
              context
              (catch Throwable t (runtime/cancel! adapter context false) (throw t)))))}))

(defn- with-session
  [f]
  (when *adapter*
    (let [sid
          (random-uuid)

          environment
          (environment! sid)]

      (try (f environment)
           (finally (runtime/close! *adapter* environment)
                    (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))))))

(defn- run-block!
  ([environment code] (run-block! environment code {}))
  ([environment code options]
   (execution/run-block! environment code (merge {:timeout-ms 10000} options))))

(defdescribe packaged-worker-start
  (it "negotiates hello and evaluates in the confined Windows worker"
      (when (fs/windows?)
        (with-session
          (fn [environment]
            (let [context
                  (runtime/context environment)

                  answer
                  (run-block! environment "print(6 * 7)")]

              (expect (contains? (:capabilities context) "check_source"))
              (expect (= {:stdout "42\n" :settled true}
                         (select-keys answer [:stdout :settled :error])))))))))

(defdescribe worker-rollover
  (it "restores state in a new interpreter after RSS rollover"
      ;; Windows has no resident memory sampler yet. The generic process test
      ;; checks rollover with a supplied sample on that platform.
      (when-not (fs/windows?)
        (with-session
          (fn [environment]
            (let [old (runtime/context environment)]
              (binding [lifecycle/*rss-limit-bytes* 1]
                (expect (:settled (run-block! environment "saved_number = 42"))))
              (expect (nil? (runtime/context-if-built environment)))
              (expect (not (.isAlive ^Process (:process old))))
              (expect (= "42" (str/trim (:stdout (run-block! environment "print(saved_number)")))))
              (expect (not= (:worker-pid old) (:worker-pid (runtime/context environment))))))))))

(defn- live-state
  [environment]
  (checkpoint/read-state (:session-id environment) (runtime/snapshot *adapter*) "helpers.txt"))

(defdescribe
  real-session-package
  (it
    "starts a full session and calls its host tools from the staged package"
    (when-not (fs/windows?)
      (let [work
            (fs/file (fs/create-temp-dir {:prefix "vis-real-workspace-"}))

            router
            (svar/make-router [{:id :lmstudio
                                :api-key "test"
                                :base-url "http://127.0.0.1:1234/v1"
                                :models [{:name "fixture"}]}])]

        (try
          (spit (io/file work "fixture.txt") "First package marker\nSecond package marker\n")
          (binding [activation/*boot-view*
                    (atom nil)

                    runtime/*adapters*
                    (atom {})]

            (let [environment
                  (binding [workspace/*workspace-root* (str work)]
                    (loop-env/create-environment router {:db :memory :runtime-id "n5-package"}))

                  adapter
                  (runtime/adapter environment)

                  run!
                  (partial run-block! environment)]

              (try
                (expect (= "n5-package" (:runtime-id environment)))
                (expect (not-any? #(contains? environment %)
                                  [:python-sandbox :python-sandbox-factory :sandbox-caps]))
                (expect (= "persistent" (:persistence (runtime/descriptor adapter))))
                (goals/set-goal! (:db-info environment) (:session-id environment) "Test goal" 5)
                (let
                  [answer
                   (run!
                     (str
                       "print(update_goal('complete')['goal_status'])\n"
                       "print(grep(query='package marker', paths=['fixture.txt'], limit=1, context=0))"))]
                  (expect (:settled answer) (pr-str answer))
                  (expect (nil? (:error answer)) (pr-str answer))
                  (expect (str/starts-with? (:stdout answer) "complete\n") (pr-str answer))
                  (expect (str/includes? (:stdout answer) "First package marker") (pr-str answer))
                  (expect (not (str/includes? (:stdout answer) "Second package marker"))
                          (pr-str answer)))
                (let [fault (run! "update_goal('invalid')")]
                  (expect (:settled fault) (pr-str fault))
                  (expect (str/includes? (get-in fault [:error :message] "")
                                         "VisToolError: tool_failed:")
                          (pr-str fault)))
                (runtime/bind-data! adapter
                                    (runtime/context environment)
                                    'fixture_slot
                                    {"seen" ["bound data"]})
                (let [answer (run! "print(fixture_slot['seen'][0])")]
                  (expect (= {:stdout "bound data\n" :settled true}
                             (select-keys answer [:stdout :settled :error]))))
                (let [answer (run! "print('bash' in globals(), 'attach' in globals())")]
                  (expect (= {:stdout "True True\n" :settled true}
                             (select-keys answer [:stdout :settled :error]))))
                (finally (loop-env/dispose-environment! environment)
                         (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id
                                                                             environment)))))))
          (finally (fs/delete-tree work))))))
  (it "refuses invalid source without evaluation and runs only the corrected source"
      (with-session
        (fn [environment]
          (let [source
                "print('must not run')\nif True print(1)"

                events
                (atom [])

                refused
                (run-block! environment source {:output-fn #(swap! events conj %)})]

            (expect (= "syntax_error" (get-in refused [:error :data :problems 0 "code"])))
            (expect (= 2 (get-in refused [:error :data :problems 0 "data" "line"])))
            (expect (= source (:display-code refused)))
            (expect (empty? @events))
            (expect (nil? (live-state environment))))
          (let [source
                "print(len([1, 2"

                repaired
                (run-block! environment source)]

            (expect (nil? (:error repaired)) (pr-str repaired))
            (expect (= {:display-code source
                        :repaired-source (str source "\n]))")
                        :auto-repaired true
                        :stdout "2\n"}
                       (select-keys repaired
                                    [:display-code :repaired-source :auto-repaired :stdout])))))))
  (it "protects a bound data name and keeps its value for the next block"
      (with-session
        (fn [environment]
          (runtime/bind-data! *adapter* (runtime/context environment) 'fixture_slot 42)
          (let [refused (run-block! environment "fixture_slot = 0\nprint('must not run')")]
            (expect (= "protected_name" (get-in refused [:error :data :problems 0 "code"])))
            (expect (nil? (:stdout refused)))
            (expect (nil? (live-state environment))))
          (expect (= "42\n" (:stdout (run-block! environment "print(fixture_slot)")))))))
  (it
    "binds the compiled session view and enforces workspace grants"
    (when-not (fs/windows?)
      (fs/with-temp-dir
        [root {:prefix "vis-runtime-grants-"}]
        (let [work
              (fs/create-dirs (fs/path root "work"))

              library
              (fs/create-dirs (fs/path root "library"))

              outside
              (fs/path root "outside.txt")

              settings
              (policy/snapshot {"workspace" {"filesystem" [{"id" "library"
                                                            "path" (str library)
                                                            "runtime_settings" {"python" {"root_alias" "library_path"}}
                                                            "access" "read-only"}]}
                                "jail" {"enabled" true
                                        "filesystem" {"allow" ["library"]}
                                        "network" {"allowed_domains" ["127.0.0.1"]}}}
                               {:base-dir (str work)})

              router
              (svar/make-router [{:id :lmstudio
                                  :api-key "test"
                                  :base-url "http://127.0.0.1:1234/v1"
                                  :models [{:name "fixture"}]}])]

          (spit (str (fs/path library "marker.txt")) "read grant")
          (spit (str outside) "not granted")
          (package-fixtures/with-local-http-server
            (fn [port]
              (with-redefs [scoped-policy/snapshot (constantly settings)]
                (binding [activation/*boot-view* (atom nil)
                          runtime/*adapters* (atom {compiled-id compiled-runtime/adapter})
                          workspace/*workspace-root* (str work)]

                  (let [package (loop-env/create-environment router
                                                             {:db :memory :runtime-id "n5-package"})
                        compiled (loop-env/create-environment router {:db :memory :runtime-id compiled-id})
                        shape
                        (str "print(json.dumps([sorted(session), sorted(session.workspace), "
                             "sorted(k for k, v in globals().items() if isinstance(v, Path))]))")]

                    (try
                      (let [expected (run-block! compiled shape)
                            actual (run-block! package shape)]

                        (expect (nil? (:error expected)) (pr-str expected))
                        (expect (nil? (:error actual)) (pr-str actual))
                        (expect (= (wire/parse-json (str/trim (:stdout expected)))
                                   (wire/parse-json (str/trim (:stdout actual))))
                                (pr-str [expected actual])))
                      (let [answer
                            (run-block!
                              package
                              (str "print((library_path / 'marker.txt').read_text())\n"
                                   "print((project_root_path / 'written.txt').write_text('ok'))\n"
                                   "view = session.workspace\n"
                                   "try:\n  view['root'] = 'elsewhere'\n"
                                   "except TypeError:\n  print('context is read-only')"))]
                        (expect (= "read grant\n2\ncontext is read-only\n" (:stdout answer))
                                (pr-str answer))
                        (expect (= "ok" (slurp (str (fs/path work "written.txt"))))))
                      (doseq [source ["(library_path / 'marker.txt').write_text('denied')"
                                      "(project_root_path.parent / 'outside.txt').read_text()"
                                      (str "socket.create_connection(('127.0.0.1', "
                                           port
                                           "), timeout=2)")]]
                        (let [answer (run-block! package source)]
                          (expect (str/includes? (get-in answer [:error :message] "")
                                                 "PermissionError")
                                  (pr-str answer))))
                      (finally (doseq [environment [package compiled]]
                                 (loop-env/dispose-environment! environment)
                                 (checkpoint/delete-tree! (checkpoint/snapshot-dir
                                                            (:session-id environment)))))))))))))))
  (it "streams both outputs without repeating them in the block result"
      (with-session
        (fn [environment]
          (let [events
                (atom [])

                answer
                (run-block! environment
                            "import sys; print(6 * 7); print('ready', file=sys.stderr)"
                            {:output-fn #(swap! events conj %)})]

            (expect (= "persistent" (:persistence (runtime/descriptor *adapter*))))
            (expect (= {:stdout "42\nready\n" :settled true}
                       (select-keys answer [:stdout :settled :error])))
            (expect (= {"stdout" "42\n" "stderr" "ready\n"}
                       (update-vals (group-by #(get % "stream") @events)
                                    #(apply str
                                       (map (fn [event]
                                              (get event "data"))
                                            %)))))))))
  (it
    "restores helpers, typed values and the largest spill in a new worker"
    (with-session
      (fn [environment]
        (let [sid
              (:session-id environment)

              context
              (runtime/context environment)

              max-size
              (dec (* (if (contains? (:capabilities context) "chunked_session") 16 12) 1024 1024))

              answer
              (run-block! environment
                          (str "from threading import Lock\n"
                               "seed = bytearray(range(3))\n"
                               "def add(x): return x + sum(seed)\n"
                               "gate = Lock()\n"
                               "large = b'x' * "
                               max-size
                               "\n"
                               "oversize = b'y' * "
                               (inc max-size)))

              state
              (live-state environment)

              original
              ^Process (:process (runtime/context environment))

              other
              (environment! sid)]

          (try
            (expect (nil? (:error answer)))
            (expect (= :partial (get-in answer [:snapshot :status])))
            (expect (= #{"gate" "oversize"} (set (keys (get-in answer [:snapshot :omissions])))))
            (expect (= {"add" "function" "large" "variable" "seed" "variable"}
                       (select-keys (get-in state [:manifest "inventory"]) ["add" "large" "seed"])))
            (expect (= (inc max-size) (alength ^bytes (get-in state [:values "large"]))))
            (expect (bytes? (get-in state [:values "seed"])))
            (runtime/close! *adapter* environment)
            (expect (not (.isAlive original)))
            (let [restored
                  (run-block! other "print(add(10), len(large), large[-1], 'gate' in globals())")]
              (expect (= (str "13 " max-size " 120 False\n") (:stdout restored)))
              (expect (nil? (:error restored))))
            (finally (runtime/close! *adapter* other)))))))
  (it "can restore the partial state of a settled block error"
      (with-session
        (fn [environment]
          (let [answer (run-block! environment "number = 11; raise ValueError('ordinary failure')")]
            (expect (:settled answer))
            (expect (str/includes? (get-in answer [:error :message]) "ordinary failure"))
            (expect (= :partial (get-in answer [:snapshot :status])))
            (runtime/replace-worker! *adapter* environment)
            (expect (= "11\n" (:stdout (run-block! environment "print(number)"))))))))
  (it "keeps cancel output but restores the last committed state before the next block"
      (with-session
        (fn [environment]
          (expect (= :committed (get-in (run-block! environment "number = 7") [:snapshot :status])))
          (let [context
                (runtime/context environment)

                ready
                (promise)

                token
                (cancellation/cancellation-token)

                answer
                (cancellation/worker-future "package-cancel-test"
                                            #(run-block!
                                               (assoc environment :cancel-token token)
                                               (str "number = 99\ntry:\n print('running')\n"
                                                    " while True: pass\nfinally:\n print('unwind')")
                                               {:output-fn (fn [event]
                                                             (when (= "running" (get event "data"))
                                                               (deliver ready true)))}))]

            (expect (true? (deref ready 5000 nil)))
            (cancellation/cancel! token)
            (let [out (deref answer 5000 nil)]
              (expect (:settled out))
              (expect (= :vis/interrupted (get-in out [:error :type])))
              (expect (str/includes? (:stdout out) "running"))
              (expect (str/includes? (:stdout out) "unwind")))
            (expect (not (.isAlive ^Process (:process context))))
            (expect (= "7\n" (:stdout (run-block! environment "print(number)"))))))))
  (it "kills an overdue block and restores the last committed state"
      (with-session
        (fn [environment]
          (expect (= :committed (get-in (run-block! environment "number = 5") [:snapshot :status])))
          (let [context
                (runtime/context environment)

                answer
                (run-block! environment
                            "number = 0\nprint('start')\nwhile True: pass"
                            {:timeout-ms 700})]

            (expect (:timeout? answer))
            (expect (false? (:settled answer)))
            (expect (str/includes? (:stdout answer) "start"))
            (expect (not (.isAlive ^Process (:process context))))
            (expect (= "5\n" (:stdout (run-block! environment "print(number)")))))))))

(defn- with-shell-workspace
  [f]
  (when-not (fs/windows?)
    (let [work
          (fs/file (fs/create-temp-dir {:prefix "vis-shell-workspace-"}))

          outside
          (fs/file (fs/create-temp-file {:dir (System/getProperty "user.home")
                                         :prefix "vis-shell-outside-"}))

          router
          (svar/make-router [{:id :lmstudio
                              :api-key "test"
                              :base-url "http://127.0.0.1:1234/v1"
                              :models [{:name "fixture"}]}])]

      (try (spit outside "original")
           (spit (io/file work "vis.yml")
                 (str "jail:\n  enabled: true\n  filesystem:\n    deny_write:\n      - "
                      (pr-str (str outside)) "\n"))
           (binding [activation/*boot-view*
                     (atom nil)

                     runtime/*adapters*
                     (atom {compiled-id compiled-runtime/adapter})

                     workspace/*workspace-root*
                     (str work)

                     ;; These tests use one worker unless they request rollover.
                     lifecycle/*rss-limit-bytes*
                     0]

             (f outside
                (fn [id body]
                  (let [env (loop-env/create-environment router {:db :memory :runtime-id id})]
                    (try (body env)
                         (finally (loop-env/dispose-environment! env)
                                  (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id
                                                                                      env)))))))))
           (finally (fs/delete-tree work) (fs/delete outside))))))

(defdescribe
  shell-service-parity
  (it
    "runs confined commands and matches printed shell handle results across blocks"
    (with-shell-workspace
      (fn [outside run!]
        (let
          [start
           (str/join
             "\n"
             ["pair = await gather(bash('printf one'), bash('printf two'))" "for item in pair:"
              "    wait(item, timeout=4)" "    print(item.exit, item.out.strip())" "del pair, item"
              "short = await bash('printf joined', wait=4)" "print(short.exit, short.out.strip())"
              "del short"
              (str "denied = await bash("
                   (pr-str (str "printf changed > '" outside "'"))
                   ", wait=4)") "print(denied.exit != 0)" "del denied"
              "sh = await bash('printf \"first\\nsecond\\n\"; IFS= read -r line; printf \"got:%s\\n\" \"$line\"; sleep 40', stdin='tty')"
              "wait(sh, timeout=0.25)" "print(sh.exit is None)"])

           later
           (str/join
             "\n"
             ["done, pending = wait(sh, timeout=0.1)" "print(not done, sh in pending)"
              "del done, pending" "page = sh.logs(0, lines=1)"
              "print(page.out.strip(), next(page).out.strip())" "del page" "sh.type('hello')"
              "import time" "until = time.monotonic() + 3"
              "while 'got:hello' not in sh.logs().out and time.monotonic() < until: time.sleep(0.02)"
              "print('got:hello' in sh.logs().out)" "print(sh.cancel())" "del sh"])

           exercise
           (fn [id]
             (run! id
                   (fn [env]
                     (mapv #(select-keys (run-block! env %) [:error :stdout]) [start later]))))

           compiled
           (exercise compiled-id)

           packaged
           (exercise "n5-package")]

          (expect (every? #(nil? (:error %)) compiled) (pr-str compiled))
          (expect (every? #(nil? (:error %)) packaged) (pr-str packaged))
          (expect (= "original" (slurp outside)))
          (expect (= [{:stdout "0 one\n0 two\n0 joined\nTrue\nTrue\n"}
                      {:stdout "True True\nfirst second\nTrue\nTrue\n"}]
                     packaged))
          (expect (= compiled packaged))))))
  (it "rejects handles from another session and from a retired generation"
      (with-shell-workspace
        (fn [_ run!]
          (run!
            "n5-package"
            (fn [env]
              (let [started
                    (run-block!
                      env
                      "sh = await bash('sleep 40', id='same'); print(sh.task_id, sh._generation)")

                    [id token]
                    (str/split (str/trim (:stdout started)) #" ")

                    probe
                    (str "try:\n    _session_shell_operation({'id': "
                         (pr-str id)
                         ", 'token': "
                         (pr-str token)
                         "}, 'snapshot', {})\nexcept ValueError:\n    print('refused')")]

                (expect (nil? (:error started)) (pr-str started))
                (run! "n5-package"
                      (fn [other]
                        (expect (= "refused\n" (:stdout (run-block! other probe))))))
                (expect (= "True\n"
                           (:stdout (run-block! env "print(sh.cancel()); wait(sh, timeout=4)"))))
                (expect (nil? (:error (run-block! env
                                                  "again = await bash('sleep 40', id='same')"))))
                (let [logs (str/replace probe "'snapshot'" "'logs'")]
                  (expect (:error (run-block! env logs))
                          "the old generation must not read the new log"))))))))
  (it
    "attaches to the same live shell after worker rollover"
    (with-shell-workspace
      (fn [_ run!]
        (run! "n5-package"
              (fn [env]
                (let [old (runtime/context env)
                      start (binding [lifecycle/*rss-limit-bytes* 1]
                              (run-block! env
                                "sh = await bash('sleep 40', id='same'); print(sh._generation)"))]
                  (expect (nil? (:error start)) (pr-str start))
                  (expect (not (.isAlive ^Process (:process old))))
                  (let [attached (run-block! env
                                   (str "sh = await bash(op='attach', id='same')\n"
                                        "print(sh._generation)\nprint(sh.cancel())"))]
                    (expect (nil? (:error attached)) (pr-str attached))
                    (expect (= (str (:stdout start) "True\n") (:stdout attached))
                            (pr-str attached)))))))))
  (it
    "starts both commands before gather finishes waiting for either command"
    (with-shell-workspace
      (fn [_ run!]
        (run!
          "n5-package"
          (fn [env]
            (let
              [out
               (run-block!
                 env
                 (str
                   "left, right = await gather(\n"
                   "    bash('until test -f shell-ready; do sleep 0.02; done; printf left', wait=4),\n"
                   "    bash('touch shell-ready; printf right', wait=4))\n"
                   "print(left.exit, left.out, right.exit, right.out)")
                 {:timeout-ms 3000})]
              (expect (= "0 left 0 right\n" (:stdout out)) (pr-str out))))))))
  (it
    "settles a cancelled parked wait and reaps the discarded block's process"
    (with-shell-workspace
      (fn [_ run!]
        (run!
          "n5-package"
          (fn [env]
            (let [ready
                  (promise)

                  token
                  (cancellation/cancellation-token)

                  sid
                  (:session-id env)

                  process
                  (promise)

                  await-first
                  task/await-first!]

              (with-redefs [task/await-first! (fn [& args]
                                                (deliver ready true)
                                                (apply await-first args))]
                (let [answer (cancellation/worker-future
                               "package-shell-cancel-test"
                               (bound-fn
                                 []
                                 (run-block!
                                   (assoc env :cancel-token token)
                                   (str "sh = await bash('sleep 40')\n" "print(sh.pid)\n"
                                        "try: wait(sh, timeout=30)\n" "finally: print('unwind')")
                                   {:output-fn
                                    (fn [event]
                                      (when-let [pid (parse-long (get event "data" ""))]
                                        (deliver process (.orElseThrow (ProcessHandle/of pid)))))})))]
                  (try (expect (true? (deref ready 5000 nil)))
                       (expect (some? (deref process 5000 nil)))
                       (cancellation/cancel! token)
                       (let [out (deref answer 5000 nil)
                             ^ProcessHandle process (deref process 5000 nil)]

                         (expect (:settled out) (pr-str out))
                         (expect (= :vis/interrupted (get-in out [:error :type])))
                         (expect (str/includes? (:stdout out) "unwind"))
                         (.get (.onExit process) 5 java.util.concurrent.TimeUnit/SECONDS)
                         (expect (empty? (task/running-shell-ids sid))))
                       (finally (.cancel ^java.util.concurrent.Future answer true)))))))))))
  (it "parks the block deadline during a wait, and reaps its process on close"
      (with-shell-workspace
        (fn [_ run!]
          (run! "n5-package"
                (fn [env]
                  (expect (:settled (run-block! env "pass")))
                  (let [out
                        (run-block!
                          env
                          "sh = await bash('sleep 5; printf ready', wait=8); print(sh.out.strip())"
                          {:timeout-ms 3500})]
                    (expect (= "ready\n" (:stdout out)) (pr-str out)))
                  (let [out
                        (run-block! env "sh = await bash('sleep 40'); print(sh.pid)")

                        pid
                        (parse-long (str/trim (:stdout out)))

                        sid
                        (:session-id env)

                        ^ProcessHandle process
                        (.orElseThrow (ProcessHandle/of pid))]

                    (expect (.isAlive process))
                    (runtime/close! *adapter* env)
                    (.get (.onExit process) 5 java.util.concurrent.TimeUnit/SECONDS)
                    (expect (empty? (task/running-shell-ids sid))))))))))

(defdescribe file-service-parity
  (it
    "matches compiled file, attachment and discovery results under workspace policy"
    (when-not (fs/windows?)
      (let [work
            (fs/file (fs/create-temp-dir {:prefix "vis-service-workspace-"}))

            outside
            (fs/file (fs/create-temp-file {:prefix "vis-service-outside-"}))

            router
            (svar/make-router [{:id :lmstudio
                                :api-key "test"
                                :base-url "http://127.0.0.1:1234/v1"
                                :models [{:name "fixture"}]}])

            code
            (str/join "\n"
                      ["print(ls('.', limit=1))" "print(show('fixture.txt', 1, 2))"
                       "print(edit('fixture.txt', 'old', 'changed'))"
                       "page = grep(query='marker', paths=['fixture.txt'], limit=1, context=0)"
                       "print(page, page.next_offset, page.is_capped, sep='\\n')"
                       "print(next(page), [str(p) for p in page.pages(2)], page.all(1), sep='\\n')"
                       "del page" "image = attach('fixture.png', audience='user')"
                       "print(show_attachment(image)['filename'])"
                       "assert get_attachment(image)['is_pending'] is True"
                       "print(get_attachment(image)['media_type'], len(read_attachment(image)))"
                       "private = attach(b'Name,Count\\na,1\\n', 'private.csv', audience='model')"
                       "assert get_attachment(private)['audience'] == 'model'"
                       "assert read_attachment(private) == b'Name,Count\\na,1\\n'"
                       "print([row['filename'] for row in list_attachments('fixture.png')])"
                       "del image" "print(doc('show'))" "print(apropos('^show$'))"
                       "def a_helper(): return 42" "print(defs('a_helper'))" "try:"
                       (str "    edit(" (pr-str (str outside)) ", 'outside', 'changed')")
                       "except PermissionError:" "    print('write refused')"])]

        (try
          (spit outside "outside")
          (spit (io/file work "vis.yml") "jail:\n  enabled: true\n")
          (with-open [out (io/output-stream (io/file work "fixture.png"))]
            (.write
              out
              (.decode
                (java.util.Base64/getDecoder)
                "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+a0ioAAAAASUVORK5CYII=")))
          (binding [activation/*boot-view*
                    (atom nil)

                    runtime/*adapters*
                    (atom {compiled-id compiled-runtime/adapter})

                    workspace/*workspace-root*
                    (str work)]

            (let [run!
                  (fn [id]
                    (spit (io/file work "fixture.txt") "old marker\nsecond marker\nthird marker\n")
                    (let [environment (loop-env/create-environment router
                                                                   {:db :memory :runtime-id id})]
                      (try (let [events (atom [])
                                 outcome (run-block! environment code {:tool-event-fn #(swap! events conj %)})]
                             (assoc outcome :listing-view (into [] (keep (fn [event]
                                                                          (when (= :ls (:operation event))
                                                                            (:presentation event)))) @events)))
                           (finally (loop-env/dispose-environment! environment)
                                    (checkpoint/delete-tree! (checkpoint/snapshot-dir
                                                               (:session-id environment)))))))

                  compiled
                  (run! compiled-id)

                  packaged
                  (run! "n5-package")

                  images
                  #(mapv (fn [a]
                           (select-keys a [:filename :media-type :kind :size :audience :base64]))
                         %)]

              (expect (nil? (:error compiled)) (pr-str (select-keys compiled [:error :stdout])))
              (expect (nil? (:error packaged)) (pr-str (select-keys packaged [:error :stdout])))
              (expect (str/includes? (:stdout packaged) "write refused"))
              (expect (= "outside" (slurp outside)))
              (expect (= (:stdout compiled) (:stdout packaged)))
              (expect (seq (:listing-view packaged)))
              (expect (= (:listing-view compiled) (:listing-view packaged)))
              (expect (not (str/includes? (:stdout packaged) "vis-table")))
              (expect (= ["fixture.png" "private.csv"] (mapv :filename (:attachments packaged))))
              (expect (= ["fixture.png"] (mapv :filename (:reinspect-attachments packaged))))
              (expect (= (images (:attachments compiled)) (images (:attachments packaged))))
              (expect (= (images (:reinspect-attachments compiled))
                         (images (:reinspect-attachments packaged))))))
          (finally (fs/delete-tree work) (fs/delete outside)))))))

(defdescribe
  sdk-view-parity
  (it
    "returns a table as data and stores the same app as the compiled session"
    (when-not (fs/windows?)
      (let [work
            (fs/file (fs/create-temp-dir {:prefix "vis-sdk-view-"}))

            router
            (svar/make-router [{:id :lmstudio
                                :api-key "test"
                                :base-url "http://127.0.0.1:1234/v1"
                                :models [{:name "fixture"}]}])

            table-code
            (str/join "\n"
                      ["from blockether import vis as sdk"
                       "node = sdk.ui.table('rates', [sdk.ui.table.column('item', 'Item')],"
                       "                    rows=[sdk.ui.table.row('r1', ['Sample'])], order='insertion', max_rows=10)"
                       "print(json.dumps(node, sort_keys=True))" "node"])

            app-code
            "print(attach(sdk.ui.app('Package table', node)).title)"

            run!
            (fn [id]
              (let [env
                    (loop-env/create-environment router {:db :memory :runtime-id id})

                    sid
                    (:session-id env)]

                (try
                  (let [table
                        (run-block! env table-code)

                        app
                        (run-block! env app-code)

                        attachment
                        (first (:attachments app))

                        stored
                        (some->> (:view-id attachment)
                                 (view/app-view sid))]

                    {:table table
                     :app app
                     :stored stored})
                  (finally (loop-env/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))]

        (try
          (binding [activation/*boot-view*
                    (atom nil)

                    runtime/*adapters*
                    (atom {compiled-id compiled-runtime/adapter})

                    workspace/*workspace-root*
                    (str work)]

            (let [compiled
                  (run! compiled-id)

                  package
                  (run! "n5-package")

                  table
                  (get-in package [:table :value])

                  data
                  #(select-keys % [:title :placement :nodes])

                  attachments
                  #(mapv (fn [a]
                           (select-keys a [:filename :media-type :kind :audience]))
                         (get-in % [:app :attachments]))]

              (doseq [outcome [(:table compiled) (:table package) (:app compiled) (:app package)]]
                (expect (nil? (:error outcome)) (pr-str (select-keys outcome [:stdout :error]))))
              (expect (= "table" (get table "type")))
              (expect (nil? (document/explain "view" "component" table)))
              (expect (= table (wire/parse-json (get-in compiled [:table :stdout]))))
              (expect (= table (wire/parse-json (get-in package [:table :stdout]))))
              (expect (= "Package table\n" (get-in compiled [:app :stdout]) (get-in package [:app :stdout])))
              (expect (= "Package table" (get-in package [:stored :title])))
              (expect (= (data (:stored compiled)) (data (:stored package))))
              (expect (= ["package-table.app.json"] (mapv :filename (attachments package))))
              (expect (= (attachments compiled) (attachments package)))
              (expect (nil? (get-in compiled [:app :activity])))
              (expect (= (get-in compiled [:app :activity]) (get-in package [:app :activity])))))
          (finally (fs/delete-tree work)))))))

(defn- legacy-revision!
  [sid literal spill-bytes omissions]
  (get (checkpoint/stage!
         sid
         nil
         legacy-state/snapshot-format
         "helpers.py"
         1024
         (util/utf8
           "import math\n\ndef saved():\n    return (lit, held, len(spilled), math.ceil(2.2))\n")
         (fn [dir _ _]
           (let [raw
                 (byte-array spill-bytes)

                 blob
                 #(checkpoint/stage-blob! dir nil (* 32 1024 1024) %)]

             {"inventory" {"saved" {"kind" "function"} "lit" {"kind" "variable"}}
              "omissions" omissions
              "literals" {"lit" (assoc (blob (util/utf8 (str "lit = " literal)))
                                  "line" 2
                                  "end_line" 2)}
              "pickles"
              {"held"
               (blob
                 (.decode
                   (Base64/getDecoder)
                   "gAWVLgAAAAAAAACMCGJ1aWx0aW5zlIwHY29tcGxleJSTlEdAAAAAAAAAAEdACAAAAAAAAIaUUpQu"))}
              "spills" {"spilled" (assoc (blob raw)
                                    "kind" "bytes"
                                    "transport_digest" (checkpoint/digest-bytes
                                                         "00000000000000000000000000000000"
                                                         raw))}})))
       "revision"))

(defdescribe
  legacy-migration
  (it
    "restores source, literals, pickles, and a spill above the inline limit; a fork restores partial history"
    (with-session
      (fn [environment]
        (let [sid
              (:session-id environment)

              fork
              (random-uuid)

              fork-env
              (environment! fork)

              first
              (legacy-revision! sid 3 2 {"lost" "Not saved."})

              last
              (legacy-revision! sid 7 (* 13 1024 1024) {})

              format
              (runtime/snapshot *adapter*)

              read!
              #(runtime/eval-block! *adapter*
                                    %
                                    "print(saved(), __vis_restore_report__['lost'].get('lost'))"
                                    {:timeout-ms 10000})]

          (try (checkpoint/write-catalog!
                 sid
                 {"schema" 1 "epoch" 0 "live" last "turns" {"first" first "last" last}})
               (expect (= "(7, (2+3j), 13631488, 3) None\n" (:stdout (read! environment))))
               (expect (= {} (get-in (live-state environment) [:manifest "omissions"])))
               (runtime/replace-worker! *adapter* environment)
               (expect (= "(7, (2+3j), 13631488, 3) None\n" (:stdout (read! environment))))
               (checkpoint/fork! sid fork [["first" "copy"]] false format)
               (expect (= "(3, (2+3j), 2, 3) not saved before the restart: Not saved.\n" (:stdout (read! fork-env))))
               (expect (= {"lost" "Not saved."}
                          (get-in (live-state fork-env) [:manifest "omissions"])))
               (finally (runtime/close! *adapter* fork-env)
                        (checkpoint/delete-tree! (checkpoint/snapshot-dir fork))))))))
  (it "refuses an unlisted file without making the old revision unreadable"
      (with-session
        (fn [environment]
          (let [sid
                (:session-id environment)

                rev
                (legacy-revision! sid 1 4 {})

                extra
                (io/file (checkpoint/revision-dir sid rev) "extra.bin")

                catalog
                {"schema" 1 "epoch" 0 "live" rev}]

            (checkpoint/write-catalog! sid catalog)
            (spit extra "keep this old artifact")
            (expect (= "unknown_state_artifact"
                       (try (runtime/context environment)
                            nil
                            (catch clojure.lang.ExceptionInfo e
                              (expect (= :runtime-state-migration (:type (ex-data e))))
                              (:worker-code (ex-data (ex-cause e)))))))
            (expect (= catalog (checkpoint/read-catalog sid)))
            (expect (= "keep this old artifact" (slurp extra)))
            (expect (string? (:source (checkpoint/read-state sid
                                                             legacy-state/snapshot-format
                                                             "helpers.py")))))))))

(defdescribe
  block-execution-parity
  (it
    "settles the same Activity and live view when either session block is cancelled"
    (when-not (fs/windows?)
      (fs/with-temp-dir
        [work {:prefix "vis-block-parity-"}]
        (let [router
              (svar/make-router [{:id :lmstudio
                                  :api-key "test"
                                  :base-url "http://127.0.0.1:1234/v1"
                                  :models [{:name "fixture"}]}])

              show!
              guest-file/show!

              source
              (str "listing = ls('.', limit=1)\n" "print('before stop')\n"
                   "shown = show('fixture.txt')\n" "while True: pass")

              run!
              (fn [id]
                (let [env
                      (loop-env/create-environment router {:db :memory :runtime-id id})

                      sid
                      (:session-id env)

                      token
                      (cancellation/cancellation-token)

                      opened
                      (promise)]

                  (try
                    (expect (nil? (:error (run-block! env "pass"))))
                    ;; Both file doors call the same host service. Open a live view there
                    ;; so the test observes the owning block without a guest-only view API.
                    (with-redefs [guest-file/show! (fn [& args]
                                                     (let [result (apply show! args)
                                                           live (view/open-live!
                                                                  {:session-id sid
                                                                   :title "Watching"
                                                                   :nodes [{:id "status"
                                                                            :type "status"
                                                                            :text
                                                                            "Fixture progress"}]})]

                                                       (deliver opened (:id live))
                                                       result))]
                      (let [evaluation
                            (cancellation/worker-future
                              "block-parity-test"
                              (bound-fn [] (run-block! (assoc env :cancel-token token) source)))]
                        (try (let [id (deref opened 15000 nil)]
                               (expect (some? id))
                               (cancellation/cancel! token)
                               (let [{:keys [activity attachments error stdout timeout? snapshot]
                                      :as result}
                                     (deref evaluation 15000 nil)]
                                 (expect result)
                                 (expect (some #(= id (:view-id %)) attachments) (pr-str result))
                                 (expect (nil? (view/live-view id)))
                                 {:rows (mapv #(select-keys %
                                                            [:operation :presenter :state :summary
                                                             :fallback])
                                              (:rows activity))
                                  :attachments (mapv #(select-keys %
                                                                   [:filename :media-type :kind
                                                                    :audience :reason])
                                                     attachments)
                                  ;; The snapshot note belongs to each adapter, not to the view.
                                  :stdout (first (str/split stdout #"(?m)^\w+ snapshot refused"))
                                  :error error
                                  :timeout? timeout?
                                  :snapshot (:status snapshot)}))
                             (finally (cancellation/cancel! token)
                                      (.cancel ^java.util.concurrent.Future evaluation true)))))
                    (finally (loop-env/dispose-environment! env)
                             (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))]

          (spit (str (fs/path work "fixture.txt")) "Fixture")
          (binding [activation/*boot-view*
                    (atom nil)

                    runtime/*adapters*
                    (atom {compiled-id compiled-runtime/adapter})

                    workspace/*workspace-root*
                    (str work)]

            (let [compiled
                  (run! compiled-id)

                  package
                  (run! "n5-package")]

              (expect (= [["ls" "succeeded"]] (mapv (juxt :operation :state) (:rows compiled))))
              (expect (= :refused (:snapshot compiled)))
              (expect (seq (:attachments compiled)))
              (expect (str/includes? (:stdout compiled) "before stop"))
              (expect (str/includes? (:stdout compiled) "Fixture progress"))
              (expect (= :vis/interrupted (get-in compiled [:error :type])))
              (expect (false? (:timeout? compiled)))
              (expect (= compiled package) (pr-str {:compiled compiled :package package})))))))))
