(ns com.blockether.vis.internal.extension.babashka-worker
  "Load a contract into a trusted worker owned by one extension scope."
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-declaration :as declaration]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.babashka-callbacks :as bb-callbacks]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.declaration :as registration]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.result :as result-schema]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.guest-ui :as guest-ui]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.view.core :as view]
            [taoensso.telemere :as tel])
  (:import [java.io BufferedReader File Writer]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Base64 HexFormat UUID]
           [java.util.concurrent CancellationException RejectedExecutionException ThreadPoolExecutor
            TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

(set! *warn-on-reflection* true)

(defn installed-executable
  "Get the binary for the session's pinned Babashka adapter. Do not search PATH."
  [environment]
  (let [adapter (runtime/adapter environment)]
    (when-not (and adapter
                   (= "babashka" (:id (runtime/descriptor adapter)))
                   (:available (runtime/descriptor adapter)))
      (throw (ex-info "Babashka is not installed for this session." {:type ::not-installed})))
    ;; install! on the installed Babashka variant returns its verified directory.
    (io/file (runtime/install! adapter nil)
             (if (str/starts-with? (System/getProperty "os.name") "Windows") "bb.exe" "bb"))))

(defn- package-path
  ^File [^File root path]
  (let [file (.getCanonicalFile (io/file root path))]
    (when-not (.startsWith (.toPath file) (.toPath root))
      (throw (ex-info "A Babashka extension path leaves its package." {:path path})))
    file))

(defn- prepared-classpath
  [^File root]
  (let [file (package-path root "classpath.json")]
    (when (.exists file)
      (let [paths (json/read-json (slurp file :encoding "UTF-8"))]
        (when-not (and (vector? paths) (every? #(and (string? %) (.isAbsolute (io/file %))) paths))
          (throw (ex-info "Expected absolute paths in the Babashka extension classpath.json file."
                          {:type ::contract})))
        ;; Old installs can omit the default source path from their classpath export.
        ;; If the package config has been removed, the prepared list is sufficient.
        (let [config (package-path root "babashka/bb.edn")
              default-src (package-path root "babashka/src")]

          (if (and (.isDirectory default-src)
                   (not (some #{(.getPath default-src)} paths))
                   (.isFile config)
                   (nil? (:paths (edn/read-string (slurp config :encoding "UTF-8")))))
            (conj paths (.getPath default-src))
            paths))))))

(defn- raw-classpath
  [^File root]
  (let [config
        (edn/read-string (slurp (package-path root "babashka/bb.edn") :encoding "UTF-8"))

        paths
        (or (:paths config) ["src"])]

    (when-not (and (map? config) (sequential? paths) (every? string? paths))
      (throw (ex-info "Invalid Babashka extension paths in bb.edn." {:type ::registration})))
    (when (or (seq (:deps config)) (seq (:pods config)))
      (throw (ex-info "Prepare the Babashka extension dependencies before loading the package."
                      {:type ::registration})))
    (mapv #(str (io/file "babashka" %)) paths)))

(defn- package-classpath
  [^File root entries]
  (->> entries
       (map (fn [path]
              (let [f
                    (io/file path)

                    file
                    (package-path root
                                  (if (.isAbsolute f)
                                    (str (.relativize (.toPath root)
                                                      (.toPath (.getCanonicalFile f))))
                                    path))]

                (when (or (not (.exists file)) (str/includes? (.getPath file) File/pathSeparator))
                  (throw (ex-info "Invalid Babashka extension classpath entry." {:path path})))
                (.getPath file))))
       distinct
       (str/join File/pathSeparator)))

;; `sdk.bb` is the guest namespace `vis.extension`. The suffix keeps JVM AOT, which compiles
;; each `.clj` namespace under resources, away from this Babashka-only file.
(def ^:private assets
  {"sdk.clj" ["vis-guest/babashka-extension/sdk.bb"
              "com/blockether/vis/contract/extension_declaration.clj"]
   "worker.clj" ["vis-guest/babashka-extension/worker.clj"]})

(def ^:private ui-source
  (delay
    (str
      "(ns vis (:require [vis.extension :as extension] [cheshire.core]))
"
      "(defn call [surface op opts] (if (= surface \"guest_media\" ) (extension/ui-media! op opts) (throw (ex-info \"Unknown UI operation.\" {}))))
"
      (guest-ui/clojure-source))))

(defn- remove-assets!
  [dir]
  (doseq [name (conj (keys assets) "bb.edn" "ui.clj")]
    (.delete (io/file dir name)))
  (.delete (io/file dir)))

(defn- start-process!
  [{:keys [executable ^File root classpath path-env]}]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-bb-extension-" (make-array FileAttribute 0)))

        file
        #(str (io/file dir %))]

    (try (doseq [[name resources] assets]
           (with-open [out (io/writer (io/file dir name) :encoding "UTF-8")]
             (doseq [resource resources]
               (with-open [src (io/reader (io/resource resource) :encoding "UTF-8")]
                 (io/copy src out))
               (.write out "\n"))))
         (spit (file "ui.clj") @ui-source :encoding "UTF-8")
         ;; Do not run package config, tasks, preloads, or dependency resolution at boot.
         (spit (file "bb.edn") "{}" :encoding "UTF-8")
         (let [argv
               [(str executable) "--config" (file "bb.edn") "--classpath" classpath "--init"
                (file "sdk.clj") (file "worker.clj")]

               builder
               (doto (ProcessBuilder. ^java.util.List argv)
                 (.directory root)
                 (.redirectError ProcessBuilder$Redirect/DISCARD))

               env
               (.environment builder)

               windows-root
               (get env "SystemRoot")]

           (.clear env)
           (when windows-root (.put env "SystemRoot" windows-root))
           (.put env "PATH" (or path-env (System/getenv "PATH") ""))
           (let [process (.start builder)]
             {:process process
              :active (atom nil)
              :subscriptions (atom {})
              :inputs (atom {})
              :dir dir
              :in (io/reader (.getInputStream process) :encoding "UTF-8")
              :out (io/writer (.getOutputStream process) :encoding "UTF-8")}))
         (catch Throwable t (remove-assets! dir) (throw t)))))

(defn- stop-process!
  [{:keys [process active dir in out subscriptions inputs]}]
  (when process
    (locking active
      (when-let [job (first (reset-vals! active services/closed))]
        (when-not (= job services/closed) (future-cancel job))))
    (shell/kill-tree! process)
    (doseq [stream [in out]]
      (try (.close ^java.io.Closeable stream) (catch java.io.IOException _ nil)))
    (locking subscriptions
      (doseq [[id {:keys [owner]}] (first (reset-vals! subscriptions {}))]
        (bus/unsubscribe! owner id)))
    (locking inputs
      (doseq [receipt (vals (first (reset-vals! inputs {})))]
        (view/stop-input! receipt)))
    (remove-assets! dir)))

;; A base64 message can carry the full 32 MiB inline attachment limit.
(def ^:private ^:const line-limit (* 48 1024 1024))

(defn- read-line!
  [^BufferedReader input]
  (let [buffer (StringBuilder.)]
    (loop []

      (let [ch (.read input)]
        (cond (= -1 ch) (throw (ex-info "The Babashka extension worker exited."
                                        {:type ::worker-exit}))
              (= 10 ch) (json/read-json (.toString buffer))
              (>= (.length buffer) (long line-limit))
              (throw (ex-info "The Babashka extension reply is too large." {:type ::protocol}))
              :else (do (.append buffer (char ch)) (recur)))))))

(defn- write-line!
  [^Writer out value]
  (let [text (wire/json-str value)]
    (when (> (count text) line-limit)
      (throw (ex-info "The Babashka extension request is too large." {:type ::protocol})))
    (.write out ^String text)
    (.write out (int 10))
    (.flush out)))

(def ^:private host-document "extension-host")

(def ^:private service-table
  (delay (get (document/schema-document host-document) "x-vis-services")))

(defn- check-service-data!
  [op spec phase data]
  (let [definition (subs (get-in spec [phase "$ref"]) (count "#/$defs/"))]
    (when-not (document/valid? host-document definition data)
      (throw (ex-info (str "Invalid " phase " for Vis extension service " op ".") {})))))

(defn- service-reply
  [service op payload]
  (try (let [spec (get @service-table op)]
         (when-not (and spec (not= "bind" (get spec "phase")))
           (throw (ex-info "Unknown Vis extension service." {})))
         (check-service-data! op spec "payload" payload)
         (let [result (service op payload)]
           (check-service-data! op spec "result" result)
           {:value result}))
       (catch InterruptedException t (throw t))
       (catch Exception t
         (when (#{::worker-exit ::protocol} (:type (ex-data t))) (throw t))
         (cond-> {:error (or (ex-message t) "The Vis extension service failed.")}
           (= :vis/unsupported (:type (ex-data t)))
           (assoc :error-type "unsupported")))))

(defn- exchange-lines!
  [{:keys [in out]} request service]
  (when-not (document/valid? host-document
                             (case (:op request)
                               "load"
                               "load_request"

                               "callback"
                               "callback_request"

                               "call_request")
                             request)
    (throw (ex-info "Invalid Babashka extension request." {:type ::protocol})))
  (write-line! out request)
  (loop []

    (let [reply (read-line! in)]
      (cond (and service (document/valid? host-document "service_request" reply))
            (do (write-line! out
                             (service-reply service (get reply "service") (get reply "payload")))
                (recur))
            (document/valid? host-document (if (= "load" (:op request)) "load_reply" "reply") reply)
            {:value (get reply "value")}
            (document/valid? host-document "error" reply) {:error (get reply "error")
                                                           :error-type (get reply "error_type")}
            :else (throw (ex-info "Invalid Babashka extension reply." {:type ::protocol}))))))

(def ^:private ^:dynamic *exchange-thread*
  "The only host thread that can send a nested request on paused worker connections."
  nil)

(defn- exchange!
  [{:keys [active] :as process} request service timeout-ms]
  (let [job (locking active
              (when (= services/closed @active)
                (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
              (reset! active
                      (future
                        (binding [*exchange-thread* (Thread/currentThread)]
                          (try (exchange-lines! process request service)
                               (catch Exception t t))))))]
    (try (let [reply (if timeout-ms (deref job timeout-ms ::timeout) @job)]
           (cond (= ::timeout reply) (throw (ex-info "The Babashka extension worker timed out."
                                                     {:type ::timeout}))
                 (instance? Exception reply) (throw reply)
                 :else reply))
         (catch CancellationException _
           (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
         (finally (future-cancel job) (compare-and-set! active job nil)))))

(defn- kebab [id] (str/replace id "_" "-"))

(defn- compile-tool
  [defs {:strs [parameters result] :as tool}]
  (let [required
        (filterv #(get % "required") parameters)

        optional
        (filterv #(not (get % "required")) parameters)]

    {:tool tool
     :required required
     :optional optional
     :validator (result-schema/compile-result defs result)}))

(defn- resolve-options
  [id parameters options]
  (let [options
        (wire/->wire options)

        pairs
        (mapcat (fn [{:strs [name aliases]}]
                  (map #(vector % name) (cons name aliases)))
                parameters)

        names
        (into {} pairs)

        parsed
        (reduce-kv (fn [m k v]
                     (let [canonical (get names k)]
                       (cond (nil? canonical) (throw (ex-info
                                                       (str "Unknown option " k " for " id ".")
                                                       {:type ::arguments}))
                             (contains? m canonical)
                             (throw (ex-info (str "Duplicate option " canonical " for " id ".")
                                             {:type ::arguments}))
                             :else (assoc m canonical v))))
                   {}
                   options)]

    (into {}
          (keep (fn [{:strs [name default] :as param}]
                  (cond (contains? parsed name) [name (get parsed name)]
                        (contains? param "default") [name default])))
          parameters)))

(defn- call-request
  [{:keys [required optional]} id args]
  (let [n
        (count required)

        args
        (vec args)

        options
        (get args n)]

    (when-not (or (= n (count args)) (and (seq optional) (= (inc n) (count args)) (map? options)))
      (throw (ex-info (str "Invalid arguments for "
                           id
                           ": give "
                           n
                           " positional arguments"
                           (when (seq optional) " and an optional map")
                           ".")
                      {:type ::arguments})))
    (walk/postwalk (fn [value]
                     (if (bytes? value)
                       {"__vis_bytes__" (.encodeToString (Base64/getEncoder) ^bytes value)}
                       value))
                   (cond-> {:op "call" :id id :args (subvec args 0 n)}
                     (seq optional)
                     (assoc :options (resolve-options id optional (or options {})))))))

(defn- state-directory
  [scope name]
  (let [digest
        (MessageDigest/getInstance "SHA-256")

        hash
        (.formatHex (HexFormat/of) (.digest digest (.getBytes (wire/json-str scope) "UTF-8")))]

    (io/file (paths/vis-home) "extension-state" "babashka" hash name)))

(declare invoke-callback!)

(defn- run-service
  [entry environment call dir secrets op payload]
  (extension/with-context {:env environment :ext (:spec entry)}
    (services/dispatch! op (if (= "notify" op) (wire/->wire payload) payload)
                        {:entry entry :environment environment :call call :dir dir :secrets secrets
                         :invoke (partial invoke-callback! entry)
                         :printer bb-callbacks/*provider-printer*
                         :shell-tool-refusal "Use vis.extension/shell! to start a shell."})))

(def ^:private ^:dynamic *active-workers*
  "Processes paused in synchronous host services, indexed by worker atom."
  {})

(def ^:private ^:dynamic *call-depth* 0)

(defn- stop-entry!
  [{:keys [worker closed? hook-worker] :as entry}]
  (when-let [process (locking worker (reset! closed? true) (first (reset-vals! worker nil)))]
    (stop-process! process)
    (view/close-owned-by! process))
  (.shutdownNow ^ThreadPoolExecutor hook-worker)
  (services/cancel-shells! entry (constantly true)))

(defn- discard-worker!
  [{:keys [worker]} process]
  (when (locking worker (compare-and-set! worker process nil))
    (stop-process! process)
    (view/close-owned-by! process)))

(defn- ensure-worker!
  [{:keys [worker closed? contract json? startup-timeout-ms] :as entry}]
  (let [process (locking worker
                  (when @closed?
                    (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
                  (if (when-let [^Process p (:process @worker)]
                        (.isAlive p))
                    nil
                    (do (when-let [old (first (reset-vals! worker nil))]
                          (stop-process! old)
                          (view/close-owned-by! old))
                        (reset! worker (start-process! entry)))))]
    (if-not process
      (or @worker (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
      (try (let [{:keys [value error]}
                 (exchange! process
                            (if (= 2 (get contract "contract_version"))
                              {:op "load" :entry declaration/entry :contract contract :json json?}
                              {:op "load"
                               :namespace (get-in contract ["implementations" "babashka" "ns"])
                               :ids (mapv #(get % "id") (get contract "tools"))})
                            nil
                            startup-timeout-ms)]
             (when-not (true? value)
               (throw (ex-info (str "Cannot load Babashka extension " (get contract "name")
                                    ": " error)
                               {:type ::registration})))
             process)
           (catch Throwable t (discard-worker! entry process) (throw t))))))

(defn- invoke-worker!
  [{:keys [^ReentrantLock calls timeout-ms worker] :as entry} environment request dir secrets]
  (when (>= (long *call-depth*) 16)
    (throw (ex-info "The Babashka extension call depth limit was reached." {})))
  (let [paused (get *active-workers* worker)
        active (when (identical? *exchange-thread* (Thread/currentThread)) paused)]
    (when (and paused (not active))
      (throw (ex-info "A nested worker call must run on its exchange thread." {})))
    (when-not active
      (cond (or extension/*nested-tool-call?* (seq *active-workers*))
            (when-not (.tryLock calls)
              (throw (ex-info "The Babashka extension is busy; the nested tool call cannot wait."
                              {})))
            (and timeout-ms (= "callback" (:op request)))
            (when-not (.tryLock calls (long timeout-ms) TimeUnit/MILLISECONDS)
              (throw (ex-info "The Babashka extension callback timed out waiting for the worker."
                              {:type ::timeout})))
            :else (.lockInterruptibly calls)))
    (try (let [token (:cancel-token environment)]
           (when (cancellation/cancelled? token) (throw (InterruptedException.)))
           (let [process (or active (ensure-worker! entry))
                 call (atom true)
                 stop! (fn []
                         (reset! call false)
                         (try (discard-worker! entry process)
                              (finally (services/cancel-shells! entry #(identical? call (:call %))))))
                 dispose! (cancellation/on-cancel! token stop!)
                 service (partial run-service
                                  (assoc (merge entry
                                                (select-keys process [:subscriptions :inputs :active]))
                                    :view-owner process)
                                  environment
                                  call
                                  dir
                                  secrets)]

             (try (let [reply (binding [*active-workers* (assoc *active-workers* worker process)
                                        *call-depth* (inc *call-depth*)]

                                ;; The guest is waiting for this host service. It can dispatch
                                ;; another call on the same connection before taking its reply.
                                (if active
                                  (exchange-lines! process request service)
                                  (exchange! process request service timeout-ms)))]
                    (when (cancellation/cancelled? token) (throw (InterruptedException.)))
                    reply)
                  (catch Throwable t
                    (if active
                      (services/cancel-shells! entry #(identical? call (:call %)))
                      (stop!))
                    (if (cancellation/cancelled? token) (throw (InterruptedException.)) (throw t)))
                  (finally (reset! call false) (when dispose! (dispose!))))))
         (finally (when-not active (.unlock calls))))))

(defn invoke!
  "Call a registered tool. A dead worker starts again for the next call. A call
   that loses its worker is never tried again."
  [{:keys [tools] :as entry} environment id args]
  (let [{:keys [validator] :as tool} (get tools id)]
    (when-not tool (throw (ex-info (str "Unknown Babashka tool " id ".") {:type ::unknown-tool})))
    (let [request (call-request tool id args)
          dir (atom nil)
          secrets (atom [])]

      (try (let [{:keys [error error-type value] :as reply}
                 (invoke-worker! entry environment request dir secrets)]
             (services/check-secret! secrets reply)
             (when error
               (throw (ex-info error
                               {:type
                                (if (= "unsupported" error-type) :vis/unsupported ::tool-error)
                                :tool id})))
             (result-schema/check! validator (str "Babashka tool " id) value
                                   {:type ::invalid-result :tool id}))
           (finally (locking dir (services/delete-temp! (first (reset-vals! dir services/closed)))))))))

(defn setting-spec
  "Build a setting row for the host catalog or session from one declaration."
  [invoke {:strs [type] :as setting}]
  (let [fields {"is_secret" :secret?
                "is_settings" :settings?
                "is_persist" :persist?
                "is_experimental" :experimental?}]
    (merge (-> (dissoc setting "read" "write" "on_change")
               (update-keys #(get fields % (wire/engine-key %)))
               (assoc :type (keyword (or type "boolean")))
               (update :persist? #(if (nil? %) true %)))
           (bb-callbacks/setting-callbacks invoke setting))))

(defn- invoke-callback!
  [entry environment id payload]
  (let [dir
        (atom nil)

        secrets
        (atom [])

        request
        {:op "callback" :version 1 :id id :payload payload}]

    (try (let [{:keys [error value] :as reply}
               (invoke-worker! (-> entry
                                   (assoc :spec @(:callback-spec entry))
                                   (update :timeout-ms #(or % settings/*eval-timeout-ms*)))
                               environment
                               request
                               dir
                               secrets)]
           (services/check-secret! secrets reply)
           (when error (throw (ex-info error {:type ::callback-error :callback id})))
           value)
         (finally (locking dir (services/delete-temp! (first (reset-vals! dir services/closed))))))))

(defn dispatch-callback!
  "Call a declared handler from a host contribution, with its callback context."
  [entry environment id payload]
  (invoke-callback! entry environment id payload))

(defn- enqueue-hook!
  [{:keys [worker closed? contract hook-worker]} run]
  (when-not (or @closed? (contains? *active-workers* worker))
    (try (.execute ^ThreadPoolExecutor hook-worker ^Runnable run)
         (catch RejectedExecutionException _
           (when-not @closed?
             (tel/log!
               {:level :warn :id ::hook-dropped :data {:extension (get contract "name")}}))))))

(defn- registry-spec
  [{:keys [contract] :as entry}]
  (let [{:strs [name alias category settings]}
        contract

        alias
        (kebab (or alias name))

        grouped?
        (seq (get contract "groups"))]

    (registration/registry-spec
      contract
      {:source-ns 'com.blockether.vis.internal.extension.babashka-worker
       :alias (symbol alias)
       :kind category}
      (merge
        {:ext/toggles (mapv (partial setting-spec (partial invoke-callback! entry)) settings)
         :ext/engine {:ext.engine/exact-symbol-names? (boolean grouped?)
                      :ext.engine/symbols
                      (mapv
                        (fn [[group {:strs [id doc result activity tag] :as tool}]]
                          (let [rpc-id
                                (declaration/tool-id group id)

                                {:keys [required optional]}
                                (get-in entry [:tools rpc-id])

                                argv
                                (into ['env] (map #(symbol (kebab (get % "name")))) required)

                                sym
                                (if grouped?
                                  (symbol (if group (kebab group) alias) (kebab id))
                                  (symbol (kebab id)))]

                            (assoc (extension/symbol-entry
                                     {:symbol sym
                                      :doc doc
                                      :arglists [(cond-> argv
                                                   (seq optional)
                                                   (conj 'options))]
                                      :fn (fn [environment & args]
                                            (extension/success
                                              {:result (invoke! entry environment rpc-id args)}))}
                                     (cond-> {:inject-env? true
                                              :tag (keyword (or tag "observation"))
                                              :description doc
                                              :result
                                              "Data that satisfies the declared result schema."
                                              :on-error-fn extension/tool-failure-on-error}
                                       activity
                                       (assoc :presenter
                                         (keyword (get activity "presenter")) :activity
                                         (cond-> {:show-start (get activity "show_start" true)}
                                           (get activity "label")
                                           (assoc :headline (get activity "label"))))

                                       (seq optional)
                                       (assoc :params
                                         (mapv (fn [{:strs [name doc]}]
                                                 (cond-> {:name name}
                                                   (seq doc)
                                                   (assoc :note doc)))
                                               optional))))
                              :extension/result-schema result
                              :extension/tool-contract tool)))
                        (declaration/tools contract))}}
        (bb-callbacks/contributions contract
                                    (partial invoke-callback! entry)
                                    (partial enqueue-hook! entry))))))

(defn pool "Make the gateway-owned pool. Close it before gateway shutdown." [] (atom {}))

(defn register!
  "Load and check an installed package before publishing its registry spec.

   :scope is the pool owner key. :package-root is the installed snapshot directory.
   :classpath overrides the prepared package-local paths from classpath.json. Either pass the
   session :environment (for its pinned binary) or an absolute :executable.
   The same immutable package and executable reuse one worker within the scope.
   Pass :state-scope when different worker owners share durable extension state."
  [pool
   {:keys [scope package-root classpath executable environment state-dir state-scope path-env
           startup-timeout-ms timeout-ms]
    :or {startup-timeout-ms 5000}}]
  (let [root
        (.getCanonicalFile (io/file package-root))

        {:keys [contract json?]}
        (implementation/source! root)

        name
        (get contract "name")

        executable
        (io/file (or executable (installed-executable environment)))]

    (when-not (and (some? scope)
                   (.isAbsolute executable)
                   (.canExecute executable)
                   (or (nil? timeout-ms) (pos-int? timeout-ms))
                   (pos-int? startup-timeout-ms))
      (throw (ex-info "Give an owner scope, an absolute Babashka binary, and positive time limits."
                      {})))
    (when (= 2 (get contract "contract_version"))
      (implementation/regular-file! root
                                    declaration/entry
                                    "The installed Babashka entry is missing."))
    (let [classpath
          (package-classpath root (or classpath (prepared-classpath root) (raw-classpath root)))

          key
          [scope name]

          setting-home-root
          (services/extension-setting-home-root environment)

          install
          [root contract json? executable classpath setting-home-root]]

      (locking pool
        (when (nil? @pool)
          (throw (ex-info "The Babashka extension pool is closed." {:type ::closed})))
        (let [current (get @pool key)]
          (if (= install (:install current))
            current
            (let [entry {:contract contract
                         :json? json?
                         :install install
                         :root root
                         :classpath classpath
                         :executable executable
                         :path-env path-env
                         :setting-home-root setting-home-root
                         :state-dir (or state-dir (state-directory (or state-scope scope) name))
                         :worker (atom nil)
                         :callback-spec (volatile! nil)
                         :closed? (atom false)
                         :calls (ReentrantLock.)
                         :hook-worker (callbacks/hook-worker name (constantly nil))
                         :shell-origin (str "babashka-extension:" (UUID/randomUUID))
                         :shells (atom {})
                         :startup-timeout-ms startup-timeout-ms
                         :timeout-ms timeout-ms
                         :tools (into {}
                                      (map (fn [[group tool]]
                                             [(declaration/tool-id group (get tool "id"))
                                              (compile-tool (get contract "$defs") tool)]))
                                      (declaration/tools contract))}
                  entry (assoc entry :spec (extension/build-extension (registry-spec entry)))]

              (vreset! (:callback-spec entry) (:spec entry))
              (ensure-worker! entry)
              (swap! pool assoc key entry)
              (when current (stop-entry! current))
              entry)))))))

(defn prune-scope!
  "Stop and forget the workers in `scope` whose package names are not in `keep-names`."
  [pool scope keep-names]
  (locking pool
    (doseq [[[owner name :as key] entry]
            @pool

            :when (and (= owner scope) (not (contains? keep-names name)))]

      (swap! pool dissoc key)
      (stop-entry! entry)))
  nil)

(defn stop-scope!
  "Stop and forget all workers owned by this scope. Call before session retirement."
  [pool scope]
  (prune-scope! pool scope #{}))

(defn close!
  "Stop all owned workers and refuse more registrations."
  [pool]
  (locking pool
    (doseq [entry (vals (first (reset-vals! pool nil)))]
      (stop-entry! entry)))
  nil)
