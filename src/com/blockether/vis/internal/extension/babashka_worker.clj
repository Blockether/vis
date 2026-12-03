(ns com.blockether.vis.internal.extension.babashka-worker
  "Load a contract into a trusted worker owned by one extension scope."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.skjema.core :as skjema]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.workspace.read-gate :as read-gate])
  (:import [java.io BufferedInputStream BufferedReader File Writer]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Base64 HexFormat]
           [java.util.concurrent CancellationException]))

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
        paths))))

(defn- package-classpath
  [^File root prepared]
  (->> prepared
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

(def ^:private assets {"sdk.clj" "vis/extension.clj" "worker.clj" "worker.clj"})

(defn- remove-assets!
  [dir]
  (doseq [name (conj (keys assets) "bb.edn")]
    (.delete (io/file dir name)))
  (.delete (io/file dir)))

(defn- start-process!
  [{:keys [executable ^File root classpath path-env]}]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-bb-extension-" (make-array FileAttribute 0)))

        file
        #(str (io/file dir %))]

    (try (doseq [[name resource] assets]
           (with-open [src (io/input-stream (io/resource (str "vis-guest/babashka-extension/"
                                                              resource)))]
             (io/copy src (io/file dir name))))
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
              :dir dir
              :in (io/reader (.getInputStream process) :encoding "UTF-8")
              :out (io/writer (.getOutputStream process) :encoding "UTF-8")}))
         (catch Throwable t (remove-assets! dir) (throw t)))))

(defn- stop-process!
  [{:keys [process active dir in out]}]
  (when process
    (locking active
      (when-let [job (first (reset-vals! active ::closed))]
        (when-not (= job ::closed) (future-cancel job))))
    (shell/kill-tree! process)
    (doseq [stream [in out]]
      (try (.close ^java.io.Closeable stream) (catch java.io.IOException _ nil)))
    (remove-assets! dir)))

;; A base64 message can carry the full 32 MiB inline attachment limit.
(def ^:private line-limit (* 48 1024 1024))

(defn- read-line!
  [^BufferedReader input]
  (let [buffer (StringBuilder.)]
    (loop []

      (let [ch (.read input)]
        (cond (= -1 ch) (throw (ex-info "The Babashka extension worker exited."
                                        {:type ::worker-exit}))
              (= 10 ch) (json/read-json (.toString buffer))
              (>= (.length buffer) line-limit)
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

(defn- service-reply
  [service op payload]
  (try {:value (service op payload)}
       (catch Exception t {:error (or (ex-message t) "The Vis extension service failed.")})))

(defn- serve-call!
  [in out request service]
  (write-line! out request)
  (loop []

    (let [reply (read-line! in)]
      (cond (and service (string? (get reply "service")))
            (do (write-line! out
                             (service-reply service (get reply "service") (get reply "payload")))
                (recur))
            (and (map? reply)
                 (= 1 (count reply))
                 (or (contains? reply "value") (string? (get reply "error"))))
            {:value (get reply "value") :error (get reply "error")}
            :else (throw (ex-info "Invalid Babashka extension reply." {:type ::protocol}))))))

(defn- exchange-lines!
  [{:keys [in out]} request service]
  (write-line! out request)
  (loop []

    (let [reply (read-line! in)]
      (cond (and service (string? (get reply "service")))
            (do (write-line! out
                             (service-reply service (get reply "service") (get reply "payload")))
                (recur))
            (and (map? reply)
                 (= 1 (count reply))
                 (or (contains? reply "value") (string? (get reply "error"))))
            {:value (get reply "value") :error (get reply "error")}
            :else (throw (ex-info "Invalid Babashka extension reply." {:type ::protocol}))))))

(defn- exchange!
  [{:keys [active] :as process} request service timeout-ms]
  (let [job (locking active
              (when (= ::closed @active)
                (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
              (reset! active (future (try (exchange-lines! process request service)
                                          (catch Exception t t)))))]
    (try (let [reply (deref job timeout-ms ::timeout)]
           (cond (= ::timeout reply) (throw (ex-info "The Babashka extension worker timed out."
                                                     {:type ::timeout}))
                 (instance? Exception reply) (throw reply)
                 :else reply))
         (catch CancellationException _
           (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
         (finally (future-cancel job) (compare-and-set! active job nil)))))

(defn- kebab [id] (str/replace id "_" "-"))

(defn- check-unique!
  [label values]
  (when-not (= (count values) (count (distinct values)))
    (throw (ex-info (str "Duplicate " label " in the Babashka extension contract.")
                    {:type ::contract}))))

(defn- schema-documents
  [schema]
  (letfn [(refs [doc]
            (into #{}
                  (keep (fn [node]
                          (when (and (map-entry? node) (#{"$ref" "$dynamicRef"} (key node)))
                            (let [ref (str (val node))]
                              (document/ref-document
                                (if (str/includes? ref "#") ref (str ref "#")))))))
                  (tree-seq coll? seq doc)))]
    (loop [pending
           (seq (refs schema))

           registry
           {}]

      (if-let [name (first pending)]
        (if (contains? registry name)
          (recur (next pending) registry)
          (let [doc (document/schema-document name)]
            (recur (into (vec (rest pending)) (refs doc)) (assoc registry name doc))))
        (into {} (map (juxt #(get % "$id") identity)) (vals registry))))))

(defn- compile-tool
  [{:strs [id parameters result] :as tool}]
  (let [required
        (filterv #(get % "required") parameters)

        optional
        (filterv #(not (get % "required")) parameters)]

    (check-unique! (str "parameter or alias for " id)
                   (mapcat #(cons (get % "name") (get % "aliases")) parameters))
    {:tool tool
     :required required
     :optional optional
     :validator (skjema/compile-schema result
                                       {:base (get (document/schema-document "extension") "$id")
                                        :registry (schema-documents result)
                                        :format-assertion true})}))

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
    (cond-> {:op "call" :id id :args (subvec args 0 n)}
      (seq optional)
      (assoc :options (resolve-options id optional (or options {}))))))

(defn- state-directory
  [scope name]
  (let [digest
        (MessageDigest/getInstance "SHA-256")

        hash
        (.formatHex (HexFormat/of) (.digest digest (.getBytes (wire/json-str scope) "UTF-8")))]

    (io/file (paths/vis-home) "extension-state" "babashka" hash name)))

(defn- attach-options
  [environment payload]
  (if-let [path (get payload "path")]
    (let [{:keys [^File file refusal]}
          (read-gate/readable-file environment (read-gate/env-root environment) path)
          limit (long capture/*attachment-limit-bytes*)]

      (when refusal (throw (ex-info (:message refusal) (dissoc refusal :message))))
      (if (> (.length file) limit)
        payload
        (with-open [in (BufferedInputStream. (io/input-stream file))]
          (let [data (.readNBytes in (int (inc limit)))]
            (if (> (alength data) limit)
              payload
              (-> payload
                  (dissoc "path")
                  (update "filename" #(or % (.getName file)))
                  (assoc "base64" (.encodeToString (Base64/getEncoder) data))))))))
    payload))

(defn- run-service
  [{:keys [contract state-dir]} environment op payload]
  (extension/with-context
    {:env environment}
    (case op
      "setting"
      (when-let [setting (some #(when (= payload (get % "id")) %) (get contract "settings"))]
        (let [value (toggles/value-of (workspace/workspace-root environment) payload)]
          (if (nil? value) (get setting "default") value)))

      "env"
      (when (some #{payload} (get contract "env")) (config/extension-env-value payload))

      "state-dir"
      (let [dir (.getCanonicalFile (io/file state-dir))]
        (when-not (or (.isDirectory dir) (.mkdirs dir))
          (throw (ex-info "Cannot make the extension state directory." {})))
        (.getPath dir))

      "attach"
      (get (attach/attach-print-reply (attach-options environment payload)) "value")

      "process"
      (let [[argv opts] payload]
        (when-not (and (:jail-policy-fn environment)
                       (vector? argv)
                       (seq argv)
                       (every? string? argv)
                       (map? opts))
          (throw (ex-info "Give a command argument vector in a session with a jail policy." {})))
        (shell/run-argv environment
                        argv
                        (select-keys (wire/->wire opts) ["dir" "timeout_secs" "env"])))

      "notify"
      ((requiring-resolve 'com.blockether.vis.internal.python.extensions/sdk-notify!)
        (get contract "name")
        (:session-id environment)
        (wire/->wire payload))

      (throw (ex-info "Unknown Vis extension service." {})))))

(defn- stop-entry!
  [{:keys [worker closed?]}]
  (locking worker (reset! closed? true) (stop-process! (first (reset-vals! worker nil)))))

(defn- discard-worker!
  [{:keys [worker]} process]
  (locking worker (when (compare-and-set! worker process nil) (stop-process! process))))

(defn- ensure-worker!
  [{:keys [worker closed? contract startup-timeout-ms prepared?] :as entry}]
  (let [process (locking worker
                  (when @closed?
                    (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
                  (if (when-let [^Process p (:process @worker)]
                        (.isAlive p))
                    nil
                    (do (stop-process! (first (reset-vals! worker nil)))
                        (reset! worker (start-process! entry)))))]
    (if-not process
      (or @worker (throw (ex-info "The Babashka extension is closed." {:type ::closed})))
      (try (let [{:keys [value error]}
                 (exchange! process
                            {:op "load"
                             :prepared prepared?
                             :namespace (get-in contract ["implementations" "babashka" "ns"])
                             :ids (mapv #(get % "id") (get contract "tools"))}
                            nil
                            startup-timeout-ms)]
             (when-not (true? value)
               (throw (ex-info (str "Cannot load Babashka extension " (get contract "name")
                                    ": " error)
                               {:type ::registration})))
             process)
           (catch Throwable t (discard-worker! entry process) (throw t))))))

(defn invoke!
  "Call a registered tool. A dead worker starts again for the next call. A call
   that loses its worker is never tried again."
  [{:keys [tools calls timeout-ms] :as entry} environment id args]
  (let [{:keys [validator] :as tool} (get tools id)]
    (when-not tool (throw (ex-info (str "Unknown Babashka tool " id ".") {:type ::unknown-tool})))
    (let [request (call-request tool id args)
          {:keys [error value]}
          (locking calls
            (let [process (ensure-worker! entry)]
              (try (exchange! process request (partial run-service entry environment) timeout-ms)
                   (catch Throwable t (discard-worker! entry process) (throw t)))))]

      (when error (throw (ex-info error {:type ::tool-error :tool id})))
      (when-let [explanation (skjema/explain validator value)]
        (throw (ex-info (str "Babashka tool " id
                             " returned a value outside its result schema: "
                             (document/explain-text explanation value))
                        {:type ::invalid-result :tool id})))
      value)))

(defn- setting-spec
  [{:strs [type] :as setting}]
  (let [fields {"is_secret" :secret?
                "is_settings" :settings?
                "is_persist" :persist?
                "is_experimental" :experimental?}]
    (-> (update-keys setting #(get fields % (wire/engine-key %)))
        (assoc :type (keyword (or type "boolean")))
        (update :persist? #(if (nil? %) true %)))))

(defn- registry-spec
  [{:keys [contract] :as entry}]
  (let [{:strs [name alias description version category settings env skills tools]} contract]
    {:ext/name name
     :ext/description description
     :ext/version version
     :ext/kind category
     :ext/source-nses ['com.blockether.vis.internal.extension.babashka-worker]
     :ext/prompt-fn (get-in contract ["prompts" "babashka"])
     :ext/toggles (mapv setting-spec settings)
     :ext/env (mapv #(hash-map :name % :required? true) env)
     :ext/engine
     {:ext.engine/alias (symbol (kebab (or alias name)))
      :ext.engine/symbols
      (mapv
        (fn [{:strs [id doc result] :as tool}]
          (let [{:keys [required optional]} (get-in entry [:tools id])
                argv (into ['env] (map #(symbol (kebab (get % "name")))) required)]

            (assoc (extension/symbol-entry
                     {:symbol (symbol (kebab id))
                      :doc doc
                      :arglists [(cond-> argv
                                   (seq optional)
                                   (conj 'options))]
                      :fn (fn [environment & args]
                            (extension/success {:result (invoke! entry environment id args)}))}
                     (cond-> {:inject-env? true
                              :tag (keyword (get-in entry [:tools id :tool "tag"] "observation"))
                              :description doc
                              :result "Data that satisfies the result schema in vis-extension.json."
                              :on-error-fn extension/tool-failure-on-error}
                       (seq optional)
                       (assoc :params
                         (mapv (fn [{:strs [name doc]}]
                                 (cond-> {:name name}
                                   (seq doc)
                                   (assoc :note doc)))
                               optional))))
              :extension/result-schema result
              :extension/tool-contract tool)))
        tools)}
     :extension/skills skills}))

(defn pool "Make the gateway-owned pool. Close it before gateway shutdown." [] (atom {}))

(defn register!
  "Load and check an installed package before publishing its registry spec.

   :scope is the pool owner key. :package-root is the installed current directory.
   :classpath overrides the prepared package-local paths from classpath.json. Either pass the
   session :environment (for its pinned binary) or an absolute :executable.
   The same immutable package and executable reuse one worker within the scope.
   Pass :state-scope when different worker owners share durable extension state."
  [pool
   {:keys [scope package-root classpath executable environment state-dir state-scope path-env
           startup-timeout-ms timeout-ms]
    :or {startup-timeout-ms 5000 timeout-ms 60000}}]
  (let [root
        (.getCanonicalFile (io/file package-root))

        contract
        (json/read-json (slurp (package-path root "vis-extension.json") :encoding "UTF-8"))

        name
        (get contract "name")

        executable
        (io/file (or executable (installed-executable environment)))]

    (when-not (and (some? scope)
                   (.isAbsolute executable)
                   (.canExecute executable)
                   (pos-int? timeout-ms)
                   (pos-int? startup-timeout-ms))
      (throw (ex-info "Give an owner scope, an absolute Babashka binary, and positive time limits."
                      {})))
    (when-let [explanation (document/explain "extension" contract)]
      (throw (ex-info (str "Invalid Babashka extension contract: "
                           (document/explain-text explanation contract))
                      {:type ::contract})))
    (check-unique! "tool ID" (mapv #(get % "id") (get contract "tools")))
    (check-unique! "setting ID" (mapv #(get % "id") (get contract "settings")))
    (let [classpath
          (or classpath (prepared-classpath root))

          prepared?
          (some? classpath)

          classpath
          (package-classpath root classpath)

          key
          [scope name]

          install
          [root contract executable classpath prepared?]]

      (locking pool
        (when (nil? @pool)
          (throw (ex-info "The Babashka extension pool is closed." {:type ::closed})))
        (let [current (get @pool key)]
          (if (= install (:install current))
            current
            (let [entry {:contract contract
                         :install install
                         :root root
                         :classpath classpath
                         :executable executable
                         :path-env path-env
                         :prepared? prepared?
                         :state-dir (or state-dir (state-directory (or state-scope scope) name))
                         :worker (atom nil)
                         :closed? (atom false)
                         :calls (Object.)
                         :startup-timeout-ms startup-timeout-ms
                         :timeout-ms timeout-ms
                         :tools (into {}
                                      (map (fn [tool]
                                             [(get tool "id") (compile-tool tool)]))
                                      (get contract "tools"))}
                  entry (assoc entry :spec (extension/build-extension (registry-spec entry)))]

              (ensure-worker! entry)
              (swap! pool assoc key entry)
              (when current (stop-entry! current))
              entry)))))))

(defn stop-scope!
  "Stop and forget all workers owned by this scope. Call before session retirement or reload."
  [pool scope]
  (locking pool
    (doseq [[[owner _ :as key] entry]
            @pool

            :when (= owner scope)]

      (swap! pool dissoc key)
      (stop-entry! entry)))
  nil)

(defn close!
  "Stop all owned workers and refuse more registrations."
  [pool]
  (locking pool
    (doseq [entry (vals (first (reset-vals! pool nil)))]
      (stop-entry! entry)))
  nil)
