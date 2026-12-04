(in-ns 'vis.extension.worker)

(clojure.core/refer 'clojure.core)

(require '[cheshire.core :as json]
         '[clojure.string :as str]
         '[com.blockether.vis.contract.extension-declaration :as declaration]
         '[vis.extension :as extension])

(defn- wire-key
  [k]
  (cond (or (keyword? k) (symbol? k)) (let [k
                                            (name k)

                                            k
                                            (if (str/ends-with? k "?")
                                              (str (when-not (str/starts-with? k "is-") "is-")
                                                   (subs k 0 (dec (count k))))
                                              k)]

                                        (str/replace k "-" "_"))
        (nil? k) "null"
        :else (str k)))

(defn- wire-value
  [value]
  (cond (map? value) (reduce-kv (fn [m k v]
                                  (let [key (wire-key k)]
                                    (when (contains? m key)
                                      (throw (ex-info (str "Ambiguous wire key " key) {})))
                                    (assoc m key (wire-value v))))
                                {}
                                value)
        (coll? value) (mapv wire-value value)
        (or (integer? value) (nil? value) (boolean? value) (string? value)) value
        (number? value) (let [n (double value)]
                          (when (Double/isFinite n) n))
        (keyword? value) (subs (str value) 1)
        (instance? java.time.Instant value) (.toEpochMilli value)
        (instance? java.util.Date value) (.getTime value)
        :else (str value)))

(defn- kebab [id] (str/replace id "_" "-"))

(defn- load-tools!
  [namespace ids]
  (let [ns-sym (symbol namespace)]
    (require ns-sym)
    (let [publics (ns-publics ns-sym)]
      (into {}
            (map (fn [id]
                   (let [sym (symbol (kebab id))
                         v (get publics sym)]

                     (when-not (and v (fn? @v) (not (:macro (meta v))))
                       (throw (ex-info (str "Missing public tool function " ns-sym "/" sym ".")
                                       {})))
                     [id v])))
            ids))))

(defn- local-handler-info
  [entry namespace v _row]
  (let [{:keys [name ns doc macro file]} (meta v)]
    (when-not (and (var? v) (not macro) (fn? @v) (= namespace (str ns)) (= entry file))
      (throw (ex-info "A declared handler must be a local Var that holds a non-macro function."
                      {})))
    {:name (str name) :doc doc}))

(defn- callback-names
  [contract]
  (concat
    (keep (fn [id]
            (when-let [row (get contract id)] [id (get row "handler")]))
          ["activation" "context" "prompt"])
    (for [[kind key] [["hooks" "id"] ["slash_commands" "name"] ["apps" "key"]
                     ["app_actions" "id"] ["automations" "key"]]
          row (get contract kind)]
      [(declaration/callback-id kind (get row key)) (get row "handler")])
    (map-indexed (fn [index row] [(declaration/callback-id "network_filters" index)
                                 (get row "handler")])
                 (get contract "network_filters"))
    (for [{:strs [id callbacks]} (get contract "providers")
          [slot handler] callbacks]
      [(declaration/callback-id (declaration/callback-id "providers" id) slot) handler])
    (for [{:strs [id] :as row} (get contract "settings")
          slot ["read" "write" "on_change"]
          :let [handler (get row slot)]
          :when handler]
      [(declaration/callback-id (declaration/callback-id "settings" id) slot) handler])))

(defn- bind-names!
  [path namespace contract]
  (let [interns
        (some-> (find-ns (symbol namespace)) ns-interns)

        tools
        (declaration/tools contract)

        callbacks
        (callback-names contract)

        resolve!
        (fn [handler]
          (let [v (get interns (symbol handler))]
            (try (local-handler-info path namespace v nil)
                 (catch clojure.lang.ExceptionInfo e
                   (throw (ex-info (str "Cannot bind handler " namespace "/" handler
                                        ". " (ex-message e))
                                   {} e))))
            v))]
    (when (and (nil? interns) (empty? tools) (empty? callbacks))
      (throw (ex-info (str "Cannot find the declared namespace " namespace ".") {})))
    {:handlers (into {}
                     (map (fn [[group {:strs [id handler]}]]
                            [(declaration/tool-id group id) (resolve! (or handler (kebab id)))]))
                     tools)
     :callbacks (into {} (map (fn [[id handler]] [id (resolve! handler)])) callbacks)}))

(defn- load-entry!
  [entry contract json?]
  (let [path
        (.getCanonicalPath (java.io.File. ^String entry))

        namespace
        (get-in contract ["implementations" "babashka" "ns"])

        form
        (load-file path)

        {:keys [handlers callbacks]}
        (if json?
          (bind-names! path namespace contract)
          (let [{realized :contract :as exports}
                (declaration/project form namespace (partial local-handler-info path namespace))]
            (when-not (= contract realized)
              (throw (ex-info "The loaded declaration does not match the installed descriptor." {})))
            exports))]

    {:tools handlers
     :callbacks callbacks
     :setting-readers (into {}
                            (keep (fn [{:strs [id read]}]
                                    (when read [id (get callbacks (str "settings/" id "/read"))])))
                            (get contract "settings"))}))

(defn- call-tool!
  [tools host-call id args options]
  (binding [extension/*host-call* host-call]
    (apply (get tools id)
      (cond-> args
        (some? options)
        (conj (update-keys options (comp keyword kebab)))))))

;; The host owns stdout. Extension output cannot become a protocol line.
(let [out
      *out*

      in
      (java.io.BufferedReader. *in*)

      owner
      (Thread/currentThread)

      send!
      (fn [value]
        (binding [*out* out]
          (println (json/generate-string (wire-value value)))
          (flush)))

      receive!
      #(some-> (.readLine in)
               json/parse-string)

      exports
      (atom {})]

  (letfn
    [(host-call [op payload]
       (when-not (identical? owner (Thread/currentThread))
         (throw (ex-info "Call Vis services on the tool thread." {})))
       (send! {:service (name op) :payload payload})
       (loop []

         (let [reply (receive!)]
           (when-not reply (throw (ex-info "Vis closed the extension connection." {})))
           (cond (#{"call" "callback"} (get reply "op")) (do (dispatch! reply) (recur))
                 (get reply "error") (throw (ex-info (get reply "error")
                                                     (if (= "unsupported" (get reply "error_type"))
                                                       {:type :vis/unsupported}
                                                       {})))
                 :else (get reply "value")))))
     (dispatch! [{:strs [op namespace ids entry contract json id args options version payload]}]
       (try (binding [extension/*host-call* (when-not (= op "load") host-call)
                      extension/*setting-readers* (:setting-readers @exports)]
              (send! {:value (case op
                               "load"
                               (do (reset! exports (if entry
                                                     (load-entry! entry contract json)
                                                     {:tools (load-tools! namespace ids)}))
                                   true)

                               "call"
                               (call-tool! (:tools @exports) host-call id args options)

                               "callback"
                               (let [handler (get-in @exports [:callbacks id])]
                                 (when-not (and (= 1 version) (map? payload) handler)
                                   (throw (ex-info "Unknown Babashka callback or payload version."
                                                   {})))
                                 (handler payload))

                               (throw (ex-info "Unknown Babashka extension request." {})))}))
            (catch Throwable t
              (send! (cond-> {:error (or (ex-message t) "The Babashka extension failed.")}
                       (= :vis/unsupported (:type (ex-data t)))
                       (assoc :error-type "unsupported"))))))]
    (binding [*out*
              *err*

              *in*
              (java.io.StringReader. "")]

      (load-file (str (java.io.File. (.getParent (java.io.File. *file*)) "ui.clj")))
      (loop []

        (when-let [request (receive!)]
          (dispatch! request)
          (recur))))))
