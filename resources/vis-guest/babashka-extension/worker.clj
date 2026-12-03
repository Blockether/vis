(in-ns 'vis.extension.worker)
(clojure.core/refer 'clojure.core)

(require '[babashka.classpath :as cp]
         '[cheshire.core :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[vis.extension :as extension])

(import '[java.io File])

(defn- load-package-paths!
  [prepared?]
  (let [root
        (.getCanonicalFile (io/file ""))

        config
        (io/file root "babashka/bb.edn")

        under-root?
        #(-> (.getCanonicalFile ^File %)
             .toPath
             (.startsWith (.toPath root)))]

    (when-not (under-root? config) (throw (ex-info "The Babashka config leaves its package." {})))
    (let [config
          (edn/read-string (slurp config :encoding "UTF-8"))

          paths
          (or (:paths config) ["src"])]

      (when-not (and (map? config) (sequential? paths) (every? string? paths))
        (throw (ex-info "Invalid Babashka extension paths in bb.edn." {})))
      (when (and (not prepared?) (or (seq (:deps config)) (seq (:pods config))))
        (throw (ex-info "Prepare the Babashka extension dependencies before loading the package."
                        {})))
      (doseq [path paths]
        (let [file (.getCanonicalFile (io/file root "babashka" path))]
          (when-not (and (under-root? file)
                         (.exists file)
                         (not (str/includes? (.getPath file) File/pathSeparator)))
            (throw (ex-info (str "Invalid Babashka extension classpath path: " path) {})))
          (cp/add-classpath (.getPath file)))))))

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
  [namespace ids prepared?]
  (load-package-paths! prepared?)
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

      host-call
      (fn [op payload]
        (when-not (identical? owner (Thread/currentThread))
          (throw (ex-info "Call Vis services on the tool thread." {})))
        (send! {:service (name op) :payload payload})
        (let [reply (receive!)]
          (when-not reply (throw (ex-info "Vis closed the extension connection." {})))
          (if-let [error (get reply "error")]
            (throw (ex-info
                     error
                     (if (= "unsupported" (get reply "error_type")) {:type :vis/unsupported} {})))
            (get reply "value"))))

      reply!
      (fn [f]
        (try (send! {:value (f)})
             (catch Throwable t
               (send! (cond-> {:error (or (ex-message t) "The Babashka extension failed.")}
                        (= :vis/unsupported (:type (ex-data t)))
                        (assoc :error-type "unsupported"))))))]

  (binding [*out*
            *err*

            *in*
            (java.io.StringReader. "")]

    (let [tools (atom {})]
      (loop []

        (when-let [{:strs [op namespace ids id args options prepared]} (receive!)]
          (case op
            "load"
            (reply! (fn []
                      (reset! tools (load-tools! namespace ids prepared))
                      true))

            "call"
            (reply! (fn []
                      (call-tool! @tools host-call id args options)))

            (throw (ex-info "Unknown Babashka extension request." {})))
          (recur))))))
