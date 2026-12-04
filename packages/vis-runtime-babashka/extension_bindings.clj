(ns extension-bindings
  (:require [babashka.classpath :as cp]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [edamame.core :as reader])
  (:import [java.nio.charset StandardCharsets]))

(defn locator
  [root implementation]
  (let [[path namespace] (str/split implementation #"#" 2)
        base (.getCanonicalFile (io/file root))
        entry (.getCanonicalFile (io/file base path))]
    (when-not (and namespace (re-matches #"[A-Za-z_][A-Za-z0-9_.-]*" namespace)
                   (.startsWith (.toPath entry) (.toPath base)) (.isFile entry))
      (throw (ex-info "Give a package file and its namespace as path#namespace." {})))
    [entry (symbol namespace)]))

(defn tools
  [declaration]
  (concat (map (juxt #(get % "id") identity) (get declaration "tools"))
          (for [{:strs [namespace methods]} (get declaration "groups")
                {:strs [id] :as row} methods]
            [(str namespace "." id) row])))

(def ^:private runtime-callbacks ["activation" "context" "prompt"])

(defn callbacks
  [declaration]
  (concat
    (filter #(map? (get declaration %)) runtime-callbacks)
    (for [[kind field] [["hooks" "id"] ["slash_commands" "name"] ["apps" "key"]
                        ["app_actions" "id"] ["automations" "key"]]
          row (get declaration kind)]
      (str kind "/" (get row field)))
    (map-indexed (fn [n _] (str "network_filters/" n)) (get declaration "network_filters"))
    (for [{:strs [id callbacks]} (get declaration "providers") slot (keys callbacks)]
      (str "providers/" id "/" slot))
    (for [{:strs [id] :as row} (get declaration "settings")
          slot ["read" "write" "on_change"] :when (get row slot)]
      (str "settings/" id "/" slot))))

(defn handler-symbol
  [id]
  (symbol (-> id (str/replace "_" "-") (str/replace #"[/.]" "--"))))

(defn inspect
  [root implementation declaration]
  (try
    (let [[entry namespace] (locator root implementation)
          source (with-open [in (io/input-stream entry)]
                   (let [data (.readNBytes in (inc (* 128 1024)))]
                     (when (> (alength data) (* 128 1024))
                       (throw (ex-info "The extension entry exceeds 128 KiB." {})))
                     (str (.decode (.newDecoder StandardCharsets/UTF_8)
                                   (java.nio.ByteBuffer/wrap data)))))
          forms (reader/parse-string-all source {:all true :read-eval false
                                                  :auto-resolve-ns true :read-cond :allow
                                                  :features #{:bb :clj}})
          names (set (keep (fn [form]
                             (when (and (seq? form)
                                        (#{'def 'defn 'defn- 'clojure.core/def
                                           'clojure.core/defn 'clojure.core/defn-} (first form)))
                               (second form))) forms))
          ids (concat (map first (tools declaration)) (callbacks declaration))
          symbols (map handler-symbol ids)]
      (cond
        (not= (list namespace) (keep #(when (and (seq? %) (#{'ns 'clojure.core/ns} (first %)))
                                      (second %)) forms))
        ["Declare the locator namespace in the extension entry."]
        (not= (count symbols) (count (set symbols)))
        ["Two declaration IDs map to the same handler."]
        :else (into [] (comp (remove names) (map #(str "Missing declared handler " % "."))) symbols)))
    (catch Throwable e
      (let [message (str "Cannot inspect the extension entry: " (ex-message e))]
        [(subs message 0 (min 4096 (count message)))]))))

(defn bind!
  [root implementation declaration prepared]
  (let [[entry namespace] (locator root implementation)
        base (.getCanonicalFile (io/file root))]
    (doseq [{:strs [path]} (get prepared "classpath")]
      (let [file (.getCanonicalFile (io/file base path))]
        (when-not (and (.startsWith (.toPath file) (.toPath base)) (.exists file))
          (throw (ex-info "A prepared classpath entry leaves its snapshot or is missing." {})))
        (cp/add-classpath (str file))))
    (load-file (str entry))
    (let [vars (ns-interns namespace)
          resolve! (fn [id]
                     (let [v (get vars (handler-symbol id))]
                       (when-not (and (var? v) (not (:macro (meta v))) (fn? @v)
                                      (= (str entry) (:file (meta v))))
                         (throw (ex-info (str "Cannot bind local function " id ".") {})))
                       v))
          tools (into {} (map (fn [[id row]] [id [(resolve! id) (get row "parameters")]]))
                      (tools declaration))
          callback-ids (distinct (concat (callbacks declaration)
                                         (filter (fn [id]
                                                   (let [v (get vars (handler-symbol id))]
                                                     (and (var? v) (fn? @v))))
                                                 runtime-callbacks)))
          callbacks (into {} (map (juxt identity resolve!)) callback-ids)
          directive #(some-> (get vars %) deref)
          prompt (directive 'vis-prompt)
          grants (directive 'vis-grants)]
      {:tools tools :callbacks callbacks
       :setting-readers (into {} (keep (fn [{:strs [id read]}]
                                         (when read [id (get callbacks (str "settings/" id "/read"))])))
                              (get declaration "settings"))
       :reply (cond-> {:bound (sort (into (set (keys tools)) (keys callbacks)))}
                (some? prompt) (assoc :prompt prompt)
                (some? grants) (assoc :grants grants))})))
