(ns com.blockether.vis.internal.extension.loose-catalog
  "Find loose extension sources and cache declarations from jailed workers."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.entry-files :as entries]
            [com.blockether.vis.internal.extension.loose-source :as loose]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel])
  (:import [java.io File]))

(set! *warn-on-reflection* true)

(defn supported?
  "True when the descriptor gives loose sources to the runtime worker."
  [descriptor]
  (contains? descriptor "discovery"))

(defn- name-matches?
  [^String pattern ^String name]
  (let [^ints p
        (.toArray (.codePoints pattern))

        ^ints s
        (.toArray (.codePoints name))

        m
        (alength p)

        n
        (alength s)]

    (loop [i
           0

           j
           0

           star
           -1

           retry
           0]

      (cond (and (= i m) (= j n)) true
            (and (< i m) (= (int \*) (aget p i))) (recur (inc i) j i j)
            (and (< i m) (< j n) (or (= (int \?) (aget p i)) (= (aget p i) (aget s j))))
            (recur (inc i) (inc j) star retry)
            (and (not (neg? star)) (< retry n)) (recur (inc star) (inc retry) star (inc retry))
            :else false))))

(defn- name-filter
  [{:strs [include exclude]}]
  (fn [^File file]
    (let [name (.getName file)]
      (and (some #(name-matches? % name) include) (not-any? #(name-matches? % name) exclude)))))

(defn- directory-entry
  [keep-name? directory-entries ^File directory]
  (let [root (.getCanonicalFile directory)]
    (some (fn [path]
            (let [file (io/file root path)]
              (when (and (keep-name? file) (.isFile file) (= file (.getCanonicalFile file))) file)))
          directory-entries)))

(defn- globs
  [keep-name? directory-entries rows]
  (mapcat (fn [{:keys [source error]}]
            (try (if error
                   [{:error error :file source}]
                   (into []
                         (keep (fn [^File file]
                                 (cond (.isDirectory file)
                                       (directory-entry keep-name? directory-entries file)
                                       (keep-name? file) file)))
                         (entries/expand-entry-glob source)))
                 (catch Exception t [{:error (ex-message t) :file source}])))
          rows))

(defn- scope-files
  [scopes descriptor]
  (let [discovery
        (get descriptor "discovery")

        keep-name?
        (name-filter discovery)]

    (into []
          (comp (mapcat (fn [items]
                          (mapcat items scopes)))
                (distinct))
          [(fn [{:keys [directory] :as scope}]
             (for [^File child
                   (sort-by #(.getName ^File %) (.listFiles (io/file directory)))

                   :when (and (not (.isDirectory child))
                              (not (str/starts-with? (.getName child) "."))
                              (keep-name? child))]

               [scope child]))
           (fn [{:keys [entries] :as scope}]
             (map #(vector scope %)
                  (globs keep-name? (get discovery "directory_entries") entries)))])))

(defn- source-record
  [descriptor root [{:keys [scope directory]} file]]
  (let [project-root
        (when (= "project" scope) root)

        record
        {:descriptor descriptor :state-scope [scope directory] :project-root project-root}]

    (if (map? file)
      (merge record file)
      (try (let [source (loose/read! file)]
             (assoc record
               :source source
               :file (:path source)))
           (catch Exception t
             (assoc record
               :file (str file)
               :error (ex-message t)))))))

(defn scan
  "Read the bounded loose source inputs for the selected runtime packages."
  [tier ids]
  (when-let [descriptors (seq (eduction (map packages/descriptor)
                                       (filter supported?)
                                       (remove #(packages/operation-unavailable? % :extension))
                                       ids))]
    (let [root (workspace/cwd-root)
          scopes (config/extension-package-scopes tier)]

      (loop [inputs (seq (mapcat (fn [descriptor]
                                   (map #(vector descriptor %) (scope-files scopes descriptor)))
                                 descriptors))
             total 0
             records []]

        (if-let [[descriptor row] (first inputs)]
          (if (or (= 256 (count records)) (>= total (* 32 1024 1024)))
            (conj records
                  {:file (str root)
                   :project-root root
                   :error "The loose extension scan reached its limit."})
            (let [record (source-record descriptor root row)]
              (recur (next inputs)
                     (+ total
                        (long (if-let [source (get-in record [:source :bytes])]
                                (alength ^bytes source)
                                0)))
                     (conj records record))))
          records)))))

(defn stamp
  "Return the content identities. The stamp never retains source bytes."
  [records]
  (mapv (fn [{:keys [descriptor state-scope source file error]}]
          [(:digest descriptor) state-scope file (:digest source) error])
        records))

(defonce ^:private cache (atom {}))

(defonce ^:private scope-status (atom {}))

(defn clear!
  "Forget declarations and status on reload."
  []
  (reset! cache {})
  (reset! scope-status {})
  nil)

(defn- declaration
  [{:keys [descriptor source]} epoch]
  (let [runtime-id
        (get descriptor "id")

        key
        [epoch runtime-id (:digest descriptor) (:source-dir source) (:entry source) (:digest source)]]

    (or (get @cache key)
        (let [result (try {:declaration (worker/discover! descriptor source)}
                          (catch Exception t {:error (or (ex-message t) (str (class t)))}))]
          (swap! cache (fn [current]
                         (let [current (assoc current key result)]
                           (if (> (count current) 64)
                             (dissoc current (first (remove #{key} (keys current))))
                             current))))
          result))))

(defn resolve-rows
  "Return the winning loose rows before the manifest catalog is applied."
  [records epoch]
  ;; Each discovery waits for a worker. Discover at once, then pick winners in order.
  (reduce (fn [out [{:keys [source descriptor project-root state-scope file]} found]]
            (let [{:keys [declaration error]} found]
              (if error
                (update out :failures conj {:file file :project-root project-root :error error})
                (assoc-in out
                  [:rows (get declaration "name")]
                  {:runtime-id (get descriptor "id")
                   :source source
                   :declaration declaration
                   :state-scope state-scope
                   :discovery-epoch epoch
                   :project-path (when project-root
                                   (paths/entry-project-path file project-root))}))))
          {:rows (sorted-map) :failures []}
          (map vector
               records
               (worker/in-parallel (fn [{:keys [error] :as record}]
                                     (if error {:error error} (declaration record epoch)))
                                   records))))

(defn publish-status!
  "Record per-file discovery results for the current host scope."
  [root failures loaded]
  (swap! scope-status assoc root {:failures failures :loaded loaded})
  (doseq [failure failures]
    (tel/log! {:level :warn :id ::discovery-failed :data failure}))
  nil)

(defn status
  "Read discovery status without scanning or starting a worker."
  [root]
  (let [all @scope-status]
    (apply merge-with
      into
      (map all
           (cond-> [nil]
             root
             (conj root))))))
