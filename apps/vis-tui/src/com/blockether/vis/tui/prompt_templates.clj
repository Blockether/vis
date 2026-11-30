(ns com.blockether.vis.tui.prompt-templates
  "Find file-based prompt templates for slash completion."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.tui.paths :as paths]
            [clojure.string :as str]
            [com.blockether.vis.tui.template-discovery :as discovery]
            [com.blockether.vis.tui.util :as util]
            [com.blockether.vis.tui.workspace :as workspace]
            [taoensso.telemere :as tel]))

;; Frontmatter — minimal `---` fenced `key: value`, no YAML dependency

(defn parse-frontmatter
  "Split a markdown doc into `{:meta {kw str} :body str}`. A leading
   `---`-fenced block is parsed as `key: value` lines. No frontmatter →
   `{:meta {} :body <whole>}`. Keys are lower-cased keywords."
  [content]
  (let [content (str content)]
    (if-let [[_ fm body] (re-find #"(?s)\A---\r?\n(.*?)\r?\n---\r?\n?(.*)\z" content)]
      {:meta (into {}
                   (keep (fn [line]
                           (when-let [[_ k v] (re-matches #"\s*([A-Za-z][\w-]*)\s*:\s*(.*)" line)]
                             [(keyword (str/lower-case k)) (str/trim v)])))
                   (str/split-lines fm))
       :body (str/triml body)}
      {:meta {} :body (str/triml content)})))

;; File template discovery

(defn- name-stem [^String filename] (str/replace filename #"\.md\z" ""))

(defn- md-files
  [^java.io.File d]
  (when (.isDirectory d)
    (->> (.listFiles d)
         (filter #(and (.isFile ^java.io.File %) (str/ends-with? (.getName ^java.io.File %) ".md")))
         (sort-by #(.getName ^java.io.File %)))))

(defn- parse-template-file
  [scope ^java.io.File f]
  (try (let [{:keys [meta body]}
             (parse-frontmatter (slurp f))

             nm
             (or (util/non-blank (:name meta)) (util/non-blank (name-stem (.getName f))))]

         (when (and nm (not (str/blank? body)))
           {:name nm
            :description (or (util/non-blank (:description meta)) "")
            :body body
            :scope scope
            :path (.getAbsolutePath f)}))
       (catch Throwable t
         (tel/log! {:level :warn
                    :id ::template-parse-failed
                    :data {:path (.getAbsolutePath f) :error (ex-message t)}})
         nil)))

(defn- discover-project-dirs
  [project-dirs global-dir]
  (discovery/dedup-by-name (vec (concat (mapcat (fn [project-dir]
                                                  (keep #(parse-template-file :project %)
                                                        (when project-dir (md-files project-dir))))
                                                project-dirs)
                                        (keep #(parse-template-file :global %)
                                              (when global-dir (md-files global-dir)))))))

(defn- project-prompts-dirs
  []
  (mapv #(io/file % ".vis" "prompts") (workspace/ancestor-roots (workspace/cwd))))

(defn- global-prompts-dir ^java.io.File [] (io/file (paths/vis-home) "prompts"))

;; ── marker cache: stat-only revalidation, content re-read on change ─────────

(defonce ^:private cache (atom {}))

(defn- dir-marker
  [^java.io.File d]
  (when d
    [(.getAbsolutePath d)
     (mapv (fn [^java.io.File f]
             [(.getName f) (.lastModified f) (.length f)])
           (or (md-files d) []))]))

(defn- template-marker
  [project-dirs]
  {:root (workspace/workspace-root (workspace/cwd))
   :projects (mapv dir-marker project-dirs)
   :global (dir-marker (global-prompts-dir))})

(defn file-templates
  "Discovered file templates, nearest project first through the Git root, then
   user-global. Caches are isolated by canonical workspace root and marker-checked
   so alternating nested sessions cannot overwrite one another's discovery view."
  []
  (let [project-dirs
        (project-prompts-dirs)

        m
        (template-marker project-dirs)

        root
        (:root m)

        c
        (get @cache root)]

    (if (and c (= m (:marker c)))
      (:templates c)
      (let [fresh {:marker m :templates (discover-project-dirs project-dirs (global-prompts-dir))}]
        (swap! cache assoc root fresh)
        (:templates fresh)))))
