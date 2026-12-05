(ns com.blockether.vis.compat.standalone-project
  "Find the import roots for the standalone interpreter. The guest reads project
   metadata. The host resolves and checks the paths. No metadata means no inferred
   roots; configuration can add roots."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.runtime :as runtime]
            [com.blockether.vis.internal.python.worker :as pyext])
  (:import [java.io File]))

(set! *warn-on-reflection* true)

(def ^:private project-config-src
  "Source of the project metadata reader. The native image includes this resource."
  (delay (some-> (io/resource "vis-python/project_config.py")
                 slurp)))

(defn- resolve-project-path
  "`path` as a `java.io.File`: absolute entries stand alone, relative ones
   resolve against `dir`, and a leading `~` expands to the home directory."
  ^File [^String dir ^String path]
  (let [expanded
        (paths/expand-home path)

        f
        (io/file expanded)]

    (if (.isAbsolute f) f (io/file dir expanded))))

(defn existing-paths
  "`paths` (raw, relative to `dir`) reduced to the canonical paths of the
   entries that actually exist, in declaration order, without duplicates.
   `pred` (default: exists) decides what counts."
  ([^String dir paths] (existing-paths dir paths #(.exists ^File %)))
  ([^String dir paths pred]
   (->> paths
        (remove str/blank?)
        (map str/trim)
        distinct
        (map #(resolve-project-path dir %))
        (filter pred)
        (mapv #(.getCanonicalPath ^File %)))))

(defn- existing-dirs
  "`existing-paths` restricted to directories, ignoring `.` (already on
   `sys.path` / already the run's target)."
  [^String dir paths]
  (existing-paths dir
                  (remove #{"." "./"} (map str/trim (remove str/blank? paths)))
                  #(.isDirectory ^File %)))

(defn- throwable-msg
  "A non-empty description of `t` for a `:error` / `:warning` string."
  ^String [^Throwable t]
  (or (not-empty (str (ex-message t))) (.getName (class t))))

(defn declared-config
  "Raw layout `dir`'s packaging metadata declares, read inside `ctx`:

     {:import-roots [\"src\" …] :testpaths [\"tests\" …]}

   in declaration order, exactly as written. Sources:

     [tool.setuptools.packages.find]   where       = [\"src\"]
     [tool.setuptools]                 package-dir = {\"\" = \"src\"}
     [tool.poetry]                     packages    = [{include = \"pkg\", from = \"src\"}]
     [tool.hatch.build.targets.wheel]  packages    = [\"src/pkg\"]
     [tool.pdm.build]                  package-dir = \"src\"
     [tool.pytest.ini_options]         pythonpath  = [\"src\"]   testpaths = [\"tests\"]
     setup.cfg [options]               package_dir = =src
     setup.cfg [tool:pytest] / pytest.ini / tox.ini [pytest]   pythonpath / testpaths

   Unreadable or absent metadata yields empty vectors, never a throw; a read that
   FAILED (as opposed to one that found nothing) also carries `:error` with why,
   so a caller can say so instead of reporting a project with no layout. The
   caller's globals are left exactly as they were found."
  [^String session ^String dir]
  (let [entry "__vis_project_config__"]
    (try (pyext/exec! pyext/shared-key session @project-config-src)
         (let [res (json/read-json
                     (pyext/run pyext/shared-key session (str entry "(" (runtime/source-string dir) ")"))
                     :key-fn
                     identity)]
           {:import-roots (mapv str (nth res 0 [])) :testpaths (mapv str (nth res 1 []))})
         (catch Throwable t {:import-roots [] :testpaths [] :error (throwable-msg t)})
         ;; The CLI interpreter is the human's own scope -- leave nothing behind.
         (finally (try (pyext/exec! pyext/shared-key session (str "del " entry))
                       (catch Throwable _ nil))))))

(defn- configured-import-roots
  "Read the configured source paths. Resolve relative paths against `dir` and
   expand `~`. Return an empty vector if configuration cannot be read."
  [^String dir]
  (try (let [configured (get-in (config/load-config-raw) ["runtime_settings" "python" "source_paths"])]
         (existing-dirs dir
                        (cond (string? configured) [configured]
                              (sequential? configured) configured
                              :else nil)))
       (catch Throwable _ [])))

(defn import-roots
  "Return the configured roots first, then the roots declared by the project in
   `dir`. Resolve them to distinct canonical paths of existing directories."
  [^String session ^String dir]
  (vec (distinct (concat (configured-import-roots dir)
                         (existing-dirs dir (:import-roots (declared-config session dir)))))))
