(ns com.blockether.vis.internal.python.project
  "What a Python project DECLARES about its own layout: import roots (the `src`
   layout every packaging backend spells differently) and pytest's `testpaths`.

   The metadata is parsed by PYTHON'S OWN parsers inside a Python session --
   `tomllib` for `pyproject.toml`, `configparser` for `setup.cfg` / `pytest.ini`
   / `tox.ini` -- never a regex over the file text. The Python side
   (`resources/vis-python/project_config.py`) returns RAW declared strings;
   everything host-shaped (`~` expansion, resolution against the project dir,
   existence, canonicalisation, dedup, `runtime_settings.python.source_paths` config) lives here.

   Inference is purely declarative: a project without such metadata gets
   nothing inferred, and `runtime_settings.python.source_paths` is how a user says it outright.
   Every failure degrades to nothing rather than breaking the caller."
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
  "Python source of the packaging-metadata reader, embedded in the native image
   by build.clj's `-H:IncludeResources=vis-python/.*`."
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
  "Import roots the user declared in merged config as `runtime_settings.python.source_paths` --
   the explicit escape hatch for a project whose layout Vis cannot infer (or
   does not infer the way the user wants):

     runtime_settings:
       python:
         source_paths: [src, lib/vendor]

   Relative entries resolve against `dir`, `~` expands, and any config failure
   degrades to nothing rather than breaking the caller."
  [^String dir]
  (try (let [configured (get-in (config/load-config-raw) ["runtime_settings" "python" "source_paths"])]
         (existing-dirs dir
                        (cond (string? configured) [configured]
                              (sequential? configured) configured
                              :else nil)))
       (catch Throwable _ [])))

(defn import-roots
  "Import roots for `dir`, read through the already-built `ctx`: the ones
   configured in `runtime_settings.python.source_paths` first, then whatever the packaging
   metadata declares. Canonical paths of directories that actually exist, in
   declaration order, so `vis-agent python -m pytest tests/` imports the project
   the same way an explicit `PYTHONPATH=src` invocation would."
  [^String session ^String dir]
  (vec (distinct (concat (configured-import-roots dir)
                         (existing-dirs dir (:import-roots (declared-config session dir)))))))
