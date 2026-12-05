(ns com.blockether.vis.compat.standalone-cli
  "Compatibility commands for the embedded interpreter. N5s removes this bridge."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis-python-runtime :as pyrt]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.commandline :as commandline]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.compat.standalone-project :as pyproj]))

(def ^:private path-separator-pattern
  (re-pattern (java.util.regex.Pattern/quote java.io.File/pathSeparator)))

;;; ── `vis-agent python` — standalone CPython interpreter ────────────────────────
;;
;; Expose JUST the embedded CPython -- the packages `pip` put in
;; `~/.vis/python/packages` or the project's environment -- with NO agent tool
;; bindings. Programs run as `__main__` with CPython's streams, tracebacks and
;; exit codes, so scripts that call `python -c ...` can call `vis-agent python`.
;; Behaves identically under the JVM and the native image: both drive the same
;; `env/*` machinery.

(defn- python-cli-project-environment
  "Select a project before interpreter startup; shared tools opt out explicitly."
  [cwd environment shared?]
  (when-not shared?
    (let [configured
          (not-empty (get environment "UV_PROJECT_ENVIRONMENT"))

          path
          (io/file (or configured ".venv"))

          venv
          (if (.isAbsolute path) path (io/file cwd path))]

      (when (or configured (.exists venv) (.isFile (io/file cwd "pyproject.toml")))
        (.getCanonicalPath venv)))))

(def ^:private python-cli-install-scheme-src
  "Guest function `__vis_install_scheme__(name, paths)`: make `paths` the place where the pip
   of the interpreter installs. pip takes its install paths from the interpreter. Without a
   scheme they name the site-packages of the runtime itself: a runtime update replaces that
   directory, and the install is in no environment. A custom prefix, such as `pip --prefix`
   or the build environment of pip, keeps the layout of CPython."
  (str
    "def __vis_install_scheme__(name, paths):\n" "    import sysconfig\n"
    "    own = sysconfig.__dict__.setdefault('_vis_install_scheme', {\n"
    "        'preferred': sysconfig.get_preferred_scheme, 'paths': sysconfig.get_paths})\n"
    "    preferred, get_paths = own['preferred'], own['paths']\n"
    "    scheme = dict(sysconfig._INSTALL_SCHEMES[sysconfig.get_default_scheme()])\n"
    "    scheme.update(paths)\n" "    sysconfig._INSTALL_SCHEMES[name] = scheme\n"
    "    def paths_of(scheme=None, vars=None, expand=True):\n" "        if scheme is None:\n"
    "            scheme = sysconfig.get_default_scheme()\n"
    "        if scheme == name and vars and 'base' in vars:\n"
    "            scheme = preferred('prefix')\n" "        return get_paths(scheme, vars, expand)\n"
    "    sysconfig.get_preferred_scheme = lambda key: name if key == 'prefix' else preferred(key)\n"
    "    sysconfig.get_paths = paths_of\n"))

(defn- activate-python-cli-environment!
  "Load an existing uv environment after confinement, without syncing or granting paths.
   Resolve UV_PROJECT_ENVIRONMENT relative to cwd; otherwise use cwd/.venv. pip installs into
   that environment, and `sys.executable` is its interpreter, so a child process imports the
   same packages."
  [ctx cwd environment]
  (pyrt/exec!
    ctx
    (str
      python-cli-install-scheme-src
      "def __vis_activate_cli_environment__(cwd, configured):\n"
      "    import os, sys, sysconfig\n"
      "    from pathlib import Path\n"
      "    import package_paths\n"
      "    venv = Path(configured or '.venv')\n"
      "    if not venv.is_absolute():\n"
      "        venv = Path(cwd) / venv\n"
      "    base = dict.fromkeys(\n"
      "        ('base', 'platbase', 'installed_base', 'installed_platbase'), str(venv))\n"
      "    paths = {name: sysconfig.get_path(name, vars=base) for name in (\n"
      "        'purelib', 'platlib', 'scripts', 'data', 'include', 'platinclude')}\n"
      "    sites = list(dict.fromkeys((paths['purelib'], paths['platlib'])))\n"
      "    if not any(Path(path).is_dir() for path in sites):\n"
      "        raise RuntimeError(\n"
      "            f'Project environment {venv} has no site-packages for embedded Python '\n"
      "            f'{sys.version_info.major}.{sys.version_info.minor}. '\n"
      "            'Run vis-agent python uv sync --python with a compatible interpreter, or use '\n"
      "            'vis-agent python uv run --no-sync python to run its own interpreter.')\n"
      "    before = list(sys.path)\n"
      "    for path in sites:\n"
      "        if Path(path).is_dir():\n"
      "            package_paths.refresh(path)\n"
      "    added = [path for path in sys.path if path not in before]\n"
      "    sys.path[:] = added + before\n"
      "    __vis_install_scheme__('vis_project', paths)\n"
      "    python = os.path.join(paths['scripts'], 'python')\n"
      "    if os.access(python, os.X_OK):\n"
      "        sys.executable = python\n"
      "try:\n"
      "    __vis_activate_cli_environment__("
      (env/py-json-literal cwd)
      ", "
      (env/py-json-literal (get environment "UV_PROJECT_ENVIRONMENT"))
      ")\n"
      "finally:\n"
      "    del __vis_activate_cli_environment__, __vis_install_scheme__\n")))

(def ^:private python-cli-shared-scheme-src
  "Guest function `__vis_share_installs__(packages)`: make shared `packages` the place where
   pip installs. The paths are those of `uv pip install --target`."
  (str python-cli-install-scheme-src
       "def __vis_share_installs__(packages):\n"
       "    import os\n" "    __vis_install_scheme__('vis_shared', dict(\n"
       "        purelib=packages, platlib=packages, data=packages,\n"
       "        scripts=os.path.join(packages, 'bin'),\n"
       "        include=os.path.join(packages, 'include'),\n"
       "        platinclude=os.path.join(packages, 'include')))\n"))

(defn- share-python-cli-installs!
  "Make shared `packages` the place where this interpreter and its child processes install
   and import packages. `sys.executable` of the runtime starts a CPython that knows only the
   runtime. This makes `packages` an environment: `pyvenv.cfg`, a link to that CPython in
   `.python`, and a site module that adds `packages` and the install paths at each start.
   `sys.executable` becomes that link. CPython reads the `pyvenv.cfg` of the directory above
   its link, so its prefix is `packages` and its pip replaces and removes the packages there:
   pip changes no package outside its prefix. The link is not in `bin`, where the console
   scripts are: that directory can be on PATH. When `packages` is read-only and has no such
   environment, `sys.executable` stays as it is."
  [ctx packages]
  (pyrt/exec!
    ctx
    (str
      python-cli-shared-scheme-src
      "def __vis_share_python__(packages, module):\n"
      "    import os, sys, sysconfig\n"
      "    site = sysconfig.get_path('purelib', vars={'base': packages, 'platbase': packages})\n"
      "    python = os.path.join(packages, '.python', 'python3')\n"
      "    def current(path, link):\n"
      "        try:\n"
      "            if link:\n"
      "                return os.readlink(path)\n"
      "            with open(path, encoding='utf-8') as file:\n"
      "                return file.read()\n"
      "        except OSError:\n"
      "            return None\n"
      "    def put(path, value, link=False):\n"
      "        if current(path, link) == value:\n"
      "            return\n"
      "        os.makedirs(os.path.dirname(path), exist_ok=True)\n"
      "        scratch = f'{path}.{os.getpid()}.new'\n"
      "        if os.path.lexists(scratch):\n"
      "            os.unlink(scratch)\n"
      "        if link:\n"
      "            os.symlink(value, scratch)\n"
      "        else:\n"
      "            with open(scratch, 'w', encoding='utf-8') as file:\n"
      "                file.write(value)\n"
      "        os.replace(scratch, path)\n"
      "    try:\n"
      "        put(os.path.join(packages, 'pyvenv.cfg'),\n"
      "            f'home = {os.path.dirname(sys._base_executable)}\\n'\n"
      "            'include-system-site-packages = true\\n')\n"
      "        put(os.path.join(site, '_vis_shared_packages.py'), module)\n"
      "        put(os.path.join(site, '_vis_shared_packages.pth'), 'import _vis_shared_packages\\n')\n"
      "        put(python, sys._base_executable, link=True)\n"
      "    except OSError:\n"
      "        return\n"
      "    sys.executable = python\n"
      "try:\n"
      "    __vis_share_installs__("
      (env/py-json-literal packages)
      ")\n"
      "    __vis_share_python__("
      (env/py-json-literal packages)
      ", "
      (env/py-json-literal (str python-cli-shared-scheme-src
                                "import site\n"
                                "site.addsitedir("
                                (env/py-json-literal packages)
                                ")\n"
                                "__vis_share_installs__("
                                (env/py-json-literal packages)
                                ")\n"))
      ")\n"
      "finally:\n"
      "    del __vis_share_installs__, __vis_share_python__, __vis_install_scheme__\n")))

(defn- python-cli-context
  "Build a fresh standalone Python sandbox for `vis-agent python`: the same
   interpreter the agent runs, filesystem rooted at the current working
   directory, network enabled unless `network?` is false. No tool bindings --
   just the interpreter and its host-call doors.

   Unlike the agent sandbox this is a HUMAN-run interpreter, so it gets
   real-`python` niceties: `argv` is bound to `sys.argv`; `env` is merged
   into `os.environ`; and `sys.path` starts with the invocation directory
   (except for FILE, whose directory the runner inserts), followed by
   `PYTHONPATH`, configured `python.source_paths`, and any `src`-layout roots
   declared by the project's packaging metadata. An existing cwd/.venv (or
   UV_PROJECT_ENVIRONMENT) supplies installed packages and editable hooks, without
   shared packages. A pyproject.toml without an environment reports a sync error.
   Without a project environment the interpreter imports shared packages. pip installs into
   the environment in use, and `sys.executable` starts a CPython that imports the same
   packages. `shared?` skips project activation and inferred/configured source roots. The
   process stdin is wired to guest `sys.stdin`, so it works alongside `-c`/FILE.
   Merged `python.tls_strict` applies as in workers and sets `VIS_PYTHON_TLS_STRICT`."
  [{:keys [network? argv env shared? mode]}]
  (let [cwd
        (.getCanonicalPath (io/file (System/getProperty "user.dir")))

        ;; #383: this interpreter runs in the CLI process, so it gets the policy after startup.
        tls-strict?
        (python-runtime/tls-strict?)

        project-environment
        (python-cli-project-environment cwd env shared?)

        _
        (env/ensure-interpreter! {:packages (when-not project-environment (pyrt/packages-dir))})

        {:keys [python-context]}
        (env/create-python-context {}
                                   (fn []
                                     [cwd])
                                   {:enabled? (boolean network?)}
                                   System/in)]

    ;; The CLI owns a real terminal: prompts must reach it before input() blocks.
    ;; Agent contexts keep the default captured-output callback.
    (python-host/install-sync-tools! python-context
                                     {"__vis_capture_stdout__" commandline/write-stdout!})
    ;; Bind an empty standing `ctx` dict so the async runtime has it available.
    (env/bind-ctx! python-context {})
    ;; Forward script argv + (by default) the caller's env — real-python CLI
    ;; semantics, distinct from the scrubbed agent sandbox.
    (env/seed-cli-runtime! python-context
                           {:argv argv :env (assoc env "VIS_PYTHON_TLS_STRICT" (str tls-strict?))})
    ;; The source launcher changes OS cwd to resolve deps, preserving the caller
    ;; in user.dir. Python and relative script reads must use that caller too.
    ;; #110: guest stderr stays the terminal's descriptor 2, not the block output.
    (try (pyrt/exec! python-context
                     (str "import os\nos.chdir(" (env/py-json-literal cwd)
                          ")\n" "__vis_keep_stderr__ = True\n"))
         (pyrt/exec!
           python-context
           (str "import tls_policy\ntls_policy.configure(" (if tls-strict? "True" "False") ")\n"))
         (if project-environment
           (activate-python-cli-environment! python-context
                                             cwd
                                             {"UV_PROJECT_ENVIRONMENT" project-environment})
           (share-python-cli-installs! python-context (pyrt/packages-dir)))
         (catch Throwable t (env/dispose-python-context! python-context) (throw t)))
    ;; The interpreter receives the environment after startup, so PYTHONPATH
    ;; needs the same explicit sys.path setup a process launch would perform.
    ;; -m/-c start with cwd, while FILE starts with its own directory in runpy;
    ;; explicit entries follow, then configured and inferred project roots.
    (let [explicit
          (remove str/blank? (str/split (or (get env "PYTHONPATH") "") path-separator-pattern))

          roots
          (distinct (concat (when-not (= :file mode) [cwd])
                            explicit
                            (when-not shared? (pyproj/import-roots python-context cwd))))]

      (when (seq roots)
        (pyrt/exec! python-context
                    (str "import sys\n" "sys.path[:0] = " (env/py-json-literal (vec roots)) "\n"))))
    python-context))

(defn- run-python-source!
  "Evaluate one Python source block in `ctx`, streaming printed output as it is
   written. Returns the process exit code (0 ok, 1 on a raised error). A bare
   trailing expression is never echoed."
  [ctx code]
  (let [{:keys [error]} (env/run-python-block ctx code)]
    (if error (do (commandline/stdout! (or (:message error) (wire/json-str error))) 1) 0)))

(defn- python-repl!
  "Minimal interactive REPL over one persistent standalone sandbox `ctx`.
   Reads a whole block (terminated by a blank line, so multi-line defs work),
   evaluates it, and prints captured stdout. Ctrl-D / EOF quits."
  [ctx]
  (commandline/stdout! (str
                         "vis-agent python -- embedded Python sandbox (no tools). "
                         "Blank line runs the block; use print(...) to see output; Ctrl-D quits."))
  (let [reader (java.io.BufferedReader. (java.io.InputStreamReader. System/in))]
    (loop []

      (commandline/write-stdout! ">>> ")
      (let [buf (StringBuilder.)
            eof? (loop []

                   (let [line (.readLine reader)]
                     (cond (nil? line) true
                           (str/blank? line) false
                           :else (do (.append buf line)
                                     (.append buf "\n")
                                     (commandline/write-stdout! "... ")
                                     (recur)))))
            code (str/trim (.toString buf))]

        (when (seq code) (run-python-source! ctx code))
        (if eof? (commandline/stdout! "") (recur))))))

(defn- python-cli-env-overrides->map
  "Turn `--env` values (`\"K=V\"`, or a bare `\"K\"`) into a `{key value}` map.
   A bare key with no `=` maps to an empty string."
  [overrides]
  (reduce (fn [m kv]
            (if-let [i (str/index-of kv "=")]
              (assoc m (subs kv 0 i) (subs kv (inc (long i))))
              (assoc m kv "")))
          {}
          overrides))

(defn- python-program-plan
  "Given the args from the program selector onward, return the run plan:
   `-c CODE …` → `{:mode :code :code CODE :argv [\"-c\" …trailing]}`,
   `-m MOD …`  → `{:mode :module :module MOD :argv [MOD …trailing]}`,
   `- …`       → `{:mode :stdin :argv [\"-\" …trailing]}`,
   `FILE …`    → `{:mode :file :file FILE :argv [FILE …trailing]}`.
   Trailing tokens ride into `argv` verbatim (CPython semantics; for `-m` the
   module name takes the `argv[0]` slot, as CPython puts the module there).
   With `uv?`, a first token `uv` selects bundled uv: `{:mode :uv :argv […trailing]}`."
  [prog uv?]
  (cond (= "-c" (first prog)) {:mode :code :code (second prog) :argv (into ["-c"] (drop 2 prog))}
        (= "-m" (first prog))
        {:mode :module :module (second prog) :argv (into [(or (second prog) "-m")] (drop 2 prog))}
        (and uv? (= "uv" (first prog))) {:mode :uv :argv (vec (rest prog))}
        (= "-" (first prog)) {:mode :stdin :argv (vec prog)}
        :else {:mode :file :file (first prog) :argv (vec prog)}))

(defn- parse-python-cli-args
  "Parse `vis-agent python` residual args into a runtime plan. Leading options
   (`--shared`, `--no-network`, `--no-env`, `--env K=V`, and an explicit `--`) are
   consumed until the program selector (`-c`, `-m`, `-`, or a FILE); everything
   from the selector on is the program plus its verbatim script `argv`
   (mirrors CPython: trailing args land in `sys.argv`, flags included).
   `-V`/`--version` before the selector reports the version, as in CPython.
   After an explicit `--`, a FILE with the name `uv` is that file and not bundled uv.
   With no selector the mode is `:interactive` (REPL on a TTY, else stdin)."
  [residual]
  (loop [network?
         true

         inherit-env?
         true

         env-overrides
         []

         shared?
         false

         args
         (vec residual)]

    (let [a
          (first args)

          base
          {:network? network?
           :inherit-env? inherit-env?
           :env-overrides env-overrides
           :shared? shared?}]

      (cond (nil? a) (assoc base
                       :mode :interactive
                       :argv [])
            (contains? #{"-V" "--version"} a) (assoc base
                                                :mode :version
                                                :argv [])
            (= a "--shared") (recur network? inherit-env? env-overrides true (subvec args 1))
            (= a "--no-network") (recur false inherit-env? env-overrides shared? (subvec args 1))
            (= a "--no-env") (recur network? false env-overrides shared? (subvec args 1))
            (= a "--env") (recur network?
                                 inherit-env?
                                 (cond-> env-overrides
                                   (some? (second args))
                                   (conj (second args)))
                                 shared?
                                 (subvec args (min (count args) 2)))
            (str/starts-with? a "--env=")
            (recur network? inherit-env? (conj env-overrides (subs a 6)) shared? (subvec args 1))
            :else (let [prog (if (= a "--") (subvec args 1) args)]
                    (merge base
                           (if (empty? prog)
                             {:mode :interactive :argv []}
                             (python-program-plan prog (not= a "--")))))))))

(def ^:private python-cli-runner-src
  "Guest runner for `vis-agent python` programs. `-c`, stdin, FILE and `-m` run
   as `__main__` with CPython's streams, tracebacks and exit status, which the
   runner records for the host."
  (slurp (io/resource "vis-python/module_runner.py")))

(defn- python-cli-exit-code
  "The exit code the guest runner recorded, or 0 when it recorded none.

   A block answers with what it PRINTED and nothing else, so the code the
   process owes is left in the session and read back here."
  [ctx]
  (try (let [v (json/read-json (pyrt/run ctx "globals().get('__vis_cli_exit__')") :key-fn identity)]
         (if (integer? v) (int v) 0))
       (catch Throwable _ 0)))

(defn- run-python-program!
  "Call guest `runner` with `args` to run a program as `__main__`, streaming its
   output to the terminal, and return the exit code the program set."
  [ctx runner & args]
  (let [code
        (str python-cli-runner-src
             "\n"
             runner
             "("
             (str/join ", " (map env/py-json-literal args))
             ")\n")

        ;; Programs own their event loop; do not wrap runpy in the tool coroutine.
        {:keys [error]}
        (json/read-json (pyrt/run ctx
                                  (str "__import__('vis_runtime').run_sync_block("
                                       (env/py-json-literal code)
                                       ", globals())"))
                        :key-fn
                        keyword)]

    (if error (do (commandline/stderr! error) 1) (python-cli-exit-code ctx))))

(defn- finish-python-cli!
  "Finish Python as CPython does at process exit: wait for non-daemon threads, then
   run `atexit` handlers. The interpreter then refuses new thread-pool work, so only
   a process about to exit calls this."
  [ctx]
  (try (pyrt/exec! ctx (str python-cli-runner-src "\n__vis_shutdown__()\n"))
       (catch Throwable t (commandline/stderr! (or (.getMessage t) (str t))))))

(def ^:private pip-flag
  "The general options of pip that take no value. pip also takes other options, shortened
   options and hidden names, so each other option can take the next argument as its value."
  #"-[hvVq]+|--(help|debug|isolated|require-virtualenv|verbose|version|quiet|no-input|no-proxy-env|no-cache-dir|disable-pip-version-check|no-color)")

(defn- pip-command-candidates
  "Each argument list in the `args` of pip that can start with the command of pip. The
   argument after an option that can take a value is that value or the command, so both
   readings count."
  [args]
  (loop [args
         (seq args)

         option
         nil

         found
         []]

    (let [arg (first args)]
      (cond (nil? arg) found
            (str/starts-with? arg "-") (recur (next args) arg found)
            (or (nil? option) (str/includes? option "=") (re-matches pip-flag option)) (conj found
                                                                                             args)
            :else (recur (next args) nil (conj found args))))))

(defn- pip-changes-itself?
  "True when `argv` of `-m pip` installs or uninstalls pip by its name or from a pip archive.
   The Python runtime of Vis owns its pip, and the sandbox installs packages with it. pip in
   this interpreter would delete that copy and install the new one in another directory.
   A requirements file or a source directory that names pip is not seen."
  [argv]
  (boolean
    (and (= "pip" (first argv))
         (some
           (fn [[command & targets]]
             (and
               (contains? #{"install" "uninstall"} command)
               (some
                 #(re-matches
                    #"(?i)pip(\[.*\])?\s*([<>=!~@;].*)?|(.*[/\\])?pip-\d[^/\\]*\.(whl|tar\.gz|zip)"
                    %)
                 targets)))
           (pip-command-candidates (rest argv))))))

(defn- run-python-module!
  "Run MODULE as `__main__` in `ctx`, returning its exit code."
  [ctx module]
  (if (str/blank? module)
    (do (commandline/stderr! "vis-agent python -m requires a MODULE argument.") 2)
    (run-python-program! ctx "__vis_run_module__" module)))

(defn- run-python-file!
  "Run FILE as `__main__` in `ctx`, returning its exit code."
  [ctx file]
  (run-python-program! ctx "__vis_run_file__" file))

(defn- run-python-cli!
  "`vis-agent python` -- run the embedded CPython without tool bindings. Modes:
   `-c CODE` (run a string), `-m MODULE`, `FILE.py`, `-` or piped stdin, an
   interactive REPL on a bare TTY, and `-V`/`--version`. Programs run as
   `__main__` with CPython's streams, tracebacks and exit codes; trailing args
   after the program selector become `sys.argv`. `--no-network` disables sandbox
   network; the caller's environment is inherited into `os.environ` by default
   (`--no-env` scrubs it, `--env K=V` sets/overrides one var). `--shared` selects
   Vis's shared packages instead of the current project's environment.
   Return the exit code of the plan from `parse-python-cli-args`."
  [{:keys [network? inherit-env? env-overrides shared? mode code file module argv]}]
  (let [env
        (merge (if inherit-env? (into {} (System/getenv)) {})
               (python-cli-env-overrides->map env-overrides))

        ctx
        (when-not (= :uv mode)
          ;; The version belongs to the interpreter; skip project activation for it.
          (python-cli-context {:network? network?
                               :argv argv
                               :env env
                               :shared? (or shared? (= :version mode))
                               :mode mode}))

        exit
        (case mode
          :uv
          (try (when (or (not network?) (not inherit-env?) (seq env-overrides))
                 (throw (ex-info
                          "Python sandbox options do not apply to uv; put uv directly after python"
                          {})))
               ;; A shared `uv run` runs its command here, in the embedded Python.
               (python-runtime/uv-command! argv
                                           {:shared? shared?
                                            :python! #(run-python-cli! (parse-python-cli-args
                                                                         (into ["--shared"] %)))})
               (catch Throwable t (commandline/stderr! (.getMessage t)) 1))

          :code
          (if code
            (run-python-program! ctx "__vis_run_code__" code "<string>" true)
            (do (commandline/stderr! "vis-agent python -c requires a CODE argument.") 2))

          :stdin
          (run-python-program! ctx "__vis_run_code__" (slurp System/in) "<stdin>")

          :file
          (let [f (io/file file)]
            (if (.isFile f)
              (run-python-file! ctx file)
              (do (commandline/stderr! (if (str/starts-with? file "-")
                                         (str "vis-agent python does not take the Python option "
                                              file
                                              ". It takes -c CODE, -m MODULE, FILE, - and -V.")
                                         (str "vis-agent python: no such file: " file)))
                  2)))

          :module
          (if (pip-changes-itself? argv)
            (do (commandline/stderr! (str "pip is part of the Python runtime of Vis. "
                                          "A Vis update replaces it; vis-agent python does not."))
                1)
            (run-python-module! ctx module))

          :interactive
          (if (some? (System/console))
            (do (python-repl! ctx) 0)
            (run-python-program! ctx "__vis_run_code__" (slurp System/in) "<stdin>"))

          :version
          (do (commandline/stdout!
                (str "Python "
                     (json/read-json (pyrt/run ctx "__import__('platform').python_version()"))))
              0))]

    (when ctx (finish-python-cli! ctx))
    exit))

(defn dispatch!
  "Run `vis-agent python` with its `residual` arguments. Return the exit code."
  [residual]
  (config/init-cli!)
  (let [exit (run-python-cli! (parse-python-cli-args residual))]
    (shutdown-agents)
    exit))

(defn early-exit
  "Run a dependency command that does not need the interpreter. Return nil for other commands."
  [args]
  (cond (= "uv" (first args)) (python-runtime/uv-command! (rest args))
        (and (= ["--shared" "uv"] (take 2 args)) (not= "run" (nth args 2 nil)))
        (try (python-runtime/uv-command! (drop 2 args) {:shared? true})
             (catch Throwable t (commandline/stderr! (.getMessage t)) 1))))

(def entries
  "The entry points that distribution aliases can use."
  {"dispatch!" #'dispatch! "early-exit" #'early-exit})
