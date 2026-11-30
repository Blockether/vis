(ns com.blockether.vis.internal.python.shell-handle-contract-test
  "The shell handle of an extension gives the answers of the contract fixture
   `vis-contract/fixtures/shell-handle.json`. A real extension worker runs each case
   through the trusted process door, and a second one through `tools.call(\"shell\", ...)`. The SDK test `test_shell_contract.py` runs the same cases outside Vis."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.core :as foundation]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.python.env :as ep]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- fixture-text [] (slurp (io/resource "vis-contract/fixtures/shell-handle.json")))

(defn- extension-source
  "A Python extension that runs each case of the fixture through one door."
  [text]
  (str
    "import json\n"
    "from blockether import vis\n"
    "from blockether.vis import _binding\n"
    "from blockether.vis._shell_tool import shell_tool_result\n"
    "\n"
    "TABLE = json.loads("
    (pr-str text)
    ")\n"
    "exec(\"\\n\".join(TABLE[\"runner\"]), globals())\n" "\n"
    "\n" "def trusted_shell(command=None, **opts):\n"
    "    backend = _binding.get('sync').backend\n"
    "    if command is not None:\n"
    "        opts = {'command': command, **opts}\n"
    "    return shell_tool_result(backend.door.shell(opts), backend.door.shell_task, is_tool=False)\n"
    "def tool_shell(*args, **kwargs):\n"
    "    return vis.tools.call('shell', args, kwargs)\n"
    "def sdk() -> str:\n"
    "    \"Run each case through the trusted shell door.\"\n"
    "    return json.dumps([drive(trusted_shell, case, tool_shell) for case in TABLE[\"cases\"]])\n"
    "def tools() -> str:\n"
    "    \"Run each case through the shell tool.\"\n"
    "    return json.dumps([drive(tool_shell, case, trusted_shell) for case in TABLE[\"cases\"]])\n"
    "\n"
    "ext = vis.Extension(name='shellcontract', description='Shell contract fixture', alias='shellcontract')\next.tool(sdk)\next.tool(tools)\n"))

(defn- answers
  "The answers of both doors, by door name, each from its own real extension worker."
  [text]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-shell-contract" (make-array FileAttribute 0)))

        store
        (ps/db-create-connection! :memory)]

    (try (spit (io/file dir "shellcontract.py") (extension-source text))
         (pyx/reload-python-extensions! {:dirs [(str dir)]})
         (let [ext
               (some #(when (= "shellcontract" (:ext/name %)) %) (extension/registered-extensions))

               active
               [ext
                (some #(when (= "foundation-core" (:ext/name %)) %)
                      (extension/registered-extensions))]

               ;; Each door has its own session and sandbox, so its own extension worker:
               ;; the two doors run at the same time and share no shell.
               run-door
               (fn [door]
                 (let [ctx
                       (:python-context (ep/create-python-context {}
                                                                  (fn []
                                                                    [(.getCanonicalPath dir)])
                                                                  {:worker? true
                                                                   :jail-enabled? false
                                                                   :enabled? false
                                                                   :allowed-domains []
                                                                   :denied-domains []
                                                                   :exclude-domains []}
                                                                  nil))

                       env
                       {:db-info store
                        :python-context ctx
                        :session-id (h/store-session! store {:title (str "Shell contract " door)})
                        :extensions (atom active)
                        :active-extensions (atom active)}]

                   (try (binding [extension/*current-environment* env]
                          (json/read-str (extension/invoke-symbol-wrapper
                                           ext
                                           (some #(when (= door (:ext.symbol/symbol %)) %)
                                                 (extension/ext-symbols ext))
                                           []
                                           env)))
                        (finally (ep/dispose-python-context! ctx)))))

               doors
               (mapv (fn [door]
                       [(name door) (future (run-door door))])
                     ['sdk 'tools])]

           (into {}
                 (map (fn [[door answer]]
                        [door @answer]))
                 doors))
         (finally (pyx/reload-python-extensions! {:dirs []})
                  (ps/db-dispose-connection! store)
                  (doseq [f (reverse (file-seq dir))]
                    (io/delete-file f true))))))

(defn- differences
  "The cases where a door did not give the answer of the fixture. `door` names the
   exception object of the case that holds the answer of that door."
  [cases got door]
  (vec (keep (fn [[case answer]]
               (let [expected (get (get case door case) "expect")]
                 (when (not= expected answer)
                   {:case (get case "name") :expect expected :answer answer})))
             (map vector cases got))))

(defdescribe
  shell-handle-contract-test
  (it "gives the answers of the fixture through the SDK handle and the runtime handle"
      (foundation/register!)
      (let [text
            (fixture-text)

            fixture
            (json/read-str text)

            cases
            (get fixture "cases")

            got
            (answers text)]

        (expect (seq cases))
        (expect (= (count cases) (count (got "sdk")) (count (got "tools"))))
        (expect (= [] (differences cases (got "sdk") nil)))
        (expect (= [] (differences cases (got "tools") "tools")))
        ;; A difference is a named exception, and it is a real difference.
        (expect (= []
                   (vec (for [case
                              cases

                              door
                              ["tools" "outside"]

                              :let [exception
                                    (get case door)]
                              :when (and exception
                                         (or (not (contains? (get fixture "exceptions")
                                                             (get exception "reason")))
                                             (= (get exception "expect") (get case "expect"))))]

                          (get case "name"))))))))
