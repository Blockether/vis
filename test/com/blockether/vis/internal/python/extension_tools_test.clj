(ns com.blockether.vis.internal.python.extension-tools-test
  "`vis.tools`: a Python extension calls another active session tool the way the
   model does and gets that extension's objects back as read-only records. Boots real
   extension contexts on the shared engine, with no model in the loop."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private svc-source
  (str
    "from __future__ import annotations\n" "from dataclasses import dataclass\n"
    "from blockether import vis\n" "\n"
    "\n" "@dataclass(frozen=True)\n"
    "class Browser:\n" "    \"A browser engine.\"\n"
    "    engine: str\n" "\n"
    "\n" "@dataclass(frozen=True)\n"
    "class Webview:\n" "    \"An embedded engine with the fields of a browser.\"\n"
    "    engine: str\n" "\n"
    "\n" "@dataclass(frozen=True)\n"
    "class Reservation:\n" "    \"A reserved browser.\"\n"
    "    id: str\n" "    profile: str\n"
    "    browser: Browser\n" "\n"
    "\n" "@dataclass(frozen=True)\n"
    "class Page:\n" "    \"Rows of one page.\"\n"
    "    __vis_sequence_field__ = \"rows\"\n" "    rows: tuple[Browser, ...]\n"
    "\n" "\n"
    "@dataclass(frozen=True)\n" "class Status:\n"
    "    \"An environment status.\"\n" "    env: str\n"
    "\n" "    def __str__(self):\n"
    "        return f\"STATUS: {self.env}\"\n" "\n"
    "\n" "class Svc:\n"
    "    def reserve(self, label: str, *, profile: str = \"default\") -> Reservation:\n"
    "        \"Reserve a browser.\"\n"
    "        return Reservation(f\"r-{label}\", profile, Browser(\"chromium\"))\n" "\n"
    "    def page(self, reservation: str) -> Page:\n" "        \"List the rows of one page.\"\n"
    "        return Page((Browser(\"a\"), Browser(\"b\")))\n" "\n"
    "    def status(self) -> Status:\n" "        \"Answer a model with its own text.\"\n"
    "        return Status(\"DEV04\")\n" "\n"
    "    def name(self, reservation: Reservation) -> str:\n" "        \"Name a reservation.\"\n"
    "        return f\"{type(reservation).__name__}:{reservation.id}:{reservation.browser.engine}\"\n"
    "\n"
    "    def kinds(self, engines: list[Browser | Webview]) -> str:\n"
    "        \"Name the class of each engine.\"\n"
    "        return \",\".join(type(engine).__name__ for engine in engines)\n" "\n"
    "    def plain(self) -> dict:\n" "        \"Answer plain JSON data.\"\n"
    "        return {\"answer\": 42, \"nested\": {\"rows\": [1, 2]}}\n" "\n"
    "    def fail(self) -> str:\n" "        \"Fail on purpose.\"\n"
    "        raise ValueError(\"no browser available\")\n" "\n"
    "    def back(self) -> str:\n" "        \"Call the client back.\"\n"
    "        return vis.tools.client.probe()\n" "\n"
    "\n"
    "ext = vis.Extension(name='svc', description='Service fixture', alias='svc')\next.expose(Svc(), name='svc')\n"))

(def ^:private client-source
  (str
    "from __future__ import annotations\n"
    "import collections.abc\n" "import json\n"
    "from blockether import vis\n" "\n"
    "\n" "def _refusal(call):\n"
    "    try:\n" "        call()\n"
    "    except Exception as error:\n" "        return f\"{type(error).__name__}: {error}\"\n"
    "    return \"no refusal\"\n" "\n"
    "\n"
    ;; An author can use these names: the shell handle must not read them.
    "def _bash_wait(spec):\n"
    "    return {\"taken\": \"_bash_wait\"}\n" "\n"
    "\n" "_bash_logs = _bash_stop = _bash_type = _bash_wait\n"
    "\n" "\n"
    ;; The runtime and the bootstrap names must stay theirs too.
    "def __vis_typed_value__(value):\n" "    return {\"hijacked\": value}\n"
    "\n" "\n"
    "__vis_record__ = __vis_typed_result__ = __vis_seal__ = __vis_settle__ = __vis_typed_value__\n"
    "_vis_json = _vis_callables = _vis_mod = None\n"
    "\n" "\n"
    "def list(*args):\n" "    raise RuntimeError(\"the extension's own list\")\n"
    "\n" "\n"
    "class Client:\n" "    def probe(self) -> dict:\n"
    "        \"Call svc through vis.tools and describe the answers.\"\n"
    "        first = vis.tools.svc.reserve(\"x-login\", profile=\"x-com\")\n"
    "        second = vis.tools.get(\"svc.reserve\")(\"other\")\n"
    "        page = vis.tools.svc.page(first.id)\n"
    "        plain = vis.tools.svc.plain()\n" "        return {\n"
    "            \"class\": type(first).__name__,\n"
    "            \"same_class\": type(first) is type(second),\n"
    "            \"id\": [first.id, first[\"id\"]],\n"
    "            \"profiles\": [first.profile, second.profile],\n"
    "            \"browser\": [type(first.browser).__name__, first.browser.engine],\n"
    "            \"frozen\": _refusal(lambda: setattr(first, \"id\", \"changed\")),\n"
    "            \"missing\": _refusal(lambda: first.missing),\n"
    "            \"rows\": [type(page).__name__, [row.engine for row in page], len(page), page[0].engine],\n"
    "            \"plain\": [isinstance(plain, dict), plain.answer, plain[\"nested\"].rows],\n"
    "            \"repr\": repr(first),\n"
    "        }\n" "\n"
    "    def records(self) -> dict:\n"
    "        \"Describe the record rules of a vis.tools answer.\"\n"
    "        first = vis.tools.svc.reserve(\"x\")\n" "        status = vis.tools.svc.status()\n"
    "        return {\n" "            \"mapping\": isinstance(first, collections.abc.Mapping),\n"
    "            \"json\": json.dumps({\"rows\": [first]}),\n"
    "            \"key\": _refusal(lambda: first[\"session\"]),\n"
    "            \"index\": _refusal(lambda: first[0]),\n"
    "            \"text\": [str(status), repr(status)],\n"
    "            \"argument\": vis.tools.svc.name(first),\n"
    "            \"nested\": vis.tools.svc.kinds([first.browser]),\n"
    "            \"passed\": vis.tools.svc.page(first.id),\n" "        }\n"
    "\n" "    def loop(self) -> str:\n"
    "        \"Call this extension back through vis.tools.\"\n"
    "        return _refusal(lambda: vis.tools.client.probe())\n"
    "\n" "    def relay(self) -> str:\n"
    "        \"Call svc, which calls this extension back.\"\n"
    "        return _refusal(lambda: vis.tools.svc.back())\n"
    "\n" "    def unknown(self) -> str:\n"
    "        \"Call a misspelled tool.\"\n"
    "        return _refusal(lambda: vis.tools.svc.reserv(\"x\"))\n"
    "\n" "    def failing(self) -> str:\n"
    "        \"Call a tool that fails.\"\n"
    "        return _refusal(lambda: vis.tools.svc.fail())\n"
    "\n" "    def cyclic(self) -> str:\n"
    "        \"Call a tool with a list that holds itself.\"\n" "        held = [1]\n"
    "        held.append({\"again\": held})\n"
    "        return _refusal(lambda: vis.tools.svc.name(held))\n"
    "\n" "    def one_shot_state(self) -> dict:\n"
    "        \"Read and update the extension state of the one-shot run.\"\n"
    "        prior = vis.state.get(\"calls\", 0)\n"
    "        vis.state.set(\"calls\", prior + 1)\n"
    "        return {\"prior\": prior, \"current\": vis.state.get(\"calls\")}\n"
    "\n" "    def one_shot_files(self) -> dict:\n"
    "        \"Write a workspace file but do not create a persisted session.\"\n"
    "        count = vis.fs.write('one-shot.txt', 'hello')\n"
    "        try:\n"
    "            vis.Session.create(title='Not persisted')\n"
    "        except vis.errors.NotSupported:\n"
    "            return {'count': count, 'text': vis.fs.read_text('one-shot.txt')}\n"
    "        raise AssertionError('a one-shot call created a persisted session')\n"
    "\n" "    def shell_handle(self) -> dict:\n"
    "        \"Run a command with the session shell tool and drive its handle.\"\n"
    "        sh = vis.Bash(\"echo handle\")\n"
     "        r = sh.wait(timeout=20)\n"
     "        slow = vis.Bash(\"sleep 30\")\n"
     "        slow.stop()\n"
     "        return {\"status\": r[\"status\"], \"out\": r[\"out\"], \"logs\": sh.logs()[\"out\"],\n"
     "                \"stopped\": slow.wait(timeout=5) is not None}\n" "\n"
     "    def shell_replay(self) -> dict:\n"
     "        \"Attach to a shell already started by this session.\"\n"
     "        sh = vis.Bash('sleep 0.5; echo replay')\n"
     "        attached = vis.Bash.attach(sh.id)\n"
     "        return {'first': sh.wait(timeout=5)['out'], 'attached': attached.wait(timeout=5)['out']}\n"
     "\n"
     "    def shell_refusals(self) -> dict:\n"
     "        \"Give a reason for each invalid shell argument.\"\n"
     "        return {\n"
     "            'stdin': _refusal(lambda: vis.Bash('true', stdin=False)),\n"
     "            'cwd': _refusal(lambda: vis.Bash('true', cwd='vis-sdk-missing-cwd-ff9a')),\n"
     "            'env': _refusal(lambda: vis.Bash('true', env={'LD_PRELOAD': 'do-not-echo'})),\n"
     "        }\n" "\n"
     "    def thread_validation(self) -> dict:\n"
     "        \"Validate a Task list from an extension thread.\"\n"
     "        from blockether.vis import contracts\n"
     "        from concurrent.futures import ThreadPoolExecutor\n"
     "        from contextvars import copy_context\n"
     "        def validate():\n"
     "            valid = contracts.validate('gateway', {'tasks': []}, definition='task_list')\n"
     "            error = _refusal(lambda: contracts.validate('gateway', {'tasks': False}, definition='task_list'))\n"
     "            return {'valid': valid, 'invalid': error.startswith('ValueError:')}\n"
     "        with ThreadPoolExecutor(max_workers=1) as executor:\n"
     "            return executor.submit(copy_context().run, validate).result(timeout=5)\n"
     "\n"
     "    def sessions_page(self) -> dict:\n"
    "        \"List and search the sessions through the session API.\"\n"
    "        page = vis.Session.list(include_empty=True)\n"
    "        found = vis.Session.list('Tools')\n"
    "        return {'titles': [row.title for row in page['sessions']], 'has_more': page['has_more'],\n"
    "                'found': [row.title for row in found['sessions']],\n"
    "                'missed': vis.Session.list('no-such-title-zzzz')['sessions']}\n"
    "\n"
    "    async def attach_probe(self) -> dict:\n" "        \"Store an artifact and read it back.\"\n"
    "        from blockether.vis.aio import Attachment as AsyncAttachment\n"
    "        row = vis.Attachment.publish(b\"a,b\\n1,2\\n\", filename=\"totals.csv\", label=\"Totals\")\n"
     "        async_row = await AsyncAttachment.get(row.id)\n"
     "        async_bytes = await async_row.read()\n"
     "        async_list = await AsyncAttachment.list(name=\"totals.csv\")\n"
     "        return {\n"
     "            \"async_bytes\": async_bytes.decode(),\n"
     "            \"async_listed\": [item.id for item in async_list] == [row.id],\n"
     "            \"row\": [row.filename, row.version, row.media_type, row.kind],\n"
     "            \"bytes\": vis.Attachment.get(\"totals.csv\").read().decode(),\n"
     "            \"listed\": [r.id for r in vis.Attachment.list(name=\"totals.csv\")] == [row.id],\n"
     "            \"same\": vis.Attachment.get(row.id).id == row.id,\n"
     "        }\n" "\n"
    "\n"
    "ext = vis.Extension(name='client', description='Client fixture', alias='client')\next.expose(Client(), name='client')\n"))

(defn- with-tools
  "Load both fixtures, run `f` with a map of their extensions by name while a bound
   session has them active, then unload them."
  [f]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-tools" (make-array FileAttribute 0)))

        store
        (ps/db-create-connection! :memory)

        session-id
        (h/store-session! store {:title "Tools"})]

    (try (spit (io/file dir "svc.py") svc-source)
         (spit (io/file dir "client.py") client-source)
         (let [result
               (pyx/reload-python-extensions! {:dirs [(str dir)]})

               exts
               (into {}
                     (keep #(when (#{"svc" "client"} (:ext/name %)) [(:ext/name %) %]))
                     (extension/registered-extensions))]

           (expect (= 2 (:loaded result)))
           (binding [extension/*current-environment* {:db-info store
                                                      :session-id session-id
                                                      :extensions (atom (vec (vals exts)))
                                                      :active-extensions (atom (vec (vals exts)))}]
             (f exts)))
         (finally (pyx/reload-python-extensions! {:dirs []})
                  (ps/db-dispose-connection! store)
                  (doseq [file (reverse (file-seq dir))]
                    (io/delete-file file true))))))

(defn- call
  "Run the tool `sym` of `ext` as the model's call does."
  [ext sym]
  (extension/invoke-symbol-wrapper ext
                                   (some #(when (= sym (:ext.symbol/symbol %)) %)
                                         (extension/ext-symbols ext))
                                   []
                                   extension/*current-environment*))

(defn- extension-modules
  "The names of the extension modules that the shared worker still holds."
  []
  (let [ctx (pyx/build-context "modules")]
    (try
      (#'pyx/run-in ctx "sorted(k for k in __import__('sys').modules if k.endswith('__extension'))")
      (finally (#'pyx/discard-context! ctx)))))

(defdescribe
  extension-tool-call-test
  (it "answers another extension's objects as read-only records of the same name"
      (with-tools
        (fn [exts]
          (expect
            (= {"class" "Reservation"
                "same_class" true
                "id" ["r-x-login" "r-x-login"]
                "profiles" ["x-com" "default"]
                "browser" ["Browser" "chromium"]
                "frozen"
                "AttributeError: Reservation is read-only; copy it with dict(r) to change it"
                "missing" (str "AttributeError: Reservation has no field 'missing'. "
                               "Shape: {id: str, profile: str, browser: {engine}}")
                "rows" ["Page" ["a" "b"] 2 "a"]
                "plain" [true 42 [1 2]]
                "repr"
                "Reservation(id='r-x-login', profile='x-com', browser=Browser(engine='chromium'))"}
               (dissoc (call (exts "client") 'client.probe) "op"))))))
  (it
    "answers a record that is a mapping, serializes, and travels on as an argument or a result"
    ;; Regressions #462 (JSON), #367 (a model's own `str` text) and #256 (sequence field).
    (with-tools
      (fn [exts]
        (expect
          (=
            {"mapping" true
             "json"
             "{\"rows\": [{\"id\": \"r-x\", \"profile\": \"default\", \"browser\": {\"engine\": \"chromium\"}}]}"
             "key" (str "KeyError: \"Reservation has no field 'session'. "
                        "Shape: {id: str, profile: str, browser: {engine}}\"")
             "index" "TypeError: Reservation field name must be a string"
             "text" ["STATUS: DEV04" "Status(env='DEV04')"]
             "argument" "Reservation:r-x:chromium"
             ;; Two classes fit the fields: the name that the record carries selects one (#427).
             "nested" "Browser"
             "passed" {"__vis_object__" "Page"
                       "__vis_attrs__"
                       {"rows" [{"__vis_object__" "Browser" "__vis_attrs__" {"engine" "a"}}
                                {"__vis_object__" "Browser" "__vis_attrs__" {"engine" "b"}}]}
                       "__vis_sequence_field__" "rows"}}
            (dissoc (call (exts "client") 'client.records) "op"))))))
  (it "validates Task data from an extension thread"
      (with-tools
        (fn [exts]
          (expect (= {"valid" {"tasks" []} "invalid" true}
                     (dissoc (call (exts "client") 'client.thread_validation) "op"))))))
  (it "drives the process of a shell answer through its handle"
    (with-tools
      (fn [exts]
        (let [env extension/*current-environment*
              store (:db-info env)
              previous @@#'services/host-exchange]
          (wiring/install!)
          (services/install-host-exchange! (#'gateway/host-exchange (#'gateway/app nil [])))
          (try
            (with-redefs [loop/db-info (constantly store)
                          loop/env-for (constantly env)]
              (expect (= {"status" "exited" "out" "handle\n" "logs" "handle\n" "stopped" true}
                         (dissoc (call (exts "client") 'client.shell_handle) "op"))))
            (finally (services/install-host-exchange! previous)))))))
  (it "runs extension SDK calls in the one-shot session without a gateway"
    (with-tools
      (fn [exts]
        (let [client (exts "client")
              previous @@#'services/host-exchange
              dir (.toFile (Files/createTempDirectory "vis-one-shot" (make-array FileAttribute 0)))
              state! #(dissoc (call client 'client.one_shot_state) "op")]
          (wiring/install!)
          (services/install-host-exchange! nil)
          (try (binding [extension/*current-environment*
                         (assoc extension/*current-environment*
                           :workspace/root (.getCanonicalPath dir)
                           :host-exchange gateway/one-shot-host-exchange)]
                 (expect (= {"count" 5 "text" "hello"}
                            (dissoc (call client 'client.one_shot_files) "op")))
                 (expect (= "hello" (slurp (io/file dir "one-shot.txt"))))
                 (expect (= {"prior" 0 "current" 1} (state!)))
                 (expect (= {"status" "exited" "out" "handle\n" "logs" "handle\n" "stopped" true}
                            (dissoc (call client 'client.shell_handle) "op")))
                 (let [store (:db-info extension/*current-environment*)]
                   (expect (= 1 (:content (ps/db-get-extension-aggregate
                                            store {:extension-id "client"
                                                   :kind "py-state"
                                                   :aggregate-key "calls"}))))))
               (finally (services/install-host-exchange! previous)
                        (doseq [file (reverse (file-seq dir))]
                          (io/delete-file file true))))))))
  (it "settles both shell handles via the embedded session Task replay"
    (with-tools
      (fn [exts]
        (let [env extension/*current-environment*
              store (:db-info env)
              previous @@#'services/host-exchange
              exchange (#'gateway/host-exchange (#'gateway/app nil []))
              queries (atom [])]
          (wiring/install!)
          (services/install-host-exchange!
            (fn [frame extra]
              (when (re-find #"/bash/[^/]+$" (get frame "route"))
                (swap! queries conj (get frame "query")))
              (exchange frame extra)))
          (try
            (with-redefs [loop/db-info (constantly store)
                          loop/env-for (constantly env)]
              (expect (= {"first" "replay\n" "attached" "replay\n"}
                         (dissoc (call (exts "client") 'client.shell_replay) "op")))
              (expect (seq @queries))
              (expect (<= 2 (count (filter #(re-find #"(?:^|&)wait_ms=[1-9]" (or % "")) @queries)))))
            (finally (services/install-host-exchange! previous)))))))
  (it "names invalid Bash arguments and does not dispatch invalid stdin"
    (with-tools
      (fn [exts]
        (let [env extension/*current-environment*
              previous @@#'services/host-exchange
              exchange (#'gateway/host-exchange (#'gateway/app nil []))
              bodies (atom [])]
          (wiring/install!)
          (services/install-host-exchange!
            (fn [frame extra]
              (when (and (= "POST" (get frame "method")) (re-find #"/bash$" (get frame "route")))
                (swap! bodies conj (get frame "body")))
              (exchange frame extra)))
          (try
            (with-redefs [loop/db-info (constantly (:db-info env))
                          loop/env-for (constantly env)]
              (expect (= {"stdin" "ValueError: Bash stdin must be 'tty', 'null' or None"
                          "cwd" "GatewayError: Gateway HTTP 400 (bash-cwd-not-found): Bash cwd does not exist."
                          "env" (str "GatewayError: Gateway HTTP 400 (bash-env-blocked-name): "
                                     "Bash env cannot set a variable that runs code before the process jail.")}
                         (dissoc (call (exts "client") 'client.shell_refusals) "op")))
              (expect (= ["vis-sdk-missing-cwd-ff9a" nil] (mapv #(get % "cwd") @bodies))))
            (finally (services/install-host-exchange! previous)))))))
  (it "lists and searches sessions for an extension as the gateway pages them"
    (with-tools
      (fn [exts]
        (let [store (:db-info extension/*current-environment*)
              previous @@#'services/host-exchange]
          (wiring/install!)
          (services/install-host-exchange! (#'gateway/host-exchange (#'gateway/app nil [])))
          (try
            (with-redefs [loop/db-info (constantly store)]
              (expect (= {"titles" ["Tools"] "has_more" false "found" ["Tools"] "missed" []}
                         (dissoc (call (exts "client") 'client.sessions_page) "op"))))
            (finally (services/install-host-exchange! previous)))))))
  (it "shows each nested call as its own Activity under the calling tool"
      (with-tools (fn [exts]
                    (let [events (atom [])]
                      (binding [extension/*tool-event-sink* #(swap! events conj %)]
                        (call (exts "client") 'client.probe))
                      (let [[outer & nested] (filter #(= :start (:phase %)) @events)]
                        (expect (= :client/client.probe (:operation outer)))
                        (expect (= [:svc/svc.reserve :svc/svc.reserve :svc/svc.page :svc/svc.plain]
                                   (mapv :operation nested)))
                        (expect (every? #(= (:invocation-id outer) (:parent-invocation-id %))
                                        nested))
                        (expect (= (* 2 (inc (count nested)))
                                   (count (filter #(#{:start :terminal} (:phase %)) @events)))))))))
  (it "refuses a call back into a waiting extension instead of hanging"
      (with-tools
        (fn [exts]
          (doseq [sym '[client.loop client.relay]]
            (expect (= (str "VisToolError: Extension `client` is waiting on this vis.tools call; "
                            "calling back into it would never return")
                       (call (exts "client") sym)))))))
  (it
    "names similar tools for an unknown name and raises a tool's own failure"
    (with-tools
      (fn [exts]
        (expect
          (=
            (str
              "VisToolError: vis.tools: no active tool is named `svc.reserv` in this session; "
              "similar: svc.back, svc.fail, svc.kinds, svc.name, svc.page, svc.plain, svc.reserve, svc.status")
            (call (exts "client") 'client.unknown)))
        (expect (= "VisToolError: ValueError: no browser available"
                   (call (exts "client") 'client.failing)))
        ;; The sandbox refuses the same argument with the same words.
        (expect (= "ValueError: Circular reference detected"
                   (call (exts "client") 'client.cyclic))))))
  (it "stores an extension artifact in the calling block and reads it back"
      (with-tools (fn [exts]
                    (let [sink (atom [])]
                      (expect (= {"async_bytes" "a,b\n1,2\n"
                                  "async_listed" true
                                  "row" ["totals.csv" 1 "text/csv" "file"]
                                  "bytes" "a,b\n1,2\n"
                                  "listed" true
                                  "same" true}
                                 (binding [mpl-capture/*attachment-sink* sink]
                                   (dissoc (call (exts "client") 'client.attach_probe) "op"))))
                      (expect (= [["totals.csv" "Totals" "user"]]
                                 (mapv (juxt :filename :label :audience) @sink)))))))
  (it "drops the module of each unloaded extension"
      ;; A kept module keeps the objects and open files of an unloaded extension.
      ;; Other tests can leave their own extensions loaded in the shared worker.
      (let [before
            (extension-modules)

            loaded
            (atom nil)]

        (with-tools (fn [_]
                      (reset! loaded (remove (set before) (extension-modules)))))
        (expect (= 2 (count @loaded)))
        (expect (= before (extension-modules)))))
  (it "refuses a call without a bound session"
      (let [call-tool (get (pyx/host-doors nil "test" nil) "__vis_host_call_tool__")]
        (expect (= :session-not-bound
                   (try (call-tool "svc.reserve" [] {})
                        (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))))))
