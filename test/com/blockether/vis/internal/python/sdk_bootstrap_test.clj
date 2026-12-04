(ns com.blockether.vis.internal.python.sdk-bootstrap-test
  "Issue #253: the host loader uses the real pinned runtime, not the SDK wheel."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.sdk-payload :as payload]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.test-python-context :as tpc]
            [lazytest.core :refer [defdescribe expect it]]
            [taoensso.telemere :as tel])
  (:import
    (java.nio.file Files)
    (java.nio.file.attribute FileAttribute)))

(defn- check-bootstrap!
  [call]
  (let [key
        (worker/extension-worker-key (str "sdk-bootstrap-" (random-uuid)) nil)

        session
        (str "sdk-bootstrap-" (random-uuid))

        fixture
        (slurp (io/file "test/resources/sdk_bootstrap.py"))

        sdk-root
        (.getCanonicalPath (io/file "packages/vis-agent/src"))]

    (try (worker/trust! key session true)
         (worker/exec!
           key
           session
           (str "import json
SDK_ROOT = json.loads("
                (pr-str (json/write-json-str sdk-root))
                ")
"
                fixture
                "
"
                call
                "
bootstrap_checked = True
"))
         (expect (= "True" (worker/eval-str key session "bootstrap_checked")))
         (finally (worker/stop-worker! key)))))

(defdescribe sandbox-discovery-bootstrap-test
             (it "batches tool metadata and standing context setup before the first block"
                 (let [tables ["__vis_docs__" "__vis_sigs__" "__vis_keys__" "__vis_results__"]
                       values ["Show \"café\".\nNext line." "probe()" "No keys." "A result."]
                       updates (atom 0)
                       context-commands (atom 0)
                       exec! worker/exec!
                       run worker/run]
                   (with-redefs [extension/sandbox-symbol-docs (constantly {'probe (nth values 0)})
                                 extension/sandbox-symbol-signatures (constantly {'probe (nth values 1)})
                                 extension/sandbox-symbol-keys (constantly {'probe (nth values 2)})
                                 extension/sandbox-symbol-results (constantly {'probe (nth values 3)})
                                 worker/run (fn [key session code]
                                              (when (re-find #"\.update\(.*\bprobe\b" code)
                                                (swap! updates inc))
                                              (run key session code))
                                 worker/exec! (fn [key session code]
                                                (when (str/includes? code "__vis_bind_ctx__(")
                                                  (swap! context-commands inc))
                                                (exec! key session code))]
                     (tpc/with-own [ctx {'probe (constantly nil)} nil {:worker? true}]
                       (let [code (str "[t['probe'] for t in (" (str/join ", " tables) ")]")]
                         (expect (= values (json/read-json (worker/run ctx ctx code))))
                         (let [block (env/run-python-block ctx "print(not session and project_root_path.is_absolute())")]
                           (expect (= "True\n" (:stdout block))))
                         (expect (= 1 @updates))
                         (expect (= 1 @context-commands))))))))

(defdescribe sandbox-discovery-bootstrap-failure-test
             (it "installs later metadata when a guest table rejects its update"
                 (let [run worker/run]
                   (with-redefs [extension/sandbox-symbol-docs (constantly {'probe "A doc."})
                                 extension/sandbox-symbol-signatures (constantly {'probe "probe()"})
                                 extension/sandbox-symbol-keys (constantly {'probe "No keys."})
                                 extension/sandbox-symbol-results (constantly {'probe "A result."})
                                 worker/run (fn [key session code]
                                              (if (re-find #"setdefault\('__vis_sigs__'.*\bprobe\b" code)
                                                (let [source (str "__vis_test_sigs__ = globals().get('__vis_sigs__', {})\n"
                                                                  "__vis_sigs__ = 7\n" code)]
                                                  (try (run key session source)
                                                       (finally
                                                         (worker/exec! key session (str "__vis_sigs__ = __vis_test_sigs__\n"
                                                                                        "del __vis_test_sigs__")))))
                                                (run key session code)))]
                     (let [{:keys [signals]}
                           (tel/with-signals
                             (tpc/with-own [ctx {'probe (constantly nil)} nil {:worker? true}]
                               (expect (= ["A doc." nil "No keys." "A result."]
                                          (json/read-json
                                            (worker/run ctx ctx
                                                        (str "[__vis_docs__.get('probe'), __vis_sigs__.get('probe'), "
                                                             "__vis_keys__.get('probe'), __vis_results__.get('probe')]")))))))
                           warnings (filter #(= ::env/binding-metadata-update-failed (:id %)) signals)]
                       (expect (= [{:level :warn
                                    :data {:table "__vis_sigs__" :class "AttributeError"
                                           :message "'int' object has no attribute 'update'"}}]
                                  (mapv #(select-keys % [:level :data]) warnings)))))))
             (it "keeps metadata collected before a host lookup fails"
                 (let [later-lookups (atom 0)]
                   (with-redefs [extension/sandbox-symbol-docs (constantly {'probe "A doc."})
                                 extension/sandbox-symbol-signatures (fn [] (throw (ex-info "Lookup failed" {})))
                                 extension/sandbox-symbol-keys (fn [] (swap! later-lookups inc) {})
                                 extension/sandbox-symbol-results (fn [] (swap! later-lookups inc) {})]
                     (tpc/with-own [ctx {'probe (constantly nil)} nil {:worker? true}]
                       (expect (= "A doc." (json/read-json (worker/run ctx ctx "__vis_docs__.get('probe')"))))
                       (expect (zero? @later-lookups)))))))

(defdescribe
  runtime-sdk-payload-test
  (it
    "loads only the SDK and schemas staged with the engine and checks their content"
    (let [temp
          (.toFile (Files/createTempDirectory "vis-sdk-payload-" (make-array FileAttribute 0)))

          classes
          (io/file temp "classes")

          binary
          (io/file temp "vis")

          sidecar
          (io/file temp "vis-agent-python")]

      (try (doseq [[_ path] worker/engine-sources]
             (let [target (io/file classes path)]
               (io/make-parents target)
               (with-open [source (io/input-stream (io/resource path))]
                 (io/copy source target))))
           (payload/stage! sidecar classes)
           (let [expected
                 (str/trim (slurp (io/file classes payload/digest-resource)))

                 paths
                 (keys worker/engine-sources)

                 root
                 (payload/checked-root binary expected paths)

                 package
                 (io/file root "blockether/vis")

                 schema
                 (io/file package "_data/schema/gateway.json")]

             (expect (= (.getCanonicalPath (io/file sidecar payload/directory)) root))
             (with-redefs [worker/sdk-root (constantly root)]
               (check-bootstrap! (str "test_staged_sdk_precedes_installed_copy(SDK_ROOT, "
                                      (json/write-json-str root :escape-slash false)
                                      ")")))
             (spit schema "{}")
             (expect (try (payload/checked-root binary expected paths)
                          false
                          (catch clojure.lang.ExceptionInfo e
                            (str/includes? (ex-message e) "does not match")))))
           (finally (doseq [^java.io.File file (reverse (file-seq temp))]
                      (io/delete-file file true)))))))

(defdescribe sdk-bootstrap-test
             (it "loads the staged SDK ahead of an installed copy and preserves sibling packages"
                 (check-bootstrap! "test_staged_sdk_precedes_installed_copy(SDK_ROOT)"))
             (it "keeps an explicit host out of the sandbox SDK"
                 (check-bootstrap! "test_explicit_extension_host_is_not_reused_by_sandbox()"))
             (it "shares one SDK module across host and sandbox bindings"
                 (check-bootstrap! "test_bindings_share_one_sdk_module()"))
             (it "does not replace the shared module when the source cannot load"
                 (check-bootstrap! "test_sdk_loader_does_not_reload_the_shared_module()"))
             (it "sends low-level sync and async requests through the extension door"
                 (check-bootstrap! "
import asyncio
import base64

vis_sdk.load()
from blockether.vis import aio, context
from blockether.vis._backend.host import HostBackend
from blockether.vis._binding import Binding, bind

def request(frame):
    sent = json.loads(frame)
    assert sent['method'] == 'GET'
    assert sent['route'] == '/v1/sessions/one%20two'
    result = base64.b64encode(b'{\"id\":\"one two\"}').decode()
    return json.dumps({'status': 200, 'content': result})

async def read_session():
    return await aio.context.routes().get_session('one two')

backend = HostBackend(SimpleNamespace(request=request))
with bind(Binding(backend, 'host', owner='route-test')):
    assert context.routes().get_session('one two')['id'] == 'one two'
    assert asyncio.run(read_session())['id'] == 'one two'
"))
             (it "leaves no partial module after a failed first load and permits a retry"
                 (check-bootstrap! "test_failed_first_load_leaves_no_partial_module()")))
