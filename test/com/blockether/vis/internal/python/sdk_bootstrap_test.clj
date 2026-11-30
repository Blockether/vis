(ns com.blockether.vis.internal.python.sdk-bootstrap-test
  "Issue #253: the host loader uses the real pinned runtime, not the SDK wheel."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.internal.python.worker :as worker]
            [lazytest.core :refer [defdescribe expect it]]))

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
