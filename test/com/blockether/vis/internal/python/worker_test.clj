(ns com.blockether.vis.internal.python.worker-test
  "The session-worker process boundary: control messages are bounded and a
   retired interpreter can never be entered again."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.contract.document :as contract]
            [com.blockether.vis.test-direct-checkpoint :as direct-checkpoint]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.test-direct-execution :as direct-exec]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.housekeeping :as housekeeping]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as worker-peer]
            [com.blockether.vis.internal.python.runtime]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
            [com.blockether.vis.internal.sandbox.jail]
            [com.blockether.vis.internal.util]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis-python-runtime]
            [lazytest.core :refer [around-each defdescribe describe expect it]]
            [taoensso.telemere :as tel])
  (:import (java.util.concurrent FutureTask)
           (java.util.concurrent.atomic AtomicLong)))

(wiring/install!)

(defn- make-worker-context [sid]
  (let [root (.getCanonicalPath (java.io.File. (System/getProperty "user.dir")))
        roots-fn (constantly [root])]
    (env/create-python-context {'worker-echo identity}
                               roots-fn
                               {:worker? true
                                :session-id sid
                                :worker-policy-fn (fn [] {:roots-fn roots-fn :net-enabled? false})
                                :jail-enabled? true
                                :enabled? false}
                               nil)))

(defn- with-worker-context
  "Run `f` with the session of a fresh confined session worker, then dispose it."
  [f]
  (let [session (:python-context (make-worker-context nil))]
    (try (f session) (finally (env/dispose-python-context! session)))))

(defdescribe worker-host-task-test
  (it "starts Tasks before await, carries them across blocks, and cancels only one"
      (with-worker-context
        (fn [session]
          (let [started (promise)
                finish (promise)
                cancel (promise)]
            (env/set-python-bindings!
              session [{:sym 'task-watch :task? true
                        :val (fn [value]
                               (if (= value 1)
                                 (do (task/install-interrupt! #(deliver cancel %))
                                     (deliver started true)
                                     @cancel
                                     (throw (ex-info "cancelled" {:vis/task-cancelled true})))
                                 (do @finish value)))}])
            (try
              (let [first-block (env/run-python-block session
                                  "a = task_watch(1)
b = task_watch(2)
print(a.done(), b.done())")]
                (expect (= "False False\n" (:stdout first-block)) (pr-str first-block)))
              (expect (true? (deref started 5000 nil)))
              (let [next-block (env/run-python-block session
                                  "import asyncio
print(a in asyncio.all_tasks(), b in asyncio.all_tasks())
import importlib
assert isinstance(a, importlib.import_module('asyncio').Task)
assert a.get_name() == 't1 task_watch(1)'
assert a.cancel('only a')
try:
    await a
except asyncio.CancelledError as e:
    assert e.args == ('only a',)
    print('cancelled', b.done())")]
                (expect (= "True True\ncancelled False\n" (:stdout next-block)) (pr-str next-block)))
              (expect (= :cancel @cancel))
              (deliver finish true)
              (let [last-block (env/run-python-block session
                                  "print(await b)
print(b in asyncio.all_tasks())")]
                (expect (= "2\nFalse\n" (:stdout last-block)) (pr-str last-block)))
              (finally (deliver finish true) (deliver cancel :interrupt))))))))

(defdescribe worker-host-task-concurrent-wait-test
  (it "observes the original host Tasks without cancelling pending work"
      (with-worker-context
        (fn [session]
          (let [finish (promise)]
            (env/set-python-bindings!
              session [{:sym 'task-watch :task? true :val (fn [] @finish)}])
            (try
              (let [pending (env/run-python-block session
                              "import concurrent.futures as cf
from concurrent.futures import wait
watch = task_watch()
assert wait([watch, watch], timeout=0) == (set(), {watch})
assert not watch.cancelled()
print('pending')")]
                (expect (= "pending\n" (:stdout pending)) (pr-str pending)))
              (deliver finish "finished")
              (let [settled (env/run-python-block session
                              "local = cf.Future()
local.set_result(None)
assert cf.wait([local, watch], timeout=5) == ({local, watch}, set())
print(watch.result())")]
                (expect (= "finished\n" (:stdout settled)) (pr-str settled)))
              (finally (deliver finish "finished"))))))))

(defdescribe worker-shell-task-test
  (it "recovers a process Task after its start handle is dropped"
      (with-worker-context
        (fn [session]
          (let [shell-env {:session-id session :jail-policy-fn (constantly {:disabled? true})}]
            (env/set-python-bindings!
              session (map (fn [[sym val]] {:sym sym :val val :task? (= 'bash sym)})
                           (extension/builtin-sandbox-bindings (constantly shell-env)))))
          (let [started (env/run-python-block session
                          "import asyncio
start = bash('printf stage2; sleep 1; exit 7', id='retained')
process = await start
assert process is not start and isinstance(process, asyncio.Task)
del process, start
print('started')")]
            (expect (= "started\n" (:stdout started)) (pr-str started)))
          (let [completed (env/run-python-block session
                            "import asyncio, json
[process] = asyncio.all_tasks() - {asyncio.current_task()}
wait(process, timeout=30)
result = process.snapshot()
fresh = await bash('sleep 30', id='retained')
assert not process.cancel() and not fresh.done()
try:
    process.logs()
except RuntimeError as error:
    assert 'no longer the same process' in str(error)
else:
    raise AssertionError('stale handle read the replacement log')
done, pending = await asyncio.wait([fresh], timeout=0.1)
assert not done and pending == {fresh} and not fresh.cancelled()
assert fresh.cancel()
done, pending = wait(fresh, timeout=10)
assert done == {fresh} and not fresh.cancel()
print(json.dumps(dict(result)))")]
            (expect (nil? (:error completed)) (pr-str completed))
            (when-let [out (:stdout completed)]
              (let [result (json/read-json out)]
                (expect (= [7 "stage2"] ((juxt #(get % "exit") #(get % "out")) result)))
                (expect (contract/valid? "shell-result" result)))))))))

(defdescribe worker-host-task-composition-test
  (it "composes host and local Tasks with gather, as_completed and TaskGroup"
      (with-worker-context
        (fn [session]
          (env/set-python-bindings! session [{:sym 'task-value :task? true :val identity}])
          (let [answer (env/run-python-block session
                          "import asyncio
async def local():
    assert asyncio.current_task() is not None
    return 1
print(await asyncio.gather(asyncio.create_task(local()), task_value(2)))
for awaitable in asyncio.as_completed([task_value(3)]):
    print(await awaitable)
async with asyncio.TaskGroup() as group:
    member = group.create_task(task_value(4))
print(member.result())")]
            (expect (= "[1, 2]\n3\n4\n" (:stdout answer)) (pr-str answer)))))))

(defdescribe worker-host-task-label-test
  (it "labels a Task tool row with its first text argument, else with the call"
      (with-worker-context
        (fn [session]
          (env/set-python-bindings! session [{:sym 'task-value :task? true :val identity}])
          (let [answer (env/run-python-block session
                          "first = task_value('git push origin main --force-with-lease')
second = task_value(2)")]
            (expect (nil? (:error answer)) (pr-str answer))
            (expect (= ["task_value git push origin main --force-with-lease" "task_value(2)"]
                       (mapv :label (task/wire-tasks (python-host/task-session session))))))))))

(defdescribe worker-host-task-turn-stop-test
  (it "stops the Task awaited by the active block and keeps the other Task alive"
      (with-worker-context
        (fn [session]
          (let [requested (promise)
                finish (promise)]
            (env/set-python-bindings!
              session [{:sym 'task-watch :task? true
                        :val (fn [kind]
                               (if (= kind "foreground")
                                 (do (task/install-interrupt! #(deliver requested %))
                                     @requested
                                     (throw (ex-info "interrupted" {:vis/task-cancelled true})))
                                 @finish))}])
            (try (let [start (env/run-python-block session
                               "foreground = task_watch('foreground')
background = task_watch('background')")]
                   (expect (nil? (:error start)) (pr-str start)))
                 (let [execution (future (env/run-python-block session "await foreground"))]
                   (try (expect (true? (loop [left 500]
                                         (cond (some #{"t1"}
                                                     (task/awaited-ids session
                                                                       (get @@#'env/block-calls session))) true
                                               (zero? left) false
                                               :else (do (Thread/sleep 10) (recur (dec left)))))))
                        (expect (true? (env/interrupt-guest! session)))
                        (expect (= :interrupt (deref requested 5000 ::timeout)))
                        (expect (not= ::timeout (deref execution 5000 ::timeout)))
                        (finally (future-cancel execution))))
                 (deliver finish 17)
                 (let [result (future (env/run-python-block session "print(await background)"))]
                   (try (let [reply (deref result 5000 ::timeout)]
                          (expect (= "17\n" (:stdout reply)) (pr-str reply)))
                        (finally (future-cancel result))))
                 (finally (deliver requested :interrupt) (deliver finish nil))))))))

(defdescribe worker-host-task-asyncio-test
  (it "keeps wait and shield non-cancelling and lists finished unread Tasks"
      (with-worker-context
        (fn [session]
          (let [finish (promise)]
            (env/set-python-bindings! session [{:sym 'task-watch :task? true :val (fn [] @finish)}])
            (try (let [answer (env/run-python-block session
                                "import asyncio
subject = task_watch()
done, pending = await asyncio.wait([subject], timeout=0.02)
assert not done and pending == {subject}
shielded = asyncio.shield(subject)
try:
    await asyncio.wait_for(shielded, 0.02)
except TimeoutError:
    pass
assert not subject.done() and subject.cancelling() == 0
assert asyncio.create_task(subject) is subject
print('waiting')")]
                   (expect (= "waiting\n" (:stdout answer)) (pr-str answer)))
                 (deliver finish 42)
                 (let [answer (env/run-python-block session
                                "done, pending = await asyncio.wait([subject])
assert done == {subject} and not pending
assert subject in asyncio.all_tasks()
print(subject.result(), await subject)
assert subject not in asyncio.all_tasks()")]
                   (expect (= "42 42\n" (:stdout answer)) (pr-str answer)))
                 (finally (deliver finish 0))))))))

(defdescribe worker-task-result-transfer-test
  (it "observes a large result without copying it until result is read"
      (with-worker-context
        (fn [session]
          (let [dispatch python-host/dispatch
                sizes (atom [])]
            (env/set-python-bindings! session [{:sym 'task-large :task? true
                                                :val #(str/join (repeat 1048576 "x"))}])
            (with-redefs [python-host/dispatch
                          (fn [& args]
                            (let [reply (apply dispatch args)
                                  tool (nth args (- (count args) 2))]
                              (when (#{"_task_await" "_task_await_batch" "_task_ack"} tool)
                                (swap! sizes conj [tool (count reply)]))
                              reply))]
              (let [answer (env/run-python-block session
                             "import asyncio
large = task_large()
done, pending = await asyncio.wait([large], timeout=5)
assert (done, pending) == ({large}, set())
print(len(large.result()), len(large.result()))")]
                (expect (= "1048576 1048576\n" (:stdout answer)) (pr-str answer))
                (expect (= {"_task_await" 1 "_task_ack" 1}
                           (frequencies (map first (remove #(= "_task_await_batch" (first %)) @sizes)))))
                (expect (some #(= "_task_await_batch" (first %)) @sizes))
                (expect (= ["_task_await"] (mapv first (filter #(< 1048576 (second %)) @sizes)))))))))))

(defdescribe worker-to-thread-test
  (it "keeps the Task returned by a plain function"
      (with-worker-context
        (fn [session]
          (env/set-python-bindings! session [{:sym 'task-value :task? true :val identity}])
          (let [answer (env/run-python-block session
                          "import asyncio
t = task_value(17)
def return_existing():
    return t
out = await asyncio.to_thread(return_existing)
print(out is t, await t)")]
            (expect (= "True 17\n" (:stdout answer)) (pr-str answer))))))
  (it "lets siblings run and requests cancellation when a host tool times out"
      (with-worker-context
        (fn [session]
          (let [requested (promise)]
            (env/set-python-bindings!
              session [{:sym 'task-slow :task? true
                        :val (fn []
                               (task/install-interrupt! #(deliver requested %))
                               (deref requested 1500 nil)
                               42)}])
            (try
              (let [answer (env/run-python-block session
                             "import asyncio
import importlib
std = importlib.import_module('asyncio')
seen = []
async def beat():
    await asyncio.sleep(0.02)
    seen.append('tick')
sibling = std.create_task(beat())
try:
    await asyncio.wait_for(asyncio.to_thread(task_slow), 0.2)
except TimeoutError:
    print('timeout', seen)
await sibling")]
                (expect (= "timeout ['tick']\n" (:stdout answer)) (pr-str answer))
                (expect (= :cancel (deref requested 2000 nil))))
              (finally (deliver requested :interrupt))))))))

(defdescribe worker-task-timeout-test
  (it "waits for a timed-out Task to finish handling the cancellation"
      (with-worker-context
        (fn [session]
          (let [cancel (promise)]
            (env/set-python-bindings!
              session [{:sym 'recover :task? true
                        :val (fn []
                               (task/install-interrupt! #(deliver cancel %))
                               @cancel
                               (Thread/sleep 100)
                               42)}])
            (try
              (let [answer (env/run-python-block session
                             "import asyncio
t = recover()
print(await asyncio.wait_for(t, 0.02), t.done(), t.cancelled())")]
                (expect (= "42 True False\n" (:stdout answer)) (pr-str answer)))
              (finally (deliver cancel :interrupt))))))))

(defdescribe
  worker-session-state-test
  (it "imports host modules and preserves globals between blocks in the runtime worker"
      (with-worker-context
        (fn [session]
          (expect (= "41\n"
                     (:stdout (env/run-python-block
                                session
                                "import vis_introspection
worker_value = 41
print(worker_value)"))))
          (expect (= "42\n" (:stdout (env/run-python-block session "print(worker_value + 1)"))))))))

(defdescribe
  worker-runtime-source-selection-test
  ;; #194: JSON-escaped forward slashes are not Python path literals.
  (it "selects the host runtime roots as real import paths before installing the worker"
      (with-worker-context
        (fn [session]
          (let [result (worker/eval-str
                         session
                         com.blockether.vis-python-runtime/default-session
                         (str "sys.path[:len(__vis_runtime_roots__)] == __vis_runtime_roots__ == "
                              (env/py-json-literal (vec
                                                     (com.blockether.vispython.Sources/roots)))))]
            (expect (= "True" result) (str result)))))))

(defdescribe
  worker-runtime-source-snapshot-test
  (it
    "uses one runtime-source snapshot for the boot policy, launch and Python imports"
    (let [boot
          #'worker/boot-read-paths

          resolve-paths
          @boot

          launch-argv
          @#'worker/child-argv

          snapshots
          (atom [])

          launch-snapshots
          (atom [])]

      (with-redefs-fn {boot (fn [& args]
                              (swap! snapshots conj (nth args 2 nil))
                              (apply resolve-paths args))
                       #'worker/child-argv (fn [& args]
                                             (swap! launch-snapshots conj (nth args 4 nil))
                                             (apply launch-argv args))}
        (fn []
          (with-worker-context
            (fn [session]
              (expect (= 1 (count @snapshots)))
              (let [roots
                    (first @snapshots)

                    result
                    (worker/eval-str session
                                     com.blockether.vis-python-runtime/default-session
                                     (str "__vis_runtime_roots__ == " (env/py-json-literal roots)))]

                (expect (vector? roots))
                (expect (= [roots] @launch-snapshots))
                (expect (= "True" result) (str result))))))))))

(defdescribe
  worker-cold-source-cache-test
  (it "starts from the host runtime roots without extracting a cold worker cache"
      (let [home
            (java.nio.file.Files/createTempDirectory
              "vis-worker-cold-sources-"
              (make-array java.nio.file.attribute.FileAttribute 0))

            cache
            (.resolve home ".vis/python/sources")

            argv
            @#'worker/child-argv]

        (try (with-redefs-fn {#'worker/child-argv
                              (fn [& args]
                                (let [[command & arguments] (apply argv args)]
                                  (into [command (str "-Duser.home=" home)]
                                        (remove #(str/starts-with? % "-Duser.home=") arguments))))}
               #(with-worker-context (fn [session]
                                       (expect (= "ready\n"
                                                  (:stdout (env/run-python-block
                                                             session
                                                             "print(await worker_echo('ready'))"))))
                                       (expect (not (java.nio.file.Files/exists
                                                      cache
                                                      (make-array java.nio.file.LinkOption 0)))))))
             (finally (doseq [file (reverse (file-seq (.toFile home)))]
                        (.delete ^java.io.File file)))))))

(defdescribe
  shared-packages-install-authority-test
  (it "does not expose a package installer to sandbox code"
      (let [installs (atom 0)]
        (with-redefs [com.blockether.vis.internal.python.runtime/pip-install! (fn [& _]
                                                                                (swap! installs inc)
                                                                                {:exit 1})]
          (with-worker-context
            (fn [session]
              (let [result (env/run-python-block
                             session
                             (str "assert '__vis_pip_install__' not in globals()\n"
                                  "try:\n    import absent_shared_packages_fixture\n"
                                  "except ModuleNotFoundError:\n    print('missing')\n"))]
                (expect (nil? (:error result)))
                (expect (= "missing\n" (:stdout result)))
                (expect (zero? @installs)))))))))

(defdescribe reload-worker-cleanup-test
             ;; Regression: /reload only advanced the policy epoch, leaving idle workers
             ;; alive until another turn or the idle reaper eventually visited the session.
             (it
               "closes idle workers on reload and rebuilds lazily under the same turn lock"
               (with-worker-context
                 (fn [session]
                   (with-redefs [loop-env/cache
                                 (atom {})

                                 loop-env/policy-reload-epoch
                                 (atom 0)]

                     (let [id
                           (java.util.UUID/randomUUID)

                           entry
                           (#'loop-env/new-cache-entry {:python-context session})

                           ^Process process
                           (:process (get @@#'worker/workers session))

                           hook
                           (get
                             @@#'extension/reload-hooks
                             :com.blockether.vis.internal.loop.environment/security-policy-reload)

                           builds
                           (atom 0)

                           fresh
                           {:marker :fresh}]

                       (swap! loop-env/cache assoc id entry)
                       (with-redefs [loop-env/open-env!
                                     (fn [_ _]
                                       (swap! builds inc)
                                       fresh)

                                     turn/turn!
                                     (fn [environment _ _]
                                       environment)]

                         (expect (.isAlive process))
                         (dotimes [_ 2]
                           (hook))
                         (expect (.waitFor process 2 java.util.concurrent.TimeUnit/SECONDS))
                         (expect (false? (worker/worker-live? session)))
                         (expect (zero? @builds))
                         (expect (identical? entry (get @loop-env/cache id)))
                         (expect (= fresh (loop/send! id "after reload")))
                         (expect (= 1 @builds))
                         (expect (identical? (:lock entry) (:lock (get @loop-env/cache id)))))))))))

(defdescribe reload-preserves-host-tasks-test
  (it "keeps a running host Task on an unchanged policy reload"
      (with-worker-context
        (fn [session]
          (let [finish (promise)
                owner (python-host/task-session session)
                handle (task/start! owner {:name "watch"} (fn [] {:state :done :value @finish}))
                hook (get @@#'extension/reload-hooks
                          :com.blockether.vis.internal.loop.environment/security-policy-reload)
                entry (#'loop-env/new-cache-entry {:session-id owner :python-context session})]
            (try
              (with-redefs [loop-env/cache (atom {owner entry})
                            loop-env/policy-reload-epoch (atom 0)
                            loop-env/policy-unchanged? (constantly true)]
                (dotimes [_ 2] (hook))
                (expect (= :running (:state (:task (task/status owner (:id handle))))))
                (expect (worker/worker-live? session)))
              (deliver finish :done)
              (expect (= {:state :done :value :done}
                         (select-keys (task/await! owner (:id handle) {:timeout-ms 3000})
                                      [:state :value])))
              (finally (deliver finish :done))))))))

(defdescribe worker-task-death-test
  (it "sweeps the session Tasks when a worker dies"
      (with-worker-context
        (fn [session]
          (let [cancelled (promise)]
            (task/start! session {:name "watch"}
              (fn []
                (task/install-interrupt! #(deliver cancelled %))
                @cancelled
                {:state :cancelled}))
            (let [^Process process (:process (get @@#'worker/workers session))]
              (.destroyForcibly process)
              (expect (.waitFor process 10 java.util.concurrent.TimeUnit/SECONDS))
              (expect (= :interrupt (deref cancelled 5000 ::timeout)))
              (expect (empty? (task/tasks session)))))))))

(defdescribe worker-unexpected-exit-test
             ;; Regression: a native image-library crash must not silently replace a fully
             ;; equipped sandbox with a bare interpreter under the same context name.
             (it "refuses a dead context and lets the next environment rebuild its tools"
                 (with-worker-context
                   (fn [session]
                     (let [^Process process (:process (get @@#'worker/workers session))]
                       (.destroyForcibly process)
                       (expect (.waitFor process 10 java.util.concurrent.TimeUnit/SECONDS))
                       (expect (false? (env/context-enterable? {:python-context session})))
                       (let [answer (try (env/run-python-block session "print('must not run')")
                                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
                         (expect (re-find #"python-worker-retired" (str answer))))
                       (expect (false? (worker/worker-live? session)))
                       (with-worker-context
                         (fn [fresh-session]
                           (expect (not= session fresh-session))
                           (expect (env/context-enterable? {:python-context fresh-session}))
                           (expect (= "restored\n"
                                      (:stdout (env/run-python-block
                                                 fresh-session
                                                 "print(await worker_echo('restored'))")))))))))))

(defdescribe guest-sources-location-test
             ;; Vis #185, CI 34498148579: a prior native test removed the cached guest directory.
             (it "stages guest modules in the current home and restores removed files"
                 (let [base
                       (java.nio.file.Files/createTempDirectory
                         (.toPath (java.io.File. "target"))
                         "worker-guest-sources-"
                         (make-array java.nio.file.attribute.FileAttribute 0))

                       old-home
                       (System/getProperty "user.home")]

                   (try (doseq [name ["first" "second"]]
                          (let [home (io/file (.toFile base) name)]
                            (.mkdirs home)
                            (System/setProperty "user.home" (.getCanonicalPath home))
                            (let [directory (worker/guest-source-dir)]
                              (expect (.startsWith (.toPath (io/file directory))
                                                   (.toPath (.getCanonicalFile home))))
                              (doseq [^java.io.File file (reverse (file-seq home))]
                                (java.nio.file.Files/deleteIfExists (.toPath file)))
                              (expect (= directory (worker/guest-source-dir)))
                              (doseq [module ["vis_introspection.py" "vis_results.py"]]
                                (let [file (io/file (worker/guest-source-dir) module)]
                                  (expect (= (slurp (io/resource (str "vis-host-python/" module)))
                                             (when (.isFile file) (slurp file)))))))))
                        (finally (System/setProperty "user.home" old-home)
                                 (doseq [^java.io.File file (reverse (file-seq (.toFile base)))]
                                   (java.nio.file.Files/deleteIfExists (.toPath file))))))))

(defdescribe
  guest-sources-publication-test
  (it
    "never truncates published modules when two cold starts stage the same sources"
    (let [base
          (java.nio.file.Files/createTempDirectory (.toPath (io/file "target"))
                                                   "worker-source-publication-"
                                                   (make-array java.nio.file.attribute.FileAttribute
                                                               0))

          source
          "VALUE = 7\n"

          sources
          {"guest.py" source}

          entered
          (promise)

          write-first
          (promise)

          truncated
          (promise)

          release
          (promise)

          result
          (promise)

          original-spit
          spit

          first-writer
          (Thread. ^Runnable
                   (fn []
                     (try (deliver result
                                   (#'worker/materialize-guest-sources! (.toFile base) sources))
                          (catch Throwable error (deliver result error))))
                   "guest-source-publication-test")]

      (.setDaemon first-writer true)
      (try (with-redefs [spit (fn [file value & opts]
                                (when (identical? first-writer (Thread/currentThread))
                                  (deliver entered true)
                                  @write-first
                                  (original-spit file "")
                                  (deliver truncated true)
                                  @release)
                                (apply original-spit file value opts))]
             (try (.start first-writer)
                  (expect (= true (deref entered 2000 ::timeout)))
                  (let [directory (#'worker/materialize-guest-sources! (.toFile base) sources)
                        target (io/file directory "guest.py")]

                    (deliver write-first true)
                    (expect (= true (deref truncated 2000 ::timeout)))
                    (expect (= source (slurp target))))
                  (finally (deliver write-first true)
                           (deliver release true)
                           (.join first-writer 2000)
                           (expect (not (.isAlive first-writer))))))
           (expect (string? @result))
           (finally (doseq [^java.io.File file (reverse (file-seq (.toFile base)))]
                      (java.nio.file.Files/deleteIfExists (.toPath file)))))))
  (it "keeps a reused generation that a concurrent sweep judges free"
      ;; Beta Native run 38203546476 lost `vis_sdk` this way. Each CLI start sweeps
      ;; the store off-thread, and an earlier process leaves its generation with a
      ;; free claim. The sweep judged that generation free, the publisher found its
      ;; modules complete, and the delete then removed them before the worker import.
      (let [temp-dir
            (fn [prefix]
              (.toFile (java.nio.file.Files/createTempDirectory
                         (.toPath (io/file "target"))
                         prefix
                         (make-array java.nio.file.attribute.FileAttribute 0))))

            seed
            (temp-dir "worker-guest-seed-")

            store
            (temp-dir "worker-guest-store-")

            sources
            {"vis_results.py" "RESULTS = 1\n" "vis_sdk.py" "SDK = 1\n"}

            generation
            (io/file store (.getName (io/file (#'worker/materialize-guest-sources! seed sources))))

            judged
            (promise)

            resume
            (promise)

            original-claim-state
            paths/claim-state]

        ;; What an earlier process leaves: complete modules and a claim that nobody holds.
        (.mkdirs generation)
        (doseq [[name source] sources]
          (spit (io/file generation name) source))
        (spit (io/file generation ".vis-live") "")
        (try (with-redefs [paths/claim-state (fn [dir]
                                               (let [state (original-claim-state dir)]
                                                 (deliver judged state)
                                                 (deref resume 5000 nil)
                                                 state))]
               (let [sweep (future
                             (#'housekeeping/sweep-guest-store! store (.getCanonicalPath store) 0))]
                 (expect (= :free (deref judged 5000 ::timeout)))
                 (let [publish (future (#'worker/materialize-guest-sources! store sources))]
                   ;; A publisher that ignores the sweep finishes in this window.
                   (deref publish 500 nil)
                   (deliver resume true)
                   (expect (pos? (long (:deleted (deref sweep 5000 {:deleted 0})))))
                   (expect (= (.getCanonicalPath generation) (deref publish 5000 ::timeout)))
                   (doseq [[name source] sources]
                     (let [file (io/file generation name)]
                       (expect (= source (when (.isFile file) (slurp file)))))))))
             (finally (deliver resume true)
                      (doseq [^java.io.File file (concat (reverse (file-seq store))
                                                         (reverse (file-seq seed)))]
                        (java.nio.file.Files/deleteIfExists (.toPath file)))))))
  (it "keeps the modules that a sweep in another process deletes while this one stages"
      ;; CI run 41287386844 failed live-primitives-test: `cannot import name
      ;; '_contracts' from 'blockether.vis'`. Test JVMs share one HOME. One process
      ;; swept a generation that a dead JVM left with a free claim, while another
      ;; found its modules complete and then imported them after the delete.
      (let [store
            (.toFile (java.nio.file.Files/createTempDirectory
                       (.toPath (io/file "target"))
                       "worker-guest-store-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))

            sources
            {"vis_results.py" "RESULTS = 1\n" "vis_sdk.py" "SDK = 1\n"}

            ;; Name the generation from a seed so that this process holds no claim on it.
            generation
            (io/file store
                     (.getName (io/file (#'worker/materialize-guest-sources!
                                         (.toFile
                                           (java.nio.file.Files/createTempDirectory
                                             (.toPath (io/file "target"))
                                             "worker-guest-seed-"
                                             (make-array java.nio.file.attribute.FileAttribute 0)))
                                         sources))))

            _
            (do (.mkdirs generation)
                (doseq [[name source] sources]
                  (spit (io/file generation name) source))
                (spit (io/file generation ".vis-live") ""))

            ;; The other process: lock the store, report it, delete the generation late.
            sweeper
            (.start (ProcessBuilder.
                      ^java.util.List
                      ["python3" "-c"
                       (str "import fcntl, shutil, sys, time\n" "f = open(sys.argv[1], 'a+')\n"
                            "fcntl.lockf(f, fcntl.LOCK_EX)\n" "print('locked', flush=True)\n"
                            "time.sleep(0.5)\n" "shutil.rmtree(sys.argv[2])\n")
                       (str (io/file store ".vis-claims.lock")) (str generation)]))]

        (try (expect (= "locked" (.readLine (io/reader (.getInputStream sweeper)))))
             (#'worker/materialize-guest-sources! store sources)
             (expect (.waitFor sweeper 10 java.util.concurrent.TimeUnit/SECONDS))
             (doseq [[name source] sources]
               (let [file (io/file generation name)]
                 (expect (= source (when (.isFile file) (slurp file))))))
             (finally (.destroyForcibly sweeper)
                      (doseq [^java.io.File file (reverse (file-seq store))]
                        (java.nio.file.Files/deleteIfExists (.toPath file))))))))

(defdescribe
  worker-long-home-test
  ;; The installed SDK's isolated HOME exposed the Unix socket's 104/108-byte limit.
  (it
    "starts from a long home without broadening or retaining its IPC grant"
    (let [base
          (java.nio.file.Files/createTempDirectory (.toPath (java.io.File. "target"))
                                                   "worker-home-"
                                                   (make-array java.nio.file.attribute.FileAttribute
                                                               0))

          dir
          (.toFile (.resolve base ^String (apply str (repeat 110 "x"))))

          socket
          (atom nil)

          launch
          @#'worker/launch-policy!]

      (.mkdirs dir)
      (try (with-redefs-fn {#'worker/worker-dir (constantly dir)
                            #'worker/launch-policy!
                            (fn [k run-directory control-socket boot-read-paths]
                              (reset! socket (java.io.File. ^String control-socket))
                              (expect (< (count (.getBytes ^String control-socket "UTF-8")) 104))
                              (expect (= "rwx------"
                                         (java.nio.file.attribute.PosixFilePermissions/toString
                                           (java.nio.file.Files/getPosixFilePermissions
                                             (.toPath (.getParentFile ^java.io.File @socket))
                                             (make-array java.nio.file.LinkOption 0)))))
                              (launch k run-directory control-socket boot-read-paths))}
             (fn []
               (with-worker-context
                 (fn [session]
                   (expect (= "42\n" (:stdout (env/run-python-block session "print(42)"))))))))
           (expect (some? @socket))
           (when-let [^java.io.File path @socket]
             (expect (not (.exists path)))
             (expect (not (.exists (.getParentFile path)))))
           (finally (doseq [^java.io.File file (reverse (file-seq (.toFile base)))]
                      (java.nio.file.Files/deleteIfExists (.toPath file))))))))

(defn- runtime-dir-fixture
  "A private task directory below target/ whose control socket path is over 103 bytes,
   but not relative to the working directory."
  ^java.io.File []
  ;; The relative bind name, target/wt-XXXXXXXX/<40 bytes>/vis-py-XXXXXXXX/control.sock,
  ;; is 88 bytes. Any real working directory makes the absolute path longer than 103.
  (let [base
        (.getCanonicalFile (java.io.File. "target"
                                          (str "wt-" (subs (str (java.util.UUID/randomUUID)) 0 8))))

        dir
        (java.io.File. base (str "zadanie-" (apply str (repeat 16 "ż"))))]

    (.mkdirs dir)
    dir))

(defn- delete-tree!
  [^java.io.File root]
  (doseq [^java.io.File file (reverse (file-seq root))]
    (java.nio.file.Files/deleteIfExists (.toPath file))))

(defn- with-runtime-dir
  "Run `f` with the `vis.runtime.dir` setting, then restore the previous value."
  [value f]
  (let [previous (System/getProperty "vis.runtime.dir")]
    (try (System/setProperty "vis.runtime.dir" (str value))
         (f)
         (finally (if previous
                    (System/setProperty "vis.runtime.dir" previous)
                    (System/clearProperty "vis.runtime.dir"))))))

(defdescribe
  worker-task-runtime-dir-test
  ;; #423: a jailed task without /tmp keeps worker IPC in its own runtime directory.
  (describe
    "with a task runtime directory"
    (it
      "dials a long non-ASCII socket path, then removes only its own endpoint"
      (let [dir
            (runtime-dir-fixture)

            sibling
            (doto (java.io.File. dir "other-task.sock") (spit "keep"))

            socket
            (atom nil)

            launch
            @#'worker/launch-policy!]

        (try (with-runtime-dir
               dir
               (fn []
                 (with-redefs-fn {#'worker/launch-policy!
                                  (fn [k run-directory control-socket boot-read-paths]
                                    (reset! socket (java.io.File. ^String control-socket))
                                    (launch k run-directory control-socket boot-read-paths))}
                   (fn []
                     (with-worker-context
                       (fn [session]
                         (expect (= "typed\n"
                                    (:stdout (env/run-python-block
                                               session
                                               "print(await worker_echo('typed'))"))))))))))
             (let [^java.io.File path @socket]
               (expect (some? path))
               (expect (= (.getPath dir) (.getParent (.getParentFile path))))
               (expect (< 103 (count (.getBytes (.getPath path) "UTF-8"))))
               (expect (not (.exists path)))
               (expect (not (.exists (.getParentFile path)))))
             ;; The runtime deletes a child's socket directory off the exit thread.
             (expect (loop [attempt 0]
                       (cond (= ["other-task.sock"] (vec (.list dir))) true
                             (= attempt 500) false
                             :else (do (Thread/sleep 10) (recur (inc attempt))))))
             (expect (= "keep" (slurp sibling)))
             (finally (delete-tree! (.getParentFile dir))))))
    (it "starts concurrent and repeated workers on unique endpoints"
        (let [dir
              (runtime-dir-fixture)

              sockets
              (atom #{})

              launch
              @#'worker/launch-policy!]

          (try (with-runtime-dir
                 dir
                 (fn []
                   (with-redefs-fn {#'worker/launch-policy!
                                    (fn [k run-directory control-socket boot-read-paths]
                                      (swap! sockets conj control-socket)
                                      (launch k run-directory control-socket boot-read-paths))}
                     (fn []
                       (let [run (fn [n]
                                   (with-worker-context
                                     (fn [session]
                                       (:stdout (env/run-python-block
                                                  session
                                                  (str "print(await worker_echo(" n "))"))))))]
                         (expect (= ["0\n" "1\n" "2\n"]
                                    (mapv deref (mapv #(future (run %)) (range 3)))))
                         (expect (= "3\n" (run 3))))))))
               (expect (= 4 (count @sockets)))
               ;; The runtime deletes a child's socket directory off the exit thread.
               (expect (loop [attempt 0]
                         (cond (empty? (.list dir)) true
                               (= attempt 500) false
                               :else (do (Thread/sleep 10) (recur (inc attempt))))))
               (finally (delete-tree! (.getParentFile dir))))))
    (it
      "fails closed on a missing, relative, symbolic or shared setting"
      (let [dir
            (runtime-dir-fixture)

            link
            (java.io.File. (.getParentFile dir) "link")

            shared
            (java.io.File. (.getParentFile dir) "shared")]

        (try (java.nio.file.Files/createSymbolicLink
               (.toPath link)
               (.toPath dir)
               (make-array java.nio.file.attribute.FileAttribute 0))
             (.mkdirs shared)
             (java.nio.file.Files/setPosixFilePermissions
               (.toPath shared)
               (java.nio.file.attribute.PosixFilePermissions/fromString "rwxrwxrwx"))
             (doseq [[setting reason] [[(java.io.File. dir "missing") "does not exist"]
                                       ["relative/task" "is not an absolute path"]
                                       [link "contains a symbolic link"]
                                       [shared "is writable by other users"]]]
               (let [error (with-runtime-dir
                             setting
                             (fn []
                               (try (with-worker-context (fn [_]
                                                           nil))
                                    nil
                                    (catch Throwable t
                                      (str/join " "
                                                (keep ex-message
                                                      (take-while some? (iterate ex-cause t))))))))]
                 (expect (some? error))
                 (expect (str/includes? (str error) reason) (str error))))
             (expect (empty? (.list dir)))
             (finally (delete-tree! (.getParentFile dir))))))
    (it "binds a socket path of 103 bytes by its relative name: the JDK takes 102 on macOS"
        (let [base
              (.getCanonicalFile (java.io.File. "target"))

              ;; <base>/<name>/control.sock is 103 bytes.
              length
              (- 103 (count (.getBytes (.getPath base) "UTF-8")) (count "//control.sock"))]

          (when (pos? length)
            (let [dir
                  (doto (java.io.File. base (apply str (repeat length "s"))) (.mkdirs))

                  socket
                  (.toPath (java.io.File. dir "control.sock"))]

              (try (with-open [server (java.nio.channels.ServerSocketChannel/open
                                        java.net.StandardProtocolFamily/UNIX)]
                     (#'worker/bind-control!
                      server
                      (:bind (#'worker/socket-names socket (.getPath dir)))
                      socket)
                     (expect (.exists (.toFile socket))))
                   (finally (delete-tree! dir)))))))
    (it "refuses a socket that does not fit, also relative to the working directory"
        (let [dir
              (runtime-dir-fixture)

              deep
              (doto (java.io.File. dir (apply str (repeat 60 "ż"))) (.mkdirs))

              socket
              (.toPath (java.io.File. deep "control.sock"))]

          (try (expect (= {:bind "/tmp/vis-py-1/control.sock" :dial "/tmp/vis-py-1/control.sock"}
                          (#'worker/socket-names
                           (.toPath (java.io.File. "/tmp/vis-py-1/control.sock"))
                           "/")))
               (expect (str/includes? (try (#'worker/socket-names socket "/")
                                           nil
                                           (catch clojure.lang.ExceptionInfo e (ex-message e)))
                                      "Set VIS_RUNTIME_DIR to a shorter directory"))
               (finally (delete-tree! (.getParentFile dir))))))))

;; Regression, CI run 33987564965: the first pip install was invisible to
;; a worker whose package directory did not exist when its jail was installed.
(defdescribe
  cold-package-directory-test
  (it
    "imports a package installed after a cold worker starts"
    (let [base
          (java.nio.file.Files/createTempDirectory (.toPath (java.io.File. "target"))
                                                   "cold-worker-packages-"
                                                   (make-array java.nio.file.attribute.FileAttribute
                                                               0))

          packages
          (.resolve base "packages")

          module
          (.resolve packages "cold_release_module.py")]

      (try
        (with-redefs [com.blockether.vis-python-runtime/packages-dir (constantly (str packages))]
          (with-worker-context
            (fn [session]
              (expect (.isDirectory (.toFile packages)))
              (spit (.toFile module) "answer = 42\n")
              (expect
                (=
                  "42\n"
                  (:stdout
                    (env/run-python-block
                      session
                      "import importlib; importlib.invalidate_caches(); import cold_release_module; print(cold_release_module.answer)")))))))
        (finally (doseq [path [module packages base]]
                   (java.nio.file.Files/deleteIfExists path)))))))

(defdescribe worker-profiler-options-test
             ;; Full-suite JFR reproduction: a confined worker inherited the parent's
             ;; recording path and failed before connecting to its control socket.
             (it "does not inherit parent recording or diagnostic destinations"
                 (expect (= ["-Xmx2g" "--enable-native-access=ALL-UNNAMED"
                             "-XX:+HeapDumpOnOutOfMemoryError" "-Dvis.example=true"]
                            (vec (#'worker/worker-jvm-options
                                  ["-Xmx2g" "-XX:StartFlightRecording=filename=parent.jfr"
                                   "--enable-native-access=ALL-UNNAMED"
                                   "-XX:FlightRecorderOptions=repository=parent-recordings"
                                   "-XX:ErrorFile=parent-crash.log" "-XX:HeapDumpPath=parent.hprof"
                                   "-XX:+HeapDumpOnOutOfMemoryError" "-Dvis.example=true"])))))
             (it "launches the worker without the current JVM's recording options"
                 (with-redefs [com.blockether.vis.internal.util/native-image? (constantly false)]
                   (expect (not-any? #(re-find #"^-XX:(StartFlightRecording|FlightRecorderOptions)"
                                               %)
                                     (#'worker/child-argv
                                      nil
                                      "/tmp/control.sock"
                                      "/tmp/host-modules"
                                      "/tmp/worker-logs"
                                      ["/runtime/sources"]))))))

(defdescribe worker-entrypoint-test
             (it "uses the Java entrypoint when the selected runtime has no packaged worker"
                 (with-redefs [com.blockether.vis.internal.util/native-image?
                               (constantly false)

                               com.blockether.vis-python-runtime/resolve-worker
                               (constantly nil)]

                   (let [argv (#'worker/child-argv
                               nil
                               "/tmp/control.sock"
                               "/tmp/host-modules"
                               "/tmp/worker-logs"
                               ["/runtime/sources"])]
                     (expect (= ["com.blockether.vispython.Worker" "/tmp/control.sock"
                                 "--resolved-sources" "/runtime/sources" "/tmp/host-modules"]
                                (vec (take-last 5 argv)))))))
             (it "makes runtime sources and their extraction marker readable at worker boot"
                 (let [roots
                       (vec (com.blockether.vispython.Sources/roots))

                       paths
                       (set (#'worker/boot-read-paths
                             nil
                             "/tmp/host-modules"
                             roots
                             (com.blockether.vis-python-runtime/packages-dir)))]

                   (expect (contains? paths
                                      (.getCanonicalPath
                                        (java.io.File.
                                          (com.blockether.vispython.Locations/sourcesDir)))))
                   (doseq [path roots]
                     (expect (contains? paths (.getCanonicalPath (java.io.File. ^String path)))))))
             (it "launches the selected runtime executable from either a JVM or native host"
                 ;; JVM dogfooding: starting another JVM needlessly tripled per-worker RSS.
                 (doseq [native? [false true]]
                   (with-redefs [com.blockether.vis.internal.util/native-image? (constantly native?)
                                 com.blockether.vis-python-runtime/resolve-worker
                                 (fn [library]
                                   (expect (= {:path "/runtime/libvispython.so"} library))
                                   "/runtime/vis-python-worker")]

                     (expect (= ["/runtime/vis-python-worker"
                                 (str "-Duser.home=" (System/getProperty "user.home"))
                                 "/tmp/control.sock" "--resolved-sources" "/runtime/source modules"
                                 "/runtime/extra-sources" "/tmp/host-modules"]
                                (#'worker/child-argv
                                 "/runtime/libvispython.so"
                                 "/tmp/control.sock"
                                 "/tmp/host-modules"
                                 "/tmp/worker-logs"
                                 ["/runtime/source modules" "/runtime/extra-sources"]))))))
             (it "refuses a native runtime without its worker instead of starting Vis again"
                 (with-redefs [com.blockether.vis.internal.util/native-image?
                               (constantly true)

                               com.blockether.vis-python-runtime/resolve-worker
                               (constantly nil)]

                   (expect (= :vis/python-worker-missing
                              (try (#'worker/child-argv
                                    nil
                                    "/tmp/control.sock"
                                    "/tmp/host-modules"
                                    "/tmp/worker-logs"
                                    ["/runtime/sources"])
                                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))

(defn- serve-host-call!
  [peer message]
  ;; These tests call the handler directly, without the peer pump.
  (swap! (:serving peer) assoc (get message "id") {})
  (#'worker/serve-host-call! peer message))

(defdescribe worker-host-authorization-test
             (it "rejects callers not assigned to the connection before host dispatch"
                 (let [peer
                       {:serving (atom {}) :host-sessions (atom #{"owned"})}

                       calls
                       (atom [])

                       replies
                       (atom [])]

                   (with-redefs [python-host/dispatch
                                 (fn [caller tool payload]
                                   (swap! calls conj [caller tool payload])
                                   "ok")

                                 worker-peer/send-line!
                                 (fn [_ reply]
                                   (swap! replies conj reply))]

                     (doseq [[id caller] [[1 "other"] [2 nil] [3 "owned"]]]
                       (serve-host-call!
                        peer
                        {"id" id "session" caller "tool" "fixture" "payload" "{}"}))
                     (expect (= [["owned" "fixture" "{}"]] @calls))
                     (expect (every? #(contains? % "error") (take 2 @replies)))
                     (expect (= {"id" 3 "value" "ok"} (last @replies)))
                     (expect (empty? @(:serving peer)))))))

(defdescribe
  background-wake-authorization-test
  ;; #202: connection ownership survives a trusted thread's missing activation;
  ;; it never grants an unbound sandbox thread access to host tools.
  (it
    "admits only the thread doors from a trusted worker's assigned namespace"
    (doseq [[trusted? caller tool payload assigned? allowed?]
            [[true "" "__vis_host_request__" "{\"session\":\"owned\"}" true true]
             [false "" "__vis_host_request__" "{\"session\":\"owned\"}" true false]
             [true "" "__vis_host_shell__" "{\"session\":\"owned\"}" true false]
             ;; A worker thread of an extension drives its board and its state.
             [true "" "__vis_host_live__" "{\"session\":\"owned\"}" true true]
             [true "" "__vis_host_state_put__" "{\"session\":\"owned\"}" true true]
             [true "" "__vis_host_call_tool__" "{\"session\":\"owned\"}" true false]
             [false "" "__vis_host_live__" "{\"session\":\"owned\"}" true false]
             [true "" "__vis_host_request__" "{\"session\":\"other\"}" true false]
             [true "" "__vis_host_request__" "{\"session\":\"owned\"}" false false]
             [true "other" "__vis_host_request__" "{\"session\":\"owned\"}" true false]
             [true nil "__vis_host_request__" "{\"session\":\"owned\"}" true false]
             [true "" "__vis_host_request__" "invalid" true false]
             [true "" "__vis_host_request__" "{}" true false]]]
      (let [peer {:serving (atom {})
                  :host-sessions (atom (if assigned? #{"owned"} #{}))
                  :trusted? trusted?}
            calls (atom [])
            replies (atom [])]

        (with-redefs [python-host/dispatch (fn [caller tool payload]
                                             (swap! calls conj
                                               [caller tool payload python-host/*guest-thread?*])
                                             "ok")
                      worker-peer/send-line! (fn [_ reply]
                                               (swap! replies conj reply))]

          (serve-host-call! peer {"id" 1 "session" caller "tool" tool "payload" payload})
          (expect (= allowed? (boolean (seq @calls))))
          (when allowed? (expect (= [["owned" tool payload true]] @calls)))
          (expect (= (if allowed?
                       {"id" 1 "value" "ok"}
                       {"id" 1 "error" "Worker is not authorized for this host session"})
                     (first @replies)))
          (expect (empty? @(:serving peer)))))))
  (it "keeps an activated call outside the guest-thread limits"
      (let [peer
            {:serving (atom {}) :host-sessions (atom #{"owned"}) :trusted? true}

            calls
            (atom [])]

        (with-redefs [python-host/dispatch
                      (fn [caller tool _]
                        (swap! calls conj [caller tool python-host/*guest-thread?*])
                        "ok")

                      worker-peer/send-line!
                      (fn [_ _])]

          (serve-host-call!
           peer
           {"id" 1 "session" "owned" "tool" "__vis_host_request__" "payload" "{}"})
          (expect (= [["owned" "__vis_host_request__" false]] @calls))))))

(defdescribe
  worker-host-authorization-lifecycle-test
  (it "assigns on host bootstrap, revokes on close, and rolls back failed bootstrap"
      (let [sessions
            (atom #{})

            peer
            {:host-sessions sessions}

            fail?
            (atom false)

            observed
            (atom [])]

        (with-redefs-fn {#'worker/live (fn [_]
                                         {:peer peer})
                         #'worker-peer/request!
                         (fn [_ message]
                           (swap! observed conj [(get message "op") @sessions])
                           (when @fail? (throw (ex-info "bootstrap failure" {}))))}
          (fn []
            (worker/install-runtime! "worker" "owned")
            (expect (= #{"owned"} @sessions))
            (worker/close-session! "worker" "owned")
            (expect (empty? @sessions))
            (reset! fail? true)
            (expect (= "bootstrap failure"
                       (try (worker/install-runtime! "worker" "failed")
                            (catch clojure.lang.ExceptionInfo error (ex-message error)))))
            (expect (empty? @sessions))
            (expect (= [["install_runtime" #{"owned"}] ["exec" #{"owned"}] ["close" #{}]
                        ["install_runtime" #{"failed"}]]
                       @observed)))))))

(defn- assert-trusted-cancellation
  [native-wait?]
  ;; A short unwind window keeps the test fast; the guest sleep below still outlives it.
  (with-redefs-fn {#'direct-exec/INTERRUPT_UNWIND_MS 300}
    (fn []
      (with-worker-context
        (fn [session]
          (let [key
                (worker/extension-worker-key session)

                caller
                (str session "-extension")

                marker
                (doto (java.io.File/createTempFile "vis-extension-wait-" ".ready") (.delete))

                entered
                (promise)

                released
                (promise)

                retired
                (atom false)

                dispatch
                python-host/dispatch]

            (try
              (worker/trust! key caller true)
              (worker/install-runtime! key caller)
              (worker/exec!
                key
                caller
                (str "import threading, vis_runtime\nextension_value = 42\n"
                     "def wait_for_cancel():\n"
                     (if native-wait?
                       ;; A raw `_thread` lock acquire stays in C: the runtime slices
                       ;; threading's own waits, so those unwind on an interrupt.
                       (str "    import _thread\n    gate = threading.Lock()\n"
                            "    waiter = _thread.allocate_lock()\n    waiter.acquire()\n"
                            "    def notify_waiting():\n        with gate:\n"
                            "            with open("
                            (pr-str (str marker))
                            ", 'w') as ready:\n"
                            "                ready.write('waiting')\n" "    gate.acquire()\n"
                            "    threading.Thread(target=notify_waiting, daemon=True).start()\n"
                            "    gate.release()\n    waiter.acquire(timeout=30)\n")
                       "    return vis_runtime.host_call('extension-blocked', '{}')\n")))
              (let [process ^Process (:process (get @(var-get #'worker/workers) key))]
                (with-redefs [python-host/dispatch (fn [host-session tool payload]
                                                     (case tool
                                                       "extension-wait"
                                                       (worker/run key caller "wait_for_cancel()")

                                                       "extension-blocked"
                                                       (do (deliver entered true)
                                                           (deref released 30000 "null"))

                                                       (dispatch host-session tool payload)))]
                  (let [execution (future (env/run-python-block
                                            session
                                            (str "import vis_runtime\nworker_value = 41\n"
                                                 "vis_runtime.host_call('extension-wait', '{}')")))]
                    (try (expect (if native-wait?
                                   (loop [remaining 500]
                                     (cond (.exists marker) true
                                           (or (zero? remaining) (realized? execution)) false
                                           :else (do (Thread/sleep 10) (recur (dec remaining)))))
                                   (true? (deref entered 5000 false))))
                         (expect (true? (#'direct-exec/interrupt-block!
                                         session
                                         execution
                                         {:python-context-retired-atom retired})))
                         (expect (not= ::parked (deref execution 5000 ::parked)))
                         (if native-wait?
                           (do
                             ;; An untracked call does not own the whole trusted worker.
                             (expect (.isAlive process))
                             (expect (false? @retired)))
                           (do
                             ;; New work may outlive the previous interrupt's unwind deadline.
                             (let [next-block (future (env/run-python-block
                                                       session
                                                       "import time\ntime.sleep(0.6)\nprint(worker_value)"))]
                               (try (let [reply (deref next-block 5000 ::timeout)]
                                      (expect (= "41\n" (:stdout reply))
                                              (pr-str reply (worker-peer/rpc-snapshot
                                                             (:peer (get @@#'worker/workers session))))))
                                    (finally (future-cancel next-block))))
                             (expect (= "42" (worker/eval-str key caller "extension_value")))
                             (expect (identical? process
                                                 (:process (get @(var-get #'worker/workers) key))))
                             (expect (.isAlive process))
                             (expect (false? @retired))
                             (expect (env/context-enterable? {:python-context session}))))
                         (finally (future-cancel execution))))))
              (finally (deliver released "null") (worker/stop-worker! key) (.delete marker)))))))))

(defdescribe trusted-extension-cancellation-test
             (it "keeps an unrelated trusted worker alive when a block stops"
                 (assert-trusted-cancellation true))
             (it "preserves both interpreters and subsequent work after cancelling a host wait"
                 (assert-trusted-cancellation false)))

(defdescribe worker-message-framing-test
             (it "leaves the channel untouched on encoding failure and frames concurrent replies"
                 (let [out
                       (java.io.StringWriter.)

                       bad
                       (reify
                         json/PToJSON
                           (->json-data [_] (throw (ex-info "fixture conversion failed" {}))))]

                   (with-open [writer (java.io.BufferedWriter. out)]
                     (let [peer {:writer writer :writes (#'worker-peer/write-executor)}
                           messages (mapv (fn [id]
                                            {"id" id "value" "Zażółć / 😀\na second line"})
                                          (range 32))]

                       (expect (= "fixture conversion failed"
                                  (try (worker-peer/send-line! peer {"before" [1 2] "bad" bad})
                                       ::no-error
                                       (catch clojure.lang.ExceptionInfo error
                                         (ex-message error)))))
                       (expect (= "" (.toString out)))
                       (let [calls (mapv (fn [message]
                                           (future (worker-peer/send-line! peer message) true))
                                         messages)]
                         (try (doseq [call calls]
                                (expect (true? (deref call 10000 false))))
                              (let [lines (str/split-lines (.toString out))]
                                (expect (= (count messages) (count lines)))
                                (expect (= (set messages) (set (map json/read-json lines)))))
                              (finally (run! future-cancel calls)))))))))

(defdescribe worker-message-allocation-test
             (it "does not allocate a file-sized buffer for every small IPC message"
                 ;; JVM SDK profiling attributed 125 MiB to send-line! for twenty tasks.
                 ;; Measure allocations, not elapsed time: JIT/scheduler speed is not the contract.
                 (let [^com.sun.management.ThreadMXBean bean
                       (java.lang.management.ManagementFactory/getThreadMXBean)

                       tid
                       (.threadId (Thread/currentThread))

                       message
                       {"op" "eval" "id" 1 "code" "print(42)"}]

                   (expect (.isThreadAllocatedMemorySupported bean))
                   (let [enabled? (.isThreadAllocatedMemoryEnabled bean)]
                     (try (.setThreadAllocatedMemoryEnabled bean true)
                          (with-open [writer (java.io.BufferedWriter. (java.io.Writer/nullWriter))]
                            (let [peer {:writer writer :writes (#'worker-peer/write-executor)}]
                              (dotimes [_ 2000]
                                (worker-peer/send-line! peer message))
                              (let [before (.getThreadAllocatedBytes bean tid)]
                                (dotimes [_ 1000]
                                  (worker-peer/send-line! peer message))
                                (expect (< (- (.getThreadAllocatedBytes bean tid) before)
                                           (* 1000 4096))))))
                          (finally (.setThreadAllocatedMemoryEnabled bean enabled?)))))))

(defdescribe
  worker-reply-lifetime-test
  (it
    "keeps a cancelled caller's completion until the actual reply or peer close"
    (doseq [reply-line ["{\"id\":1,\"value\":42}\n" ""]]
      (let [sent (promise)
            finished (promise)
            peer {:pending (atom {})
                  :rpc-state (atom {})
                  :seq (AtomicLong. 0)
                  :reader (java.io.BufferedReader. (java.io.StringReader. reply-line))
                  :workers (java.util.concurrent.Executors/newSingleThreadExecutor)
                  :writes (#'worker-peer/write-executor)}]

        (try (with-redefs [worker-peer/send-line! (fn [_ _]
                                                    (deliver sent true))]
               (let [call (future (try (worker-peer/request! peer {"op" "run"})
                                       (finally (deliver finished true))))]
                 (try (expect (true? (deref sent 1000 false)))
                      (expect (= "run" (get-in @(:rpc-state peer) [:outbound :active 1 :op])))
                      (let [waiting (get @(:pending peer) 1)]
                        (future-cancel call)
                        (expect (true? (deref finished 1000 false)))
                        (expect (identical? waiting (get @(:pending peer) 1)))
                        (expect (not (realized? waiting)))
                        (worker-peer/pump! peer
                                           (fn [_ _])
                                           (constantly "closed"))
                        (expect (= (if (empty? reply-line) {"error" "closed"} {"id" 1 "value" 42})
                                   (deref waiting 1000 ::pending)))
                        (expect (empty? @(:pending peer)))
                        (expect (empty? (get-in @(:rpc-state peer) [:outbound :active])))
                        (expect (= (if (empty? reply-line) :closed :ok)
                                   (get-in @(:rpc-state peer)
                                           [:outbound :last-completed :status]))))
                      (finally (future-cancel call)))))
             (finally (.close ^java.io.BufferedReader (:reader peer))
                      (.shutdownNow ^java.util.concurrent.ExecutorService (:workers peer))))))))

(defn- expect-stalled-interrupt-timeout
  [blocked-op]
  (let [key
        (str (java.util.UUID/randomUUID))

        entered
        (promise)

        released
        (promise)

        exited
        (promise)

        peer
        {:pending (atom {})
         :rpc-state (atom {})
         :serving (atom (if blocked-op {} {"host-call" {:task (FutureTask. ^Runnable (fn []) nil)}}))
         :seq (AtomicLong. 0)}]

    (swap! @#'worker/workers assoc key {:peer peer})
    (try (with-redefs-fn {#'worker/alive? (fn [state]
                                            (= peer (:peer state)))
                          #'worker/INTERRUPT_REPLY_MS 100
                          #'worker-peer/send-line!
                          (fn [_ message]
                            (when (= blocked-op (get message "op"))
                              (deliver entered true)
                              (try @released (finally (deliver exited true))))
                            (when (= "interrupt" (get message "op"))
                              (deliver (get @(:pending peer) (get message "id")) {"value" true})))}
           (fn []
             (let [call (future (try (worker/interrupt! key "sandbox")
                                     (catch clojure.lang.ExceptionInfo e (ex-data e))))]
               (try (expect (true? (deref entered 1000 false)))
                    ;; A reply-only timeout cannot help while either socket write stalls.
                    (expect (= {:type :vis/python-worker-timeout :op "interrupt" :timeout-ms 100}
                               (deref call 1500 ::blocked)))
                    (expect (true? (deref exited 1000 false)))
                    (finally
                      ;; Release the pre-fix implementation too: failed tests must not leak tasks.
                      (deliver released true)
                      (deref call 1000 nil)
                      (future-cancel call))))))
         (finally (swap! @#'worker/workers dissoc key)))))

(defdescribe
  worker-interrupt-deadline-test
  (it "bounds a stalled interrupt request write" (expect-stalled-interrupt-timeout "interrupt"))
  (it "bounds a stalled host-call failure write after the interrupt reply"
      (expect-stalled-interrupt-timeout nil))
  (it "uses the observed peer on a platform thread and preserves bindings and errors"
      (let [key
            (str (java.util.UUID/randomUUID))

            peer
            {:serving (atom {})}

            failure
            (ex-info "control failed" {:type :vis/python-worker})

            observed
            (atom nil)]

        (swap! @#'worker/workers assoc key {:peer peer})
        (try (with-redefs-fn {#'worker/alive? (constantly true)
                              #'worker/live (fn [_]
                                              (throw (IllegalStateException.
                                                       "must not start a worker")))
                              #'worker-peer/request!
                              (fn [actual-peer message]
                                (reset! observed [actual-peer message *print-length*
                                                  (.isVirtual (Thread/currentThread))])
                                (throw failure))}
               (fn []
                 (binding [*print-length* 7]
                   (expect (identical? failure
                                       (try (worker/interrupt! key "sandbox")
                                            (catch clojure.lang.ExceptionInfo error error)))))
                 (expect (= [peer {"op" "interrupt" "session" "sandbox"} 7 false] @observed))))
             (finally (swap! @#'worker/workers dissoc key)))))
  (it
    "cancels control work when the cancellation caller is interrupted"
    (let [key
          (str (java.util.UUID/randomUUID))

          peer
          {:serving (atom {})}

          caller
          (promise)

          entered
          (promise)

          released
          (promise)

          exited
          (promise)]

      (swap! @#'worker/workers assoc key {:peer peer})
      (try
        (with-redefs-fn {#'worker/alive? (constantly true)
                         #'worker/INTERRUPT_REPLY_MS 10000
                         #'worker-peer/request! (fn [_ _]
                                                  (deliver entered true)
                                                  (try @released (finally (deliver exited true))))}
          (fn []
            (let [call (future (deliver caller (Thread/currentThread))
                               (try (worker/interrupt! key "sandbox")
                                    (catch InterruptedException _ ::interrupted)))]
              (try (expect (true? (deref entered 1000 false)))
                   (.interrupt ^Thread @caller)
                   (expect (= ::interrupted (deref call 1000 ::blocked)))
                   (expect (true? (deref exited 1000 false)))
                   (finally (deliver released true) (deref call 1000 nil) (future-cancel call))))))
        (finally (swap! @#'worker/workers dissoc key))))))

(defdescribe
  worker-control-plane-test
  (it "does not interrupt a worker with no active block"
      (with-worker-context (fn [session]
                             (expect (false? (env/interrupt-guest! session))))))
  (it "bounds an interrupt whose child never replies"
      (let [pending
            (atom {})

            peer
            {:pending pending :rpc-state (atom {}) :serving (atom {}) :seq (AtomicLong. 0)}]

        (swap! @#'worker/workers assoc "session" {:peer peer})
        (with-redefs-fn {#'worker/alive? (fn [state]
                                           (= peer (:peer state)))
                         #'worker-peer/send-line! (fn [_ _]
                                                    nil)}
          (fn []
            (let [call
                  (future (try (worker/interrupt! "session" "sandbox")
                               (catch clojure.lang.ExceptionInfo e (ex-data e))))

                  observed
                  (deref call 1500 ::blocked)]

              ;; Release the old, unbounded implementation so a failing run leaves
              ;; no parked future behind.
              (doseq [[_ waiting] @pending]
                (deliver waiting {"value" false}))
              (deref call 1000 nil)
              (swap! @#'worker/workers dissoc "session")
              (expect (= :vis/python-worker-timeout (:type observed))))))))
  (it
    "fails a host call in flight so an interrupted guest parked in it unwinds"
    (with-worker-context
      (fn [session]
        (let [dispatch
              (deref #'python-host/dispatch)

              entered
              (promise)

              released
              (promise)]

          (with-redefs-fn {#'python-host/dispatch
                           (fn [caller tool payload]
                             (if (= "slow" tool)
                               (do (deliver entered true) (deref released 30000 nil) "\"late\"")
                               (dispatch caller tool payload)))}
            (fn []
              (let [block (future
                            (env/run-python-block
                              session
                              "import vis_runtime\nprint(vis_runtime.host_call('slow', '{}'))"))]
                (try (expect (true? (deref entered 5000 false)))
                     (expect (true? (env/interrupt-guest! session)))
                     (let [answer (deref block 5000 ::parked)]
                       (expect (not= ::parked answer))
                       ;; The failed host call lets the guest run Python again,
                       ;; where the pending KeyboardInterrupt lands; either
                       ;; spelling is the block ending for the right reason.
                       (expect (re-find #"(?i)interrupt" (str answer))))
                     (expect (worker/worker-live? session))
                     ;; The same worker, its tools intact, serves the next block.
                     (let [next-block (future (env/run-python-block session "print('ok')"))]
                       (try (let [answer (deref next-block 5000 ::parked)]
                              (expect (= "ok\n" (:stdout answer))
  (pr-str answer (worker-peer/rpc-snapshot
                  (:peer (get @@#'worker/workers session))))))
                            (finally (future-cancel next-block))))
                     (finally (deliver released true))))))))))
  (it "refuses to restart a retired worker until its session is rebuilt"
      (with-worker-context (fn [session]
                             (expect (= "1\n" (:stdout (env/run-python-block session "print(1)"))))
                             (worker/retire-worker! session "test")
                             (expect (worker/retired? session))
                             (expect (false? (worker/worker-live? session)))
                             (let [answer (try (env/run-python-block session "print(2)")
                                               (catch clojure.lang.ExceptionInfo e (ex-data e)))]
                               (expect (re-find #"python-worker-retired" (str answer))))
                             (expect (false? (worker/worker-live? session)))
                             (worker/configure! session (constantly {}))
                             (expect (false? (worker/retired? session))))))
  (it "refuses an environment whose worker was retired"
      (expect (false? (env/context-enterable? {:python-context "retired-session"
                                               :python-context-retired-atom (atom true)}))))
  (it "keeps the worker when an interrupted thread writes to it (#465)"
      (with-worker-context
        (fn [session]
          (expect (= "1\n" (:stdout (env/run-python-block session "print(1)"))))
          (let [k
                (#'env/worker-of session)

                peer
                (:peer (get @@#'worker/workers k))

                sent
                @(future (.interrupt (Thread/currentThread))
                         (try (worker-peer/send-line!
                                peer
                                {"id" -1 "op" "eval" "session" session "code" "1"})
                              (.isInterrupted (Thread/currentThread))
                              (catch Throwable error (class error))))]

            (expect (true? sent))
            (expect (worker/worker-live? k))
            (expect (= "2\n" (:stdout (env/run-python-block session "print(2)"))))))))
  (it "refuses an environment whose extension worker exited (#465)"
      (with-worker-context
        (fn [session]
          (expect (= "1\n" (:stdout (env/run-python-block session "print(1)"))))
          (let [extension-key (worker/extension-worker-key (#'env/worker-of session))]
            (worker/start-worker! extension-key)
            (expect (true? (env/context-enterable? {:python-context session})))
            (let [^Process process (:process (get @@#'worker/workers extension-key))]
              (.destroyForcibly process)
              (.waitFor process))
            (expect (false? (env/context-enterable? {:python-context session})))))))
  (it "confines a session worker before its first interpreter operation"
      (with-worker-context
        (fn [session]
          (let [answer (env/run-python-block
                         session
                         "import os\nprint(os.environ.get('VIS_SEATBELT_ACTIVE', 'missing'))")]
            (expect (= "1\n" (:stdout answer)))))))
  (it "kills only a worker whose interrupt control plane failed"
      (let [retired
            (atom false)

            stopped
            (atom [])

            release-task
            (promise)

            exec-task
            (future @release-task)]

        (try (with-redefs-fn {#'env/interrupt-guest! (fn [_]
                                                       (throw (ex-info "worker unavailable" {})))
                              #'env/retire-python-context! (fn [session]
                                                             (swap! stopped conj session))}
               (fn []
                 (expect (false? ((deref #'direct-exec/interrupt-block!)
                                   "broken-session"
                                   exec-task
                                   {:python-context-retired-atom retired})))
                 (expect (true? @retired))
                 (expect (= ["broken-session"] @stopped))))
             (finally (deliver release-task true)))))
  (it "retires a worker that accepts an interrupt but never unwinds"
      (let [retired
            (atom false)

            stopped
            (promise)

            release-task
            (promise)

            exec-task
            (future @release-task)]

        (try (with-redefs-fn {#'direct-exec/INTERRUPT_UNWIND_MS 25
                              #'env/interrupt-guest! (fn [_]
                                                       true)
                              #'env/retire-python-context! (fn [session]
                                                             (deliver stopped session))}
               (fn []
                 (expect (true? ((deref #'direct-exec/interrupt-block!)
                                  "stuck-native-session"
                                  exec-task
                                  {:python-context-retired-atom retired})))
                 (expect (= "stuck-native-session" (deref stopped 1000 ::not-stopped)))
                 (expect (true? @retired))))
             (finally (deliver release-task true)))))
  (it "includes every worker process in the runtime RSS ownership set"
      (let [self (.pid (java.lang.ProcessHandle/current))]
        (with-redefs-fn {#'env/python-worker-pids (fn []
                                                    [self 424242 424242])}
          #(expect (= [self 424242] (vec ((deref #'loop-env/runtime-pids))))))))
  (it
    "kills the real session process when a native wait does not unwind"
    (let [marker
          (java.io.File/createTempFile "vis-native-wait-" ".ready")

          _
          (.delete marker)

          made
          (env/create-python-context {}
                                     (constantly [])
                                     {:worker? true
                                      :jail-enabled? false
                                      :enabled? false
                                      :allowed-domains []
                                      :denied-domains []
                                      :exclude-domains []}
                                     nil)

          session
          (:python-context made)

          ^Process process
          (:process (get @(var-get #'worker/workers) session))

          retired
          (atom false)

          ;; The notifier takes the gate only after the main thread releases it
          ;; to wait. A raw `_thread` lock acquire stays in C, because the
          ;; runtime slices threading's own waits so that they unwind.
          execution
          (future (env/run-python-block
                    session
                    (str "import threading, _thread\n"
                         "gate = threading.Lock()\n"
                         "waiter = _thread.allocate_lock()\nwaiter.acquire()\n"
                         "def notify_waiting():\n"
                         "    with gate:\n"
                         "        with open("
                         (pr-str (str marker))
                         ", 'w') as ready_file:\n"
                         "            ready_file.write('ready')\n" "gate.acquire()\n"
                         "threading.Thread(target=notify_waiting, daemon=True).start()\n"
                         "gate.release()\nwaiter.acquire(timeout=30)\n")))]

      (try (expect (loop [remaining 500]
                     (cond (.exists marker) true
                           (or (zero? remaining) (realized? execution)) false
                           :else (do (Thread/sleep 10) (recur (dec remaining))))))
           (expect (true? ((deref #'direct-exec/interrupt-block!)
                            session
                            execution
                            {:python-context-retired-atom retired})))
           (expect (true? (.waitFor process 10 java.util.concurrent.TimeUnit/SECONDS)))
           (expect (true? @retired))
           (expect (false? (worker/worker-live? session)))
           (expect (false? (.isAlive process)))
           (finally (try (env/dispose-python-context! session) (catch Throwable _ nil))
                    (.delete marker)))))
  ;; Vis session b7ff5cee: the slots of a gather outlived its interrupt, so the
  ;; block missed the unwind window and its session process was retired.
  (it
    "keeps the real session process when an interrupted gather unwinds"
    (let [marker
          (java.io.File/createTempFile "vis-gather-" ".ready")

          _
          (.delete marker)

          made
          (env/create-python-context {}
                                     (constantly [])
                                     {:worker? true
                                      :jail-enabled? false
                                      :enabled? false
                                      :allowed-domains []
                                      :denied-domains []
                                      :exclude-domains []}
                                     nil)

          session
          (:python-context made)

          ^Process process
          (:process (get @(var-get #'worker/workers) session))

          retired
          (atom false)

          execution
          (future (env/run-python-block
                    session
                    (str "import time\n"
                         "async def slot(n):\n"
                         "    if n == 0:\n"
                         "        with open("
                         (pr-str (str marker))
                         ", 'w') as ready_file:\n"
                         "            ready_file.write('ready')\n" "    time.sleep(5)\n"
                         "try:\n" "    await gather(*[slot(n) for n in range(4)])\n"
                         "except Exception as error:\n" "    print('swallowed', repr(error))\n")))]

      (try (expect (loop [remaining 500]
                     (cond (.exists marker) true
                           (or (zero? remaining) (realized? execution)) false
                           :else (do (Thread/sleep 10) (recur (dec remaining))))))
           (expect (true? ((deref #'direct-exec/interrupt-block!)
                            session
                            execution
                            {:python-context-retired-atom retired}
                            :await-unwind?
                            true)))
           (let [outcome (deref execution 5000 ::hung)]
             (expect (str/includes? (pr-str (:error outcome)) "KeyboardInterrupt") (pr-str outcome))
             (expect (not (str/includes? (str (:stdout outcome)) "swallowed"))))
           (expect (false? @retired))
           (expect (.isAlive process))
           (expect (= "2\n" (:stdout (env/run-python-block session "print(1 + 1)"))))
           (finally (try (env/dispose-python-context! session) (catch Throwable _ nil))
                    (.delete marker)))))
  (it "reclaims a condemned environment's worker before detaching it"
      (let [retired
            (atom false)

            stopped
            (atom [])

            key
            (random-uuid)

            entry
            {:environment {:python-context "abandoned-session"
                           :python-context-retired-atom retired}}]

        (with-redefs-fn {#'loop-env/cache (atom {key entry})
                         #'env/retire-python-context! (fn [session]
                                                        (swap! stopped conj session))}
          (fn []
            (expect (true? ((deref #'loop-env/detach-entry!) key entry)))
            (expect (true? @retired))
            (expect (= ["abandoned-session"] @stopped))))))
  (it "keeps a healthy worker when interrupt lost a completion race"
      (let [retired
            (atom false)

            stopped
            (atom [])

            release-task
            (promise)

            exec-task
            (future @release-task)]

        (try (with-redefs-fn {#'env/interrupt-guest! (fn [_]
                                                       false)
                              #'env/retire-python-context! (fn [session]
                                                             (swap! stopped conj session))}
               (fn []
                 (expect (false? ((deref #'direct-exec/interrupt-block!)
                                   "healthy-session"
                                   exec-task
                                   {:python-context-retired-atom retired})))
                 (expect (false? @retired))
                 (expect (empty? @stopped))))
             (finally (deliver release-task true))))))

;; Regression: a worker rejecting its arguments exited immediately, but startup
;; still waited sixty seconds for a connection that could never arrive.
(defdescribe
  worker-startup-exit-test
  (it "reports an exited worker without waiting for the connection deadline"
      (let [^java.util.List command
            ["sh" "-c" "exit 2"]

            process
            (.start (ProcessBuilder. command))]

        (.waitFor process)
        (with-redefs-fn {#'com.blockether.vis.internal.python.runtime/ensure-library! (constantly
                                                                                        nil)
                         #'com.blockether.vis.internal.python.worker/child-argv (constantly
                                                                                  ["unused"])
                         #'com.blockether.vis.internal.sandbox.jail/spawn! (fn [& _]
                                                                             process)}
          (fn []
            (let [task (future (try (#'com.blockether.vis.internal.python.worker/start!
                                     worker/shared-key)
                                    (catch clojure.lang.ExceptionInfo e (ex-data e))))]
              (try (let [result (deref task 2000 ::timeout)]
                     (expect (not= ::timeout result))
                     (expect (= :vis/python-worker (:type result))))
                   (finally (future-cancel task))))))))
  (it "waits for the connection when the wall clock jumps during a host sleep"
      ;; Issue #476: a wall-clock jump must not use up a worker's start limit.
      (let [first-check (promise)
            next-check (promise)
            jumped (promise)
            offset (atom 0)
            process (proxy [Process] []
                      (isAlive []
                        (if (realized? first-check)
                          (deliver next-check true)
                          (do (deliver first-check true) (deref jumped 5000 nil)))
                        true))]
        (with-open [server (doto (java.nio.channels.ServerSocketChannel/open)
                             (.bind (java.net.InetSocketAddress. "127.0.0.1" 0)))]
          (with-redefs [com.blockether.vis.internal.util/now-ms (fn ^long []
                                                                  (+ (System/currentTimeMillis)
                                                                     (long @offset)))]
            (let [task (future (#'com.blockether.vis.internal.python.worker/await-worker-connection
                                server
                                process))]
              (try
                (expect (true? (deref first-check 5000 nil)))
                (reset! offset 7200000)
                (deliver jumped true)
                (expect (true? (deref next-check 5000 nil)))
                (with-open [_client (java.nio.channels.SocketChannel/open (.getLocalAddress server))]
                  (let [accepted (deref task 5000 ::timeout)]
                    (expect (instance? java.nio.channels.SocketChannel accepted))
                    (when (instance? java.nio.channels.SocketChannel accepted)
                      (.close ^java.nio.channels.SocketChannel accepted))))
                (finally (deliver jumped true) (future-cancel task)))))))))

;; Report 2026-11-17: a spawn that did not return kept the lock of its worker,
;; and each turn of the session waited for that worker without a limit.
(defdescribe worker-startup-limit-test
             (it
               "gives up on a spawn that does not return and stops the process that arrives late"
               (let [release
                     (java.util.concurrent.CountDownLatch. 1)

                     ^java.util.List command
                     ["sh" "-c" "sleep 30"]

                     process
                     (.start (ProcessBuilder. command))]

                 (try
                   (with-redefs-fn
                     {#'com.blockether.vis.internal.python.runtime/ensure-library! (constantly nil)
                      #'com.blockether.vis.internal.python.worker/child-argv (constantly ["unused"])
                      #'com.blockether.vis.internal.python.worker/START_LIMIT_MS 200
                      #'com.blockether.vis.internal.sandbox.jail/spawn! (fn [& _]
                                                                          (.await release)
                                                                          process)}
                     (fn []
                       (let [task (future (try (#'com.blockether.vis.internal.python.worker/start!
                                                worker/shared-key)
                                               (catch clojure.lang.ExceptionInfo e (ex-data e))))]
                         (try (let [result (deref task 3000 ::timeout)]
                                (expect (= :vis/python-worker (:type result)))
                                (.countDown release)
                                (expect (.waitFor process 3 java.util.concurrent.TimeUnit/SECONDS)))
                              (finally (future-cancel task))))))
                   (finally (.countDown release) (.destroyForcibly process)))))
             ;; CI run 44248341950: on Linux a confined child dies with the thread that
             ;; started it, and the thread of the spawn ended when the spawn returned.
             (it "keeps the thread of a spawn alive after the spawn returns"
                 (let [^java.util.List command
                       ["sh" "-c" "sleep 30"]

                       process
                       (.start (ProcessBuilder. command))

                       thread
                       (promise)]

                   (try (#'com.blockether.vis.internal.python.worker/spawn-within!
                         (fn []
                           (deliver thread (Thread/currentThread))
                           process)
                         (+ (System/nanoTime) 5000000000))
                        (.join ^Thread @thread 500)
                        (expect (.isAlive ^Thread @thread))
                        (finally (.destroyForcibly process))))))

;; Report 2026-11-17: a caller takes the spare out of the registry before it waits
;; for it. A caller that left the wait kept that worker running with no owner.
(defdescribe
  spare-wait-test
  (let [waits (fn [limit-ms leave!]
                (let [release (promise)
                      stopped (promise)
                      state {:process :fake}
                      spare (future @release state)
                      key (worker/extension-worker-key (str (java.util.UUID/randomUUID)))]

                  (with-redefs-fn {#'worker/START_LIMIT_MS limit-ms
                                   #'worker/spare-warmup (atom "pass\n")
                                   #'worker/spares (atom {(:packages key) spare})
                                   #'worker/spare-dirs (atom #{})
                                   #'worker/stop-state! (fn [s]
                                                          (deliver stopped s))}
                    (fn []
                      (let [taken (promise)
                            waiter (doto (Thread. ^Runnable
                                                  #(deliver taken
                                                            (try (#'worker/take-spare! key)
                                                                 (catch InterruptedException _
                                                                   :interrupted))))
                                     (.setDaemon true)
                                     (.start))]

                        (leave! waiter)
                        (let [answer (deref taken 3000 :waiting)]
                          (deliver release true)
                          {:answer answer
                           :stopped? (= state (deref stopped 3000 :not-stopped))}))))))]
    (it "stops a spare whose caller was interrupted in the wait"
        (expect (= {:answer :interrupted :stopped? true}
                   (waits 60000
                          (fn [^Thread waiter]
                            (Thread/sleep 100)
                            (.interrupt waiter))))))
    (it "leaves a spare that is not ready in the start limit, and stops it"
        (expect (= {:answer nil :stopped? true}
                   (waits 100
                          (fn [_])))))))

;; A blocked startup held the process-wide monitor before the first provider call,
;; stalling unrelated sessions in :engine-start and ignoring their cancellation.
(defdescribe
  worker-startup-isolation-test
  (it
    "keeps ready and new workers independent while same-key waiters can cancel"
    (let [entered
          (promise)

          release
          (promise)

          threads
          (atom [])

          starts
          (atom {})

          state
          {:peer {:host-sessions (atom #{})}
           :process (proxy [Process] []
                      (onExit [] (java.util.concurrent.CompletableFuture.)))}

          call
          (fn [k]
            (let [result
                  (promise)

                  thread
                  (Thread. ^Runnable
                           (fn []
                             (try (deliver result (worker/exec! k k "pass"))
                                  (catch InterruptedException _ (deliver result ::interrupted))
                                  (catch Throwable error (deliver result error))))
                           "worker-startup-test")]

              (.setDaemon thread true)
              (swap! threads conj thread)
              (.start thread)
              [thread result]))]

      (with-redefs-fn {#'worker/workers (atom {"ready" state})
                       #'worker/retired-workers (atom {})
                       #'worker/worker-locks (atom {})
                       #'worker/alive? boolean
                       #'worker/start! (fn [k]
                                         (swap! starts update k (fnil inc 0))
                                         (when (= "blocked" k) (deliver entered true) @release)
                                         state)
                       #'worker-peer/request! (fn [& _]
                                                ::ok)}
        (fn []
          (try (let [[_ started] (call "blocked")]
                 (expect (= true (deref entered 2000 ::timeout)))
                 (let [[_ ready] (call "ready")
                       [_ cold] (call "cold")
                       [^Thread waiter waiting] (call "blocked")
                       [^Thread follower following] (call "blocked")
                       ^java.util.concurrent.locks.ReentrantLock gate
                       (:lock (get @(var-get #'worker/worker-locks) "blocked"))]

                   (expect (= ::ok (deref ready 1000 ::timeout)))
                   (expect (= ::ok (deref cold 1000 ::timeout)))
                   (expect (loop [remaining 200]
                             (cond (and (.hasQueuedThread gate waiter)
                                        (.hasQueuedThread gate follower))
                                   true
                                   (zero? remaining) false
                                   :else (do (Thread/sleep 5) (recur (dec remaining))))))
                   (.interrupt waiter)
                   (expect (= ::interrupted (deref waiting 1000 ::timeout)))
                   (expect (not (realized? started)))
                   (expect (not (realized? following)))
                   (deliver release true)
                   (expect (= ::ok (deref started 1000 ::timeout)))
                   (expect (= ::ok (deref following 1000 ::timeout)))
                   (expect (= {"blocked" 1 "cold" 1} @starts))))
               (finally (deliver release true)
                        (doseq [^Thread thread @threads]
                          (.join thread 2000)
                          (expect (not (.isAlive thread))))))
          (expect (empty? @(var-get #'worker/worker-locks))))))))

(defdescribe
  worker-lifecycle-lock-test
  (it "releases the per-key lock after a startup failure"
      (with-redefs-fn {#'worker/workers (atom {})
                       #'worker/retired-workers (atom {})
                       #'worker/worker-locks (atom {})
                       #'worker/start! (fn [_]
                                         (throw (ex-info "Startup failed" {:type ::failed})))}
        (fn []
          (expect (= ::failed
                     (try (worker/exec! "failed" "failed" "pass")
                          (catch clojure.lang.ExceptionInfo error (:type (ex-data error))))))
          (expect (empty? @(var-get #'worker/workers)))
          (expect (empty? @(var-get #'worker/worker-locks))))))
  (it "still stops a live worker when teardown's thread was interrupted"
      (with-worker-context
        (fn [session]
          (let [result
                (promise)

                thread
                (Thread. ^Runnable
                         (fn []
                           (.interrupt (Thread/currentThread))
                           (try (worker/stop-worker! session)
                                (deliver result ::stopped)
                                (catch Throwable error (deliver result error))
                                (finally (Thread/interrupted))))
                         "worker-stop-test")]

            (.setDaemon thread true)
            (.start thread)
            (try (expect (= ::stopped (deref result 2000 ::timeout)))
                 (expect (not (worker/worker-live? session)))
                 (expect (not (contains? @(var-get #'worker/worker-locks) session)))
                 (finally (.join thread 2000) (expect (not (.isAlive thread))))))))))

(defdescribe
  worker-rpc-evidence-test
  (it
    "records both sides of a live host callback without code, arguments or results"
    (with-worker-context
      (fn [session]
        (let [peer
              (:peer (get @@#'worker/workers session))

              dispatch
              python-host/dispatch

              entered
              (promise)

              release
              (promise)]

          (with-redefs [python-host/dispatch (fn [& args]
                                               (deliver entered true)
                                               @release
                                               (apply dispatch args))]
            (let [call (future (env/run-python-block
                                 session
                                 "print(await worker_echo('rpc-payload-fixture'))"))]
              (try (expect (true? (deref entered 2000 false)))
                   (let [snapshot (worker-peer/rpc-snapshot peer)]
                     (expect (= "run_block" (:op (first (get-in snapshot [:outbound :active])))))
                     (expect (= "host" (:op (first (get-in snapshot [:inbound :active])))))
                     (expect (seq (:stack (first (get-in snapshot [:inbound :active])))))
                     (expect (not (str/includes? (pr-str snapshot) "rpc-payload-fixture"))))
                   (deliver release true)
                   (expect (= "rpc-payload-fixture\n" (:stdout (deref call 2000 {}))))
                   (let [snapshot (worker-peer/rpc-snapshot peer)]
                     (expect (empty? (get-in snapshot [:outbound :active])))
                     (expect (not (str/includes? (pr-str snapshot) "rpc-payload-fixture"))))
                   (finally (deliver release true) (future-cancel call)))))))))
  (it "keeps only the last completion and caps active snapshots"
      (let [peer {:rpc-state (atom {})}]
        (dotimes [id 100]
          (#'worker-peer/begin-rpc! peer :outbound {"id" id "op" "eval" "code" "private"}))
        (let [snapshot (worker-peer/rpc-snapshot peer)]
          (expect (= 100 (get-in snapshot [:outbound :active-count])))
          (expect (= 64 (count (get-in snapshot [:outbound :active]))))
          (expect (not (str/includes? (pr-str snapshot) "private"))))
        (dotimes [id 100]
          (#'worker-peer/finish-rpc! peer :outbound id :ok))
        (let [snapshot (worker-peer/rpc-snapshot peer)]
          (expect (zero? (get-in snapshot [:outbound :active-count])))
          (expect (= 99 (get-in snapshot [:outbound :last-completed :id])))
          (expect (not (contains? (get-in snapshot [:outbound :last-completed]) :thread)))))))

(defdescribe worker-failed-block-test
  (around-each [run]
    ;; Test how a block failure settles, not how worker RSS triggers replacement.
    (binding [lifecycle/*rss-limit-bytes* 0]
      (run)))
  (it "keeps previous Tasks across a discarded block and cancels that block's Tasks"
      (let [sid (str (random-uuid))
            gates {"kept" (promise) "cancel" (promise) "discard" (promise)}
            payload "job = task_watch('discard')\nraise ValueError('discard this block')"
            py-run-block @#'env/py-run-block
            make (fn [] (delay
                          (let [{context :python-context :as sandbox} (make-worker-context sid)]
                            (try
                              (env/set-python-bindings!
                                context [{:sym 'task-watch :task? true
                                          :val (fn [id]
                                                 (let [gate (get gates id)]
                                                   (task/install-interrupt!
                                                     (fn [reason]
                                                       (deliver gate reason)
                                                       (when (= id "cancel")
                                                         (deliver (get gates "kept") "ready"))))
                                                   (deref gate 30000 ::timeout)))}])
                              (direct-checkpoint/restore-session-defs! context sid)
                              sandbox
                              (catch Throwable t
                                (env/dispose-python-context! context)
                                (throw t))))))
            environment {:session-id sid
                         :python-sandbox (atom (make))
                         :python-sandbox-factory make
                         :python-context-retired-atom (atom false)}]
        (try
          (let [first-block (direct-exec/execute-code environment
                              "keep = task_watch('kept')\ncancel = task_watch('cancel')")
                old (env/python-context environment)]
            (expect (some? (get-in first-block [:snapshot :revision])) (pr-str first-block))
            (let [failed (with-redefs-fn {#'env/py-run-block
                                         (fn [context code]
                                           (let [reply (py-run-block context code)]
                                             ;; A confirmed Python exception keeps partial state.
                                             ;; Discard this block because its reply cannot be read.
                                             (if (= code payload) "{}" reply)))}
                           #(direct-exec/execute-code environment payload))]
              (expect (str/includes? (get-in failed [:error :message]) "did not return a block result"))
              (expect (= :refused (get-in failed [:snapshot :status])))
              (expect (not (worker/worker-live? old))))
            (let [next-block (direct-exec/execute-code environment
                               "import asyncio
assert asyncio.all_tasks() == {keep, cancel}
assert not keep.done() and not cancel.done()
assert cancel.cancel()
print(await keep)")]
              (expect (= "ready\n" (:stdout next-block)) (pr-str next-block)))
            (expect (= :cancel (deref (get gates "cancel") 5000 nil)))
            (expect (= :interrupt (deref (get gates "discard") 5000 nil))))
          (finally
            (run! #(deliver % "ready") (vals gates))
            (env/dispose-sandbox! environment)
            (task/sweep! sid :session-close)
            (checkpoint/delete-session-state! sid)))))
  (it "does not restore a saved Task reference to a fork's Task with the same ID"
      (let [source (str (random-uuid))
            fork (str (random-uuid))
            source-context (:python-context (make-worker-context source))
            fork-context (:python-context (make-worker-context fork))
            finish (promise)]
        (try
          (env/set-python-bindings!
            source-context [{:sym 'task-watch :task? true :val (fn [] (deref finish 30000 nil))}])
          (env/set-python-bindings!
            fork-context [{:sym 'task-watch :task? true :val (fn [] (deref finish 30000 nil))}])
          (expect (= "1\n" (:stdout (env/run-python-block source-context
                                        "original = task_watch()\nprint(original.get_name().startswith('t1 ') * 1)"))))
          (expect (= "1\n" (:stdout (env/run-python-block fork-context
                                        "unrelated = task_watch()\nprint(unrelated.get_name().startswith('t1 ') * 1)"))))
          (expect (= :committed (:status (direct-checkpoint/checkpoint-session-turn! source-context source nil))))
          (expect (env/fork-session-defs! source fork [] true))
          (direct-checkpoint/restore-session-defs! fork-context fork)
          (let [result (env/run-python-block fork-context
                         "assert original.done() and not unrelated.done()
assert not original.cancel()
assert not unrelated.cancelling()
try:
    await original
except LookupError as error:
    print(error)")]
            (expect (= "This Task no longer belongs to the session\n" (:stdout result)) (pr-str result)))
          (finally
            (deliver finish true)
            (env/dispose-python-context! source-context)
            (env/dispose-python-context! fork-context)
            (doseq [sid [source fork]]
              (task/sweep! sid :session-close)
              (checkpoint/delete-session-state! sid))))))
  (it "keeps the worker, globals, and Tasks after a Python exception"
      (with-worker-context
        (fn [session]
          (let [slot (delay {:python-context session})
                finish (promise)
                environment {:session-id session
                             :python-sandbox (atom slot)
                             :python-sandbox-factory (constantly (delay :replacement))
                             :python-context-retired-atom (atom false)}]
            (env/set-python-bindings! session [{:sym 'task-watch :task? true :val (fn [] @finish)}])
            (try
              (let [value (direct-exec/execute-code environment
                                                    "kept_value = 42\njob = task_watch()\nraise ValueError('Expected test error')")]
                (expect (str/includes? (get-in value [:error :message]) "Expected test error"))
                (expect (worker/worker-live? session))
                (expect (identical? slot @(:python-sandbox environment)))
                (expect (= :partial (get-in value [:snapshot :status])))
                (expect (some? (get-in value [:snapshot :revision])))
                (deliver finish 7)
                (expect (= "42 7\n" (:stdout (direct-exec/execute-code environment "print(kept_value, await job)")))))
              (finally (deliver finish 7)))))))
  (it "reports a discarded block without capturing hang evidence when the host fails"
      (with-worker-context
        (fn [session]
          (let [state (get @@#'worker/workers session)
                log-dir (.getParentFile ^java.io.File (:log state))
                replacement (delay :replacement)
                environment {:session-id session
                             :python-sandbox (atom (delay {:python-context session}))
                             :python-sandbox-factory (constantly replacement)
                             :python-context-retired-atom (atom false)}
                {:keys [value signals]}
                (tel/with-signals
                  (with-redefs [env/run-python-block (fn [& _]
                                                      (throw (ex-info "Expected host error" {})))]
                    (direct-exec/execute-code environment "pass")))
                stops (filter #(= ::env/sandbox-stopped (:id %)) signals)]
            (expect (str/includes? (get-in value [:error :message]) "Expected host error"))
            (expect (= :refused (get-in value [:snapshot :status])))
            (expect (not (worker/worker-live? session)))
            (expect (identical? replacement @(:python-sandbox environment)))
            (expect (= {:stops ["the gateway stopped its Python process to discard the changes from an unsuccessful block"]
                        :hang-report? false
                        :python-stacks? false}
                       {:stops (mapv #(get-in % [:data :detail]) stops)
                        :hang-report? (.exists (io/file log-dir "hang.json"))
                        :python-stacks? (pos? (.length (io/file log-dir "python-stacks.log")))})))))))

(defdescribe
  worker-hang-evidence-test
  (it
    "writes private local evidence before stopping, and nothing for a healthy probe"
    (with-worker-context
      (fn [session]
        (let [state
              (get @@#'worker/workers session)

              file
              (io/file (.getParentFile ^java.io.File (:log state)) "hang.json")

              python-file
              (io/file (.getParentFile ^java.io.File (:log state)) "python-stacks.log")

              stop
              worker/stop-worker!]

          (expect (worker/workers-ready? [[session session]]))
          (expect (not (.exists file)))
          (expect (zero? (.length python-file)))
          (with-redefs [worker/stop-worker! (fn [key]
                                              (expect (.isAlive ^Process (:process state)))
                                              (expect (.isFile file))
                                              (expect (pos? (.length python-file)))
                                              (stop key))]
            (worker/retire-worker! session "diagnostic fixture"))
          (let [report (json/read-json (slurp file))]
            (expect (= session (get report "worker")))
            (expect (= "eval" (get-in report ["rpc" "outbound" "last_completed" "op"])))
            (expect (seq (get report "jvm_threads")))
            (expect (= {"status" "written" "path" (.getAbsolutePath python-file)}
                       (get report "python_stacks")))
            (expect (= (java.nio.file.attribute.PosixFilePermissions/fromString "rw-------")
                       (java.nio.file.Files/getPosixFilePermissions
                         (.toPath python-file)
                         (make-array java.nio.file.LinkOption 0))))
            (expect (= (java.nio.file.attribute.PosixFilePermissions/fromString "rw-------")
                       (java.nio.file.Files/getPosixFilePermissions
                         (.toPath file)
                         (make-array java.nio.file.LinkOption 0)))))
          (let [before (slurp file)]
            (worker/retire-worker! session "already retired")
            (expect (= before (slurp file))))))))
  (it "still retires after a failed capture without logging exception payloads"
      (with-worker-context
        (fn [session]
          (let [{:keys [signals]} (tel/with-signals
                                    (with-redefs-fn {#'worker/write-hang-diagnostic!
                                                     (fn [& _]
                                                       (throw (java.io.IOException.
                                                                "private-error-fixture")))}
                                      #(worker/retire-worker! session "capture failure")))]
            (expect (not (worker/worker-live? session)))
            (expect (= [:failed]
                       (mapv #(get-in % [:data :status])
                             (filter #(= ::worker/hang-diagnostic (:id %)) signals))))
            (expect (not (str/includes? (pr-str signals) "private-error-fixture")))))))
  (it "bounds slow collection, cancels its helper and then retires"
      (with-worker-context
        (fn [session]
          (let [entered
                (promise)

                exited
                (promise)

                release
                (promise)

                started
                (System/nanoTime)]

            (try (with-redefs-fn {#'worker/HANG_DIAGNOSTIC_MS 50
                                  #'worker/write-hang-diagnostic!
                                  (fn [& _]
                                    (deliver entered true)
                                    (try @release (finally (deliver exited true))))}
                   #(worker/retire-worker! session "slow capture"))
                 ;; The helper waits for `release` without the cancel, so a loaded runner
                 ;; gets 5 s and a retire that waits still fails.
                 (expect (true? (deref entered 5000 false)))
                 (expect (true? (deref exited 5000 false)))
                 (expect (< (- (System/nanoTime) started) 5000000000))
                 (expect (not (worker/worker-live? session)))
                 (finally (deliver release true))))))))

(defdescribe
  worker-stack-control-test
  (it "keeps only known statuses, never a control reply or exception payload"
      (doseq [status ["ready" "written" "unavailable" "busy" "failed"]]
        (with-redefs [worker-peer/request! (fn [_ _]
                                             {"status" status "detail" "private-control-fixture"})]
          (expect (= {:status (keyword status)}
                     (#'worker/stack-control! {} {"op" "dump_stacks"})))))
      (with-redefs [worker-peer/request! (fn [_ _]
                                           {"status" "private-control-fixture"})]
        (expect (= {:status :failed :reason :invalid-reply}
                   (#'worker/stack-control! {} {"op" "dump_stacks"})))))
  (it "bounds the whole exchange even when its socket write stalls"
      (let [entered
            (promise)

            exited
            (promise)

            release
            (promise)

            peer
            {:pending (atom {}) :rpc-state (atom {}) :seq (AtomicLong. 0)}]

        (try (with-redefs-fn {#'worker/STACK_CONTROL_MS 50
                              #'worker-peer/send-line!
                              (fn [_ _]
                                (deliver entered (not (.isVirtual (Thread/currentThread))))
                                (try @release (finally (deliver exited true))))}
               #(expect (= {:status :timed-out}
                           (#'worker/stack-control! peer {"op" "dump_stacks"}))))
             (expect (true? (deref entered 1000 false)))
             (expect (true? (deref exited 1000 false)))
             (finally (deliver release true)))))
  (it "does not request a dump without this worker's successful setup"
      (with-redefs [worker-peer/request! (fn [& _]
                                           (throw (AssertionError. "unexpected dump request")))]
        (doseq [status [:failed :unavailable :timed-out]]
          (expect (= {:status status}
                     (#'worker/python-stack-diagnostic! {:python-stacks {:status status}}))))))
  (it "preserves RPC and JVM evidence and retires after a failed or stalled Python dump"
      (doseq [mode [:failed :timed-out]]
        (with-worker-context
          (fn [session]
            (let [state (get @@#'worker/workers session)
                  file (io/file (.getParentFile ^java.io.File (:log state)) "hang.json")
                  release (promise)]

              (expect (= "True" (worker/eval-str session session "True")))
              (swap! @#'worker/workers assoc-in [session :python-stacks] {:status :ready})
              ;; A loaded runner can need more than the 500 ms budget to write the report.
              (try (with-redefs-fn {#'worker/STACK_CONTROL_MS 50
                                    #'worker/HANG_DIAGNOSTIC_MS 30000
                                    #'worker-peer/request!
                                    (fn [_ message]
                                      (expect (= "dump_stacks" (get message "op")))
                                      (if (= :failed mode)
                                        (throw (java.io.IOException. "private-control-fixture"))
                                        @release))}
                     #(worker/retire-worker! session "stack control fixture"))
                   (expect (not (worker/worker-live? session)))
                   (let [report (json/read-json (slurp file))]
                     (expect (= (name mode) (get-in report ["python_stacks" "status"])))
                     (expect (seq (get report "jvm_threads")))
                     (expect (= "eval" (get-in report ["rpc" "outbound" "last_completed" "op"])))
                     (expect (not (str/includes? (pr-str report) "private-control-fixture"))))
                   (finally (deliver release true)))))))))

(defdescribe
  spare-worker-test
  ;; Issue #407: a gateway keeps one warm trusted worker ready for the next context.
  (it "gives the warm spare to the next trusted worker and starts a new spare"
      (with-worker-context
        (fn [session]
          (let [key
                (worker/extension-worker-key session)

                caller
                (str session "-extension")

                spares
                @#'worker/spares]

            ;; Another test can leave spares with another warm-up in this JVM.
            (worker/keep-spares! nil nil)
            (try (worker/keep-spares! "import json\njson.__vis_spare_warm__ = True\n" [nil])
                 (let [spare @(get @spares (:packages key))]
                   (worker/trust! key caller true)
                   (worker/install-runtime! key caller)
                   (expect (identical? (:process spare) (:process (get @@#'worker/workers key))))
                   (expect
                     (= "True"
                        (str (worker/eval-str
                               key
                               caller
                               "str(getattr(__import__('json'), '__vis_spare_warm__', False))"))))
                   (expect (some? (get @spares (:packages key))))
                   (expect (not (identical? spare @(get @spares (:packages key))))))
                 (finally (worker/keep-spares! nil nil) (worker/stop-worker! key))))))))

(defdescribe retain-spares-test
             ;; Report 2026-11-02: after vis-spel moved from 0.1.21 to 0.1.25, the gateway kept a
             ;; warm worker for the 0.1.21 packages until its restart.
             (it "stops the spare of a package directory that the loaded extensions left"
                 (let [tmp
                       (java.nio.file.Files/createTempDirectory
                         "retain-spares"
                         (make-array java.nio.file.attribute.FileAttribute 0))

                       old-dir
                       (.getCanonicalPath (doto (io/file (str tmp) "old") .mkdirs))

                       new-dir
                       (.getCanonicalPath (doto (io/file (str tmp) "new") .mkdirs))

                       spares
                       @#'worker/spares

                       key
                       (worker/extension-worker-key (str (java.util.UUID/randomUUID)) old-dir)]

                   (worker/keep-spares! nil nil)
                   (try (worker/keep-spares! "pass\n" [old-dir])
                        (let [^Process old-spare (:process @(get @spares old-dir))]
                          (worker/retain-spares! [new-dir])
                          (expect (= #{new-dir} (set (keys @spares))))
                          (expect (.waitFor old-spare 10 java.util.concurrent.TimeUnit/SECONDS))
                          ;; A late request for the old directory starts no new spare for it.
                          (worker/start-worker! key)
                          (expect (= #{new-dir} (set (keys @spares)))))
                        (finally (worker/keep-spares! nil nil) (worker/stop-worker! key))))))

(defdescribe
  prestart-worker-test
  ;; Regression, v0.4.8 release run 41321545703: the native gateway loaded extensions
  ;; in the prestarted shared worker while its warm-up still ran, and the loads failed.
  (it
    "publishes a prestarted worker only after its warm-up"
    (with-worker-context
      (fn [session]
        (let [key
              (worker/extension-worker-key session)

              caller
              (str session "-extension")

              start
              (System/nanoTime)

              _
              (worker/keep-spares! nil nil)

              prestart
              (future (worker/prestart-worker!
                        key
                        "import json, time\ntime.sleep(0.3)\njson.__vis_prestart_warm__ = True\n"))]

          (try (loop [n 0]
                 (when (and (< n 1000) (not (worker/worker-live? key)))
                   (Thread/sleep 10)
                   (recur (inc n))))
               (expect (<= 300 (quot (- (System/nanoTime) start) 1000000)))
               @prestart
               (worker/trust! key caller true)
               (worker/install-runtime! key caller)
               (expect (= "True"
                          (str
                            (worker/eval-str
                              key
                              caller
                              "str(getattr(__import__('json'), '__vis_prestart_warm__', False))"))))
               (finally (worker/stop-worker! key))))))))

(defdescribe
  stop-all-workers-test
  ;; Regression: a gateway stop left the children of a trusted extension worker
  ;; running. The worker exited on EOF alone, so nothing killed its process group.
  (it
    "kills every process that a worker started, every spare, and installs the exit hook"
    (let [key
          (worker/extension-worker-key (str (java.util.UUID/randomUUID)))

          alive?
          (fn [pid]
            (.orElse (.map (java.lang.ProcessHandle/of (long pid))
                           (reify
                             java.util.function.Function
                               (apply [_ handle] (.isAlive ^java.lang.ProcessHandle handle))))
                     false))

          gone?
          (fn [pids]
            (loop [attempt 0]
              (cond (not-any? alive? pids) true
                    (< attempt 500) (do (Thread/sleep 10) (recur (inc attempt)))
                    :else false)))]

      (worker/keep-spares! nil nil)
      (try (worker/exec! key
                         com.blockether.vis-python-runtime/default-session
                         (str "import subprocess\n"
                              "__vis_child__ = subprocess.Popen(['sleep', '600'])\n"
                              "__vis_detached__ = subprocess.Popen(['sleep', '601'],"
                              " start_new_session=True)\n"))
           (worker/keep-spares! "pass\n" [nil])
           (let [^Process process
                 (:process (get @@#'worker/workers key))

                 children
                 (with-open [stream (.descendants (.toHandle process))]
                   (mapv #(.pid ^java.lang.ProcessHandle %) (iterator-seq (.iterator stream))))

                 ^Process spare
                 (:process @(get @@#'worker/spares nil))]

             ;; Both children, also the one outside the worker's process group.
             (expect (<= 2 (count children)))
             (expect (realized? @#'worker/stop-on-exit))
             (worker/stop!)
             (expect (gone? (into [(.pid process) (.pid spare)] children)))
             (expect (empty? @@#'worker/spares))
             (expect (not (contains? @@#'worker/workers key)))
             ;; A second stop finds nothing and still ends cleanly.
             (expect (nil? (worker/stop!))))
           (finally (worker/keep-spares! nil nil) (worker/stop-worker! key))))))

(defdescribe stop-after-shutdown-agents-test
             ;; Regression: `vis-agent extension sync` exited 0, but its exit hook printed a
             ;; RejectedExecutionException. CLI commands call `shutdown-agents` before exit.
             (it "stops every worker when the future pool is already shut down"
                 (let [key
                       (worker/extension-worker-key (str (java.util.UUID/randomUUID)))

                       solo
                       clojure.lang.Agent/soloExecutor

                       closed
                       (doto (java.util.concurrent.Executors/newSingleThreadExecutor) (.shutdown))]

                   (try
                     (worker/exec! key com.blockether.vis-python-runtime/default-session "pass\n")
                     (let [^Process process (:process (get @@#'worker/workers key))]
                       (set-agent-send-off-executor! closed)
                       (expect (nil? (worker/stop!)))
                       (set-agent-send-off-executor! solo)
                       (expect (.waitFor process 5 java.util.concurrent.TimeUnit/SECONDS))
                       (expect (not (contains? @@#'worker/workers key))))
                     (finally (set-agent-send-off-executor! solo) (worker/stop-worker! key))))))

(defdescribe sleeping-worker-test
             ;; Regression: an idle sandbox stop killed the processes that its Python started.
             ;; A sleeping worker keeps them; only `stop!` ends them.
             (it
               "keeps the children of a sleeping worker until the worker stop"
               (let [key
                     (worker/extension-worker-key (str (java.util.UUID/randomUUID)))

                     alive?
                     (fn [^java.lang.ProcessHandle handle]
                       (.isAlive handle))

                     gone?
                     (fn [handles]
                       (loop [attempt 0]
                         (cond (not-any? alive? handles) true
                               (< attempt 500) (do (Thread/sleep 10) (recur (inc attempt)))
                               :else false)))]

                 (try (worker/exec!
                        key
                        com.blockether.vis-python-runtime/default-session
                        "import subprocess\n__vis_child__ = subprocess.Popen(['sleep', '600'])\n")
                      (let [^Process process
                            (:process (get @@#'worker/workers key))

                            handle
                            (.toHandle process)

                            children
                            (with-open [stream (.descendants handle)]
                              (vec (iterator-seq (.iterator stream))))]

                        (expect (= 1 (count children)))
                        (binding [worker/*keep-children?* true]
                          (worker/stop-worker! key))
                        (expect (gone? [handle]))
                        (Thread/sleep 300)
                        (expect (every? alive? children))
                        (expect (every? (set @@#'worker/kept-children) children))
                        (worker/stop!)
                        (expect (gone? children))
                        (expect (empty? @@#'worker/kept-children)))
                      (finally (worker/stop-worker! key))))))

(defdescribe trusted-worker-missing-packages-test
             (it "never creates a missing project packages directory"
                 ;; #377: a created site-packages left an invalid .venv that uv rejected.
                 (let [project
                       (.toFile (java.nio.file.Files/createTempDirectory
                                  "vis-missing-venv"
                                  (make-array java.nio.file.attribute.FileAttribute 0)))

                       session
                       (str (java.util.UUID/randomUUID))

                       key
                       (worker/extension-worker-key
                         session
                         (io/file project ".venv" "lib" "python3.14" "site-packages"))]

                   (try (expect (str/includes?
                                  (str (try (worker/trust! key (str session "-extension") true)
                                            nil
                                            (catch clojure.lang.ExceptionInfo error
                                              (ex-message error))))
                                  "does not exist"))
                        (expect (not (worker/worker-live? key)))
                        (expect (not (.exists (io/file project ".venv"))))
                        (finally (worker/forget-policy! key)
                                 (doseq [^java.io.File f (reverse (file-seq project))]
                                   (.delete f)))))))
