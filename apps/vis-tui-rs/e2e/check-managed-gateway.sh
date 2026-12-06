#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
app=$PWD
repo=$(cd ../.. && pwd -P)
tuidiff=${TUIDIFF_BIN:-$app/target/debug/tuidiff}
candidate=${VIS_TUI_RS_BIN:-$app/target/debug/vis-tui}
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-managed.XXXXXX")
out=$(cd -- "$out" && pwd -P)
printf 'Managed gateway artifacts: %s\n' "$out"
mkdir -p "$out/bin" "$out/project"
# Keep frames and failures, not the test gateway databases and credentials.
cleanup() { rm -rf -- "$out/reference/home" "$out/candidate/home"; }
trap cleanup EXIT

classpath() {
  local cwd=$1 cp part separator=
  local -a entries
  cp=$(cd "$cwd" && clojure -Spath)
  IFS=: read -r -a entries <<< "$cp"
  for part in "${entries[@]}"; do
    [[ "$part" = /* ]] || part="$cwd/$part"
    printf '%s%s' "${separator:-}" "$part"
    separator=:
  done
}
export TUIDIFF_GATEWAY_CP="$(classpath "$repo")"
ref_cp=$(classpath "$repo/apps/vis-tui")
export TUIDIFF_TOY_FIXTURE="$repo/test/com/blockether/vis/internal/runtime/toy_fixture.clj"
export TUIDIFF_LAUNCH_FIXTURE="$out/launcher.clj"
cat > "$out/bin/vis-agent" <<'SH'
#!/bin/sh
exec java -XX:TieredStopAtLevel=1 --enable-preview --enable-native-access=ALL-UNNAMED -cp "$TUIDIFF_GATEWAY_CP" clojure.main "$TUIDIFF_LAUNCH_FIXTURE" "$@"
SH
cat > "$out/bin/check-child" <<'PYTHON'
#!/usr/bin/env python3
import json
import os
import sys
import urllib.error
import urllib.request

url = os.environ["VIS_GATEWAY_URL"]
assert url == os.environ["VIS_TUI_LOCAL_GATEWAY"]
assert os.environ["VIS_GATEWAY_TOKEN"]
with urllib.request.urlopen(url + "/healthz", timeout=10) as response:
    health = json.load(response)
assert health["managed"] and health["require_token"] and health["client_leases"] > 0
request = urllib.request.Request(url + "/v1/sessions",
    headers={"x-vis-protocol": str(health["protocol"]["protocol"])})
try:
    urllib.request.urlopen(request, timeout=10).close()
except urllib.error.HTTPError as error:
    assert error.code in (401, 403), error.code
else:
    raise SystemExit("The managed gateway accepted a request without a token")
os.execvp(sys.argv[1], sys.argv[1:])
PYTHON
chmod +x "$out/bin/vis-agent" "$out/bin/check-child"
cat > "$TUIDIFF_LAUNCH_FIXTURE" <<'CLJ'
(require '[com.blockether.vis.internal.gateway.client :as gateway]
         '[com.blockether.vis.internal.gateway.discovery :as discovery]
         '[com.blockether.vis.contract.wire :as wire]
         '[clojure.java.io :as io])
(when (= ["--cleanup"] (vec *command-line-args*))
  (gateway/stop-daemon!)
  (shutdown-agents)
  (System/exit 0))
(load-file (System/getenv "TUIDIFF_TOY_FIXTURE"))

;; This test opens a session but never calls a worker.
(let [root (io/file (System/getenv "VIS_HOME") "runtimes/toy/1.0.0")
      executable (io/file root "worker")]
  (.mkdirs root)
  (spit executable "#!/bin/sh\nexit 1\n")
  (.setExecutable executable true)
  (spit (io/file root "vis-runtime.json")
        (wire/json-str
          (-> (var-get (resolve 'com.blockether.vis.internal.runtime.toy-fixture/descriptor))
              (assoc "commands" {"session" ["worker"]})
              (dissoc "platforms")))))

(let [[command subcommand separator & argv] *command-line-args*
      spawn discovery/spawn-detached!
      port (parse-long (System/getenv "TUIDIFF_GATEWAY_PORT"))]
  (assert (= [command subcommand separator] ["gateway" "tui" "--"]))
  ;; Isolate the daemon and require the child's real authentication headers.
  (let [runtime (Runtime/getRuntime)
        stop (fn [] (gateway/stop-daemon!))
        hook (Thread. ^Runnable stop "tuidiff-managed-cleanup")
        _ (.addShutdownHook runtime hook)
        code (try
               (with-redefs-fn {#'gateway/DEFAULT_PORT port
                                #'discovery/spawn-detached! #(spawn (assoc % :require-token? true))}
                 #(gateway/run-tui! (into ["check-child"] argv)))
               (finally
                 (when (try (.removeShutdownHook runtime hook)
                            (catch IllegalStateException _ false))
                   (stop))))]
    (shutdown-agents)
    (System/exit (int code))))
CLJ

unset VIS_GATEWAY_URL VIS_GATEWAY_TOKEN VIS_TUI_LOCAL_GATEWAY VIS_TUI_FORWARD_TOKEN \
  VIS_RUNTIME VIS_EXTENSIONS VIS_SOURCES VIS_TOOLS
export PATH="$out/bin:$PATH" TZ=UTC

check() {
  local side=$1 port status
  local -a isolated
  shift
  port=$(python3 - <<'PYTHON'
import socket
with socket.socket() as sock:
    sock.bind(("127.0.0.1", 0))
    print(sock.getsockname()[1])
PYTHON
)
  mkdir -p "$out/$side/home"
  isolated=(HOME="$HOME" PATH="$PATH" TZ=UTC VIS_RUNTIME=toy JAVA_HOME="${JAVA_HOME:-}"
    TUIDIFF_GATEWAY_CP="$TUIDIFF_GATEWAY_CP" TUIDIFF_LAUNCH_FIXTURE="$TUIDIFF_LAUNCH_FIXTURE"
    TUIDIFF_TOY_FIXTURE="$TUIDIFF_TOY_FIXTURE" TUIDIFF_GATEWAY_PORT="$port"
    VIS_HOME="$out/$side/home" VIS_DB_PATH="$out/$side/home/vis.mdb")
  if env -i "${isolated[@]}" "$tuidiff" run --cols 120 --rows 40 --theme dark --cwd "$out/project" \
    --script e2e/scenarios/keys-cli-managed.tuid --out "$out/$side" -- "$@"; then
    return 0
  else
    status=$?
    # The PTY driver can kill the launcher on failure. Stop this test's daemon.
    (cd -- "$out/project" && env -i "${isolated[@]}" "$out/bin/vis-agent" --cleanup)
    return "$status"
  fi
}
check reference "$out/bin/vis-agent" gateway tui -- java -XX:TieredStopAtLevel=1 \
  --enable-native-access=ALL-UNNAMED -cp "$ref_cp" clojure.main -m com.blockether.vis.tui.main
check candidate "$out/bin/vis-agent" gateway tui -- "$candidate"
"$tuidiff" compare "$out/reference" "$out/candidate"
