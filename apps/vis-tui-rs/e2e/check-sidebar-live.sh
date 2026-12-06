#!/usr/bin/env bash
# Use a new local gateway for each client. The test does not use a model provider.
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
scene=${1:?Use cascade or move-failure}
case "$scene" in cascade|move-failure) ;; *) exit 2 ;; esac
theme=${2:-dark}
case "$theme" in dark|light) ;; *) exit 2 ;; esac
app=$PWD
reference_root=${VIS_TUI_REFERENCE_ROOT:-}
pin=b300b6221b5b0376515b8cca38e6f85f9dc3dda2
if [[ -z "$reference_root" || $(git -C "$reference_root" rev-parse HEAD 2>/dev/null) != "$pin" ]]; then
  printf 'Set VIS_TUI_REFERENCE_ROOT to the worktree in docs/REFERENCE.md.\n' >&2
  exit 1
fi
mkdir -p target
out=$(mktemp -d "$app/target/sidebar-live.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$app/target/debug/tuidiff}
workspace=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-sidebar-project.XXXXXX")

capture() (
  client=$1
  private=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-sidebar-gateway.XXXXXX")
  path=$out/$client
  mkdir -p -- "$path"
  cleanup() {
    for pid in ${race:-} ${record:-} ${gateway:-}; do kill "$pid" 2>/dev/null || true; done
    for pid in ${race:-} ${record:-} ${gateway:-}; do wait "$pid" 2>/dev/null || true; done
    rm -r -- "$private"
  }
  trap cleanup EXIT
  trap 'exit 130' INT
  trap 'exit 143' TERM
  : >"$path/engine.log"
  (
    cd -- "$reference_root"
    env -i HOME="$HOME" PATH="$PATH" JAVA_HOME="${JAVA_HOME:-}" TMPDIR="${TMPDIR:-/tmp}" VIS_HOME="$private" \
      clojure -J-XX:TieredStopAtLevel=1 -J--enable-preview -J--enable-native-access=ALL-UNNAMED \
      -Sdeps '{:paths ["src" "resources" "target/vis-jail" "test" "apps/vis-tui/test"]}' \
      -M -m com.blockether.vis.tui.golden.tuidiff 0 sidebar "$workspace"
  ) >"$path/engine.log" 2>&1 &
  gateway=$!
  upstream=''
  for ((i=0;i<240;i++)); do
    upstream=$(sed -n 's/^Gateway ready at //p' "$path/engine.log" | tail -1)
    if [[ -n "$upstream" && -s "$private/gateway.token" ]]; then break; fi
    kill -0 "$gateway" 2>/dev/null || exit 3
    sleep 1
  done
  [[ "$upstream" = http://127.0.0.1:* && -s "$private/gateway.token" ]]
  "$tuidiff" gateway record --upstream "$upstream" --token "$(cat "$private/gateway.token")" \
    --out "$out/$client-world.json" --port 0 >"$path/gateway.log" 2>&1 &
  record=$!
  address=''
  for ((i=0;i<100;i++)); do
    if [[ -s "$path/gateway.log" ]] && read -r marker address <"$path/gateway.log" && [[ "$marker" = Gateway: ]]; then break; fi
    address=''
    kill -0 "$record" 2>/dev/null || exit 4
    sleep .05
  done
  [[ "$address" = http://127.0.0.1:* ]]
  if [[ "$scene" = move-failure ]]; then
    protocol=$(jq -er '."$defs".handshake.properties.protocol.const' \
      ../../packages/vis-contract/resources/vis-contract/schema/gateway.json)
    (
      # Close one selected session after the picker captured the selected IDs.
      until [[ -s "$path/move-pending.json" ]]; do sleep .05; done
      curl --header "X-Vis-Protocol: $protocol" --noproxy '*' --fail --silent --show-error --max-time 10 --request DELETE \
        "$address/v1/sessions/0d3140a1-36fd-4e2f-a014-d0264ca9e0aa" >"$path/deleted-response.log"
    ) &
    race=$!
  fi
  TUIDIFF_SCENARIO="e2e/scenarios/keys-sidebar-$scene.tuid" TUIDIFF_WORKSPACE="$workspace" \
    "e2e/$client.sh" session "$theme" "$path" "$address"
  if [[ -n ${race:-} ]]; then wait "$race"; fi
)

capture reference &
reference=$!
capture candidate &
candidate=$!
trap 'kill "$reference" "$candidate" 2>/dev/null || true; wait "$reference" "$candidate" 2>/dev/null || true; rmdir -- "$workspace"' EXIT
status=0
wait "$reference" || status=$?
wait "$candidate" || status=$?
[[ "$status" = 0 ]] || exit "$status"
"$tuidiff" compare "$out/reference" "$out/candidate"
