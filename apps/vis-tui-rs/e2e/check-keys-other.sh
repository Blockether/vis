#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
mkdir -p target
out=$(mktemp -d "target/keys-other.XXXXXX")
printf 'Captures: %s\n' "$out"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
world=${TUIDIFF_QUEUE_WORLD:-$PWD/e2e/worlds/turn-stop.json}

queue_capture() (
  local client=$1 theme=$2 dir=$3 marker gateway=''
  mkdir -p -- "$dir"
  TUIDIFF_GATE_DIR=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-gates.XXXXXX")
  export TUIDIFF_GATE_DIR
  "$tuidiff" gateway replay "$world" --port 0 >"$dir/replay.log" 2>&1 &
  local server=$!
  trap 'kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true; rm -rf -- "$TUIDIFF_GATE_DIR"' EXIT
  for ((i=0; i<100; i++)); do
    if [[ -s "$dir/replay.log" ]] && read -r marker gateway <"$dir/replay.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$dir/replay.log" >&2; exit 1; }
  TUIDIFF_WORKSPACE="${TUIDIFF_QUEUE_WORKSPACE:-/tmp/tuidiff-turn/project}" \
    TUIDIFF_SCENARIO=e2e/scenarios/keys-queue.tuid \
    "./e2e/$client.sh" session "$theme" "$dir" "$gateway"
)

for theme in dark light; do
  for client in reference candidate; do
    TUIDIFF_SCENARIO=e2e/scenarios/keys-other.tuid \
      "./e2e/$client.sh" session "$theme" "$out/other-$theme-$client"
    queue_capture "$client" "$theme" "$out/queue-$theme-$client"
  done
  for scene in other queue; do
    "$tuidiff" compare "$out/$scene-$theme-reference" "$out/$scene-$theme-candidate"
  done
done
