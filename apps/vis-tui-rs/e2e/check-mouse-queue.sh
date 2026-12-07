#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-queue.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Queue PTY artifacts: %s\n' "$out"
capture() (
  local client=$1 theme=$2 dir=$3 marker gateway=''
  mkdir -p -- "$dir"
  export TUIDIFF_GATE_DIR="$dir/gates"
  mkdir -p -- "$TUIDIFF_GATE_DIR"
  "$tuidiff" gateway replay e2e/worlds/keys-mouse-queue.json --port 0 >"$dir/replay.log" 2>&1 &
  local server=$!
  trap 'kill "$server" 2>/dev/null || true; wait "$server" 2>/dev/null || true' EXIT
  for ((i=0; i<100; i++)); do
    if [[ -s "$dir/replay.log" ]] && read -r marker gateway <"$dir/replay.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$dir/replay.log" >&2; exit 1; }
  TUIDIFF_WORKSPACE=/tmp/tuidiff-keys-direct/queue \
    TUIDIFF_SCENARIO=e2e/scenarios/keys-mouse-queue.tuid \
    "./e2e/$client.sh" session "$theme" "$dir" "$gateway"
)

for theme in dark light; do
  capture reference "$theme" "$out/$theme-reference"
  capture candidate "$theme" "$out/$theme-candidate"
  for client in reference candidate; do
    grep -Fq 'Space mark' "$out/$theme-$client/queue-edit-pointer.txt"
    grep -Fq 'next ▸  Second queued report' "$out/$theme-$client/queue-send-pointer.txt"
    grep -Fq 'next ▸  First queued report' "$out/$theme-$client/queue-all-pointer.txt"
    ! grep -Eq 'not recorded: (PATCH .*turns/|POST .*queue/send-now)' "$out/$theme-$client/replay.log"
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
