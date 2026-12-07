#!/usr/bin/env bash
set -euo pipefail

usage() {
  printf 'Usage: %s reference|candidate turn-stream|turn-stop|turn-ctrl-c|turn-queued|keys-terminal-throttle|fleet-global-app dark|light OUT [GATEWAY_URL]\n' "$0" >&2
  exit 2
}
[[ $# -ge 4 && $# -le 5 ]] || usage
case "$1" in reference|candidate) client=$1 ;; *) usage ;; esac
scene=$2
case "$scene" in
  turn-stream|turn-stop|turn-queued|fleet-global-app) world=$scene ;;
  turn-ctrl-c) world=turn-stop ;;
  keys-terminal-throttle) world=turn-stream ;;
  *) usage ;;
esac
case "$3" in dark|light) theme=$3 ;; *) usage ;; esac
out=$4
gateway=${5:-}
app=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
tuidiff=${TUIDIFF_BIN:-"$app/target/debug/tuidiff"}
mkdir -p -- "$out"
TUIDIFF_GATE_DIR=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-gates.XXXXXX")
export TUIDIFF_GATE_DIR
cleanup() {
  if [[ -n ${server:-} ]]; then
    kill "$server" 2>/dev/null || true
    wait "$server" 2>/dev/null || true
  fi
  rm -r -- "$TUIDIFF_GATE_DIR"
}
trap cleanup EXIT

if [[ -z "$gateway" ]]; then
  workspace="${TUIDIFF_WORKSPACE:-/tmp/tuidiff-turn/project}"
  mkdir -p -- "$workspace"
  "$tuidiff" gateway replay "$app/e2e/worlds/$world.json" --port 0 \
    --workspace "$(cd -- "$workspace" && pwd -P)" >"$out/replay-$scene.log" 2>&1 &
  server=$!
  for ((i=0; i<100; i++)); do
    if [[ -s "$out/replay-$scene.log" ]] && read -r marker gateway <"$out/replay-$scene.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$out/replay-$scene.log" >&2; exit 1; }
fi

TUIDIFF_WORKSPACE="${TUIDIFF_WORKSPACE:-/tmp/tuidiff-turn/project}" \
TUIDIFF_SCENARIO="${TUIDIFF_SCENARIO:-e2e/scenarios/$scene.tuid}" \
  "$app/e2e/$client.sh" session "$theme" "$out" "$gateway"
