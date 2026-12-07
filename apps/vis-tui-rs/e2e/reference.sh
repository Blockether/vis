#!/usr/bin/env bash
set -euo pipefail

usage() {
  printf 'Usage: %s empty|session|team-dock|team-navigation|live-canvas|live-motion dark|light OUT [GATEWAY_URL [FLAG ...]]\n' "$0" >&2
  exit 2
}
[[ $# -ge 3 ]] || usage
case "$1" in
  empty) mode=empty; args=() ;;
  session) mode=session; args=(--session-id c55b6250-1526-4b99-88a5-45eb99d89f51) ;;
  team-dock|team-navigation|live-canvas|live-motion) mode=$1; args=(--session-id a43e2fd6-ecf0-4202-8aca-dbfc0e447496) ;;
  *) usage ;;
esac
case "$2" in dark|light) theme=$2 ;; *) usage ;; esac
out=$3
[[ "$out" = /* ]] || out="$PWD/$out"
gateway=${4:-}
# Explicit startup options replace the defaults for this replay world.
if [[ $# -ge 5 ]]; then args=("${@:5}"); fi

app=$(cd -- "$(dirname -- "$0")/.." && pwd -P)
reference=${VIS_TUI_REFERENCE_ROOT:-}
pin=b300b6221b5b0376515b8cca38e6f85f9dc3dda2
if [[ -z "$reference" || $(git -C "$reference" rev-parse HEAD 2>/dev/null) != "$pin" ]]; then
  printf 'Set VIS_TUI_REFERENCE_ROOT to the worktree in docs/REFERENCE.md.\n' >&2
  exit 1
fi
ref="$reference/apps/vis-tui"
tuidiff=${TUIDIFF_BIN:-"$app/target/debug/tuidiff"}
workspace=${TUIDIFF_WORKSPACE:-/tmp/tuidiff-slice/project}
[[ -x "$tuidiff" ]] || { printf 'Build tuidiff with cargo build -p tuidiff.\n' >&2; exit 1; }
mkdir -p -- "$workspace" "$out"
private=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-client.XXXXXX")
cleanup() {
  if [[ -n ${server:-} ]]; then
    kill "$server" 2>/dev/null || true
    wait "$server" 2>/dev/null || true
  fi
  rm -r -- "$private"
}
trap cleanup EXIT

# Turn replay can pass its own gates to this launcher.
if [[ -z ${TUIDIFF_GATE_DIR:-} ]]; then
  export TUIDIFF_GATE_DIR="$private/gates"
  mkdir -- "$TUIDIFF_GATE_DIR"
fi

# These scenarios test the chosen palette, not terminal theme reports.
if [[ "$mode" == team-navigation || "$mode" == live-motion ]]; then
  mkdir -p -- "$private/tui"
  printf '{"theme_name":"blockether-%s"}\n' "$theme" >"$private/tui/config.json"
fi

# Resolve classpath entries before the child changes to the fixture workspace.
classpath=$(cd -- "$ref" && clojure -Spath)
IFS=: read -r -a items <<< "$classpath"
classpath=''
for part in "${items[@]}"; do
  [[ "$part" = /* ]] || part="$ref/$part"
  classpath="${classpath:+$classpath:}$part"
done

cd -- "$app"
if [[ -z "$gateway" ]]; then
  if [[ -z "${TUIDIFF_GATE_DIR:-}" ]]; then
    export TUIDIFF_GATE_DIR="$private/replay-steps"
    mkdir -- "$TUIDIFF_GATE_DIR"
  fi
  timing=${TUIDIFF_TIMING:-}
  if [[ -z "$timing" ]]; then
    case "$mode" in team-*) timing=1 ;; *) timing=0 ;; esac
  fi
  replay_flags=()
  [[ "$timing" != 1 ]] || replay_flags+=(--timing)
  # The client sends its canonical working directory. Replay maps the recorded root to it.
  replay_flags+=(--workspace "$(cd -- "$workspace" && pwd -P)")
  "$tuidiff" gateway replay "${TUIDIFF_WORLD:-e2e/worlds/$mode.json}" --port 0 ${replay_flags[@]+"${replay_flags[@]}"} >"$out/replay-$mode.log" 2>&1 &
  server=$!
  for ((i=0; i<100; i++)); do
    if [[ -s "$out/replay-$mode.log" ]] && read -r marker gateway <"$out/replay-$mode.log" && [[ "$marker" = Gateway: ]]; then break; fi
    gateway=''
    kill -0 "$server" 2>/dev/null || break
    sleep .05
  done
  [[ -n "$gateway" ]] || { cat "$out/replay-$mode.log" >&2; exit 1; }
fi

artifact_env=() java_home=()
if [[ ${TUIDIFF_SAVE_ARTIFACTS:-0} = 1 ]]; then
  mkdir -p -- "$out/home"
  artifact_env=(--env "HOME=$out/home" --env "XDG_CONFIG_HOME=$out/home/.config")
  java_home=("-Duser.home=$out/home")
fi
client_home=${TUIDIFF_VIS_HOME:-$private}
mkdir -p -- "$client_home"
gateway_flags=(--gateway "$gateway" --gateway-token fixture)
gateway_env=()
if [[ ${TUIDIFF_GATEWAY_ENV:-} = 1 ]]; then
  gateway_flags=()
  gateway_env=(--env "VIS_GATEWAY_URL=$gateway" --env VIS_GATEWAY_TOKEN=fixture)
fi
capture=()
if [[ ${TUIDIFF_RAW_OUTPUT:-} = 1 ]]; then capture=(--raw "$out/terminal.raw"); fi
TZ=UTC "$tuidiff" run ${capture[@]+"${capture[@]}"} --cols "${TUIDIFF_COLS:-120}" --rows "${TUIDIFF_ROWS:-40}" --theme "$theme" --cwd "$workspace" \
  --env "VIS_HOME=$client_home" --env VIS_TUI_LOCAL_GATEWAY= --env "TERM=${TUIDIFF_TERM:-xterm-256color}" --env "COLORTERM=${TUIDIFF_COLORTERM-truecolor}" \
  ${gateway_env[@]+"${gateway_env[@]}"} ${artifact_env[@]+"${artifact_env[@]}"} \
  --script "${TUIDIFF_SCENARIO:-e2e/scenarios/$mode.tuid}" --out "$out" -- \
  java ${java_home[@]+"${java_home[@]}"} -XX:TieredStopAtLevel=1 --enable-native-access=ALL-UNNAMED -cp "$classpath" \
  clojure.main -m com.blockether.vis.tui.main ${gateway_flags[@]+"${gateway_flags[@]}"} ${args[@]+"${args[@]}"}
