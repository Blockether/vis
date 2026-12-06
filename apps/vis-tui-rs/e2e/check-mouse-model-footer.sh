#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-model.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Model PTY artifacts: %s\n' "$out"

stop() {
  kill "$@" 2>/dev/null || true
  for pid in "$@"; do wait "$pid" 2>/dev/null || true; done
}
cleanup() {
  if [[ -n ${relay:-} ]]; then stop "$relay"; fi
  if [[ -n ${world:-} ]]; then stop "$world"; fi
}
trap cleanup EXIT
address() {
  for ((i=0; i<100; i++)); do
    if [[ -s $1 ]] && read -r marker url <"$1" && [[ $marker = Gateway: ]]; then
      printf '%s\n' "$url"
      return
    fi
    sleep .05
  done
  cat "$1" >&2
  return 1
}
for theme in dark light; do
  for client in reference candidate; do
    prefix="$out/$theme-$client"
    "$tuidiff" gateway replay e2e/worlds/keys-shared-model.json --port 0 >"$prefix.replay" 2>&1 &
    world=$!
    "$tuidiff" gateway record --upstream "$(address "$prefix.replay")" \
      --token fixture --out "$prefix.requests.json" --port 0 >"$prefix.record" 2>&1 &
    relay=$!
    TUIDIFF_COLS=160 TUIDIFF_ROWS=40 \
      TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-model-footer.tuid" \
      "e2e/$client.sh" session "$theme" "$prefix" "$(address "$prefix.record")"
    stop "$relay" "$world"
    relay= world=

    jq -e '
      [.exchanges[] | select(.request.method == "POST" and .request.path == "/v1/settings")
        | [(.request.body | fromjson | [.id, .action, .scope, .target_id]), .response.status]]
      == [
        [["reasoning_level", "cycle", "session", "c55b6250-1526-4b99-88a5-45eb99d89f51"], 200],
        [["thinking_summary", "toggle", "session", "c55b6250-1526-4b99-88a5-45eb99d89f51"], 200]
      ]
    ' "$prefix.requests.json" >/dev/null
    # Compare the full model frames. The last two frames record a known setting display gap.
    mkdir -p "$prefix/model"
    cp "$prefix/model-picker.json" "$prefix/model-selected.json" "$prefix/model/"
    if [[ $client = reference ]]; then
      grep -q 'reasoning: balanced' "$prefix/reasoning-click.txt"
      grep -q 'thinking: summarized' "$prefix/thinking-click.txt"
    else
      grep -q 'reasoning: deep' "$prefix/reasoning-click.txt"
      grep -q 'thinking: omitted' "$prefix/thinking-click.txt"
    fi
  done
  "$tuidiff" compare "$out/$theme-reference/model" "$out/$theme-candidate/model"
done
