#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-app-field.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'App field PTY artifacts: %s\n' "$out"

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

# The recorded seq 1 view is available for both the reference's delta read
# and the Rust client's whole read. Release the patch only after the POST.
for theme in dark light; do
  for client in reference candidate; do
    prefix="$out/$theme-$client"
    "$tuidiff" gateway replay e2e/worlds/keys-mouse-app-field-paste.json \
      --port 0 >"$prefix.replay" 2>&1 &
    world=$!
    "$tuidiff" gateway record --upstream "$(address "$prefix.replay")" \
      --token fixture --out "$prefix.requests.json" --port 0 >"$prefix.record" 2>&1 &
    relay=$!
    TUIDIFF_COLS=120 TUIDIFF_ROWS=40 \
      TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-app-field-paste.tuid" \
      "e2e/$client.sh" session "$theme" "$prefix" "$(address "$prefix.record")"
    stop "$relay" "$world"
    relay= world=

    jq -e '
      [.exchanges[] | select(.request.method == "POST" and (.request.path | endswith("/actions")))
        | [(.request.body | fromjson), .response.status, (.response.data | fromjson | .is_accepted)]]
      == [[{"action":"change", "node_id":"handle", "value":"reader@example.test"}, 200, true]]
    ' "$prefix.requests.json" >/dev/null
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
