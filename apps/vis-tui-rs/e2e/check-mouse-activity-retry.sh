#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=${1:-$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-mouse-activity.XXXXXX")}
mkdir -p "$out"
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Activity PTY artifacts: %s\n' "$out"

# Fail the automatic read. Only a retry for the visible revision gets the real page.
jq -e '
  def inject_failure:
    . as $page
    | ($page.response.data | fromjson | .history.revision | tostring) as $revision
    | ($page | .response = {
        status: 503, headers: [["content-type", "application/json"]],
        type: "http", data: "{\"error\":\"Fixture page temporarily unavailable.\"}"
      }),
      ($page | .request.query += [["revision", $revision]]);
  .exchanges |= map(
    if (.request.method == "GET" and (.request.path | contains("/activity/")))
    then inject_failure else . end
  )
' e2e/worlds/keys-shared-activity.json > "$out/world.json"

for theme in dark light; do
  for client in reference candidate; do
    TUIDIFF_WORLD="$out/world.json" TUIDIFF_COLS=120 TUIDIFF_ROWS=40 \
      TUIDIFF_SCENARIO="$PWD/e2e/scenarios/keys-mouse-activity-retry.tuid" \
      "e2e/$client.sh" session "$theme" "$out/$theme-$client"
    if grep -Fq 'search every operation' "$out/$theme-$client/activity-retry.txt" \
      "$out/$theme-$client/activity-recovered.txt"; then
      printf 'Unexpected Activity search footer in %s (%s).\n' "$client" "$theme" >&2
      exit 1
    fi
  done
  "$tuidiff" compare "$out/$theme-reference" "$out/$theme-candidate"
done
