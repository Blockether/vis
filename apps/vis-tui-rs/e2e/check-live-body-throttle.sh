#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-live-body.XXXXXX")
out=$(cd -- "$out" && pwd -P)
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Live body artifacts: %s\n' "$out"

scenario=e2e/scenarios/keys-terminal-throttle.tuid
control="$out/unthrottled.tuid"
# With no throttle, wait for the tool block, not just for the spinner.
sed 's/^wait-text "3.8s" 60000$/wait-text "RAW EXECUTION" 60000/' "$scenario" >"$control"
for throttle in 2000 0; do
  steps=$scenario
  [[ $throttle != 0 ]] || steps=$control
  for client in reference candidate; do
    TUIDIFF_SCENARIO="$steps" VIS_LIVE_BODY_THROTTLE_MS=$throttle \
      e2e/turn.sh "$client" keys-terminal-throttle dark "$out/$throttle/$client"
  done
  "$tuidiff" compare "$out/$throttle/reference" "$out/$throttle/candidate"
done

for client in reference candidate; do
  early="$out/2000/$client/body-early.txt"
  grep -Fq 'The sample adds two and two.' "$early"
  grep -Fq '3.8s' "$early"
  ! grep -Fq 'RAW EXECUTION' "$early" || exit 1
  grep -Fq 'RAW EXECUTION' "$out/2000/$client/body-expired.txt"
  grep -Fq 'RAW EXECUTION' "$out/0/$client/body-early.txt"
done
