#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/.."
out=$(mktemp -d "${TMPDIR:-/tmp}/tuidiff-term-cli.XXXXXX")
out=$(cd -- "$out" && pwd -P)
export TUIDIFF_WORKSPACE="$out/project"
mkdir -p -- "$TUIDIFF_WORKSPACE"
tuidiff=${TUIDIFF_BIN:-$PWD/target/debug/tuidiff}
printf 'Terminal and CLI artifacts: %s\n' "$out"

check() {
  local mode=$1 scenario=$2
  shift 2
  local world="$out/$mode.json"
  python3 - "$TUIDIFF_WORKSPACE" "e2e/worlds/$mode.json" "$world" <<'PY'
import json
from pathlib import Path
import sys

workspace, source, target = sys.argv[1:]
old = "/private/tmp/tuidiff-slice/project"

def move(value):
    if isinstance(value, str):
        return value.replace(old, workspace)
    if isinstance(value, list):
        return [move(item) for item in value]
    if isinstance(value, dict):
        return {key: move(item) for key, item in value.items()}
    return value

Path(target).write_text(json.dumps(move(json.loads(Path(source).read_text()))))
PY
  for client in reference candidate; do
    TUIDIFF_SCENARIO="e2e/scenarios/$scenario.tuid" TUIDIFF_WORLD="$world" \
      "e2e/$client.sh" "$mode" dark "$out/$client-$scenario" '' "$@"
  done
  "$tuidiff" compare "$out/reference-$scenario" "$out/candidate-$scenario"
}

check session term-paste-resize
check empty cli-continue --continue
