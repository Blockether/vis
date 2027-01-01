#!/usr/bin/env bash
# Linux x64 CI. Read the SDK revision and interpreter checksum from the runtime pins.
set -euo pipefail
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
read -r repo revision < <(awk '/^# interpreter bb$/ {getline; print}' ../../../contract/engine/runtimes.lock)
[[ "$repo" == https://github.com/Blockether/* && "$revision" =~ ^[0-9a-f]{40}$ ]]
curl -fsSL --retry 3 "$repo/archive/$revision.tar.gz" | tar -xz --strip-components=1 -C "$stage"
read -r url digest member < <(jq -r '.archives["linux-x64"] | [.url,.sha256,.member] | @tsv' "$stage/vis-tests.json")
curl -fsSL --retry 3 "$url" -o "$stage/interpreter.tgz"
echo "$digest  $stage/interpreter.tgz" | sha256sum -c -
tar -xz -C "$stage" -f "$stage/interpreter.tgz" "$member"
PATH="$stage:$PATH" "$VENV_PYTHON" sdk/tests/session_tool_parity.py "$stage/src"
