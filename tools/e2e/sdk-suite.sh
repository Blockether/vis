#!/bin/sh
# Run the pinned SDK tests with isolated engine homes and loopback providers.
set -eu
ROOT=$(CDPATH='' cd -- "$(dirname -- "$0")/../.." && pwd)
cd "$ROOT"
export PYTHONDONTWRITEBYTECODE=1
exec python3 tools/e2e/sdk-suite.py "$@"
