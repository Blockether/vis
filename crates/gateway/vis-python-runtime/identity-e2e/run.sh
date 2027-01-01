#!/usr/bin/env bash
# This test uses the same workspace SDK environment as the Rust Native fixture.
set -euo pipefail
umask 077
work=$(realpath -e -- "${1:?pass a fresh private directory under HOME}")
shift
here=$(dirname "$0")
project=$(dirname "$here")
export VENV_PYTHON="$PWD/$project/.venv/bin/python"
if [[ ${1:-} == --reuse-assets ]]; then
    shift
    bash "$here/build.sh" "$work" --reuse-assets
else
    [[ ! -e $project/.venv ]] || { echo 'Use a fresh CI checkout' >&2; exit 1; }
    python3 -m venv "$project/.venv"
    "$VENV_PYTHON" -m pip install pexpect==4.9.0 "$project/sdk"
    bash "$here/build.sh" "$work"
fi
# Companion checks presentation. Also verify enforcement below the browser.
fixture=$(<"$work/fixture")
for case in local_model_choice_is_scoped_to_one_admission a_member_reads_only_a_shared_project_until_it_is_withdrawn; do
    TMPDIR="$work" "$fixture" "$case" | grep -E '^test result: ok\. 1 passed; 0 failed; 0 ignored;'
done
CARGO_PROFILE_TEST_DEBUG=0 CARGO_INCREMENTAL=0 cargo test --locked -p vis-gateway-core \
    --test provider_routes member_model_choice_is_not_provider_access -- --exact \
    | grep -E '^test result: ok\. 1 passed; 0 failed; 0 ignored;'
exec "$VENV_PYTHON" -B -u "$here/scenario.py" \
    "$CARGO_TARGET_DIR/debug/vis" "$CARGO_TARGET_DIR/debug/identity-remote/vis" \
    "$fixture" "$work/run" "$@"
