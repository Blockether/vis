#!/usr/bin/env bash
# Each test must run. A stale libtest filter can otherwise pass with zero tests.
set -euo pipefail
: "${VIS_JAIL_TEST_RESOURCES:?set the pinned jail resources}"
case "${1:?expected a jail backend}" in
    userns|seatbelt)
        tests=(real_private_worker concurrent_leaves_keep_workspaces_and_control_pipes_private
               real_leaf_rechecks_before_spawn_and_call_and_rejects_all_callbacks) ;;
    landlock) tests=(unavailable_namespaces_refuse_leaf_before_authorization) ;;
    *) exit 2 ;;
esac
log=$(mktemp)
trap 'rm -f "$log"' EXIT
cargo test --locked -j2 -p vis-gateway-server --features identity-bootstrap --lib \
    -- --ignored --test-threads=1 --format pretty "${tests[@]}" | tee "$log"
for test_name in "${tests[@]}"; do
    grep -Eq "^test .*::${test_name} \.\.\. ok$" "$log"
done
