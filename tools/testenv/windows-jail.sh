#!/usr/bin/env bash
set -euo pipefail
VIS_WINDOWS_JAIL_TEST_RESOURCES=$(cygpath -aw target/windows-jail)
export VIS_WINDOWS_JAIL_TEST_RESOURCES
echo "Windows isolation: $TARGET at $GITHUB_SHA"
cat target/windows-jail/vis-jail/prebuilds/*/release.json
check_tests() {
  local output name
  output=$(mktemp)
  cargo test --locked -j2 --target "$TARGET" --lib "$@" -- --include-ignored --test-threads=1 --show-output </dev/null | tr -d '\r' | tee "$output"
  while read -r name; do
    grep -Fxq "test $name ... ok" "$output" || { echo "Missing pass: $name" >&2; return 1; }
  done
  rm "$output"
}
check_tests -p vis-guest --features native jail::windows::tests::refuses_live_path_policy_and_observes_process_exit <<'TESTS'
jail::windows::tests::refuses_live_path_policy_and_observes_process_exit
TESTS
check_tests -p vis-guest --features native refuses_missing_or_modified_release_members_before_creating_a_work_folder <<'TESTS'
jail::windows::copy_in::tests::refuses_missing_or_modified_release_members_before_creating_a_work_folder
TESTS
check_tests -p vis-guest --features native native_windows_copy_in_pipes_conpty_and_job_cleanup <<'TESTS'
jail::windows::copy_in::tests::native_windows_copy_in_pipes_conpty_and_job_cleanup
TESTS
check_tests -p vis-gateway-server --no-default-features discovery::tests <<'TESTS'
discovery::tests::registry_does_not_hash_the_win32_verbatim_prefix
TESTS
check_tests -p vis-gateway-server --no-default-features host_exec::windows:: <<'TESTS'
host::extensions::package::session::services::host_exec::windows::refuses_foreground_without_side_effects
host::extensions::package::session::services::host_exec::windows::refuses_background_without_side_effects
TESTS
check_tests -p vis-tools --features native native::windows::tests <<'TESTS'
native::windows::tests::session_worker_requires_the_provider_and_keeps_private_files_out
native::windows::tests::extension_worker_requires_the_provider_and_keeps_private_files_out
native::windows::tests::a_worker_runs_as_the_user_when_the_jail_is_off
native::windows::tests::a_staged_stdio_server_answers_through_its_pipes
native::windows::tests::the_jailed_shell_names_its_account_with_whoami
native::windows::tests::a_jailed_pipe_refuses_direct_network_access
TESTS
