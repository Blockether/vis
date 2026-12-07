# Native portability

The gateway reads installed runtime packages. It does not install a runtime,
start an interpreter on the host as a fallback, or change the TUI or runtime.
The table describes the code, not release availability.
On Windows, `vis-golden replay` needs an explicit `--shadow-home`. The
Unix-only shadow gateway tests do not run there; the capture checks still build.

| Area | Windows x64 | Linux arm64 | macOS arm64 |
| --- | --- | --- | --- |
| Core and gateway | MSVC target. CI builds `vis-micro`, runs portable tests, and checks a loopback text turn without a jail. | Native GNU target. | Native Darwin target. |
| Path policy | Refuses with `Process denied: use WindowsJail on Windows; JailPolicy is not supported`. | Embedded bubblewrap from the pinned `libvisjail`. Applies read-only, writable, and denied path mounts. | Seatbelt from the pinned `libvisjail`. |
| File doors | No Windows adapter for Unix directory-descriptor file doors. Do not mount that service. | Native Unix file doors. | Native Unix file doors. |
| Child and PTY | Pinned copy-in LPAC provider with Windows Job Objects and pipe or ConPTY I/O. Used by the runtime CLI. Native Windows proof is pending. | Confined pipe launch. No PTY adapter here. Stop the whole jail tree; worker-only stop is unsupported. | Confined pipe and PTY launch with a Seatbelt owner mark for descendant stop. |
| Network | Copy-in launches deny direct and proxy network access. | Off uses a new network namespace; open uses host networking; proxy and the first inbound port use the native bridge. | Seatbelt network rules. |
| Private files and discovery | Inherited filesystem ACL when there is no POSIX mode, as a fallback. No owner-only DACL adapter. Registry observes live PIDs with Win32 and uses a file lock. | Owner-only Unix mode on new secret files, POSIX record lock and live PID check. | Same Unix mode, lock and PID check. |
| Paths | Registry uses native Windows paths. Unix file tools and Unix control socket driver are not available. | Unix paths and local Unix control socket. | Unix paths and local Unix control socket. |
| `vis-runtime/1` package | Select `windows-x64` overrides. Descriptor and command resolution work without starting a worker. | Select `linux-arm64` overrides. | Select `darwin-arm64` overrides. |

## Windows journal

The event journal uses Windows file locks to reserve sequence ranges and update
live markers. Cross-process replay is not tested on Windows.

## Windows jail

See [guest.md](subsystems/guest.md) for the pinned Windows policy. The
runtime CLI uses the pinned copy-in ABI. The Unix worker pumps and file doors
are still not available on Windows. The Windows CI text turn does not prove
confinement. The separate native fixture requires the pinned sidecar and tests
staging, ACLs, streams, ConPTY and Job Object cleanup.

## Linux jail

The same `vis-policy::Profile` feeds Seatbelt and bubblewrap. The Linux library
uses user and mount namespaces. It uses Landlock signal scope if the kernel
reports ABI 6 or later. It does not use Landlock for the filesystem or install a
seccomp filter. `Jail::signal_scope_gap()` reports a warning
if Landlock lacks signal scope. WSL1 is not supported. A jail load or launch
failure does not start the child outside the jail.

Linux deny globs mask entries that exist at launch. They do not deny creation
of a new matching file in a writable directory. Host file doors still evaluate
live rules. Linux only binds Unix socket paths through file grants; it does not
apply Seatbelt's separate socket connect filter. Linux includes a private PID
namespace for tree cleanup.

Ubuntu 23.10 and later can refuse user namespaces to a program that no
AppArmor profile allows (`kernel.apparmor_restrict_unprivileged_userns = 1`).
Then no confined worker can start. `vis_jail_native::userns::probe` makes a
user and mount namespace in a child, as the jail does, to find this state.
The gateway runs it at start and prints the problem and the fix. `vis-agent
doctor` reports it as an error. A worker that cannot start for this reason
ends the turn with the same text, so the model cannot hide it. The preferred
fix is an AppArmor profile that allows user namespaces only for the installed
engines (`/etc/apparmor.d/vis-agent`): `vis-agent apparmor` writes and loads
it with sudo, and `vis-agent install` offers it on a terminal (`--apparmor`,
`--no-apparmor`). The other fix is the sysctl, for all programs. The jail
library runs in the engine process, so the profile names the engine.

On Ubuntu 24.04 x64 and arm64 runners, the `linux-jail` job permits
unprivileged user namespaces in the runner's AppArmor setting, if present.
It then asserts that an unprivileged namespace and a confined child both
start. The jail tests start the pinned worker, run a block, check denied
writes, and test open, off, and proxy network modes. There is no skip when
`VIS_REQUIRE_LINUX_JAIL` is set. The gateway smoke test builds both editions
and uses loopback providers to check text and jailed `py3` turns, recovery
after SIGTERM and SIGKILL, and the SDK 0.9.2 stream, queue, and cancel paths.

Run the same jail checks on a supported Linux test host with `curl`, `tar`,
`sha256sum` and the pinned Rust toolchain:

```sh
stage=$(mktemp -d)
bin/stage-linux-jail-test "$stage"
VIS_JAIL_TEST_RESOURCES="$stage" \
VIS_TEST_SESSION_PACKAGE="$stage/runtimes/python/<locked-version>" \
VIS_REQUIRE_LINUX_JAIL=1 \
  cargo test --locked -j2 -p vis-jail-native --test real_jail -- --nocapture
```

Without the required flag, missing test assets or unavailable user namespaces
print `SKIP real jail test`. An invalid artifact or a different probe failure
fails the test. The jail tests do not start a gateway. For the gateway smoke
test, build each edition with `bin/build` and run:

```sh
python3 tools/e2e/live-providers.py --binary target/release/vis-micro \
  --packages "$stage/runtimes" --resources "$stage"
```

Add `--restart` or `--graceful` to check recovery. Install `vis-agent==0.9.2`
in a test Python environment and use `--sdk` to check the released SDK.

## Runtime package selection

A package root is `<vis-home>/runtimes/<id>/<version>/`. The resolver checks
`vis-runtime.json` against the descriptor revision at this checkout. The root,
descriptor, and command executable must not be links. Discovery selects the
newest version per ID. An explicit selection never falls back to another
version. The target replaces only the commands listed in its override. The
resolver expands host paths into argv values and never invokes a shell.

`Package::command` constructs a command but does not grant filesystem access,
network access, or environment variables. The caller must apply approved host
policy, select a confined launcher, and negotiate `vis-runtime/1`. It must also
keep the installed revision immutable while it starts and uses the worker.
`Package::package_command` selects `inspect`, `files`, or `prepare` without a
shell. `Package::environment` accepts only host-approved values and returns
paths that the caller must grant read-only and deny for writes before launch.
`Launcher::run_package_tool` applies those grants and exchanges one JSON
request and reply inside the jail. The host still checks snapshots, artifacts,
and approval. The gateway uses the same descriptor for both roles.
