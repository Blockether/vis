# Native portability

The gateway uses installed runtime packages. A missing package fails without an install or host interpreter fallback. Windows skips Unix-only shadow tests. Release availability is separate from the paths below.

| Area | Windows x64 | Linux arm64 | macOS arm64 |
| --- | --- | --- | --- |
| Core and gateway | MSVC target. CI builds `vis`, runs portable tests, and checks a loopback text turn without a jail. | Native GNU target. | Native Darwin target. |
| Path policy | Refuses with `Process denied: use WindowsJail on Windows; JailPolicy is not supported`. | Embedded bubblewrap from the pinned `libvisjail`. Applies read-only, writable, and denied path mounts. | Seatbelt from the pinned `libvisjail`. |
| File doors | Leave Unix directory-descriptor file doors unmounted. Windows has no adapter. | Native Unix file doors. | Native Unix file doors. |
| Child and PTY | Pinned copy-in LPAC provider with Windows Job Objects and pipe or ConPTY I/O. Used by the runtime CLI. Native Windows proof is pending. | Confined pipe launch. No PTY adapter here. Stop the whole jail tree; worker-only stop is unsupported. | Confined pipe and PTY launch with a Seatbelt owner mark for descendant stop. |
| Network | Copy-in launches deny direct and proxy network access. | Off uses a new network namespace; open uses host networking; proxy and the first inbound port use the native bridge. | Seatbelt network rules. |
| Private files and discovery | Inherited filesystem ACL when there is no POSIX mode, as a fallback. No owner-only DACL adapter. Registry observes live PIDs with Win32 and uses a file lock. | Owner-only Unix mode on new secret files, POSIX record lock and live PID check. | Same Unix mode, lock and PID check. |
| Paths | Registry uses native Windows paths. Unix file tools are not available. Session and extension peers use inherited pipes. | Unix paths and inherited pipes. | Unix paths and inherited pipes. |
| Session package | Select `windows-x64` overrides. [Built-in runtime support](../resources/vis-docs/gateway-service.md#runtime-interpreters). | Select `linux-arm64` overrides. | Select `darwin-arm64` overrides. |

## Windows journal

The journal uses Windows locks for sequence ranges and live markers. Cross-process replay is untested there.

## Windows jail

The pinned Windows sidecar fixture checks staging, ACLs, streams, ConPTY and Job Object cleanup. The CI text turn runs without confinement. [Windows copy-in policy](subsystems/guest.md#windows-x64-copy-in-and-project-grants)

## Linux jail

`vis-policy::Profile` feeds Seatbelt and bubblewrap. Linux uses Landlock signal scope on ABI 6 or later. `Jail::signal_scope_gap()` reports when it is missing. WSL1 is unsupported. Load or launch failure blocks the child. Host file doors still check live rules after launch. [Linux jail rules](subsystems/guest.md#linux-bubblewrap)

Linux prefers the namespace jail. On a host that blocks unprivileged user or mount
namespaces, it uses Landlock (ABI 3 or later) and seccomp. The latter uses host paths
and PIDs. It exposes no shared `/tmp` unless granted and refuses nested path masks,
Unix socket grants, proxies, and inbound port rules. Session shells and installed
extensions run without network access in this mode. The shell can use `/dev/shm` and
run programs from the project, private scratch, `~/.local/bin`, and `~/.cargo/bin`.
It can change modes and timestamps on files you own, even outside the project. Runtime
peers and extensions still cannot change that metadata. Explicit `bind`, AF_UNIX endpoints,
terminal job groups, and shell reads from `/proc` are blocked, so `ps` does not work.
Landlock ABI 6 or later scopes signals and abstract Unix sockets. On earlier kernels
it denies signalling individual processes from inside the sandbox. Both modes stop
the entire tree. `vis-agent doctor` reports the rootless limits and names any mounted
Unix socket grants it cannot enforce.

See [Linux requirements](../resources/vis-docs/distributions.md#linux-requirements)
for the profile setup. The `linux-jail` CI job checks unprivileged namespace creation
and confined launch on Ubuntu 24.04 x64 and arm64.

The jail test checks denied writes and exercises open, off and proxy networking. With `VIS_REQUIRE_LINUX_JAIL`, missing assets or an unavailable jail fail. Without it they print `SKIP real jail test`. Invalid artifacts and other probe failures always fail.

Use a supported Linux host with `curl`, `tar`, `sha256sum` and the pinned Rust toolchain:

```sh
stage=$(mktemp -d)
bin/stage-linux-jail-test "$stage"
VIS_JAIL_TEST_RESOURCES="$stage" \
VIS_REQUIRE_LINUX_JAIL=1 \
  cargo test --locked -j2 -p vis-guest --features native --test real_jail -- --nocapture
```

The separate smoke test uses `bin/build` for Vis, a loopback provider, text and jailed `py3` turns, SIGTERM and SIGKILL recovery, and SDK 0.9.2 stream, queue and cancel:

```sh
python3 tools/e2e/live-providers.py --binary target/release/vis \
  --packages "$stage/runtimes" --resources "$stage"
```

Add `--restart` or `--graceful` for recovery. Install `vis-agent==0.9.2` in a test Python environment and use `--sdk`.

## Runtime package selection

The resolver checks `<vis-home>/runtimes/<id>/<version>/vis-runtime.json` against the checked-out descriptor revision. The root, descriptor and executable must be link-free. Discovery picks the newest version per ID. Explicit selection requires that version. Target overrides replace only listed commands. Resolution expands host paths into argv without a shell.

| Interface | Caller and runtime |
| --- | --- |
| `Package::command` | Builds argv only. Apply approved file, network and environment policy, choose a confined launcher, keep the pin immutable and confirm the reviewed session wire before eval. |
| `Package::package_command` | Selects `inspect`, `files` or `prepare` without a shell. |
| `Package::environment` | Accepts approved values. Grant returned paths read-only before launch. |
| `Launcher::run_package_tool` | Applies grants and exchanges one JSON request and reply in jail. The host checks snapshots, artifacts and approval. Both roles use the same descriptor. |
