# Native jail and file doors

On macOS, `vis_tools::jail::Jail::load(resources, scratch)` checks `vis-jail/prebuilds/<platform>/libvisjail.dylib` and its `.sha256` sidecar. It loads a private copy under a scratch parent guests cannot change. Use the staged library, independent of `PATH` and runtime packages.

`contract/engine/resources/vis-jail/release.json` pins the tag, commit and archive digests. For a local test, use staged resources. The loader checks the library and its digest sidecar against the compiled pin.

Run the launcher tests on macOS with the staged jail resources. The tests need no runtime package or gateway state.

```sh
VIS_JAIL_TEST_RESOURCES="$resources" \
cargo test --locked -j2 -p vis-tools --features native --test real_jail -- --ignored --test-threads=1
```

`PolicyProvider` supplies a fresh `Profile` per confined spawn. `Profile::for_worker` limits the request to the exact control socket, verified boot files and host-owned log directory. `LaunchStdio` passes output files separately from `std::process::Command`. Only reviewed explicit environment values cross the launcher. Failed confinement blocks launch.

`files::Authority` supplies live policy, held paths, inode identities and the extension access gate. `FileDoor::open` checks identity and opens existing regular files relative to directories without following links. Use `resolve` only for previews. `CheckedFile::rewrite` writes the checked inode. The edit tool owns content matching and results.

## MCP stdio

Approved stdio commands run as the gateway user in a separate process group, with normal file and network access. Stop and timeout reap the process. Run commands and settings you trust. Share admin credentials only with trusted clients.

Set global `jail.mcp_stdio: true` to enforce the session root file policy and disable the child's network. Project settings and argv cannot bypass it or add access. HTTP MCP is independent.

## Linux and macOS: live paths

Both load the pinned C library with arguments from `vis_tools::jail` (`linux.rs`, `macos/seatbelt.rs`, `abi.rs`, `process.rs`).

### Linux: namespaces and Landlock

Native leaf jobs require `namespace_leaf_no_tasks` and working user namespaces.
Vis uses `visjail_spawn_v2` with `VISJAIL_LEAF_NO_TASKS`, a private network
namespace, the reviewed entry, system libraries and an empty writable run
directory. It passes no arguments, environment or extra descriptors. The jail
blocks new processes and threads. Never retry a leaf as a session or under
Landlock. Vis requires `namespace_private_ipc`. Each namespace job has
private System V queues, semaphores and shared memory. Landlock blocks
System V IPC calls. These worker checks do not enable multi-user admission.

Linux ABI 3 uses a setup process from a sealed executable memfd. All launches need trusted procfs and an already dumpable launcher (value 1). Do not relax host policy to make a launch succeed. Serialize changes to that policy with launch. A namespace launch acknowledges supervisor setup, not guest readiness. Resolve `--chdir` in the guest. Keep `/usr` read-only. Refuse a missing literal write deny under a writable parent (10004).

| Area | Rule | Test or gap |
| --- | --- | --- |
| Namespaces and devices | `--die-with-parent`, a fresh `/proc`, a synthetic `/dev` and `--unshare-pid` to stop detached descendants. The helper creates the user and mount namespaces. | `linux_jail_confines_every_process_and_never_falls_back`, `linux_jail_stops_a_confined_tree`. No per-device matrix. |
| System roots and executable files | The broad read-only system roots apply to general tools and runtime workers at literal mount points. The profile does not express a restricted executable rule or loader-only mounts. | **Gap:** the worker test proves launch, not executable isolation. |
| File grants and aliases | Resolve grants, bind only readable paths, refuse a missing write path unless below a writable directory, and recreate links outside mounted trees. Do not bind a socket directory again if a writable parent already contains it. `Profile::for_worker` compares boot paths and the control socket with host-owned paths. | `refuses_missing_write_grant_outside_writable_roots`; the worker test covers the control socket. |
| Denies and root | After grants, remount literal write denies read-only, hide read denies behind a read-only empty directory or `/dev/null`, mask denied executables at existing aliases, and remount `/` read-only. Glob entries present at launch are expanded. A newly created match in a writable tree is not masked. | `locks_masks_and_root_after_mounts`, `linux_jail_enforces_path_masks_and_network`. |
| Temporary files | The compiler adds host `/tmp` and its configured temporary directory as writable binds. A read-only mask can override a bind. | No temporary-grant test. |
| IP network | Off without inbound ports unshares the network. Open uses host networking. The C bridge gives a private network for an exact proxy port or the first inbound port. There is no separate direct-loopback allow list. A zero first inbound or proxy port is refused. | `linux_jail_enforces_path_masks_and_network` covers off, open and proxy. No inbound test. |
| Local sockets and keys | Unix socket access follows path mounts, not a per-socket network filter. An explicit keychain grant can bind the XDG session bus and set its address. The profile can name an exact control socket; Linux accesses it through the mounted path. | The worker test covers the socket. No bus test. |
| Landlock, seccomp and quotas | The C helper uses Landlock ABI 6 signal scope when available and warns when it is not. Without user namespaces the Landlock profile uses file rules and seccomp. Package protocol deadlines and reply bounds are not kernel limits. | `linux_jail_confines_every_process_and_never_falls_back` and `confined_package_tool_runs_one_request_and_limits_its_reply`. No signal-scope test across independent jails. |
| Environment and working directory | The native call gets only reviewed explicit values and non-interactive defaults. It removes blocked names and adds the bus address only for its grant. It requires absolute program and directory paths and also passes `--chdir`. | `copies_only_reviewed_explicit_environment_and_applies_defaults`. |
| Worker exit and stop | Use the library to signal and wait for the namespace supervisor. A hard stop tears down the PID namespace. Landlock alone covers the initial group, not detached processes. Worker-only stop is refused. | `linux_jail_stops_a_confined_tree`; `extension-services.py --linux-worker-lifetime` checks both workers between completed calls in one live turn, then after gateway SIGKILL. |

### macOS: Seatbelt

| Area | Rule | Test or gap |
| --- | --- | --- |
| Baseline and process launch | The profile imports `system.sb`, denies by default, and allows fork, sysctl reads and POSIX semaphores. Execution starts allowed and only the deny list limits it. There is no restricted executable root. | **Gap:** no restricted executable proof. The worker test proves launch only. |
| Reads and executable writes | The general system roots apply to every profile. Boot paths get explicit read-only grants; no automatic write deny exists for exact executable files. | **Gap:** the general file tests do not prove a restricted worker rule. |
| File grants and tmp | Grant metadata on parents and aliases, read subtrees, write subtrees, and exact missing leaves with valid parents. The host supplies the temporary directory and file grants. | `real_seatbelt_allows_one_write_and_blocks_denied_paths` covers a writable leaf and denied paths. No temporary-root test. |
| Denies | Subtree denies and anchored regex rules follow the allow rules. An executable deny needs `process-exec*`. A read deny also applies a write deny. | `real_seatbelt_allows_one_write_and_blocks_denied_paths`; no test for write-only access through a read deny. |
| Devices and `/proc` | No Linux pseudo-filesystems. Explicit device literals for null, zero, entropy and terminal I/O; terminal ioctl rule for `/dev/tty` and `/dev/ttysNNN`. | The terminal launcher uses the rule; no per-device test. |
| IP network | Open allows all. Off denies outbound and allows loopback inbound plus listed public inbound ports. Proxy adds the exact localhost port, then optional direct loopback and port denies. Zero proxy and inbound ports are refused. | No real macOS IP matrix in `real_jail.rs`. |
| Unix sockets and Keychain | Exact Unix connects and socket directory bind/connect rules. A keychain grant adds paths and three Mach services. | The worker test exercises the socket; no Keychain test. |
| Environment, quotas and stop | An explicit environment and working directory, with no kernel quota in this ABI. The host strips blocked keys. Child signals are permitted only in the same sandbox. The owner Mach mark identifies descendants beyond the process group; forced tree stop uses the owner sweep, and terminal stop also targets its own process group. | `copies_only_reviewed_explicit_environment_and_applies_defaults`, `stop_worker_then_clean_up_its_detached_descendants`. |

## Windows x64: copy-in and project grants

Windows x64 and arm64 use [vis-jail v0.5.1][windows-jail] on Windows 11 or Server 2022 without a service or driver.

| Area | Pinned Windows policy |
| --- | --- |
| Token and UI | A new AppContainer profile per context. A full AppContainer, not LPAC, so sockets work; the firewall still blocks every connection out of the container. `registryRead` is the only capability. Access follows Windows ACLs; the name does not prevent registry writes allowed by an object's ACL. Each context gets a private window station and desktop. Access to other UI objects still depends on Windows ACLs. |
| Job Objects | A context job and a job for each launch both set `KILL_ON_JOB_CLOSE`. No CPU, memory, or active-process quota is set. The process is created suspended, assigned to both jobs, then resumed. Main-process reaping terminates its descendants. Both stop requests terminate the launch job; worker-only stop is not supported. |
| Files and ACLs | A new, empty work folder on a local fixed drive contains `app`, `work` and `tmp`. The host copies staged application inputs into new relative paths. The library pins source objects and refuses reparse points, links, device names, network volumes and ambiguous paths. Staging does not change or copy source ACLs. First launch seals `app` for read and execute. The profile can write in `work` and `tmp`, which have private ACLs and low-integrity write labels. The Windows profile has its own folders and registry storage. |
| Program and cwd | No PATH search. The provider checks absolute executables against the staged app, System32 and Program Files. A relative cwd starts under private `work`. The provider checks an absolute cwd against the private work folder or a granted root. |
| Network and host authority | No direct network, inbound port or credential-store grant. With a proxy port, a relay in the same AppContainer listens on loopback and forwards to a host Unix socket, which reaches the gateway proxy. The provider rewrites `127.0.0.1:<proxy>` in the environment to the relay port. A native caller can grant a checked local project root before seal. No Windows translation of Unix live-path policy exists. |
| Environment | The complete explicit environment replaces the host environment. Names cannot be empty, contain an equals sign, or repeat ignoring case. The provider overrides `SystemRoot` with the OS Windows directory and `TEMP`, `TMP`, `LOCALAPPDATA` with private locations under `tmp`. The host adds `USERNAME` and `USERDOMAIN` from its process token and `COMPUTERNAME` from its environment when the command does not set them. |
| Stdin and terminal | Standard pipes have separate stdout/stderr unless merged. ConPTY requires positive rows and columns up to 32767 and combines output in one duplex stream. The process inherits only the required desktop and stream handles. A package CLI gets stdin only when approved for the exact digest. |
| Close | Terminate and wait for descendants; close pipes, console and desktop; remove the project grants and AppContainer profile. The work folder remains for the host to collect output. Retry a failed close. The jobs kill descendants on a host crash, but the work folder and profile can remain. |

`WindowsJail::load` verifies `visjail.dll` and `visjail-ui.exe` against pinned hashes and sidecars. It loads a private copy with restricted DLL lookup and requires ABI 1, copy-in fields and `host_grant`. `WindowsJail<Preparing>` accepts `stage` and grants. `seal` returns `WindowsJail<Sealed>` for `spawn`, which returns `WorkerProcess` with Windows streams. The loader refuses Wine before any AppContainer call. A failed jail blocks launch.

`vis-tools` with `native` uses a fresh context for each session peer, model shell, package tool, loose extension worker and hardened MCP stdio server. Direct network profiles fail. Proxy profiles reach the session proxy through the relay. The model shell supplies a `sitecustomize` shim: `os.devnull` names a scratch file, because no AppContainer can open NUL, and `os.mkdir(mode=0o700)` keeps the inherited ACL.

Before seal, call `WindowsJail::grant_project_root` per approved absolute root. It grants a writable ACL and low-integrity label. Overlaps, drive roots and the Windows directory fail and prevent seal. Grant individual project roots and close the jail to revoke them. Unix held-inode rules use a different API.

| Shell path | Behavior |
| --- | --- |
| `WindowsJail::spawn_powershell` | Confined PowerShell 7 under Program Files with `-NoProfile -NonInteractive -Command` and optional ConPTY. Maps `VIS:` to the cwd because the container cannot list its ancestors. |
| Gateway `powershell` verb | `vis_tools::powershell` invokes `pwsh.exe` under Program Files with `-OutputFormat Text` and an encoded script. It maps `VIS:` and preserves exit status. System32 PowerShell 5.1 cannot launch in the jail. |
| Identity | The container cannot query LSA. `whoami.exe` alone fails with “The handle is invalid” and `[Environment]::UserName` is empty. The jail omits `lpacIdentityServices` to withhold SSPI identity. The shell's `whoami` prints `domain\user` from `USERDOMAIN` and `USERNAME` without arguments and runs `whoami.exe` with them. Use `$env:USERNAME` in scripts. |
| Staged programs | Outside System32 and Program Files, stage at `runtime/<name>`. The original directory is readable and first on `PATH` for DLLs and runtime homes such as Python's. Package tools start in private `work` because read-only roots cannot be a cwd. |
| Final path | `GetFinalPathNameByHandle` returns access denied even in granted roots. Python `Path.resolve(strict=True)` fails. Resolve another way and check existence. |

`.github/scripts/check --full` checks and lints installed Windows GNU LLVM targets. Install matching LLVM-MinGW and set the target Cargo linker and C compiler. Test LPAC, ACLs, desktops, console size, pipes and Job Object cleanup on real Windows with checked sidecars and a supported runtime per role. Wine can check refusal and non-jail paths.

[windows-jail]: https://github.com/Blockether/vis-jail/blob/ded1472d7313edd7ce14504c9811f4af4e3ee361/visjail_windows.c
