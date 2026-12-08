# Native jail and file doors

On macOS, `vis_jail_native::Jail::load(resources, scratch)` checks the staged
`vis-jail/prebuilds/<platform>/libvisjail.dylib` and its `.sha256` sidecar. It
loads the checked bytes from a private host directory. The host must give it a
scratch parent that guest processes cannot change. Do not load a jail library
from `PATH` or let a package select the library.

Vis pins `vis-jail` v0.2.2 at `9ebe8038d206e8e90db3efbff389c2da8cdf6b63`.
Use the Vis build resources if available. To prepare a local test on arm64,
get the `vis-jail-darwin-arm64.tar.gz` release asset from `Blockether/vis-jail`.
Before extraction, compare its SHA-256 digest with
`91f27dcb7ac10c60b3ab46264c40be5c56b4ab7b4ec5f10db183b259292fa258`.
Copy the regular `libvisjail.dylib` archive member to
`vis-jail/prebuilds/darwin-arm64/` under the test resource root. Write the
library digest to `libvisjail.dylib.sha256` in the same directory. The loader
checks both against the pinned library digest. The test does not need the
real gateway or its state directory.

Use a temporary resource root and an installed session runtime package.
`VIS_TEST_SESSION_PACKAGE` points to the directory that holds `vis-runtime.json`.
Run the tests on macOS:

```sh
VIS_JAIL_TEST_RESOURCES="$resources" \
VIS_TEST_SESSION_PACKAGE="$session_package" \
cargo test -j2 -p vis-jail-native --test real_jail -- --ignored --test-threads=1
```

The host supplies a new `Profile` for each confined spawn through
`PolicyProvider`.
Use `Profile::for_worker` to limit the worker's request to the exact control
socket, verified boot files and a host-owned log directory. `LaunchStdio`
carries the host output files separately from `std::process::Command`. Only
explicit, reviewed environment values cross the launcher. The launcher does
not inherit the terminal environment or fall back to an unconfined spawn.

For host-side file tools, implement `files::Authority` with the live policy,
held paths and inode identities, and the extension access gate. Use
`FileDoor::open` for an existing regular file. It checks stable identity, then
uses directory-relative opens that do not follow links. `resolve` is for
preview only, not for authority to open later. `CheckedFile::rewrite` writes
the checked inode; an edit tool still owns its content match and edit result.

## MCP stdio

The native gateway runs an approved MCP stdio
command as a local program in its own process group. Its filesystem and
network access are those of the gateway user. Stop and timeout reap the
owned process. Install only commands and configurations that you trust.
Do not share administrative gateway credentials with untrusted clients.

To confine these commands, set `jail.mcp_stdio: true` in the gateway's global
configuration. This setting uses the existing workspace file
policy and disables network access in the child. Project settings and
process arguments cannot turn it off or add file access. HTTP MCP does not
use this setting.

## Linux and macOS: live paths

Both hosts load the pinned `vis-jail` C library. The arguments come from
`linux.rs`, `macos/seatbelt.rs`, `abi.rs` and `process.rs` in `vis-jail-native`.
The tests named here are evidence for the stated parts, not for untested rules.

### Linux: bubblewrap

| Area | Rule | Test or gap |
| --- | --- | --- |
| Namespaces and devices | `--die-with-parent`, a fresh `/proc`, a synthetic `/dev` and `--unshare-pid` to stop detached descendants. The helper creates the user and mount namespaces. | `linux_jail_namespace_feature`, `linux_jail_stops_a_confined_tree`. No per-device matrix. |
| System roots and executable files | The broad read-only system roots apply to general tools and runtime workers at literal mount points. The profile does not express a restricted executable rule or loader-only mounts. | **Gap:** the worker test proves launch, not executable isolation. |
| File grants and aliases | Resolve grants, bind only readable paths, refuse a missing write path unless below a writable directory, and recreate links outside mounted trees. Do not bind a socket directory again if a writable parent already contains it. `Profile::for_worker` compares boot paths and the control socket with host-owned paths. | `refuses_missing_write_grant_outside_writable_roots`; the worker test covers the control socket. |
| Denies and root | After grants, remount literal write denies read-only, hide read denies behind a read-only empty directory or `/dev/null`, mask denied executables at existing aliases, and remount `/` read-only. Glob entries present at launch are expanded. A newly created match in a writable tree is not masked. | `locks_masks_and_root_after_mounts`, `linux_jail_enforces_path_masks_and_network`. |
| Temporary files | The compiler adds host `/tmp` and its configured temporary directory as writable binds. A read-only mask can override a bind. | No temporary-grant test. |
| IP network | Off without inbound ports unshares the network. Open uses host networking. The C bridge gives a private network for an exact proxy port or the first inbound port. There is no separate direct-loopback allow list. A zero first inbound or proxy port is refused. | `linux_jail_enforces_path_masks_and_network` covers off, open and proxy. No inbound test. |
| Local sockets and keys | Unix socket access follows path mounts, not a per-socket network filter. An explicit keychain grant can bind the XDG session bus and set its address. The profile can name an exact control socket; Linux accesses it through the mounted path. | The worker test covers the socket. No bus test. |
| Landlock, seccomp and quotas | The C helper uses Landlock ABI 6 signal scope when available and warns when it is not. It does not use Landlock for file policy, install a seccomp filter, or set per-launch CPU or memory limits. Package protocol deadlines and reply bounds are not kernel limits. | `linux_jail_namespace_feature` and `confined_package_tool_runs_one_request_and_limits_its_reply`. No signal-scope test across independent jails. |
| Environment and working directory | The native call gets only reviewed explicit values and non-interactive defaults. It removes blocked names and adds the bus address only for its grant. It requires absolute program and directory paths and also passes `--chdir`. | `copies_only_reviewed_explicit_environment_and_applies_defaults`. |
| Worker exit and stop | Bubblewrap has parent-death handling. A dedicated spawn thread owns each package launch until cleanup. Root signal plus the private PID namespace stops the tree. Worker-only stop is refused. | `linux_jail_stops_a_confined_tree`; `extension-services.py --linux-worker-lifetime` checks both workers between completed calls in one live turn, then after gateway SIGKILL. |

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

The gateway uses [vis-jail v0.2.2][windows-jail] on Windows x64 and arm64. The Unix pin
is unchanged. The Windows provider requires Windows 11 or Server 2022.
It does not install a service or driver.

| Area | Pinned Windows policy |
| --- | --- |
| Token and UI | A new AppContainer profile per context. The launch opts out of `ALL APPLICATION PACKAGES` (LPAC). `registryRead` is the only capability. Access follows Windows ACLs; the name does not prevent registry writes allowed by an object's ACL. Each context gets a private window station and desktop. Access to other UI objects still depends on Windows ACLs. |
| Job Objects | A context job and a job for each launch both set `KILL_ON_JOB_CLOSE`. No CPU, memory, or active-process quota is set. The process is created suspended, assigned to both jobs, then resumed. Main-process reaping terminates its descendants. Both stop requests terminate the launch job; worker-only stop is not supported. |
| Files and ACLs | A new, empty workspace on a local fixed drive contains `app`, `work` and `tmp`. The host copies staged application inputs into new relative paths. The library pins source objects and refuses reparse points, links, device names, network volumes and ambiguous paths. Staging does not change or copy source ACLs. First launch seals `app` for read and execute. The profile can write in `work` and `tmp`, which have private ACLs and low-integrity write labels. The Windows profile has its own folders and registry storage. |
| Program and cwd | No PATH search. The provider checks absolute executables against the staged app, System32 and Program Files. A relative cwd starts under private `work`. The provider checks an absolute cwd against the private workspace or a granted root. |
| Network and host authority | No direct or proxy-only mode, inbound port, credential-store grant, or Unix socket. A native caller can grant a checked local project root before seal. A runtime CLI approval that requests network or host directories is still refused. No Windows translation of Unix live-path policy exists. |
| Environment | The complete explicit environment replaces the host environment. Names cannot be empty, contain an equals sign, or repeat ignoring case. The provider overrides `SystemRoot` with the OS Windows directory and `TEMP`, `TMP`, `LOCALAPPDATA` with private locations under `tmp`. The host adds `USERNAME` and `USERDOMAIN` from its process token and `COMPUTERNAME` from its environment when the command does not set them. |
| Stdin and terminal | Standard pipes have separate stdout/stderr unless merged. ConPTY requires positive rows and columns up to 32767 and combines output in one duplex stream. The process inherits only the required desktop and stream handles. A package CLI gets stdin only when approved for the exact digest. |
| Close | Terminate and wait for descendants; close pipes, console and desktop; remove the project grants and AppContainer profile. The workspace remains for the host to collect output. A failed close can be retried. The jobs kill descendants on a host crash, but the workspace and profile can remain. |

`WindowsJail::load` checks both `visjail.dll` and `visjail-ui.exe` against pinned
hashes and sidecars. It loads a private copy with a restricted DLL search path
and requires ABI 1, the copy-in fields and `host_grant`. The state is in the
type. `load` gives a `WindowsJail<Preparing>`: `stage` copies files and the
grant methods add roots. `seal` gives a `WindowsJail<Sealed>`, which only
spawns. Thus a copy or a grant after the first spawn does not compile.
`spawn` returns the common `WorkerProcess` interface with Windows streams.
The launcher requires confinement. It refuses to open a jail on Wine, before
any LPAC call. It does not start a process outside the jail.

On Windows, the `native` feature of `vis-tools` uses this copy-in path for the
session worker, the model shell, package tools, loose extension workers and
hardened MCP stdio servers. The host opens a new jail context and grants the
profile roots before each spawn. The jail has no network. The host refuses
profiles that ask for direct network access. A proxy profile runs with no
network. There is no TCP or unconfined fallback.
Call `WindowsJail::grant_project_root` once for each approved absolute project
root, before spawn. The ABI adds a writable ACL grant and a low integrity
label. It refuses overlapping roots, a drive root and the Windows directory.
A failed grant makes `seal` fail for that context. Close the jail to revoke the
grants. Do not grant a broad directory such as a user home. This is not the
Unix held-inode file API.

`WindowsJail::spawn_powershell` uses PowerShell 7 below Program Files with
`-NoProfile -NonInteractive -Command`. The script first maps the drive `VIS:`
to the working directory, because the jail cannot list its ancestors. It uses
the same confined spawn path and can use ConPTY. The gateway shell route uses
`vis_tools::powershell`, not this method.

On native Windows the model shell verb is `powershell`, as in Vis 466419bf5.
`vis_tools::powershell` gives the PowerShell 7 argv: `pwsh.exe` below Program
Files, `-OutputFormat Text` and an encoded script. The script maps the drive
`VIS:` to the working directory and keeps the exit code. Windows PowerShell 5.1
from System32 does not start in the jail.

An LPAC process cannot ask LSA for its account name. `whoami.exe` without
arguments fails with "The handle is invalid", and `[Environment]::UserName` is
empty. The jail does not get the `lpacIdentityServices` capability, because it
gives the process the user's SSPI identity. The shell script defines a
`whoami` function: without arguments it writes `domain\user` from
`USERDOMAIN` and `USERNAME`. With arguments it starts `whoami.exe`. Use
`$env:USERNAME` in scripts.

A program outside System32 and Program Files is staged below the jail as
`runtime/<name>`. The jail reads its original folder, and that folder comes
first on `PATH`. The loader takes the program's DLL files from there, and a
runtime such as Python finds its home next to its DLL. A package tool runs in
the private work folder, because the provider does not start a process in a
read-only root.

An LPAC process cannot get the final path of an open handle, also in a granted
root. `GetFinalPathNameByHandle` fails with access denied, so Python's
`Path.resolve(strict=True)` fails. A jailed program must resolve paths without
the final-path call and check that they exist.

`bin/check` checks and lints the workspace for each installed Windows GNU LLVM
target. Install the matching LLVM-MinGW compiler and set the Cargo linker and
C compiler for that target. A successful cross build does not prove LPAC
creation, access under the real ACLs, the private desktop, console sizing,
active pipe I/O, or descendant death under Job Objects. Those tests need real
Windows, the checked sidecar, and a supported runtime for each worker role.
Wine can test the refusal and the non-jail paths; it cannot prove the LPAC
policy.

[windows-jail]: https://github.com/Blockether/vis-jail/blob/9ebe8038d206e8e90db3efbff389c2da8cdf6b63/visjail_windows.c
