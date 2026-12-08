# Linux jail in Podman on a Mac

## `/proc` mount probe

| Setting | Value |
| --- | --- |
| Podman | Mac client 6.0.0, rootless VM 6.0.2 |
| VM | Fedora kernel `7.1.3-200.fc44.aarch64`, SELinux enforcing, Rosetta for x86-64 ELF, 12 GiB RAM, 80 GB disk. VM settings stayed fixed. |
| Probe | System bubblewrap, UID 1000, `--network none`, no host mounts. Count child mounts in `/proc/self/mountinfo` and read `Seccomp` in `/proc/self/status`. |

```sh
bwrap --unshare-user --unshare-pid --unshare-net --ro-bind / / \
    --proc /proc --dev /dev -- true
```

| Changes to the rootless container | Mounts under `/proc` | Result |
| --- | ---: | --- |
| None | 12 | Permission denied (`EACCES`) |
| `unmask=/proc/*` | 0 | `EACCES` |
| `seccomp=unconfined` | 12 | `EACCES` |
| Both unmask and seccomp changes | 0 | `EACCES` |
| `label=disable` | 12 | Operation not permitted (`EPERM`) |
| Both label and seccomp changes | 12 | `EPERM` |
| `label=disable` and `unmask=/proc/*` | 0 | Pass, `Seccomp: 2` |
| Privileged (diagnostic control only) | — | Pass |

Use `label=disable` with `unmask=/proc/*` and keep seccomp enabled. Privileged mode was a diagnostic control. Nested user namespaces worked in rootless mode. The kernel journal had no matching SELinux AVC to identify the hook.

Both Ubuntu 22.04 tool images passed the probe and `unshare --user --map-root-user --mount --pid --fork --net true`. Both showed UID 1000, `CapEff: 0000000000000000` and `Seccomp: 2`. Rosetta runs x64 userspace on an arm64 kernel.

## Released jail

| Gateway | Check | Result |
| --- | --- | --- |
| arm64 `be05b759` | Locked stock v0.2.0 jail, rootless options above | `CapEff: 0000000000000000`, `Seccomp: 2`. LX4 review, approval, use of grants and denial outside grants passed (1 test, 7.15 s). |
| arm64 `57c6e8e2` | Same tool image after host reboot, released library | Strict suite 5/5, zero skips. Covered nested namespaces, path masks, read-only file, network off/open/proxy, tree stop, pinned worker block and reply bounds. LX4 passed (1 test, 12.63 s). Source stayed read-only with the specific write grant. |
| arm64 `57c6e8e2` | Native gate | Clippy, workspace and full library tests passed. SIGTERM stopped the gate before completion. |
| x64 `cdfd2662` | LX4, stock jail and test worker, default seccomp plus both Podman options | Passed (1 test, 66.44 s under Rosetta). |
| x64 `cdfd2662` | Strict `real_jail` | 5/5, zero skips, 5.06 s. Covered namespace, tree stop, path masks, network policy, pinned worker block and reply limit. |
| x64 `cdfd2662` | Native gate | Both Clippy runs passed. Workspace tests exited 101. Codex device OAuth timed out at 8 s and Copilot Enterprise at 12 s. All 9 OAuth tests passed in 16.43 s with one test thread. The gate stopped before SDK checks. |
| x64 `cdfd2662` | Full Linux check | Exited 1. Built and verified all three archives. Same-home upgrade and rollback with the TUI passed. Released workers stopped with the gateway and retained state across restart. The 600-second soak hit a broken loopback pipe and passed on retry. |

The stock x64 v0.2.0 library passed a direct ABI 1 smoke test under Rosetta. `visjail_spawn` with `VISJAIL_CONFINED`, nested user and PID namespaces, `--proc /proc`, `--unshare-net` and a read-only bind started `/bin/sh`. The shell read the fixture, couldn't write it and had a separate network namespace. `visjail_wait` returned exit zero. With `--network none`, rootless defaults failed with `EACCES` at the procfs mount. The two Podman options fixed it.

[Soak results](../SOAK.md).

## SDK on arm64

| Build | SDK results |
| --- | --- |
| Initial `vis-micro` with both staged runtime packages and stock jail | 62/64, zero skips, 535.99 s. |
| `734ec383` Micro and Full | Both 62/64, zero skips. Micro 520.69 s, Full 510.19 s. LX4 passed. `bin/check --native-only` exited 1. |
| `734ec383` development Small standard library | Micro 8,898,984 bytes, Full 10,448,360 bytes. Both referenced symbols through `GLIBC_2.34`. |

In both HTTP and stdio tests, cancellation during a native extension wait reached `cancelled`. The assertion still found a process with `os.kill(pid, 0)` using the Activity PID. Both failures reported jail PID 2, which was the holder `sleep` in the observer's container. The strict jail tree-stop test passed. The SDK needs a process identity from the observer's namespace. Keep the jail PID namespace.

## SDK on x64

After the gate stopped at `cdfd2662`, both packaged executables passed 62/64 SDK tests with no skips (Micro 892.25 s, Full 865.59 s). The same two cancellation tests reached `cancelled` and failed the worker-alive assertion. The PID diagnostic ran only on arm64.

## Worktree check on macOS

`VIS_BUILD_JOBS=2 bin/check` exited zero in each row. SDK quick checks passed 4/4 per edition. Optional Windows cross tools were unavailable.

| Gateway | Base | Stable Micro / Full bytes |
| --- | --- | --- |
| `734ec383` | — | 8,166,544 / 9,481,184 |
| `cdfd2662` | `fb088196` | 8,183,136 / 9,481,264 |
| `dd79ad58` | `f476d86d` | 8,183,136 / 9,481,264 |

The x64 Micro build with the small standard library and default `dev` version measured 11,218,856 bytes at `cdfd2662`. The test archive version was `0.0.2-linux-check`.
