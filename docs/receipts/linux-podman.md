# Linux jail in Podman on a Mac

## `/proc` mount probe

The Mac client was Podman 6.0.0. The rootless Podman 6.0.2 machine used the
Fedora `7.1.3-200.fc44.aarch64` kernel, with SELinux enforcing and Rosetta for
x86-64 ELF files. The machine had 12 GiB of RAM and an 80 GB disk. No machine
setting changed. The probe ran as UID 1000 with `--network none` and no host
mounts. It asked bubblewrap for nested user, PID and network namespaces and
a new procfs:

```sh
bwrap --unshare-user --unshare-pid --unshare-net --ro-bind / / \
    --proc /proc --dev /dev -- true
```

This probe uses the OS copy of bubblewrap to separate the container options.
It is not the jail release test. Count child mounts under `/proc` in
`/proc/self/mountinfo`. Read `Seccomp` in `/proc/self/status`.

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

The label and the procfs masks each prevented the nested mount in this
configuration. With the masks removed, disabling the label changed the
result from `EACCES` to success. With the label disabled, removing the masks
changed `EPERM` to success. The successful test retained seccomp. The kernel
journal did not show a matching SELinux AVC, so this test does not identify
an exact kernel hook. Nested user namespaces worked; rootful mode was not
needed or tested. Do not use the privileged control as the test setup.

The two Ubuntu 22.04 tool images later passed the same system probe, as
well as `unshare --user --map-root-user --mount --pid --fork --net true`.
Both reported UID 1000, `CapEff: 0000000000000000` and `Seccomp: 2`.
Rosetta ran the x64 user programs on the arm64 kernel. This check does
not compare native x64 kernel behavior.

## Released jail

The arm64 Linux check in Podman at gateway `be05b759` used the options above
and verified the stock v0.2.0 jail archive against the lock. The container
reported `CapEff: 0000000000000000` and `Seccomp: 2`. The test worker's
LX4 test passed (one test, 7.15 s). It checked review, approval, use of the
approved grants, and refusal outside those grants. This is not a native
release gate or same-home result.

After the host reboot, the arm64 run resumed in the same tool image and
used gateway `57c6e8e2`. The strict jail suite passed
5/5, with no skips, using the released library. It checked the nested
namespace, the path masks and read-only file, network off/open/proxy, tree
stop, a real pinned worker block, and bounds on package tool replies.
LX4 passed again (one test, 12.63 s). Its source directory remained
read-only when the specific write grant was approved.

The arm64 native gate passed Clippy, workspace tests and full library
tests. The process received SIGTERM before the gate finished, so there is
no pass for the command as a whole. A separate run reused its unmodified
micro executable. The required micro replay matched 754 of 754 exchanges
(no differences, unimplemented exchanges or unstaged inputs).

The x64 v0.2.0 library also passed a direct ABI 1 smoke test in the same
Podman setup under Rosetta. `visjail_spawn` with `VISJAIL_CONFINED`, nested
user and PID namespaces, `--proc /proc`, `--unshare-net`, and a read-only
bind started `/bin/sh`. It read the fixture, could not write it, and reported
a different network namespace from the observer. `visjail_wait` reported
exit zero. A second pair of runs used `--network none` with the same library
and arguments. The rootless defaults failed at the procfs mount with
`EACCES`; the two options passed. This is a released-library test, not the
x64 gateway test.

A separate x64 check at gateway `cdfd2662` passed LX4 with the stock
jail and the test worker (one test, 66.44 s). It kept both Podman
options and the default seccomp filter. The x64 time includes execution
under Rosetta on the shared machine, not elapsed time on a native x64
kernel.

The strict `real_jail` suite in the same x64 check passed 5/5, with no
skips (5.06 s). It checked the namespace, tree stop, path masks and
network policy, a block in the pinned worker, and the tool reply limit.
Both Clippy commands passed. The workspace test command exited 101:
two loopback OAuth tests timed out. The Codex device worker
hit its 8 s limit; the Copilot Enterprise test hit its 12 s limit.
All nine OAuth tests passed (16.43 s) with one test thread in a
separate run. The native gate stopped before the SDK and replay checks.
The serial result does not replace the gate result or establish what
happens on a native x64 kernel.

The full Linux check exited 1. It continued to build and
verify the three archives without a size override. Same-home upgrade
and rollback with the TUI passed. The released workers
stopped with the gateway and retained saved state across restart.
The first 600-second soak stopped early on a broken loopback pipe.
A repeat of that soak passed.
See [soak](../SOAK.md).

## SDK on arm64

The pinned SDK ran against the same `vis-micro` build with both staged
runtime packages and the stock jail. It passed 62 of 64 tests, with no
skips (535.99 s). In both HTTP and stdio tests for cancellation during a
native extension wait, the turn reached `cancelled`. The test still found a
process when it used `os.kill(pid, 0)` with the PID from Activity. This does
not establish that the worker survived. A diagnostic run selected those two tests and read the PID from
the failing assertion. Both reported PID 2 from the jail. In the container
PID namespace, PID 2 was `sleep`, the test container's holder process. The
SDK probes that process, not the jailed worker. The strict jail suite passed
its tree-stop test. The complete Linux native gate is still open. To check a
jailed process from outside the jail, the SDK needs a process
identity in the observer's namespace. Do not remove the jail PID namespace
to make the SDK test pass.

A second arm64 run at `734ec383` exited 1 in `bin/check --native-only`.
LX4 passed. Both SDK suites again passed 62/64 with no skips;
they failed the same two tests. The Micro suite ran in 520.69 s and the
Full suite in 510.19 s. The development Small standard library binaries
measured 8,898,984 bytes for Micro and 10,448,360 bytes for Full. Both
referenced GLIBC symbols up to `GLIBC_2.34`.

## SDK on x64

A separate run at `cdfd2662` used both packaged executables after the
native gate stopped. Each SDK suite passed 62/64, with no
skips: Micro took 892.25 s and Full took 865.59 s. The same HTTP and
stdio cancellation tests failed after they saw the cancelled status.
They reported the same worker-alive assertion as on arm64. The x64 run
did not repeat the arm64 PID diagnostic. No SDK test or jail rule changed.

The required Micro replay on the test archive reported 747 matches and
seven differences. The archive had version `0.0.2-linux-check` and
reported that the gateway was behind. The normal Small build used the
default `dev` version and measured 11,218,856 bytes. With that build at
the same source commit, the required replay matched 754/754, with no
differences, unimplemented exchanges or unstaged inputs. This is a
separate replay result, not a Linux native gate pass.

## Worktree check on macOS

`VIS_BUILD_JOBS=2 bin/check` exited zero at `734ec383`. The stable
host Micro and Full files were 8,166,544 and 9,481,184 bytes. The SDK
quick check passed four tests for each edition. Micro matched 754 of 754
required native exchanges. Full matched 89; 13 model exchanges did not
have staged inputs. The Micro browser boot measured 400,286 gzip bytes,
and the Chromium checks passed. The optional Windows cross tools and
browser model inputs were not available. This is a macOS gate result,
not a Linux SDK or release result.

After the rebase on `fb088196`, the two-job command also exited zero at
`cdfd2662`. The boot payload was 396,087 gzip bytes. Stable host Micro
and Full measured 8,183,136 and 9,481,264 bytes. The SDK quick checks,
Micro replay and the available Full and browser checks passed. The same
optional inputs were not available. The Linux proof changes do not enter
the product binaries or browser package.

After the second rebase, `VIS_BUILD_JOBS=2 bin/check` exited zero at
`dd79ad58` on base `f476d86d`. Required Micro replay matched 754/754;
Full matched the same 89 available exchanges. The SDK quick checks passed
4/4 in each edition and the Chromium gate passed. Stable host files were
8,183,136 and 9,481,264 bytes; Micro browser boot was 396,087 gzip bytes.
The optional Windows cross and browser model checks were not run. The
Linux size table is historical: `SIZES` is unchanged from `f476d86d`.
