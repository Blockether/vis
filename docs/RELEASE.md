# Release bundles

| Target | `vis-micro` | `vis` |
| --- | --- | --- |
| Native | `bin/release` | `bin/release` with staged inference libraries |
| Web | `bin/web-package` writes `target/web` | `bin/web-package --full` writes `target/web-full` |

Serve each web edition as static files on its own origin. Only `vis` has
a browser boot size limit. The engine probe is not part of either web edition.

## Web archives

```sh
bin/release --with-web
bin/release --web-only
```

`--with-web` adds `vis-micro-<version>-web.tar.gz` and
`vis-<version>-web.tar.gz` to the two native assets in the host target
folder. One `SHA256SUMS` file covers all four. `--web-only` writes the two
web assets to `target/release-artifacts/wasm32-unknown-unknown/` instead.
The web build needs the Rust Wasm target, Node, and npm or staged engine
packages. Stage the manual in `target/manual/$(bin/manual-id)` before the
web build, or pass its directory with `--manual-dir`. The manual is a lazy asset.
See [web hosting](WEB-HOSTING.md) for the origin, headers and upgrade rules.
Verify an archive with `bin/test-release <archive>
--verify-only`. The verifier checks the archive checksum and each file
hash. It also checks that the boot and route Wasm modules have the same
pair stamp. It does not open a browser. Extract each archive into its own
empty directory, then run `node web/browser-release.mjs <directory>` to
check startup from a static origin. Set `VIS_WEB_PACKAGE_OUT` to that directory
to replay golden cohorts with `web/browser-golden.mjs`. For cohorts that use
an actual native host, set `VIS_BROWSER_RUNTIME_PACKAGES` and
`VIS_BROWSER_NATIVE_RESOURCES` to the root of the extracted native bundle.
Set `VIS_BROWSER_SNAPSHOT_NATIVE` to its gateway executable.

Supply `VIS_WEB_MODEL_ARCHIVES` at build time to include the permitted
pinned packs. `VIS_WEB_MODEL_FILES` supplies individually pinned VibeVoice
TTS files. Without a pack, the full release includes the runtime but
reports that model as unavailable. See [model staging and
qualification](subsystems/inference.md#full-browser-speech) and review the model and
engine license notices before public hosting.

## Native bundles

Build both editions on a host that matches the Rust target. For a cross-build,
use `--cross` with the target linker and Rust standard library. Each pinned
runtime repository owns the tools that build its package. Verify the archive on a host that can run it.

```sh
bin/release
```

Without a target, the command selects the host Rust target. The command uses
the Cargo lockfile and separate stripped builds of the `vis-agent` binary for
`vis-micro` and `vis` (`full`). It writes two archives, the bootstrap binary
`vis-agent-<target>` (`.exe` on Windows) and `SHA256SUMS` to
`target/release-artifacts/<target>/`. Use `--output` to select a different output
folder, or `--version` to select a numeric version instead of the workspace
version. The packer verifies both staged archives before it moves them into the
output directory. On a matching host, it also runs a loopback text turn from
each extracted archive. A cross-build verifies the files but does not execute
them. Local inference stubs skip these checks. The executable, health response
and build stamp use the same release
version. Use `--inference-stub` for a **local** archive test if `bin/stage-inference`
is not yet available. Do not distribute that archive. GitHub Actions refuses it.
`VIS_RELEASE_CACHE` may name a directory with the original jail archives.
Use the release tag as the subdirectory, for example
`v0.2.1/vis-jail-darwin-arm64.tar.gz` or `v0.2.1/vis-jail-windows-x64.zip`.
A cached archive must pass the same pinned SHA-256 check as a download.
Run `bin/test-release` to test the packer without builds or downloads.
`vis-micro` has no executable size limit. The packer prints the size of each
executable.

Both native editions use the small standard library by default on the
macOS and Linux GNU release targets. Windows uses stable Rust. The packer
does not support musl targets. See `bin/build --release-std <target>` for
the default on one target. Install the nightly from `rust-toolchain-small` and its
standard library source before building on a small target:

```sh
rustup toolchain install "$(cat rust-toolchain-small)" --profile minimal --component rust-src
```

Keep the stable toolchain in `rust-toolchain.toml` installed. It builds debug
artifacts and unverified release targets. `VIS_RELEASE_STD=stable` selects the
stable release. `bin/check` checks this fallback by default. Use
`VIS_RELEASE_STD=small bin/check` to check the small binaries and the small
browser build. Unit tests and lint still use stable Rust. The small
native build logs the panic message and source file to standard error before
it stops. It does not keep the source line and column or a Rust backtrace.
The optional small Wasm build still traps without a Rust panic log.
The arm64 macOS small build uses the pinned Rust linker (LLD) with safe
identical code folding. The stable build keeps the usual macOS linker.
Both builds rerun the LLVM machine outliner four times. This shares
repeated instructions without changing the macOS SDK or deployment
target. Other targets do not use these options.

The full edition runs `bin/stage-inference <target>`, which writes
`target/inference/<target>/inference/`. Its `manifest.json` identifies the
Rust target and lists `{file, bytes, sha256}` for each sibling file. The
packer checks the libraries, licenses, and each size and digest. Only `vis`
loads from this adjacent directory.

| Target | Runner | Archive |
| --- | --- | --- |
| `aarch64-apple-darwin` | macOS arm64 | `tar.gz` |
| `aarch64-unknown-linux-gnu` | Linux arm64 | `tar.gz` |
| `x86_64-unknown-linux-gnu` | Linux x86-64 | `tar.gz` |
| `x86_64-pc-windows-msvc` | Windows x86-64 | `zip` |
| `aarch64-pc-windows-msvc` | Windows arm64 | `zip` |

Vis does not support Intel Macs. On an Intel Mac, `install.sh` stops with an error.

Each filename starts with `vis-micro-<version>-` or `vis-<version>-`. Linux
uses glibc: the pinned jail and native packages load glibc shared libraries.
The glibc floor is 2.35. The release builds in Ubuntu 22.04 containers and checks each ELF
file in the bundle against that limit. Use a case-sensitive output volume for
GNU bundles. The Ubuntu 24.04 CI smoke test does not
check the release ABI. See [SIZE.md](SIZE.md) for budgets.

The release workflow runs on manual dispatch and on a `v*` tag. It uploads
Actions artifacts for all five targets. It uses the same standard library selector as
`bin/release`. The Windows arm64 job uses `--micro-only`, because no inference library
for Windows arm64 is pinned. This option writes only the micro archive
and its checksum. Use a separate output directory if the full archive exists.
The workflow does not create tags or drafts. The full
check, Linux jail tests, and Windows smoke test run each
night and on manual CI dispatch. Push and pull request run the small check.

## Layout

```text
vis-agent-native                  # vis-agent-native.exe in a Windows ZIP
vis-agent-native.build            # <version> <full commit> <track> <UTC ISO instant>
vis-tui                           # terminal client (apps/vis-tui); vis-tui.exe on Windows
LICENSE
manifest.json                    # target, edition, source commit, runtime pins, file digests
runtimes/<id>/<version>/         # packages built from the runtime lock
vis-jail/prebuilds/<platform>/    # pinned release, with digest files and licenses
vis-docs/                        # optional pinned manual, both editions
inference/                       # vis only; manifest, libraries and licenses
```

To include the gateway manual, stage it in `target/manual/$(bin/manual-id)`
or pass its directory to `bin/release <target> --manual-dir <directory>`. The
stage includes validated manuals from the locked runtime packages. Both
binaries serve that sidecar at `/docs`. It does not change the executable or
browser startup bundle. The packer checks the pin and refuses symbolic links.

The Linux jail directory includes the bubblewrap and libcap licenses and source
archives. Windows x64 and arm64 ship `visjail.dll` and `visjail-ui.exe` from v0.2.1. The
`runtime ID ...` command uses this guarded copy-in provider. The session and
extension worker transport still requires Unix, and the Windows archive does
not include the locked default session package. The Linux and macOS jail resource
root is the directory of the active executable. The native loaders verify their
own pins; `SHA256SUMS` protects the delivery of the archives.

`vis-agent version` prints `vis-agent <version>` with the same version as
`protocol.version` in `GET /healthz`. The contract does not define
`/v1/health`. `protocol.build` is the first 12 hexadecimal
characters of the Git commit. The stamp uses the full commit and the
`release` track for a stable version, `beta` for a pre-release.

## Install with vis-agent

The `vis-agent` binary is the engine, the installer and the updater in one
file. The crate is `crates/host/vis-agent`. `bin/release` builds it once for
each edition: `vis-micro`, and `vis` with the `full` feature. The archive keeps
the name `vis-agent-native`. On macOS, Linux and Windows, install the newest
stable release with a short script. The script downloads
`vis-agent-<target>` (the `vis-micro` binary), checks it against the
`SHA256SUMS` of the release, and then runs `vis-agent install`:

```sh
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

```powershell
irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex
```

The scripts send their arguments to `vis-agent install`. `VIS_AGENT_TAG`
selects the release of the downloaded binary. You can also download a
`vis-agent-<target>` binary yourself and run `vis-agent install`.

| Command | Result |
| --- | --- |
| `vis-agent install` | Copy the command to `--install-dir` (default `VIS_INSTALL_DIR`, else `~/.local/bin`, or `%LOCALAPPDATA%\Vis\bin` on Windows). Install a release and add the folder to `PATH`. |
| `vis-agent update` (`upgrade`) | Install the newest build of the recorded track. This also replaces the command. |
| `vis-agent switch list\|release\|beta\|dev\|vX.Y.Z\|beta-<commit>\|<commit>` | Show or select a build. |
| `vis-agent rollback` | Select the previous build. |
| `vis-agent uninstall [--yes] [--keep-data] [--dry-run]` | Stop the gateway and remove what the installer made. |
| `vis-agent tui` | Start the terminal client with a local gateway. |
| `vis-agent desktop [--track T] [--update] [--no-gateway]` | Install and open the Companion desktop app. |

The options of `install` and `update` are `--track release|beta|dev`,
`--version vX.Y.Z|beta-<commit>` (install only; `update` takes the tag as an
argument), `--edition vis-micro|vis`, `--components tui,web,desktop|all|none`,
`--runtimes all|none|<ids>` and `--keep-gateway`. `install` also takes
`--install-dir` and `--no-modify-path`.

State is in `$VIS_HOME/install`. The default is `~/.vis/install`, or
`%LOCALAPPDATA%\Vis\install` on Windows:

```text
install.json          # the command path, the edition, and the PATH entry that install added
track                 # release, beta or dev
components            # for example tui,web
runtimes              # all, none or runtime IDs
selected              # <stamp>[ rollback=<bundle>] bundle=<bundle>
bundles/<tag>.<edition>.<id>/   # unpacked archives; the selected and the rollback bundle stay
src/, tui-src/        # dev track source checkouts
```

The release source is GitHub (`VIS_REPO_SLUG`, default
`Blockether/vis`). `release` follows `releases/latest`. `beta` reads
the asset `installer/native-beta`. `GH_TOKEN` or `GITHUB_TOKEN` goes only to
`api.github.com`. `VIS_AGENT_RELEASES=<dir>` reads a local folder instead:
`<dir>/<tag>/<asset>`, `<dir>/latest` and `<dir>/installer/native-beta`.
The tests use this folder.

An update finds the archive name in `SHA256SUMS`. It downloads the archive,
checks its SHA-256, and unpacks it into a staging folder with safe paths only.
It then checks `manifest.json` (target, edition, version, commit, and the size
and SHA-256 of each file). The engine must print `vis-agent <version>`. After
these checks, a rename publishes the bundle and the `selected` file changes
in one atomic write. A failed step leaves the installation unchanged. New
runtime packages go to `$VIS_HOME/runtimes`. Installed versions stay.
Before the switch, the update stops an idle managed gateway with
`gateway stop --if-idle`, unless you give `--keep-gateway`.

The public command forwards each engine command to the engine of the selected
bundle. On Unix it uses `exec`. On Windows it starts the engine and waits.
The engine finds its resources (jail, runtimes, inference, `vis-tui`) next to
its own file. An update copies the new engine to the command path. On Windows
the running command first moves to `vis-agent.exe.old-<id>`. The next start
removes that file. On Unix the command raises the open-file limit to 65536
(or the hard limit, if it is lower).

The `dev` track builds the `main` branch with Cargo: the gateway from
`VIS_GATEWAY_REPO_URL` and the terminal client from `VIS_REPO_URL`
(`apps/vis-tui`). It needs Git and Cargo. It does not need a JDK. The dev
bundle uses the resources of the release bundle that was selected before it.

The desktop app comes from the Vis releases (`VIS_DESKTOP_REPO_SLUG`,
default `Blockether/vis`), or from `VIS_DESKTOP_RELEASES=<dir>` with the same
folder layout. The asset is `vis-companion-<version>-<platform>.<ext>`:
`macos-universal.dmg`, `linux-x64.AppImage`, `linux-arm64.AppImage` or
`windows-x64.msi`. It must match the `SHA256SUMS` of its release. The app goes
to `$VIS_HOME/install/desktop/[beta/|dev/]<platform>/<version>`, and the file
`current` in that folder names the selected version. No step needs an
administrator: `hdiutil` and `ditto` copy `Vis.app` from the disk image, and
`msiexec /a` unpacks the MSI into an administrative image. On macOS the app is
also copied to `/Applications` (`VIS_APPLICATIONS_DIR`; an empty value turns
this off). The command starts the app through `gateway desktop --`, so the
local gateway stays up while the app runs. The `dev` track builds
`apps/vis-companion` from the dev source with `npm`. An update refreshes the
installed app of the same track, or installs it when the `desktop` component
is selected. A failed desktop step only gives a warning.

`uninstall` removes the command, the old `.old-*` copies, the old launcher
files, `$VIS_HOME` (or only `$VIS_HOME/install` with `--keep-data`), the
desktop app copies with a Vis bundle ID, and the desktop app data. It removes
the `PATH` line or the user `Path` value only if `install` added it. On
Windows the running command cannot be deleted. It moves to
`vis-agent.exe.old-<id>`, and a hidden helper deletes it after the command ends.

The release workflow builds, verifies and installs the archives, and uploads
them as workflow artifacts. A manual run is a dry run: it never publishes. A build
on a tag `vX.Y.Z` takes the version `X.Y.Z` from the tag. Another build needs
the `version` input (`VIS_RELEASE_VERSION`). In GitHub Actions, `bin/release`
refuses to build without one of the two, so an archive cannot get the
placeholder version of `Cargo.toml`. The `install` job puts the archives in a
local release folder and runs `install.sh` or `install.ps1` on each operating
system, Windows x64 and arm64 included. On Linux, where AppArmor restricts user
namespaces, `vis-agent doctor` must report it, and `vis-agent apparmor` must fix
it with a profile for the installed engine. `tools/e2e/release-smoke.py` then uses
the installation: it starts the installed engine as a gateway on its own port,
makes a session, and runs a text turn and a jailed runtime tool turn against the
loopback golden provider. The tool turn needs a runtime with the `py3` tool. A
platform with no package of that runtime runs the text turns only. On Linux the
job first allows unprivileged user namespaces, as the jail needs them. Then it opens a session with the installed command in
a pseudo terminal (a pty, or a ConPTY from `pywinpty` on Windows). It types a
prompt at once, before the session opens, and checks that the prompt becomes a
turn of that session. Then the job updates and uninstalls. The `ready` job
needs all of these jobs. On a `v*` tag, the `publish` job needs `ready`. It
attaches the archives, `install.sh`, `install.ps1` and one `SHA256SUMS` to the
draft release of the tag. It refuses a release that is not a draft, because a
published release is immutable. Make the draft first:

```sh
gh release create vX.Y.Z --draft --verify-tag
```

The macOS arm64 jobs run on the local Mac (`vis-macos-arm64`). Each job gets its
own home, and the job does not save the Cargo cache of the shared user home.

The release workflow builds `vis-tui` from `apps/vis-tui` and adds it to each
native archive (`--tui` or `VIS_RELEASE_TUI`).

## macOS signing

`bin/release` calls `bin/sign-macos-release` before it hashes the staged
engine. With `VIS_MACOS_SIGNING_IDENTITY` set, the helper signs the engine
with that identity and checks the signature. Without it, the helper prints a
skip message. `--adhoc` is for a local verification of a staging copy, not
for distribution. The helper does not modify pinned runtime or jail files.

```sh
bin/sign-macos-release --adhoc "$staged_engine"
codesign --verify --strict "$staged_engine"
```

To submit a signed distribution ZIP, run `bin/sign-macos-release --notarize
<zip>` with the signing identity and `VIS_ASC_KEY_ID`, `VIS_ASC_ISSUER_ID`,
and `VIS_ASC_KEY_PATH` in the environment. The helper uses only these explicit
credentials and requires Apple to return `Accepted`. The command does not sign
pinned sidecars, staple a ticket, publish an archive or provision identities.
Developer ID and Apple notarization require release operator verification.

## Runtime packages on a new home

`vis_guest_native::discover_installed` reads installed packages using
`Package::discover_at` in `$VIS_HOME/runtimes/<id>/<version>`. It does not
run code or search `PATH` during discovery. Session workers start only from
the selected descriptor and use `vis-runtime/1` inside the jail.

To stage the locked packages separately on macOS or Linux, use a new state
directory:

```sh
bin/stage-runtime-packages <test-vis-home>
```

The packer and this command read `contract/engine/runtimes.lock`. They run
unchanged package build scripts at the exact source commits. Those scripts
verify the published native assets. The release manifest records each pin.
`bin/release` lists the locked revisions that have no package for a Windows
platform, and the manifest of that platform marks them unavailable. The archive leaves the launcher unchanged. Copy its
`runtimes/` tree
into a new test home; standalone staging refuses to replace an installed
version.

Use `vis-micro runtime list` to see the installed descriptors. A session can
select a runtime ID through `POST /v1/sessions` or the `runtime` setting. The
package must declare a session role. The gateway records its version and tree
digest when it creates a session and checks the pin before it starts a worker.
A package can also declare a command for `vis-micro runtime ID [ARGS...]`.
Commands that require a proxy are not available in this build.

Do not substitute unpinned workers. For an SDK client test, `bin/sdk-source`
selects the SDK of the pinned session runtime.

The macOS and Linux bundles carry the `o200k_base` vocabulary in
`tokenizer/`. The gateway verifies its SHA-256 and loads it on the first prompt
inspection. It does not fetch files at runtime. For a build from source, run
`bin/golden stage` and set `VIS_GATEWAY_RESOURCES` to the stage's `resources`
directory to use the prompt inspector with the staged runtime.

## Test a release archive

The test scripts need an interpreter with `tomllib` (3.11 or later). Put
this interpreter first on `PATH` when the test host is Ubuntu 22.04. Run
`bin/test-release <archive> --verify-only` to check the archive checksum,
file manifest, runtime pins, and inference sidecars. Keep `SHA256SUMS` next to
the archive. On the target, `--text-only` also runs a loopback text turn.
Use `--runtime-only` to check the session package, jail, and checkpoint restore
without the TUI. A full test of `vis` needs a model cache staged in advance.
For the macOS or Linux managed test, add the launcher and TUI:

```sh
bin/test-release "$archive" --launcher "$launcher" --tui "$tui" \
  --model-cache "$model_cache"
```

This test extracts the archive into a new directory. It checks the bundled
session package, managed discovery, text and jailed tool turns, operator input,
and restart restore. For `vis` it also checks Parakeet ASR from the staged
sidecars and model cache. Add `--sdk-python` with an interpreter that has the
SDK installed to also answer guest input from the SDK. The test does
not connect to a live provider.

## Local soak check

```sh
python3 tools/e2e/soak.py "$micro_archive" --turns 180 --seconds 1800 \
  --output target/soak.json
```

The soak uses a loopback provider, a private temporary home, and the archive's
jailed session runtime. It records startup, idle and sampled peak RSS and file
descriptor counts, SQLite size, turn counts, and restart continuity.
