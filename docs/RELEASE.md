# Release bundles

`tools/release/release` builds and verifies native archives for `vis`.

## Native bundles

Build from a clean checkout on the target host. For `--cross`, install the target linker and Rust standard library, then run `tools/release/test-release` on the target host.

```sh
tools/release/release
```

| Setting | Behavior |
| --- | --- |
| Target | Defaults to the host Rust target. Uses the Cargo lockfile and a stripped build of `vis-agent` for `vis`. |
| `--output` | Defaults to `target/release-artifacts/<target>/` for the archive, the bootstrap `vis-agent-<target>` (`.exe` on Windows) and `SHA256SUMS`. |
| `--version` | Numeric version. Defaults to the workspace version locally. The executable, health response and build stamp agree. |
| Verification | Archives are checked before publication. A matching host also runs a loopback text turn from each extracted archive. Cross-builds check files only. |
| `VIS_RELEASE_CACHE` | Directory of jail archives, e.g. `v0.2.2/vis-jail-darwin-arm64.tar.gz` and `v0.2.2/vis-jail-windows-x64.zip`. Cached files need the pinned SHA-256. |

Run `tools/release/test-release` without arguments to test the packer without builds or downloads. [Size reports](SIZE.md).

| Target | Runner | Archive |
| --- | --- | --- |
| `aarch64-apple-darwin` | macOS arm64 | `tar.gz` |
| `aarch64-unknown-linux-gnu` | Linux arm64 | `tar.gz` |
| `x86_64-unknown-linux-gnu` | Linux x86-64 | `tar.gz` |
| `x86_64-pc-windows-msvc` | Windows x86-64 | `zip` |
| `aarch64-pc-windows-msvc` | Windows arm64 | `zip` |

Archives start with `vis-<version>-`. On Intel Macs, `install.sh` stops with an unsupported host error. Linux GNU bundles need a case-sensitive output volume. The pinned jail and native packages load glibc. Release builds run on Ubuntu 24.04 and check every ELF file against glibc 2.39. The Ubuntu 24.04 CI smoke test skips the release ABI check.

### Rust toolchains

Query the target default with `tools/build --release-std <target>`. macOS arm64 and Linux GNU releases use the small standard library. Windows uses stable Rust. The packer rejects musl targets.

```sh
rustup toolchain install "$(cat rust-toolchain-small)" --profile minimal --component rust-src
```

| Setting | Behavior |
| --- | --- |
| `rust-toolchain.toml` | Stable Rust for debug, unverified release targets, unit tests and lint. Keep it installed. |
| `VIS_RELEASE_STD=stable` | Stable release build. `.github/scripts/check --full` defaults to this fallback. |
| `VIS_RELEASE_STD=small .github/scripts/check` | Checks small binaries. A panic prints the message and source file to standard error. The source line, column and Rust backtrace are omitted. |
| macOS arm64 | Small uses pinned LLD with safe identical code folding. Stable uses the normal macOS linker. Both rerun the machine outliner four times with the same SDK and deployment target. |

## Layout

```text
vis-agent-native                  # vis-agent-native.exe in a Windows ZIP
vis-agent-native.build            # <version> <full commit> <track> <UTC ISO instant>
vis-tui                           # terminal client (apps/vis-tui); vis-tui.exe on Windows
LICENSE
manifest.json                    # target, edition, source commit, runtime pins, file digests
runtimes/<id>/<version>/         # core and external runtime packages
vis-jail/prebuilds/<platform>/    # pinned release, with digest files and licenses
vis-docs/                        # optional pinned manual
```

| Sidecar | Details |
| --- | --- |
| Manual | Stage at `target/manual/$(tools/release/manual-id)` or use `tools/release/release <target> --manual-dir <directory>`. The stage includes validated manuals from staged runtime packages. Vis serves `/docs` without changing the executable. The packer checks the pin and rejects symlinks. |
| Jail | Linux includes bubblewrap and libcap licenses and source archives. Windows x64 and arm64 include v0.2.1 `visjail.dll` and `visjail-ui.exe` for guarded copy-in. Session and extension worker transport needs Unix, so Windows omits the locked default session package. Linux and macOS load jail files beside the active executable. Native loaders check their pins. `SHA256SUMS` covers delivery. |
| Version | `vis-agent version` prints `vis-agent <version>`, matching `protocol.version` in `GET /healthz`. `/v1/health` is undefined. `protocol.build` is the first 12 hex digits of the Git commit. The stamp uses the full commit and track `release` for stable or `beta` for prerelease. |

## Install with vis-agent

`crates/gateway/vis-agent` builds the engine, installer and updater in one binary. Archives name it `vis-agent-native`. The scripts download the verified bootstrap and run `vis-agent install` for the latest stable release.

```sh
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

```powershell
irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex
```

Scripts forward arguments to `vis-agent install`. Set `VIS_AGENT_TAG` to pick the bootstrap release, or download `vis-agent-<target>` and run the command yourself. The scripts verify it against the release's `SHA256SUMS`.

| Command | Result |
| --- | --- |
| `vis-agent install` | Copy the command to `--install-dir` (default `VIS_INSTALL_DIR`, else `~/.local/bin`, or `%LOCALAPPDATA%\Vis\bin` on Windows). Install a release and add the folder to `PATH`. |
| `vis-agent update` (`upgrade`) `[release\|beta\|dev\|vX.Y.Z\|beta-<commit>\|<commit>]` | Install the newest build of the recorded track, or the track or build it names, and follow that track. This also replaces the command. `--list` shows the builds. `--only gateway\|tui` builds one part on the dev track. |
| `vis-agent rollback` | Select the previous build. |
| `vis-agent uninstall [--yes] [--keep-data] [--dry-run]` | Stop the gateway and remove what the installer made. |
| `vis-agent tui` | Start the terminal client with a local gateway. |
| `vis-agent desktop [--track T] [--update] [--no-gateway]` | Install and open the Companion desktop app. |

| Option | Commands and values |
| --- | --- |
| `--track` | `install`. Values `release\|beta\|dev`. `update` takes the track as a positional argument and keeps `--track` only for older desktop apps and scripts. |
| `--version` | `install` only. Values `vX.Y.Z\|beta-<commit>`. Give the tag as a positional argument to `update`. |
| `--components` | `install`, `update`. Values `tui,web,desktop\|all\|none`. |
| `--runtimes` | `install`, `update`. Values `all\|none\|<ids>`. |
| `--keep-gateway` | `install`, `update`. Skips `gateway stop --if-idle` before the new build is selected. |
| `--only` | `update` on the dev track. Values `gateway\|tui`. |
| `--list` | `update`. Show the installed build and the published builds. |
| `--install-dir`, `--no-modify-path` | `install` only. |

State lives in `$VIS_HOME/install` (default `~/.vis/install` or `%LOCALAPPDATA%\Vis\install` on Windows).

```text
install.json          # the command path, the edition, and the PATH entry that install added
track                 # release, beta or dev
components            # for example tui,web
runtimes              # all, none or runtime IDs
selected              # <stamp>[ rollback=<bundle>] bundle=<bundle>
bundles/<tag>.<edition>.<id>/   # unpacked archives; the selected and the rollback bundle stay
src/, tui-src/        # dev track source checkouts
```

| Source | Details |
| --- | --- |
| GitHub | `VIS_REPO_SLUG` defaults to `Blockether/vis`. `release` follows `releases/latest`. `beta` reads `installer/native-beta`. `GH_TOKEN` or `GITHUB_TOKEN` goes only to `api.github.com`. |
| Local test releases | Set `VIS_AGENT_RELEASES=<dir>` with `<dir>/<tag>/<asset>`, `<dir>/latest` and `<dir>/installer/native-beta`. |
| Dev | Git and Cargo build `main` from `VIS_GATEWAY_REPO_URL` (gateway) and `VIS_REPO_URL` (`apps/vis-tui`). Dev uses the previously selected release bundle's resources. |

An update finds the archive in `SHA256SUMS`, verifies its SHA-256 and unpacks safe paths into staging. It checks `manifest.json` for target, edition, version, commit, file sizes and digests, then checks `vis-agent <version>`. It publishes by rename and writes `selected` atomically. Failed checks leave the install intact. New runtime versions join existing ones in `$VIS_HOME/runtimes`.

The public command runs the selected engine via Unix `exec` or starts it and waits on Windows. The engine finds the jail, runtimes and `vis-tui` beside its file. On Unix the command raises the open-file limit to 65536, capped at the hard limit.

An update copies the new engine to the command path. Windows first moves the running command to `vis-agent.exe.old-<id>`. The next start deletes it, or a hidden helper deletes it after uninstall.

`uninstall` removes the command, `.old-*` copies, old launchers, desktop apps with a Vis bundle ID and desktop data. It removes `$VIS_HOME`, or only `$VIS_HOME/install` with `--keep-data`. It removes the `PATH` line or user `Path` entry it added.

### Desktop app

| Setting | Behavior |
| --- | --- |
| Source | `VIS_DESKTOP_REPO_SLUG` (default `Blockether/vis`) or `VIS_DESKTOP_RELEASES=<dir>` with the same local layout. The asset must match its release's `SHA256SUMS`. |
| Asset | `vis-companion-<version>-<platform>.<ext>`. Suffixes are `macos-universal.dmg`, `linux-x64.AppImage`, `linux-arm64.AppImage`, `windows-x64.msi` and `windows-arm64.msi`. |
| Install | `$VIS_HOME/install/desktop/[beta/\|dev/]<platform>/<version>`. `current` selects the version. Installs without admin access. `hdiutil` and `ditto` copy `Vis.app`. `msiexec /a` unpacks the MSI into an administrative image. |
| macOS copy | `/Applications` by default. Override with `VIS_APPLICATIONS_DIR` or leave it empty to skip. |
| Run | `__launch desktop --` keeps the local gateway up while the app runs. |
| Update | Refreshes the installed app on the same track, or installs the selected `desktop` component. Failures warn. Dev builds `apps/vis-companion` from dev source with `npm`. |

### Release workflow

Run `gh workflow run release.yml --ref main` on the release commit before tagging.
For seven days, a tag with the same commit and version can use the verified assets
and notes. Another manual run checks the candidate without touching the draft.
Use `-f rebuild=true` to skip both candidate and terminal client reuse.

On a different commit, the workflow can still reuse all five terminal clients from
one successful manual run on `main` for seven days. The version, TUI sources,
local dependencies, contracts, embedded page, Cargo files, toolchain and build
recipe must match. The agent and Companion embed the commit, so they build again.

| Job | Behavior |
| --- | --- |
| Build | Manual dispatch or `v*` tag. Uses the same standard library selector as `tools/release/release` and uploads artifacts for five targets. Bundles `apps/vis-tui` via `--tui` or `VIS_RELEASE_TUI`. |
| Version | `vX.Y.Z` supplies `X.Y.Z`. A manual run defaults to the workspace version. Set `version` (`VIS_RELEASE_VERSION`) to override it for a dry run. |
| Install | Stages a local release folder and runs `install.sh` or `install.ps1` on each OS, including both Windows targets. Linux install does not ask for elevated privileges or change host security settings. Test Linux with and without unprivileged namespaces. When neither namespaces nor Landlock are available, `vis-agent doctor` reports the refusal. |
| Publish | On a `v*` tag, `promote` verifies the candidate or waits for `ready` to assemble a new one. It attaches archives, both install scripts and one `SHA256SUMS` to the tag's existing draft. Published releases are immutable. Manual runs are dry runs. |
| Runners | The local `vis-macos-arm64` runner builds the agent, packs and signs the Mac release and tests installation. A hosted Mac builds the TUI and runs routine CI. CI runs the full check, jail tests and Windows smoke nightly, on manual dispatch and on `v*` tags. Branch pushes and pull requests run the small check. |

Create the tag and draft before publishing. The `promote` job replaces the draft's notes with the
tag's `CHANGELOG.md` section from `vis-changelog notes <tag>`. The section comes from the
`Changelog:` and `Breaking:` commit trailers; see `.agents/skills/vis-release/SKILL.md`.

```sh
gh release create vX.Y.Z --draft --verify-tag
```

## TestFlight

After `promote` updates the draft, the product tag sends Companion to all TestFlight groups and Google Play test tracks, not production. It attaches the signed `.ipa` and `.aab` to the draft. Manual runs of `release.yml` skip both stores.

Wait for both uploads before publishing the draft. Missing credentials, an Android freeze or a failed upload fail the workflow. Check each store before retrying. Do not upload the same build twice.

The script takes the version from the workspace and the build number from Git. It uploads the signed app, sets What to Test, links the external groups, and submits for Beta App Review. In App Store Connect, check the version, build number, and internal and external testing states. Public testers get the build after Apple approves it.

## macOS signing

`tools/release/release` calls `tools/release/sign-macos-release` before hashing the staged engine. Set `VIS_MACOS_SIGNING_IDENTITY` to sign and verify. An unset identity prints a skip message. For local checks on a staging copy, use ad hoc signing.

```sh
tools/release/sign-macos-release --adhoc "$staged_engine"
codesign --verify --strict "$staged_engine"
```

For distribution, run `tools/release/sign-macos-release --notarize <zip>` on a signed ZIP. Set the signing identity and `VIS_ASC_KEY_ID`, `VIS_ASC_ISSUER_ID` and `VIS_ASC_KEY_PATH`. The helper uses only these credentials and requires `Accepted`. The release operator verifies Developer ID and Apple notarization. The helper leaves pinned sidecars alone. Ticket stapling, publishing and identity setup are separate.

## Runtime packages on a new home

The packer and staging command reuse built packages from `~/.cache/vis/runtime-builds`.
A change to the target or `tools/release/release` starts a new build. External packages also track
the repository URL and pin. The core package tracks its source digest, the build
interpreter's cache tag and the interpreter settings used to compile bytecode.
Each use checks a separate copy before packaging. Use a private, trusted directory:
the digest catches damaged files, not a malicious cache writer. Set `VIS_RUNTIME_BUILD_CACHE`
to change the directory or set it to an empty string to force a fresh build after toolchain changes.

On macOS or Linux, stage packages in a fresh test home.

```sh
tools/release/stage-runtime-packages <test-vis-home>
```

| Step | Behavior |
| --- | --- |
| Build | Build the core runtime from this checkout and external runtimes from `contract/engine/runtimes.lock`. The manifest records local source digests, external pins and unavailable Windows packages. `tools/release/release` prints the missing revisions. |
| Install | Copy the archive's `runtimes/` tree into the new home. The archive leaves the launcher in place. Standalone staging refuses to replace installed versions. |
| Discover | `vis_guest::native::discover_installed` calls `Package::discover_at` under `$VIS_HOME/runtimes/<id>/<version>` without executing code or reading `PATH`. List descriptors with `vis runtime list`. |
| Run a session | Select a package with a session role via `POST /v1/sessions` or the `runtime` setting. Sessions keep the runtime ID across updates. The gateway checks the selected package before launching it in a jail. |
| SDK | `tools/sdk-source` prints the core SDK directory in this checkout. |

Bundles carry no tokenizer. Prompt inspection shows bytes/4 estimates and, when the routed provider has a count endpoint, scales them to its count. From source, run `tools/test-env stage` and set `VIS_GATEWAY_RESOURCES` to the stage's `resources` directory.

## Test a release archive

Use a 3.11+ interpreter with `tomllib`.

| Command or flag | Checks |
| --- | --- |
| `tools/release/test-release <archive> --verify-only` | Archive checksum, file manifest and runtime pins. Keep `SHA256SUMS` beside the archive. |
