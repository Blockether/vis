# Release bundles

`bin/release` builds and verifies native archives for `vis`.

## Native bundles

Build from a clean checkout on the target host. For `--cross`, install the target linker and Rust standard library, then run `bin/test-release` on the target host.

```sh
bin/release
```

| Setting | Behavior |
| --- | --- |
| Target | Defaults to the host Rust target. Uses the Cargo lockfile and a stripped build of `vis-agent` for `vis`. |
| `--output` | Defaults to `target/release-artifacts/<target>/` for the archive, the bootstrap `vis-agent-<target>` (`.exe` on Windows) and `SHA256SUMS`. |
| `--version` | Numeric version. Defaults to the workspace version locally. The executable, health response and build stamp agree. |
| Verification | Archives are checked before publication. A matching host also runs a loopback text turn from each extracted archive. Cross-builds check files only. |
| `--inference-stub` | Skips archive checks for local tests without `bin/stage-inference`. Keep stub archives local. GitHub Actions rejects them. |
| `VIS_RELEASE_CACHE` | Directory of jail archives, e.g. `v0.2.2/vis-jail-darwin-arm64.tar.gz` and `v0.2.2/vis-jail-windows-x64.zip`. Cached files need the pinned SHA-256. |

Run `bin/test-release` without arguments to test the packer without builds or downloads. [Size reports](SIZE.md).

| Target | Runner | Archive |
| --- | --- | --- |
| `aarch64-apple-darwin` | macOS arm64 | `tar.gz` |
| `aarch64-unknown-linux-gnu` | Linux arm64 | `tar.gz` |
| `x86_64-unknown-linux-gnu` | Linux x86-64 | `tar.gz` |
| `x86_64-pc-windows-msvc` | Windows x86-64 | `zip` |
| `aarch64-pc-windows-msvc` | Windows arm64 | `zip` |

Archives start with `vis-<version>-`. On Intel Macs, `install.sh` stops with an unsupported host error. Linux GNU bundles need a case-sensitive output volume. The pinned jail and native packages load glibc. Ubuntu 22.04 release builds check every ELF file against glibc 2.35. The Ubuntu 24.04 CI smoke test skips the release ABI check.

### Rust toolchains

Query the target default with `bin/build --release-std <target>`. macOS arm64 and Linux GNU releases use the small standard library. Windows uses stable Rust. The packer rejects musl targets.

```sh
rustup toolchain install "$(cat rust-toolchain-small)" --profile minimal --component rust-src
```

| Setting | Behavior |
| --- | --- |
| `rust-toolchain.toml` | Stable Rust for debug, unverified release targets, unit tests and lint. Keep it installed. |
| `VIS_RELEASE_STD=stable` | Stable release build. `bin/check` defaults to this fallback. |
| `VIS_RELEASE_STD=small bin/check` | Checks small binaries. A panic prints the message and source file to standard error. The source line, column and Rust backtrace are omitted. |
| macOS arm64 | Small uses pinned LLD with safe identical code folding. Stable uses the normal macOS linker. Both rerun the machine outliner four times with the same SDK and deployment target. |

## Layout

```text
vis-agent-native                  # vis-agent-native.exe in a Windows ZIP
vis-agent-native.build            # <version> <full commit> <track> <UTC ISO instant>
vis-tui                           # terminal client (apps/vis-tui); vis-tui.exe on Windows
LICENSE
manifest.json                    # target, edition, source commit, runtime pins, file digests
runtimes/<id>/<version>/         # packages built from the runtime lock
vis-jail/prebuilds/<platform>/    # pinned release, with digest files and licenses
vis-docs/                        # optional pinned manual
inference/                       # vis only; manifest, libraries and licenses
```

| Sidecar | Details |
| --- | --- |
| Manual | Stage at `target/manual/$(bin/manual-id)` or use `bin/release <target> --manual-dir <directory>`. The stage includes validated manuals from locked runtime packages. Vis serves `/docs` without changing the executable. The packer checks the pin and rejects symlinks. |
| Inference | `bin/stage-inference <target>` writes `target/inference/<target>/inference/`. Its `manifest.json` gives the Rust target and each sibling file's `{file, bytes, sha256}`. The packer checks libraries, licenses, sizes and digests. Only `vis` loads these files. |
| Jail | Linux includes bubblewrap and libcap licenses and source archives. Windows x64 and arm64 include v0.2.1 `visjail.dll` and `visjail-ui.exe` for guarded copy-in in `runtime ID ...`. Session and extension worker transport needs Unix, so Windows omits the locked default session package. Linux and macOS load jail files beside the active executable. Native loaders check their pins. `SHA256SUMS` covers delivery. |
| Version | `vis-agent version` prints `vis-agent <version>`, matching `protocol.version` in `GET /healthz`. `/v1/health` is undefined. `protocol.build` is the first 12 hex digits of the Git commit. The stamp uses the full commit and track `release` for stable or `beta` for prerelease. |

## Install with vis-agent

`crates/host/vis-agent` builds the engine, installer and updater in one binary. Archives name it `vis-agent-native`. The scripts download the verified bootstrap and run `vis-agent install` for the latest stable release.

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

The public command runs the selected engine via Unix `exec` or starts it and waits on Windows. The engine finds the jail, runtimes, inference and `vis-tui` beside its file. On Unix the command raises the open-file limit to 65536, capped at the hard limit.

An update copies the new engine to the command path. Windows first moves the running command to `vis-agent.exe.old-<id>`. The next start deletes it, or a hidden helper deletes it after uninstall.

`uninstall` removes the command, `.old-*` copies, old launchers, desktop apps with a Vis bundle ID and desktop data. It removes `$VIS_HOME`, or only `$VIS_HOME/install` with `--keep-data`. It removes the `PATH` line or user `Path` entry it added.

### Desktop app

| Setting | Behavior |
| --- | --- |
| Source | `VIS_DESKTOP_REPO_SLUG` (default `Blockether/vis`) or `VIS_DESKTOP_RELEASES=<dir>` with the same local layout. The asset must match its release's `SHA256SUMS`. |
| Asset | `vis-companion-<version>-<platform>.<ext>`. Suffixes are `macos-universal.dmg`, `linux-x64.AppImage`, `linux-arm64.AppImage`, `windows-x64.msi` and `windows-arm64.msi`. |
| Install | `$VIS_HOME/install/desktop/[beta/\|dev/]<platform>/<version>`. `current` selects the version. Installs without admin access. `hdiutil` and `ditto` copy `Vis.app`. `msiexec /a` unpacks the MSI into an administrative image. |
| macOS copy | `/Applications` by default. Override with `VIS_APPLICATIONS_DIR` or leave it empty to skip. |
| Run | `gateway desktop --` keeps the local gateway up while the app runs. |
| Update | Refreshes the installed app on the same track, or installs the selected `desktop` component. Failures warn. Dev builds `apps/vis-companion` from dev source with `npm`. |

### Release workflow

| Job | Behavior |
| --- | --- |
| Build | Manual dispatch or `v*` tag. Uses the same standard library selector as `bin/release` and uploads artifacts for five targets. Bundles `apps/vis-tui` via `--tui` or `VIS_RELEASE_TUI`. |
| Version | `vX.Y.Z` supplies `X.Y.Z`. Other Actions builds need the `version` input (`VIS_RELEASE_VERSION`) to avoid the `Cargo.toml` placeholder. |
| Install | Stages a local release folder and runs `install.sh` or `install.ps1` on each OS, including both Windows targets. Linux install does not ask for elevated privileges or change host security settings. Test Linux with and without unprivileged namespaces. When neither namespaces nor Landlock are available, `vis-agent doctor` reports the refusal. |
| Smoke | `tools/e2e/release-smoke.py` starts the installed gateway on its own port and runs a session text turn and jailed tool turn against a scripted loopback provider. Without a runtime package with `py3`, it runs text only. It also checks a prompt typed before the session opens in a pty (Windows ConPTY via `pywinpty`), then updates and uninstalls. |
| Publish | On a `v*` tag, `publish` waits for `ready`, which needs the preceding jobs. It attaches archives, both install scripts and one `SHA256SUMS` to the tag's existing draft. Published releases are immutable. Manual runs are dry runs. |
| Runners | macOS arm64 uses the local `vis-macos-arm64` runner, with a home per job and no cache from the shared user home. CI runs the full check, Linux jail tests and Windows smoke nightly and on manual dispatch. Push and pull request run the small check. |

Create the tag and draft before publishing. The `publish` job replaces the draft's notes with the
tag's `CHANGELOG.md` section from `xtask changelog notes <tag>`. The section comes from the
`Changelog:` and `Breaking:` commit trailers; see `.agents/skills/vis-release/SKILL.md`.

```sh
gh release create vX.Y.Z --draft --verify-tag
```

## TestFlight

The product tag builds the desktop Companion installers. To ship that version to iOS testers, run this from the same commit on a Mac with the signing credentials:

```sh
cd apps/vis-companion
npm run release:ios:store -- --audience all
```

The script takes the version from the workspace and the build number from Git. It uploads the signed app, sets What to Test, links the external groups, and submits for Beta App Review. In App Store Connect, check the version, build number, and internal and external testing states. Public testers get the build after Apple approves it.

## macOS signing

`bin/release` calls `bin/sign-macos-release` before hashing the staged engine. Set `VIS_MACOS_SIGNING_IDENTITY` to sign and verify. An unset identity prints a skip message. For local checks on a staging copy, use ad hoc signing.

```sh
bin/sign-macos-release --adhoc "$staged_engine"
codesign --verify --strict "$staged_engine"
```

For distribution, run `bin/sign-macos-release --notarize <zip>` on a signed ZIP. Set the signing identity and `VIS_ASC_KEY_ID`, `VIS_ASC_ISSUER_ID` and `VIS_ASC_KEY_PATH`. The helper uses only these credentials and requires `Accepted`. The release operator verifies Developer ID and Apple notarization. The helper leaves pinned sidecars alone. Ticket stapling, publishing and identity setup are separate.

## Runtime packages on a new home

On macOS or Linux, stage packages in a fresh test home.

```sh
bin/stage-runtime-packages <test-vis-home>
```

| Step | Behavior |
| --- | --- |
| Build | The packer and staging command read `contract/engine/runtimes.lock`. Each runtime repo builds at its exact pin with unchanged scripts that verify published native assets. The release manifest records pins and marks unavailable Windows packages. `bin/release` prints the missing revisions. |
| Install | Copy the archive's `runtimes/` tree into the new home. The archive leaves the launcher in place. Standalone staging refuses to replace installed versions. |
| Discover | `vis_guest::native::discover_installed` calls `Package::discover_at` under `$VIS_HOME/runtimes/<id>/<version>` without executing code or reading `PATH`. List descriptors with `vis runtime list`. |
| Run a session | Select a package with a session role via `POST /v1/sessions` or the `runtime` setting. Session creation records the version and tree digest. The gateway checks the pin before launching the selected package in a jail. |
| Run a command | `vis runtime ID [ARGS...]` needs a declared command. Proxy-dependent commands are unavailable. |
| SDK | Use pinned workers. `bin/sdk-source` selects the pinned session runtime's SDK. |

Bundles carry no tokenizer. Prompt inspection shows bytes/4 estimates and, when the routed provider has a count endpoint, scales them to its count. From source, run `bin/test-env stage` and set `VIS_GATEWAY_RESOURCES` to the stage's `resources` directory.

## Test a release archive

Use a 3.11+ interpreter with `tomllib`. Put it first on `PATH` on Ubuntu 22.04.

| Command or flag | Checks |
| --- | --- |
| `bin/test-release <archive> --verify-only` | Archive checksum, file manifest, runtime pins and inference sidecars. Keep `SHA256SUMS` beside the archive. |
| `--text-only` | Also runs a loopback text turn on the target. |
| `--runtime-only` | Session package, jail and checkpoint restore without the TUI. |
| `--sdk-python` | An interpreter with the SDK answers guest input. |

Stage a model cache before the full `vis` test. On macOS or Linux, add the launcher and TUI for managed testing.

```sh
bin/test-release "$archive" --launcher "$launcher" --tui "$tui" \
  --model-cache "$model_cache"
```

The managed test extracts to a new directory and checks package discovery, text and jailed tool turns, operator input and restart restore. It also checks Parakeet ASR in `vis` using the staged sidecars and model cache. It uses a loopback provider.

## Local soak check

```sh
python3 tools/e2e/soak.py "$vis_archive" --turns 180 --seconds 1800 \
  --output target/soak.json
```

[Soak setup and reported metrics](SOAK.md).
