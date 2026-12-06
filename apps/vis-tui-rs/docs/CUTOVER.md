# Replace the terminal client

This plan is for the cutover on Vis `main`. It does not publish a release. It uses
`tuirs/main` at `26e9bc340` for the Rust tree and Vis `main` at `48987a9fd`
for the release and install paths. Repeat the inventory on the merged commit.

## What changes for a user

Keep `vis-agent tui`, `vis-tui`, the `tui` install component, and the archive
names. Ship one Rust `vis-tui` in each TUI archive. There is no Java Sound
library, JVM, or engine in that archive. The gateway still has its own runtime
and release. Keep `apps/vis-tui-rs/` as the Cargo workspace; remove
`apps/vis-tui/` after the checks below. Do not rename both paths in the same cut.

- `vis-agent tui` selects the matching binary and asks the selected engine to
  run `gateway tui -- <binary> <args>` for a local launch. Preserve gateway reuse,
  lease release, exit status, signal handling, and the caller's working directory.
  Remote and information commands do not start a local gateway.
- `--jvm` selects the **gateway** runtime; it does not select a different TUI.
  For dev, build the binary from the selected source checkout (`~/.vis/install/src`
  or the checkout that owns the launcher). Use `cargo build --locked --release
  -p vis-tui` from that workspace and select its output, not a random binary on
  `PATH`. State the prerequisites or print the build command if it is missing.
  Resolve a direct remote/help/version/audio launch before Java setup. A dev
  launch must work from outside the checkout. Do not build Rust on a normal launch
  of an installed release.
- Drop TUI-only `-Duser.home`, `-J-Duser.dir`, Java trust flags, Clojure classpath,
  and `clojure.main -m` dispatch. Keep them where the engine needs them. Preserve
  `HOME`/`VIS_HOME`, gateway URL and token, session runtime flags, and TLS trust
  for the Rust client. Test custom CA roots, including `VIS_CA_CERT`; Java trust
  flags cannot supply roots to Rust TLS. Do not log tokens.
- Decide who starts the local gateway. The Rust snapshot has a managed launcher
  path (`crates/vis-tui/src/main.rs`, `vis-tui-wire/src/target.rs`), but the public
  contract says direct `vis-tui` only connects. Keep gateway ownership in
  `vis-agent tui` and test that a spawned child does not start another launcher.
  Check `--gateway` and `--gateway=…`, token forms and aliases against the old CLI;
  the snapshot parser has separate-value branches, and the shell detects both forms.

## Release and installer inventory

| Path | Cutover change |
| --- | --- |
| `.github/workflows/native-release.yml` | Keep the three engine targets and their GraalVM builds. Replace both standalone TUI build steps with the locked Cargo build. Stage its binary. Preserve version, help, audio, PTY tests, Linux ABI check, macOS signing and notarization, checksums, and upload. Set `VIS_TUI_RELEASE` from the exact source `VIS_VERSION` at compile time; verify `--version` against the engine in the same bundle. The Cargo package version is not the Vis release version. |
| `bin/stage-tui-release` | Stage an executable `vis-tui` only; remove the host case switch, sibling-library checks/copy and `libjsound` archive member. Keep `VIS_TUI_BUNDLE_DIR`, target default, executable mode and asset name. Assert the exact member list and reject missing/non-executable input. |
| `bin/sign-macos-release`, `bin/vis-tui-macos.entitlements` | Change the example and both workflow invocations to sign and notarize `vis-tui` alone. Keep Developer ID, hardened runtime and the audio-input entitlement. Remove `disable-library-validation` only after confirming the Rust binary loads no out-of-team plug-in. Verify with `otool -L`, `codesign --verify --strict`, and an accepted notarization before upload. Stage the signed bytes; do not strip or rebuild after signing. |
| `bin/vis-agent` (update) | Replace the `tui_library`/`tui_check` parameter in `native_install_current` with component selection. A new complete TUI has an executable `vis-tui`; an engine-only bundle does not. Validate the archive before changing the active build. Move only the executable into a new Rust bundle. Support old bundles without moving their Java Sound file out of reach. Keep tag and checksum checks, same-build pairing, version warm-up, no-op update and atomic rollback. Keep the two legacy `libjsound` names in flat-install uninstall/cleanup until those layouts are no longer supported. |
| `bin/vis-agent` (launch) | Remove the `apps/vis-tui` JVM launch block; use a Rust child for both native and dev modes. Do not pass Java options to Rust. Preserve explicit target/info routing and same-release selection. Scope any old-launch arguments to a proved legacy format; do not determine the format from `--version` output. Keep the JVM engine classpath resolver. |
| `bin/install-vis-agent`, `.github/workflows/installer-assets.yml` | Keep `--components`, installed command names, pinned tag/hash checks, and real update delegation. Describe the component as the Rust terminal client. Test the installer-tag launcher and pinned release launchers. If a bridge needs a refreshed launcher, publish the installer assets in the approved order and document the verified refresh command. |
| `bin/release-native` | This helper stages the engine only. At the same commit, run `bin/release-tui macos-arm64`, `bin/release-tui linux-arm64`, or `bin/release-tui linux-x64` for the TUI. The Linux helper builds inside an Ubuntu 22.04 container for that target. `bin/stage-release-bundle` stays engine-only; `bin/release-checksums.py` stays generic. |
| `bin/verify-linux-abi`, `test/com/blockether/vis/release_abi_test.clj` | Keep the glibc 2.35 check and the simulated bad TUI ELF case. Run the existing check on the Rust staging directory. Add a dynamic library check and run the binary on a base image with only its documented runtime dependencies. |
| `.github/workflows/beta-native.yml`, `.github/workflows/release.yml`, `bin/verify-release-assets.py` | Keep six engine/TUI archives (three target pairs) and same-tag checksums. The verifier checks asset names, not archive contents; add archive checks at staging. Remove `classpath / apps/vis-tui` from the recovery checks for new workflows. Keep `tui / linux` and `tui / macos` job names or update the verifier. Version recovery check lists if recovery must verify old workflow runs. Review required branch checks when removing the old classpath job. |
| `build.clj`, `build/`, `bin/prepare-jvm`, `bin/require-graalvm`, `.graalvm-version` | No TUI build change to root helpers. Root `build.clj` already treats the TUI as a separate executable. Keep the GraalVM CE pin and checks for the engine. Delete the TUI's own `build/vis_tui/build.clj`, `deps.edn` aliases, and `resources/META-INF/native-image/com.blockether/vis-tui/{native-image.properties,reachability-metadata.json}` with the old app. Its Lanterna, native imaging jar, and GraalVM audio packing are not needed by Rust. |
| `runtimes.lock`, `bin/stage-runtime-packages` | No TUI pin or runtime package. These ship execution runtimes selected by the engine; do not add `vis-tui` to them or change runtime selection. |

### Upgrade across the archive change

The active install is under the command directory (default `~/.local/bin`) or
`${VIS_HOME:-$HOME/.vis}/install` for a launcher owned by Git. A `vis-agent-native.build`
record selects `.vis-native-bundles/release.*`, or the old flat layout. The
record also holds a rollback selection. The engine and the TUI must come from
the same selected bundle. Do not fall back to `PATH` when a paired bundle
omits `tui`. The paired installer does not create a public `vis-tui` symlink. Start the
client with `vis-agent tui`. To connect without the launcher, run `vis-tui`
from the `.vis-native-bundles/release.*` directory in the final `bundle=` field
of the active stamp. Run the gateway separately.

**An installed old launcher rejects a new binary-only archive before publishing
the new launcher.** The current paired launcher also re-execs the selected
bundle's launcher before handling `update`. A fresh install with a new
bootstrap does not prove that `vis-agent update` works from an old release.

The bridge updater accepts both formats. The engine archive has `tui=rust`
in its build stamp when its peer archive contains only `vis-tui`. Check the
SHA256SUMS at that tag before using the marker. With no marker, check for the
old platform's Java Sound file. Do not add a dummy library to a Rust archive.

The `v0.9.2` updater rejects the binary-only archive without changing the
active bundle. Publish the bridge launcher and install script to the
`installer` tag before the first release with a Rust-only archive. After that
release is available, refresh a default stable installation with this command:

```sh
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash
```

Use the same install directory and `VIS_HOME` if they differ from the defaults.
Keep `--track beta` if you want to update to a beta. The installer checks the
bootstrap launcher against the installer checksum and runs that launcher for
this update, not the launcher from the active paired bundle. The release bundle
takes over routine launches after the update. The upgrade fixture loads the
`v0.9.2` launcher with `git show` and exercises flat and paired installations.
A local check also used the released v0.9.2 terminal archive and the staged
macOS Rust archive with a local asset server. Old flat and paired launchers
refused the Rust archive; the exact refresh command installed it. The bridge
also installed the old archive, and paired rollback worked in both directions.
A paired launcher that already contains the bridge can use `vis-agent update`
directly. Ship the bridge in a Java Sound release first to make this path available.
Set `VIS_TEST_TUI_RELEASE_ARCHIVE` to the host archive from `bin/release-tui`
to test the packaged executable instead of a test program.

Test old flat and old paired installs to the new release, a skipped bridge,
new installs of old pinned tags, old-to-new and new-to-old rollback, beta
and stable, `--keep-gateway`, component add/remove, and uninstall with and
without `--keep-data`. A failed checksum, invalid marker, or incomplete bundle
must leave the active selection and rollback ref unchanged. Do not remove
older bundle files when a running client or rollback needs them.

## Build targets and limits

| Target | Build and proof |
| --- | --- |
| `linux-x64` | `x86_64-unknown-linux-gnu` on `ubuntu-22.04`. Install `pkg-config` and `libasound2-dev` for `cpal`. Check `ldd`/ELF needed libraries and require `libasound2` on the Ubuntu 22.04 runtime image. Run the actual binary, including on a headless host. |
| `linux-arm64` | `aarch64-unknown-linux-gnu` on `ubuntu-22.04-arm`, with the same ALSA packages and checks. Prefer native CI to a cross linker/sysroot; the local helper may use the target container. |
| `macos-arm64` | `aarch64-apple-darwin` on the existing Apple-silicon runner. Build the standalone TUI with `MACOSX_DEPLOYMENT_TARGET=11.0`. Check the Mach-O load command. A paired install also needs the OS version of its engine. Run the signed binary on its oldest supported macOS version before release. Check microphone and playback on a real host in addition to headless diagnostics. |

Only these three targets ship. The Companion Intel and Windows installers
do not provide a CLI or a terminal client.

Pin the exact toolchain in `apps/vis-tui-rs/rust-toolchain.toml` (the cutover
input names rustc `1.100.1`; validate that pin on all three runners). `rust-version`
in `Cargo.toml` is just the minimum. Install rustup with a pinned CI setup,
`rustfmt` and `clippy` in test jobs. Before replacing `HOME`, export
`RUSTUP_HOME=${RUSTUP_HOME:-$HOME/.rustup}` and
`CARGO_HOME=${CARGO_HOME:-$HOME/.cargo}` to `GITHUB_ENV` and put `$CARGO_HOME/bin`
on `GITHUB_PATH`. The fix is `1b13bca5b`, present in `9afb0d783`; retain it or
set explicit job-local homes. Smoke tests still use an empty Vis state directory.
Cache by host, target, toolchain and `Cargo.lock`. Build only `-p vis-tui` for
release; do not stage `tuidiff`, test fonts, goldens, or build caches.

Proposed first size limit: at most **20 MiB** signed/stripped executable and
**10 MiB** compressed TUI archive per target, and smaller than the old TUI
archive for that target. The following local dry runs use `VIS_VERSION` 0.10.0
and compare with the published v0.9.2 archive. The Mac binary has only its
linker signature; the release must rerun the checks after Developer ID signing.

| Target | v0.9.2 archive bytes | Rust binary bytes | Rust archive bytes |
| --- | ---: | ---: | ---: |
| `macos-arm64` | 37,449,044 | 13,467,504 | 6,334,419 |
| `linux-arm64` | 39,074,012 | 14,301,760 | 6,628,065 |
| `linux-x64` | 39,276,072 | 17,545,344 | 7,270,528 |

These are size limits to approve, not performance results. Also record help/startup, time to first useful frame, idle and peak RSS,
and input/resize latency on the same host, gateway replay and terminal size.
Measure the TUI process separately from the gateway. Do not claim a speedup
from the build profile alone.

## Tests, assets and references

| Path | Cutover change |
| --- | --- |
| `.github/workflows/ci.yml` | Replace standalone TUI test/reflection with `cargo fmt --all --check`, `cargo clippy --locked --workspace --all-targets -- -D warnings`, `cargo test --locked --workspace`, and end-to-end replay. Do not wait on Clojure dependency warm-up for these jobs. Remove the TUI `clojure -P` step and classpath matrix row. Keep main engine `deps`, lint and `classpath / .` jobs. |
| `deps.edn`, `.clj-kondo/config.edn`, `.gitignore` | Remove the old TUI source from root lint inputs and the kondo filename pattern. Remove `LANTERNA_3X_API_REFERENCE.md` from ignore if obsolete and ensure nested Cargo `target/` is ignored. Keep the `vis-presentation` root dependency for the formatter unless a separate engine change retires it. |
| `test/com/blockether/vis/release_bundle_test.clj`, `test_selection.clj`, `test_selection_test.clj` | Port the stage/member assertions and fake updater releases; keep both archive shapes as compatibility fixtures, atomic install and uninstall tests, runtime selection, and source/checkout trust tests. Replace JVM TUI/classpath assertions with Rust executable, cwd and clean argv checks while keeping JVM gateway checks. Include `apps/vis-tui-rs/` release inputs in the skip filter and test it; `release-bundle-test` remains in `python-cli`, and gateway/contract tests stay in `core`. |
| `test-native/com/blockether/vis/{native_tui_resize_test,native_tui_audio_test}.clj`, `test-native/com/blockether/vis/fixtures/tui_resize.py` | Keep the packaged-binary PTY resize, clean exit and fake-gateway checks. Use `VIS_TUI_NATIVE_BIN` or the new Cargo release path. Test `--check-audio` in a headless environment and with real devices; check output shape, bounded exit and recorder paths, not Java Sound provider/mixer counts. Keep coverage of #293 and #298 or follow `Drops-Test:` policy. Run on the signed/staged artifact. |
| `test/com/blockether/vis/{namespace_layering_test,native_reachability_test}.clj` | Replace the old Clojure source/deps boundary test with a Cargo dependency check plus standalone binary launch test. The TUI may use shared contract data, not engine code. Retain the engine HTTP/HTTPS constructor checks; replace the deleted TUI metadata check with real Rust HTTP and HTTPS connections. |
| `test/com/blockether/vis/internal/{channel/render_test,extension/core_test,gateway/view_test}.clj` | Update the literal long path fixture (preserve the path-chip and root-strip assertions) and the stale location of the standalone view test. Keep engine theme, attachments, editing, provider and gateway behavior. TUI tokens in gateway/main/activity/client tests are peer labels, test commands, or wire samples, not imports of the deleted app. |
| `packages/vis-contract/`, engine contract tests, Rust `vis-tui-wire` | Keep schemas, client IDs, fixture values, protocol IDs, and engine fixture producers. Port consumer assertions from old `parity_test`, `block_fixtures_test`, `html_backend_test`, and adjacent view/activity/replay tests to tests that read the same schema and fixture data (`vis-tui-wire/tests/contract.rs` for wire, grid tests for paint). Keep engine contract tests and recorded `gateway-answers.json`/`sdk-exchanges.json`; generated examples may name `vis-tui`. Recheck attachment ingestion with the final attach protocol and replay across disconnect and rewind. No second wire catalog. |
| `packages/vis-presentation/` | The Java highlighters, `BoundedCache`, and `SceneRaster` have no production caller outside the old TUI in the scanned main tree. Remove them after the last syntax/scene export; retain tests that prove their Rust behavior. Remove the Java-only highlighter suite after the token tests cover it (including ANSI pass-through and token spans). `PythonFormatter` is different: engine `internal/python/format.clj` calls it. Keep its deps, prep marker/build, NOTICE, and formatter tests. Do not move or rewrite the formatter as part of this cut. Keep shared imaging used by the engine. |
| `test/com/blockether/vis/runtime_neutral_test.clj`, `test/resources/runtime-neutral*-baseline.edn` | Check the version on the merged branch. At scanned main the ratchet covers gateway/contract roots; client syntax is outside it. The cutover base also has a repository-wide ratchet that scans Rust and golden text. Removing `PythonHighlighter.java` drops its named path and 7 words in that baseline; `vis-tui-syntax` adds a named lexer path and 30 words at `26e9bc340`, before its token inputs and outputs. The generator rejects new named files; deletion alone cannot pay for them. If this ratchet is retained on merge, agree on a narrow client syntax and recorded-fixture classification for the move before landing, with no change to the gateway/contract rule. Run `regenerate-all!` for that version or `regenerate!` for main's narrower version; use the generator, not manual credits. |
| `bin/check-coverage`, `bin/check_coverage.clj` | Leave engine and SDK thresholds in place. They do not measure TUI coverage. Add a separate Rust coverage job if approved, with a measured starting threshold. Parity and PTY replay are required regardless. |
| `scripts/gen_audit.clj`, `audit/README.md`, `.github/workflows/{audit-md,security-audit}.yml` | Remove obsolete Lanterna inventory/license text only when the old dependency is gone. Keep engine audits; the current generator scans `deps.edn` and does not audit Cargo. Add a locked Cargo advisory/license check (for example `cargo deny` with checked-in policy), include the TUI lockfile in triggers, and ship required notices for dependencies and embedded assets. Run `clojure -M:audit` to refresh the generated README and `clojure -M:audit --check` to verify it. Do not edit the generated file by hand. |
| `README.md`, `resources/vis-docs/`, `apps/vis-docs/` | Read the `vis-docs` skill before edits. In `distributions.md` explain Rust for both tracks, dev Cargo/ALSA needs, that `--jvm` affects only the gateway, actual bundle selection paths, Linux runtime dependencies and upgrade/rollback. Keep `vis-agent tui` examples in README, quickstart, gateway-service, sessions and configuration docs. Check `keyboard-shortcuts.md` against real key, mouse, and audio behavior; keep anchors including `#use-an-app` and `#use-background-in-the-terminal`. `site.json` still owns the same page ID/title; no route rename. Keep engine JVM docs. Keep screenshot URLs and update their files only from actual Rust paint (see below). The public Extension Center stays separate. |
| `AGENTS.md`, `apps/vis-tui-rs/{AGENTS.md,docs,bin,e2e}` | Update the separate-project path, cargo checks, tool/test commands and Activity review recipe. Keep the production-renderer rule. Turn the Clojure-specific instructions in `GRID.md`, `SYNTAX.md` and `TUIDIFF.md` into an archived reference at the pinned old commit; make the normal case Cargo/replay only. Remove/retarget `bin/export-goldens` and `e2e/reference.sh` commands that assume the deleted source is present. Keep `PLAN.md`, `INVENTORY.md`, authorship metadata and provenance as history, not active build instructions. |
| Companion, SDK, specs and history | Change stale Clojure source pointers in `apps/vis-companion/src/components/ui.tsx` and review the TUI comment in `src/lib/council-markdown.ts`; keep the engine fixture and the `ActivityPanel.stories.tsx` producer reference. In `apps/vis-companion/native/desktop/engine.rs`, keep the `tui,web` component default; verify its launcher install/update route across the bridge. Python SDK `_backend/_install.py` stays engine-only; `tests/test_install.py` keeps asserting that it does not fetch the TUI even when it is listed. Keep shared UI/wire types. Update TUI implementation citations in `specs/tla/{contract/ContractCursor,contract/ContractFrame,contract/ContractProtocol,server/GatewayReplay}.md` (`resources/tla/` on the cutover base) to the Rust client and add replay evidence for each guarantee. Historical changelog entries and captured paths remain valid history. |

### Review and screenshot replacement

Before deleting the old app, export the final reference grids, CLI output and
reference PNGs from the accepted commit. Preserve the commit, fixture digests,
size, theme, input steps and final counts. Keep the old exporter reproducible
from a worktree of that commit, not a runtime dependency of the new workspace.
Do not overwrite a reference golden to get a pass.

- Add a dev-only Rust capture command that paints with the production renderer
  into the same cell buffer, with fixed size, time, theme and input. It must take
  an explicit output directory, select a frame, crop/pad like `cap/shot!`, and
  output a single PNG or a frame series. Keep grid and PNG output separate:
  `vis-tui-grid` has a diff PNG writer, not a drop-in `cap/shot!` replacement.
  Use the same font and raster rules for comparison of documentation PNGs,
  including style flags, glyph widths and backgrounds. Do not confuse this
  image check with terminal shaping or the authoritative cell comparison.
- Port `docs_screenshots_test.clj`'s `write-screenshots!` and
  `write-nesting-screenshots!`: `ask.png`, `live-running.png`, `live-stop.png`,
  `nesting-finding.png`, and `nesting-clear.png` in the same docs assets path.
  Preserve the 80x36 Ask/live cases, frame settings and example secret mask;
  capture nesting from the same before/after Activity data. Also document how
  to capture `tui-conversation.png`, `tui-sessions.png` and `tui-settings.png`
  for the docs index/README. Check decoded pixels against the old PNG where the
  font and raster contract are the same; report visual differences for review.
- Keep the engine's `internal/activity/shell_gallery_test.clj` and its real
  `regenerate!` producer of `activity-shell.json`. Use the Rust production
  renderer to replace `write-gallery!`/`cap/shot!`; attach the Rust TUI PNG and
  the Companion `Session/Activity` Storybook image for each changed theme.
- Replace Lanterna `HtmlTerminal`/`HtmlTerminalPreview`, `html_backend_test.clj`,
  `build/vis_tui/{review,review_test}.clj` and `:html-review` with a dev-only
  review surface that reads the production buffer and fixtures. Retain loopback
  preview, static HTML export, click-to-toggle, resize and clean close if still
  used. Do not approximate the paint in hand-written HTML. If the owner retires
  the interactive review, record the decision; the PNG review remains required.

## Ordered checklist

1. Merge and test against current `main` and its gateway events. Freeze reference
   inputs and old archives. From the Rust workspace run `cargo fmt --all --check`,
   `cargo clippy --locked --workspace --all-targets -- -D warnings` and
   `cargo test --locked --workspace`. Run the candidate PTY replay in both themes
   and compare with `tuidiff compare`. Record exact/total (all 12 original PTY
   snapshots must match or have an explicit lead decision), plus wider scenarios
   for resize, paste, reconnect, remote auth, local leases, terminal restoration,
   tmux and wide glyphs. Record old/new release measurements before the switch.
2. Add and prove the Rust review/capture and package jobs while the old reference
   is still present. Build `cargo build --locked --release --target <triple>
   -p vis-tui`; stage/test all three host artifacts, including signing,
   notarization, TLS, clean-host loading and recording/playback. Run
   `clojure -M:test-native` with the staged binary via `VIS_TUI_NATIVE_BIN`.
3. Land the approved updater bridge or bootstrap refresh. Test actual old/new
   launcher pairs before choosing the Rust-only archive as the default. Make
   launcher, stage and verifier changes together; test unknown bundle markers.
   Run `VIS_TEST_ALL=1 clojure -M:test --namespace
   com.blockether.vis.release-bundle-test` and the ABI and test-selection tests.
4. Remove the old source, native-image and review hooks only after replacement
   tests pass. Retain engine dependencies and historical references. Port docs,
   regenerate baselines/audit with their tools, run `clojure -M:lint`,
   `clojure -M:test` (including contract, neutral ratchet and namespace layering),
   the SDK install test, Companion checks if touched, the docs skill's checks,
   and `bin/check-test-drops`. Confirm the old source path is not a live input.
5. With release approval, run the exact-commit build/installer workflow, check
   all three TUI archives plus their engine peers and checksums, and install into
   an empty directory on each target. Upgrade then roll back a previous stable
   and pinned beta. The remaining assets and publication gates stay unchanged.
   Keep the last known good stable release available. Do not rewrite an old tag.

## Decisions to approve

- Use a compatibility release plus verified refresh for skip upgrades, or use
  a refresh for all existing installs. Approve the format marker and the exact
  upgrade command after testing the old paired launcher.
- Confirm `--jvm` means gateway only, the dev binary build policy, and whether
  direct standalone launch can ever start a gateway.
- Keep the three current target pairs or fund a distinct Intel macOS/Windows
  path. Approve the minimum supported macOS version and size/RSS/start limits
  after measurements.
- Keep the loopback HTML review or retire it in favor of production PNGs. Decide
  how long to support the pinned reference exporter and old install format.
- If the merged ratchet includes repository-wide counts, agree on the scope
  for client lexers and recorded fixtures. Do not increase the neutral gateway
  or shared contract baseline to make the cutover pass.
