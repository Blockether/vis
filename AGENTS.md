# Vis guidance

Only decisions that the code cannot show. Contracts live in code and schemas, invariants in tests.

## Invariants
- One Cargo workspace, one `Cargo.lock`, one `rust-toolchain.toml`. Gateway crates are in
  `crates/<group>/<crate>`, terminal client crates in `apps/vis-tui/crates/`. `xtask check-layout`
  refuses a crate outside these folders.
- Shared dependency versions of the terminal client are in the root `[workspace.dependencies]`.
- `contract/` owns shared wire keys, vocabulary, bounds, fixtures and engine resources. No second
  catalog in a client. A change in `contract/` changes the gateway, the terminal client, the
  Companion and the SDK in the same work.
- `vis-contract`, `vis-core` and each crate that they use get sockets, files, threads, process
  calls and clocks from the host (`vis-gateway`) through ports. Tests supply other ports.
- There is no browser edition of the gateway. The gateway serves the Companion web build at `/`.
- One package gives two release binaries: `vis-micro` (no local inference, no decision models, no ASR,
  no TTS) and `vis` (feature `full`).
- Size is a feature. A new dependency needs a row in `docs/deps/<crate>.md`: reason and size cost.
- The terminal client is a gateway client over HTTP and SSE. It links no gateway crate.
- Guest runtimes, `vis-jail` and the SDK live in their own repositories. `contract/engine/runtimes.lock`
  pins the runtime packages. A runtime ID is an open string. Runtime-specific text stays in the
  runtime (`xtask runtime-names` limits it here).
- `tests/golden/` holds recorded golden exchanges. The gateway must replay them. `apps/vis-tui/golden/`
  holds the golden grids of the terminal client. Never edit a golden file by hand to make a test pass.
- The Companion relay has no device-token store and accepts no OAuth callbacks.
- `apps/vis-docs/` is the public site and Extension Center, never a `doc()` page.
  `resources/vis-docs/site.json` owns the manual titles and navigation.

## Decide
- Request changes files -> verify, commit only its changes, push. Analysis, preview or local work -> no
  commit. Release or deploy -> only on request.
- Crate groups and subsystem owners: `docs/subsystems/README.md`.
- Wire value that another program reads -> test it against a `contract/` schema or fixture, or a
  recorded golden exchange.
- Defect that a person or a program would see -> a test that fails without the fix. Constants, prose,
  styles, markup and delegation -> no test.
- Delete a test that names an issue, report or fixture -> `Drops-Test:` trailer. `bin/check-test-drops`
  prints it.
- Touch a sibling repository -> finish it there too and update its pin in `contract/engine/runtimes.lock`.
- Change `resources/vis-docs/` or this README -> read `.agents/skills/vis-docs/SKILL.md` first.
- Show or review an Activity or view design -> use contract fixtures and the production renderers:
  Companion in a Storybook story, the terminal client in a golden grid or capture PNG. Attach
  pictures from both clients in each changed theme.
- Companion control -> `apps/vis-companion/src/components/ui.tsx`.
- Tracked text (docs, comments, commits) -> Simplified English, ASD-STE100. Chat -> exempt.
- Commit -> human identity, `type(scope): summary` under 72 characters, trailer `Vis-Session: <bare-uuid>`.
  Not every change needs an issue. When an issue exists, put its number in the summary.
- Other sessions' changes -> keep them out of commits. Stage files by path, never `git add -A`.
  `bin/check` refuses a tracked file over 1 MB and a tracked executable that is not a script.
- Check or hook fails -> fix it, never bypass.
- Builds on a shared machine use at most 2 jobs (`cargo -j2`, `VIS_BUILD_JOBS=2`).

## Commands
- Quick check -> `cargo check --locked -j2 -p vis-gateway` (or `-p vis-core`).
- Terminal client -> `cargo test --locked -j2 -p vis-tui`; end-to-end replay: `apps/vis-tui/e2e/candidate.sh`.
- Final word -> `VIS_BUILD_JOBS=2 bin/check`: format, Clippy, tests, both release binaries, sizes.
- Golden replay -> `bin/golden stage`, then `bin/golden test target/release/vis-micro`
  (`docs/GOLDEN.md`).
- Manual -> `bin/golden stage-docs` renders `resources/vis-docs` into `target/manual/$(bin/manual-id)`.
- Lint count -> `cargo run -p xtask -- lint-ratchet`: a strict lint count must not go up (`docs/LINT.md`).
- Release -> `bin/release <target>`; CI: `.github/workflows/release.yml`. A manual run is a dry run.
  To publish, push the tag `vX.Y.Z`, then `gh release create vX.Y.Z --draft --verify-tag`; the
  `publish` job attaches the archives and installers to the draft (`docs/RELEASE.md`).
- macOS arm64 CI and release jobs run on the local Mac (`vis-macos-arm64`). Give each job its own
  home, never touch the user's Vis state, and never save its Cargo home as a cache.
- Companion -> `npm ci && npm run typecheck` in `apps/vis-companion`; Storybook: `npm run storybook`.
- Companion Android Gradle -> stock JDK 21.
