# Vis guidance

Only what the code does not tell you.

## Layout
- One Cargo workspace. Gateway crates live in `crates/<group>/<crate>`, terminal client crates in
  `apps/vis-tui/crates/`. `xtask check-layout` refuses others. Owners: `docs/subsystems/README.md`.
- One release with local inference. The gateway serves the Companion web build at `/`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. A change there changes the gateway,
  the terminal client, the Companion and the SDK in the same work. Test wire values against it.
- The terminal client talks to the gateway over HTTP and SSE only. It links no gateway crate.
- `vis-core` and `vis-contract` get sockets, files, clocks and processes from `vis-gateway` via ports.
- The Companion relay keeps no device tokens and takes no OAuth callbacks.
- Companion control -> `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Runtimes, `vis-jail` and the SDK live in their own repos, pinned in `contract/engine/runtimes.lock`.
  Runtime-specific text stays in the runtime. Finish a sibling repo change there, then bump the pin.
- A new dependency needs a row in `docs/deps/<crate>.md`: why, and what it costs in size.
- Manual: `resources/vis-docs/` (`site.json` owns titles and navigation). Read
  `.agents/skills/vis-docs/SKILL.md` before you change it. `apps/vis-docs/` is the public site.

## Work
- Commit only when asked to change files. A feature is done when its checks pass and its commits
  are pushed straight to `main`. Push without asking again, including changes in sibling repos
  before pushing their pins. Release or deploy only when asked.
- A bug someone could see gets a test that fails without the fix. Never edit a snapshot just to pass a test.
- Commit as the human: `type(scope): summary` under 72 characters, trailer `Vis-Session: <uuid>`,
  no Claude or Anthropic trailers. Stage by path, never `git add -A`. A deleted test that names an
  issue or fixture needs a `Drops-Test:` trailer.
- A failing check or hook gets fixed, never bypassed. Build with 2 jobs at most (`-j2`, `VIS_BUILD_JOBS=2`).
- Write docs, comments and commits plainly: short words, short sentences, nothing the reader does not need.
- Answers to the user: terse technical English. Facts, paths, decisions; no filler, no recap.

## Commands
- Quick: `cargo check --locked -j2 -p vis-gateway`. Terminal client: `cargo test --locked -j2 -p vis-tui`.
- Everything: `VIS_BUILD_JOBS=2 bin/check`. Lint counts must not rise: `cargo run -p xtask -- lint-ratchet`.
- Companion: `npm ci && npm run typecheck` in `apps/vis-companion`. Release: `docs/RELEASE.md`.
- macOS arm64 CI runs on the local Mac. Each job gets its own home and never touches the user's Vis state.
