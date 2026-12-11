# Vis guidance

Only what the code does not tell you.

## Layout
- One Cargo workspace. Rust library and gateway crates live in `crates/<group>/<crate>`, terminal client crates in
  `apps/vis-tui/crates/`. `xtask check-layout` refuses others. Owners: `docs/subsystems/README.md`.
- One release with local inference. The gateway serves the Companion web build at `/`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. A change there changes the gateway,
  the terminal client, the Companion and the SDK in the same work. Test wire values against it.
- The terminal client talks to the gateway over HTTP and SSE only. It links no gateway crate.
- `vis-core` and `vis-contract` get sockets, files, clocks and processes from `vis-gateway` via ports.
- The Companion relay keeps no device tokens and takes no OAuth callbacks.
- Companion control -> `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Runtimes and `vis-jail` live in their own repos, pinned in `contract/engine/runtimes.lock`.
  Runtimes own their language SDKs. The Rust extension SDK lives in `crates/sdk`.
  Runtime-specific text stays in the runtime.
- A runtime is the language only: run a block, keep state, show values, bind tools, interrupt.
  Supervision, tasks, shells, checkpoints and validation -> the gateway, once for all runtimes.
- No version names (v1, v2) in code, flags or docs. One interface; the cutover drops the old one.
- Manual: `resources/vis-docs/` (`site.json` owns titles and navigation). Read
  `.agents/skills/vis-docs/SKILL.md` before you change it. `apps/vis-docs/` is the public site.

## Work
- Before changing, building or releasing Vis, fetch and sync local main with origin/main.
  Preserve local work, reconcile diverged commits, and push checked commits before continuing.
Each line: situation -> what to do. Commands run from the repo root with 2 jobs at most.

- Asked to change files -> commit; done = checks pass and pushed straight to `main`, without asking
  again. Release or deploy only when asked (`docs/RELEASE.md`).
- Sibling repo change (runtime, `vis-jail`) -> commit and push it there first, then bump its pin in
  `contract/engine/runtimes.lock`.
- Bug a person could see -> first a test that fails without the fix.
- Snapshot test fails -> fix the code, never the snapshot.
- Rust edit -> `cargo test --locked -j2 -p <crate>`.
- Terminal client edit -> `cargo test --locked -j2 -p vis-tui`.
- Companion edit -> `npm ci && npm run typecheck` in `apps/vis-companion`.
- Edit in `contract/schema/`, `contract/engine/` or a file that `xtask gen` reads ->
  `cargo run -q --locked -j2 -p xtask -- gen`; commit its outputs in the same commit.
- `*.gen.*` conflict in a merge or rebase -> take either side, run `xtask gen`; never merge by hand.
- Other sessions' uncommitted changes in files you regenerate -> `bin/wt new <name>` a clean checkout of
  `origin/main`, make the change and generate there; `bin/wt rm <name>` after the push.
- Otherwise work in the main checkout. Build in a worktree only through `bin/wt run <name> -- ...`
  (shared target root, no incremental cache, sccache when installed).
- Lint exception -> `#[expect(lint, reason = "...")]`; the reason names the invariant
  (`xtask -- reasons` refuses `fix`, `ok`, `temp`).
- Repo path needed at run time -> look up from the current directory to the workspace `Cargo.toml`; never
  `env!("CARGO_MANIFEST_DIR")` (a shared target dir keeps a path from another worktree).
- New dependency -> a row in `docs/deps/<crate>.md`: why, and its size cost.
- Before the push -> `VIS_BUILD_JOBS=2 bin/check`. Fast subset:
  `cargo run -q --locked -j2 -p xtask -- check-layout`, `... -- gen --check`, `... -- runtime-names`,
  `... -- reasons`, `... -- complexity`, `... -- lint-ratchet`.
- Lint or complexity count went down -> `xtask -- lint-ratchet --lower` or `xtask -- complexity --lower`
  in the same commit. Higher complexity cap -> edit its row in `tools/complexity.json`; say why in
  the commit body.
- `bin/check` ends with `NOT RUN: ...` -> say which checks did not run; never report "all checks pass".
- Check or hook fails -> fix the cause; never `--no-verify`. Fails in code you did not touch -> name the
  file and the check in the answer; leave it to its owner.
- Commit -> `type(scope): summary` under 72 characters, trailer `Vis-Session: <full session uuid>`, no
  Claude or Anthropic trailers. Stage by path, never `git add -A`. Deleted test that names an issue or
  fixture -> trailer `Drops-Test:`.
- `feat`, `fix` or `perf` commit -> trailer `Changelog: <one sentence a user understands>`, or
  `Changelog: none` for a change users cannot see. Users must act -> also `Breaking: <what to do>`.
  These lines become the release notes.
- `git pull` refuses an untracked file -> compare `git show origin/main:<path> | cmp - <path>`;
  same: delete it and pull; different: ask the person.
- Your push moves or deletes a file that another session edits -> `council.publish` with the path and
  the step it needs, `ping="all"`.
- Writing docs, comments, commits -> short words, short sentences, nothing the reader does not need.
- Answer to the user -> in the person's language, terse and technical: facts, paths, decisions; no
  filler, no recap. Code, commits and docs stay in English.
- macOS arm64 CI runs on the local Mac. Each job gets its own home, never the user's Vis state.
