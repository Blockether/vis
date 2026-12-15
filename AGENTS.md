# Vis guidance

Only what the code does not tell you. Each line: situation -> what to do.

## Layout
- One Cargo workspace. Rust library and gateway crates live in `crates/<group>/<crate>`, terminal client
  crates in `apps/vis-tui/crates/`; `xtask check-layout` refuses others. Owners: `docs/subsystems/README.md`.
- One release with local inference. The gateway serves the Companion web build at `/`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. A change there changes the gateway, the
  terminal client, the Companion and the SDK in the same work. Test wire values against it.
- The terminal client talks to the gateway over HTTP and SSE only and links no gateway crate.
- `vis-gateway-core` and `vis-contract` get sockets, files, clocks and processes from `vis-gateway-server` via ports.
- The Companion relay keeps no device tokens and takes no OAuth callbacks.
- Companion control -> `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Runtimes and `vis-jail` live in their own repos, pinned in `contract/engine/runtimes.lock`. Runtimes own
  their language SDKs and runtime-specific text; the Rust extension SDK lives in `crates/sdk`.
- A runtime is the language only: run a block, keep state, show values, bind tools, interrupt.
  Supervision, tasks, shells, checkpoints and validation -> the gateway, once for all runtimes.
- No version names (v1, v2) and no compatibility shims in code, flags or docs. One interface; the cutover
  drops the old one.
- Manual: `resources/vis-docs/` (`site.json` owns titles and navigation); read
  `.agents/skills/vis-docs/SKILL.md` first. `apps/vis-docs/` is the public site.

## Work
- Start -> `git fetch`; sync local `main` with `origin/main`, keep local work, push checked commits first.
- Asked to change files -> commit and push straight to `main` once checks pass; do not ask again.
  Release or deploy only when asked (`docs/RELEASE.md`).
- Sibling repo change (runtime, `vis-jail`) -> push it there first, then bump its pin in
  `contract/engine/runtimes.lock`.
- Bug a person could see -> first a test that fails without the fix.
- Snapshot test fails -> fix the code, never the snapshot.
- New dependency -> a row in `docs/deps/<crate>.md`: why, and its size cost.
- Lint exception -> `#[expect(lint, reason = "...")]`; the reason names the invariant
  (`xtask -- reasons` refuses `fix`, `ok`, `temp`).
- Repo path needed at run time -> look up from the current directory to the workspace `Cargo.toml`;
  never `env!("CARGO_MANIFEST_DIR")` (a shared build dir keeps a path from another checkout).

## Build and disk
The Mac is shared by many sessions; each Rust build dir costs 5-15 GB.
- Commands run from the repo root with 2 jobs at most (`-j2`, `VIS_BUILD_JOBS=2`).
- Change files -> your own worktree: `bin/wt new <name>`, run commands with `bin/wt run <name> -- <cmd>`,
  push from there, `bin/wt rm <name>` after the push. The main checkout only follows `origin/main`:
  sessions that build or rebase in it wait on each other's locks and break each other's rebases.
  Never `git worktree add`, a worktree outside `.worktrees/`, or your own `CARGO_TARGET_DIR`: each
  makes a private `target/` with incremental caches (one such tree reached 53 GB).
- `bin/wt` links the worktree's `target` to `target/wt/<name>`, turns incremental caches off and shares
  compiled dependencies through sccache (30 GB cap), also for plain `cargo` in the worktree.
  On APFS, a successful local workspace check refreshes `target/wt-seed`. `bin/wt new` clones
  registry dependencies from it, never local crates. `du` counts shared blocks in each clone.
  `VIS_WT_APFS=0` skips both steps. `bin/wt seed <name>` refreshes it from a finished debug build.
- `bin/check` refuses the main checkout and stops when less than 20 GB is free
  (`VIS_CHECK_MIN_FREE_GB`). After a run it deletes build output the run did not use.
- Disk low or a check fails with `No space left on device` -> `bin/wt ls`, `bin/wt rm` your finished
  worktrees, `bin/wt sweep 1`. Never `rm` another session's worktree or build dir.
- Delete only build output you made, or that its owner released in Council.
- macOS arm64 CI runs on this Mac. Each job gets its own home, never the user's Vis state.

## Checks
- Rust edit -> `cargo test --locked -j2 -p <crate>`; terminal client -> `-p vis-tui`.
- Companion-only edit -> `bin/check` installs and typechecks the app. For mixed edits also run
  `npm ci && npm run typecheck` in `apps/vis-companion`.
- Edit in `contract/schema/`, `contract/engine/` or another `xtask gen` input -> `bin/xtask gen`; commit
  its outputs in the same commit. After a merge or rebase -> run `gen` again: generated files keep
  our side without a conflict (`.gitattributes`).
- Before the push -> `bin/wt run <name> -- bin/check --detach`, then `bin/wt run <name> -- bin/check --wait`
  until it exits. The run outlives your shell, so a timeout or restart does not lose the build.
  Local checks use changes since the fork from `origin/main`. `--workspace` forces the Rust checks.
  `bin/xtask` shares the built tool across worktrees; each runs it in its own checkout.
- Lint count went down -> `bin/xtask lint-ratchet --lower` in the same commit.
- `bin/check` ends with `NOT RUN: ...` -> name those checks; never report "all checks pass".
- Check or hook fails -> fix the cause; never `--no-verify`. Fails in code you did not touch -> name the
  file and the check in the answer and tell its owner in Council.

## Commits and Council
- Commit -> `type(scope): summary` under 72 characters, trailer `Vis-Session: <full session uuid>`, no
  Claude or Anthropic trailers. Stage by path, never `git add -A`. Deleted test that names an issue or
  fixture -> trailer `Drops-Test:`.
- `feat`, `fix` or `perf` -> trailer `Changelog: <one sentence a user understands>`, or `Changelog: none`
  when users cannot see it. Users must act -> also `Breaking: <what to do>`. These become release notes.
- `git pull` refuses an untracked file -> `git show origin/main:<path> | cmp - <path>`; same: delete it
  and pull; different: ask the person.
- Your push moves or deletes a file that another session edits -> `council.publish` with the path and the
  step it needs, `ping="all"`.

## Writing
- Docs, comments, commits -> short words, short sentences, nothing the reader does not need.
- Answer to the user -> the person's language, terse and technical: facts, paths, decisions; no filler,
  no recap. Code, commits and docs stay in English.
