# Vis guidance

## Layout
- One Cargo workspace. Rust library and gateway crates live in `crates/<group>/<crate>`, terminal client
  crates in `apps/vis-tui/crates/`; `bin/check-layout` refuses others. Owners: `docs/subsystems/README.md`.
- One release with local inference. The gateway serves the Companion web build at `/`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. A change there changes the gateway, the
  terminal client, the Companion and the SDK in the same work. Test wire values against it.
- Time names: a value a model or a person types is `timeout` (Council: `reply_timeout`), seconds as
  a float. Wire, JSON and stored durations end `_ms`, instants end `_at`; both integer milliseconds.
  `vis-gen` refuses other time names in `contract/schema/`. A renamed stored key migrates old rows.
- The terminal client talks to the gateway over HTTP and SSE only and links no gateway crate.
- `vis-gateway-core` and `vis-contract` get sockets, files, clocks and processes from `vis-gateway-server` via ports.
- The Companion relay keeps no device tokens and takes no OAuth callbacks.
- Companion control -> `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Core Python runtime and SDK -> `crates/gateway/vis-python-runtime`. Build from this checkout.
  Prefer system CPython. Use bundled MicroPython for eligible sessions. Keep one session protocol.
- Runtimes run blocks, keep state, show values, bind tools and interrupt. The gateway owns
  supervision, tasks, shells, checkpoints and validation.
- One interface. Drop the old one at cutover. No version names or compatibility shims.
- Manual: `resources/vis-docs/` (`site.json` owns titles and navigation); read
  `.agents/skills/vis-docs/SKILL.md` first. `apps/vis-docs/` is the public site.

## Work
- Start -> `git fetch`; sync local `main` with `origin/main`, keep local work, push checked commits first.
- Asked to change files -> commit and push straight to `main` once checks pass; do not ask again.
  Release or deploy only when asked (`docs/RELEASE.md`).
- External runtime or `vis-jail` change -> push upstream first, then update its pin under `contract/engine/`.
- Stage and bundle via `bin/release`. Reuse cached packages; rebuild when inputs or target change.
- Bug a person could see -> first a test that fails without the fix.
- Snapshot test fails -> fix the code, never the snapshot.
- New dependency -> a row in `docs/deps/<crate>.md`: why, and its size cost.
- Lint exception -> `#[expect(lint, reason = "...")]`; the reason names the invariant
  (`bin/check-reasons` refuses `fix`, `ok`, `temp`).
- Repo path needed at run time -> look up from the current directory to the workspace `Cargo.toml`;
  never `env!("CARGO_MANIFEST_DIR")` (a shared build dir keeps a path from another checkout).

## Shared checkout
- Work directly on `main` in the same checkout and `target/` as other sessions. No separate worktrees.
- Check `git status` and both staged and unstaged diffs. Keep other edits, even in the same file.
  Commit only your hunks. Use a private Git index if the real index has other changes.
  The index isolates commits, not builds. If inputs changed during a check, rerun the affected tests.
- Before pushing, check the commits in `origin/main..HEAD`. Coordinate unrelated commits in Council.
- Run commands from the repo root. Let the Rust extension and Cargo choose build parallelism.
  Keep Cargo's incremental defaults. Do not split `target/` by session or clean shared caches.
- Delete only build output you made, or that its owner released in Council.
- macOS arm64 CI runs on this Mac. Each job gets its own home, never the user's Vis state.

## Language extensions
- Keep REPL state private to each session and project. Check the available tools before use. After a
  source change, refresh affected code before relying on a live REPL. Warn before losing bindings.
- When adding cross-session coordination, put worker registration, expiry and change notifications in
  the gateway. Scope them to the same checkout and access grants. Share no bindings or source text.
- Pass changed paths and a revision through `vis-lang`, including deletions and both sides of renames.
  Extensions map paths to crates, modules or namespaces. If history has gaps, widen the check.
- For Rust, schedule builds across sessions. Coalesce only identical inputs and build options. Prefer
  interactive work. Cancel a shared job only when its last caller leaves. Respect Cargo's locks.

## Checks
- Rust -> use `rs.workspace` to find the crate, `rs.repl_eval` for probes, `rs.run_tests` for affected
  tests, `rs.check` for Clippy and `rs.format` for formatting. For the terminal client select `vis-tui`.
- Companion edit -> `npm run typecheck` in `apps/vis-companion`. The live Vite (:5273) serves from
  its `node_modules`: run `npm ci` only when `package-lock.json` changed or `node_modules` is missing.
- Edit in `contract/schema/`, `contract/engine/` or another `vis-gen` input -> `cargo run --bin vis-gen`; commit
  its outputs in the same commit. After a merge or rebase -> run `gen` again: generated files keep
  our side without a conflict (`.gitattributes`).
- Run affected tests before pushing. For prose changes, review the diff. No mandatory docs build.
- Optional `bin/check` runs shell checks without compiling Rust. Full workspace checks run in CI.
- Lint count went down -> `cargo run --bin vis-lint-ratchet -- --lower` in the same commit.
- `bin/check` ends with `NOT RUN: ...` -> name those checks; never report "all checks pass".
- Check or hook fails -> fix the cause; never `--no-verify`. Fails in code you did not touch -> name the
  file and the check in the answer; `council.owners([path])` names who changed it, then
  `council.publish(..., ping={"paths": [path]})` tells them.

## Commits and Council
- Commit -> `type(scope): summary` under 72 characters, trailer `Vis-Session: <full session uuid>`, no
  Claude or Anthropic trailers. Stage by path, never `git add -A`. Deleted test that names an issue or
  fixture -> trailer `Drops-Test:`.
- `feat`, `fix` or `perf` -> trailer `Changelog: <one sentence a user understands>`, or `Changelog: none`
  when users cannot see it. Users must act -> also `Breaking: <what to do>`. These become release notes.
- `git pull` refuses an untracked file -> `git show origin/main:<path> | cmp - <path>`; same: delete it
  and pull; different: ask the person.
- Your push moves or deletes a file that another session edits -> `council.publish` with the path and the
  step it needs, `ping={"paths": [path]}`.

## Writing
- Docs, comments, commits -> short words, short sentences, nothing the reader does not need.
- Answer to the user -> the person's language, terse and technical: facts, paths, decisions; no filler,
  no recap. Code, commits and docs stay in English.
