# Vis guidance

## Layout
- One Cargo workspace. Rust crates live in `crates/<group>/<crate>`, terminal client crates in
  `apps/vis-tui/crates/`; `.github/scripts/check-layout` refuses others. Owners: `docs/subsystems/README.md`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. A change there changes the gateway, the
  terminal client, the Companion and the SDK in the same work. Test wire values against it.
- Time names: a value a model or a person types is `timeout` (Council: `reply_timeout`), seconds as
  a float. Wire, JSON and stored durations end `_ms`, instants end `_at`; both integer milliseconds.
  A renamed stored key migrates old rows.
- The terminal client talks to the gateway over HTTP and SSE only and links no gateway crate.
- `vis-gateway-core` and `vis-contract` get sockets, files, clocks and processes from `vis-gateway-server` via ports.
- The Companion relay keeps no device tokens and takes no OAuth callbacks.
- Companion control -> `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Python runtime and SDK -> `crates/gateway/vis-python-runtime`. Runtimes run blocks, keep state, show
  values, bind tools and interrupt. The gateway owns supervision, tasks, shells, checkpoints and validation.
- One interface. Drop the old one at cutover. No version names or compatibility shims.
- Manual: `resources/vis-docs/`; read `.agents/skills/vis-docs/SKILL.md` first.

## Work
- Bug a person could see -> first a test that fails without the fix. Snapshot test fails -> fix the code.
- New dependency -> a row in `docs/deps/<crate>.md`: why, and its size cost.
- Lint exception -> `#[expect(lint, reason = "...")]`; the reason names the invariant.
- Repo path at run time -> look up the workspace `Cargo.toml` from the current directory, never
  `env!("CARGO_MANIFEST_DIR")`.
- Edit in `contract/schema/`, `contract/engine/` or another `vis-gen` input -> `cargo run --bin vis-gen`;
  commit its outputs in the same commit.
- External runtime or `vis-jail` change -> push upstream first, then update its pin under `contract/engine/`.
- Release or deploy only when asked (`docs/RELEASE.md`).

## Checks
- Check only what you changed. Rust -> `rs.check` and `rs.run_tests` for the touched crates.
  Companion -> `npm run typecheck` in `apps/vis-companion`. Python runtime -> its tests in `test/`.
- Do not run `cargo ... --workspace`, `.github/scripts/check --workspace`, `.github/scripts/check --full` or `vis-lint-ratchet`
  locally. CI runs them on every push. CI red in your crate -> fix it.
- One shared `target/`. No private target dirs, `git archive` copies or `CARGO_TARGET_DIR`: each one
  builds the whole workspace again. Logs and scratch files go to `/tmp`, not `target/`.
- Check fails in code you did not touch -> name the file and the check in the answer;
  `council.owners([path])` names who changed it, `council.publish(..., ping={"paths": [path]})` tells them.
- Never `--no-verify`. Never report "all checks pass" for checks you did not run.

## Shared checkout
- Many sessions edit one checkout on `main`. Keep other sessions' edits, even in the same file.
- Trunk: local `main` in ~/vis is `origin/main`, and `HEAD` moves with every commit. No branches,
  worktrees, private index or `git commit-tree`.
- Asked to change files -> once your checks pass, `git commit -o <your paths>` on local `main`
  (never `git add -A`), then `git push`. Rejected -> `git pull --rebase --autostash`, rerun the
  affected tests, push again.
- End of turn -> no unpushed commits and no finished uncommitted work.
- Never `git reset --hard`, `git checkout -- .` or `git stash drop` on other sessions' changes.
- Your push moves or deletes a file that another session edits -> `council.publish` with the path and
  the step it needs, `ping={"paths": [path]}`.

## Commits
- `type(scope): summary` under 72 characters, trailer `Vis-Session: <full session uuid>`, no Claude or
  Anthropic trailers. Deleted test that names an issue or fixture -> trailer `Drops-Test:`.
- `feat`, `fix` or `perf` -> trailer `Changelog: <one sentence a user understands>`, or `Changelog: none`.
  Users must act -> also `Breaking: <what to do>`.

## Writing
- Docs, comments, commits -> short words, short sentences, nothing the reader does not need.
- Answer -> the person's language, terse and technical. Code, commits and docs stay in English.
