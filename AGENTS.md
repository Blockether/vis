# Vis guidance

## Layout
- One Cargo workspace. Rust crates live in `crates/<group>/<crate>`.
  `.github/scripts/check-layout` checks membership. Owners: `docs/subsystems/README.md`.
- Vis TUI is on hold. We may revisit it. The last version lives in
  `apps/vis-tui/` at `5f9a2209bf60fc84081d972ba27fe0f974c3930f`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. A change there changes the gateway, the
  Companion and the SDK in the same work. Test wire values against it.
- Time names: a value a model or a person types is `timeout` (Council: `reply_timeout`), seconds as
  a float. Wire, JSON and stored durations end `_ms`, instants end `_at`; both integer milliseconds.
  A renamed stored key migrates old rows.
- `vis-gateway-core` and `vis-contract` get sockets, files, clocks and processes from `vis-gateway-server` via ports.
- The Companion relay keeps no device tokens and takes no OAuth callbacks.
- Companion control -> `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Python runtime and SDK -> `crates/gateway/vis-python-runtime`. Runtimes run blocks, keep state, show
  values, bind tools and interrupt. The gateway owns supervision, tasks, shells, checkpoints and validation.
- Generate project tool signatures from declarations in each runtime’s system prompt.
  Keep shared rules there and tool descriptions execution-specific.
- One interface. Drop the old one at cutover. No version names or compatibility shims.
- Manual: `resources/vis-docs/`; read `.agents/skills/vis-docs/SKILL.md` first.

## Companion UI
- Keep corners square on phone and desktop. No rounded controls, pills, panels, menus or swatches.
- Keep label weight fixed on hover, focus, press, preview and selection so text stays in place.
- Icon buttons show only the glyph. No background, border, box, shadow or padding on the icon
  or its toolbar. Use ink colour for hover, pressed and selected states.
- Space icons with the row's gap. Keep the hit area invisible with the shared icon button.
- Keep these rules when adapting a mockup. Test the rendered controls, including open and active states.

## Work
- Bug a person could see -> first a test that fails without the fix. Snapshot test fails -> fix the code.
- New dependency -> a row in `docs/deps/<crate>.md`: why, and its size cost.
- Lint exception -> `#[expect(lint, reason = "...")]`; the reason names the invariant.
- Repo path at run time -> look up the workspace `Cargo.toml` from the current directory, never
  `env!("CARGO_MANIFEST_DIR")`.
- External runtime or `vis-jail` change -> push upstream first, then update its pin under `contract/engine/`.
- Release or deploy only when asked (`docs/RELEASE.md`).

## Checks
- Use each language's `check` and `run_tests` with named arguments.
  - Rust -> `rs.check` and `rs.run_tests` with `package` set to each touched crate.
    To select a test target, pass a root from `rs.workspace()` (`test_paths`) as `paths`.
    Run `rs.format(paths=...)` on the changed `.rs` files.
  - Companion -> `js.check` and `js.run_tests` with `cwd="apps/vis-companion"`.
  - Python runtime -> `py.check` and `py.run_tests` with `cwd="crates/gateway/vis-python-runtime"`.
- Edit in `contract/schema/`, `contract/engine/` or another `vis-gen` input -> `cargo run --bin vis-gen`
  in `bash`; commit its outputs in the same commit.
- Workspace checks and `.github/scripts/` -> CI. Each run on `main` ends and takes every commit pushed
  during the run before.
- One shared `target/`. Logs and scratch files -> `/tmp`.
- Keep ad hoc tests local in `tests/local/`. Never commit them. For tests that must live elsewhere,
  add their exact paths to `.git/info/exclude`.
- Check fails in code you did not touch -> name the file and the check in the answer.
- Answer -> name each check you ran and each one you could not run.

## Shared checkout
- Many sessions edit one checkout on `main`. Keep other sessions' edits, even in the same file;
  undo only your own paths with `git restore <your paths>`.
- Trunk: local `main` in ~/vis is `origin/main`; `HEAD` moves with every commit.
- Checks pass -> `git add <your new files>`, `git commit -o <your paths>` on local `main`, then `git push`.
  `-o` refuses a path git does not track yet. Rejected ->
  `git pull --rebase --autostash`, rerun the affected checks, push again.
- Pushed -> end the turn; the answer says CI is pending. CI red in your crate -> fix it.
- End of turn -> every finished change is pushed.
- Your push moves or deletes a file that another session edits -> `council.publish` with the path and
  the step it needs. Use `ping=[session_id]` if you know the session.

## Commits
- `type(scope): summary` under 72 characters, trailer `Vis-Session: <full session uuid>`, no Claude or
  Anthropic trailers. Deleted test that names an issue or fixture -> trailer `Drops-Test:`.
- `feat`, `fix` or `perf` -> trailer `Changelog: <one sentence a user understands>`, or `Changelog: none`.
  Users must act -> also `Breaking: <what to do>`.

## Writing
- Docs, comments, commits -> short words, short sentences, nothing the reader does not need.
- Answer -> the person's language, terse and technical. Code, commits and docs stay in English.
