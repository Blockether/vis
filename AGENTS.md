# Vis guidance

## Writing
- Match the user's language. Use simple Polish or English. Be brief and technical.
- The user decides. When a decision is needed, lead with your recommendation and the key trade-off.
- Name checks run and skipped. For failures in untouched code, name the file and check.
- Keep code, commits and docs in English. Use short words and sentences in docs, comments and commits.

## Layout
- One Cargo workspace. Crates: `crates/<group>/<crate>`. Membership: `.github/scripts/check-layout`.
  Owners: `docs/subsystems/README.md`.
- Vis TUI paused. Last version: `apps/vis-tui/` at `5f9a2209bf60fc84081d972ba27fe0f974c3930f`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. Test wire values against it.
  Update gateway, Companion and SDK together on contract changes.
- Typed durations (human or model): `timeout` (Council: `reply_timeout`), float seconds.
  Wire, JSON and storage: integer milliseconds, durations `_ms`, instants `_at`. Migrate old rows on key renames.
- `vis-gateway-server` supplies sockets, files, clocks and processes to `vis-gateway-core` and `vis-contract` via ports.
- Companion relay: no device tokens or OAuth callbacks.
- Python runtime and SDK: `crates/gateway/vis-python-runtime`. Runtimes run blocks, keep state, show
  values, bind tools and interrupt. Gateway owns supervision, tasks, shells, checkpoints and validation.
- Generate project tool signatures from declarations in each runtime's system prompt.
  Keep shared rules there and tool descriptions execution-specific.
- One interface. Drop the old one at cutover. No version names or compatibility shims.
- Manual: `resources/vis-docs/`. Read `.agents/skills/vis-docs/SKILL.md` first.

## Companion UI
- Controls: `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Square corners everywhere on phone and desktop, including controls, panels, menus and swatches. No pills.
- Keep label weight fixed on hover, focus, press, preview and selection.
- Icon buttons: glyph only. No background, border, box, shadow or padding on icons or toolbars.
  Use ink colour for hover, pressed and selected states. Space icons with row gap.
  Use the shared icon button for an invisible hit area.
- Apply these rules to mockups too. Test rendered controls, including open and active states.

## Work
- User-visible bug: first write a failing test. Snapshot failure: fix the code.
- New dependency: record why and size cost in `docs/deps/<crate>.md`.
- Lint exception: `#[expect(lint, reason = "...")]`. Name the invariant.
- Runtime repo paths: find workspace `Cargo.toml` from the current directory. Never use `env!("CARGO_MANIFEST_DIR")`.
- External runtime or `vis-jail`: push upstream before updating its pin in `contract/engine/`.
- Release or deploy only when asked (`docs/RELEASE.md`).

## Dev instance
- One dev instance: gateway on `127.0.0.1:17890`, Companion (Vite) on `127.0.0.1:15273`. Home: `~/.local/share/vis-dev-main/`.
- Try changes on this instance and its real database. Never copy the database or home, and never start a second gateway to test.
- Companion follows the checkout. The gateway keeps its old build until a restart. After gateway or contract changes,
  run `cargo build --bin vis`, stop the gateway on 17890 and run `~/.local/share/vis-dev-main/start gateway` in the background.
- Restart without asking. Then check that `/healthz` shows the current protocol, and report any turns that stopped.

## Checks
Use named arguments for `check` and `run_tests`.

| Target | Tools | Arguments |
| --- | --- | --- |
| Rust | `rs.check`, `rs.run_tests` | `package` for each touched crate |
| Companion | `js.check`, `js.run_tests` | `cwd="apps/vis-companion"` |
| Python runtime | `py.check`, `py.run_tests` | `cwd="crates/gateway/vis-python-runtime"` |

- Run `rs.format(paths=...)` on changed `.rs` files. For a test target, pass a root from
  `rs.workspace()` (`test_paths`) as `paths`.
- Changed `vis-gen` inputs (including `contract/schema/` or `contract/engine/`): run
  `cargo run --bin vis-gen` in `bash`. Commit outputs with inputs.
- Leave workspace checks and `.github/scripts/` to CI. Each `main` run finishes.
  The next covers all commits pushed during it.
- Share one `target/`. Logs and scratch files go in `/tmp`, never in `~/.cache`.
- Never commit ad hoc tests. Use `tests/local/` or list exact paths in `.git/info/exclude` if they must live elsewhere.

## Shared checkout and commits
- Sessions share `main` in ~/vis tracking `origin/main`. `HEAD` moves. Preserve others' edits even in the same file.
  Undo only your own changes with `git restore <your paths>`.
- Work only in ~/vis. Never create a Git worktree, clone or other copy of the repo, not even for checks, rebases or conflicts.
- After checks pass, run `git add <your new files>`, then `git commit -o <your paths>` on local `main`.
  `-o` requires tracked paths.
- Use `type(scope): summary` under 72 characters. No Claude or Anthropic trailers.
  - Always: `Vis-Session: <full session uuid>`.
  - Deleted test naming an issue or fixture: `Drops-Test:`.
  - `feat`, `fix`, `perf`: `Changelog: <one sentence a user understands>` or `Changelog: none`.
    If users must act, add `Breaking: <what to do>`.
- `git push` every finished change. If rejected, `git pull --rebase --autostash`, rerun affected checks and push again.
- If your push moves or deletes a file another session edits, use `council.publish` with the path and
  required step. Include `ping=[session_id]` if known.
- After push, end the turn saying CI is pending. Fix CI failures in your crate.
