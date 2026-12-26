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
- All languages have the same tool calls: `vis_lang::CALLS`. The prompt describes them once, and a test checks
  each language. Other arguments are only in the `doc` of a tool. Keep shared rules in the runtime's system prompt.
- Shared types live in `crates/wire/vis-contract`, generated from `contract/schema/`. No other types crate.
  Known shapes are structs and enums. Never read them as `row["status"]`. Translate a database row in one place.
- One interface. Drop the old one at cutover. No version names or compatibility shims.
- Manual: `resources/vis-docs/`. Read `.agents/skills/vis-docs/SKILL.md` first.

## Agents and prompts
- One set of communication rules for every session: leader, subagent, API, CLI and automation
  (`contract/engine/prompts/common.txt`). Never make prose depend on whether a session is interactive.
- The prose beside tool calls is the note of a subagent. There is no separate note call.
- Team rows show prose, notes and results. Never show the questions of a subagent.
- Subagents have no step limits, file rules or permission requests. They cannot start subagents.
- Prompts put the language tools of a project before the shell. Name only tools that exist.
- When unsure how an agent should behave, compare with Pi.

## Companion UI
- Controls: `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Square corners everywhere on phone and desktop, including controls, panels, menus and swatches. No pills.
- Public style variables: `src/tokens.css` only, named `--vis-<role>`, with a touch and a mouse value.
  Colours: `--vis-color-<role>` in `src/lib/themes.generated.css`. The gateway accepts the same names.
  A theme sets nine main colours. Derive all others from them with `var`, `color-mix` or `oklab(from ...)`, never a plain value.
  Icons take a role (`iconSize`), never a size.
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
- One dev instance: gateway on `127.0.0.1:17890` and one dev web. Home: `~/.local/share/vis-dev-main/`.
- The dev web is Vite on `127.0.0.1:15273`, run by launchd (`local.vis.dev.web`, `web.plist` in the dev home). Tailscale shows it
  on port 17890 of this machine and sends `/v1` and the other gateway paths to the gateway. A saved change shows there at once,
  so never leave the checkout broken. Never start a second one, and never put the gateway token into its page (`VIS_DEV_AT_GATEWAY`).
- Try changes on this instance and its real database. Never copy the database or home, and never start a second gateway to test.
- To test the built Companion, run `.github/scripts/dev-web` and open `http://127.0.0.1:17890`. It builds the checkout in about
  6 s, and the gateway serves it without a restart. An open tab needs a reload.
- The gateway keeps its old build until a restart. After gateway or contract changes,
  run `cargo build -p vis-gateway-server --bin vis` and stop the gateway on 17890. launchd (`local.vis.dev.gateway`) starts it again
  from `target/debug/vis`. Never start it by hand or from a copy of the binary.
  Its job file is `gateway.plist` in the dev home, with `ProcessType` `Interactive`. Never use `launchctl submit`:
  macOS then runs the gateway and its builds like a background service, about four times slower.
- Changed runtime package or SDK: run its `build-package macos-arm64 <dir>` and put the result in
  `home/.vis/runtimes/<id>/<version>` of the dev home before the restart. The gateway does not do this in dev.
  Move away `home/.vis/runtimes/.release-<sha256 of "<id>/<version>">.sha256` too. It holds the digest of the first
  package of that version, and with another package no session can run a tool. Then run one tool call in a session.
  Never import the SDK from that package or change its files: sessions stop when they differ from the reviewed ones.
- Restart without asking. Then check that `/healthz` shows the current protocol, and report any turns that stopped.

## Checks
Use these tools, not `cargo test` or `npm test` in the shell. Use named arguments for `check` and `run_tests`.

| Target | Tools | Arguments |
| --- | --- | --- |
| Rust | `rs.check`, `rs.run_tests` | `package` for each touched crate |
| Companion | `js.check`, `js.run_tests` | `cwd="apps/vis-companion"` |
| Python runtime | `py.check`, `py.run_tests` | `cwd="crates/gateway/vis-python-runtime"` |

- Run `rs.format(paths=...)` on changed `.rs` files. For a test target, pass a root from
  `rs.workspace()` (`test_paths`) as `paths`.
- `js.check` runs `npm run typecheck` and `npm run lint` of the Companion too, and `rs.check` is Clippy on all targets.
  Outside a Vis session run them yourself: CI does.
- Push only after the checks pass.
- Changed `vis-gen` inputs (including `contract/schema/` or `contract/engine/`): run
  `cargo run --bin vis-gen` in `bash`. Commit outputs with inputs.
- Leave workspace checks and `.github/scripts/` to CI. Each `main` run finishes.
  The next covers all commits pushed during it.
- Clippy in the shell: `cargo clippy -p <crate> --all-targets`. No `--no-deps` and nothing after `--`: each other
  form makes the next one check all crates again (13-22 s, not 0.2 s). To fail on warnings, set `CARGO_BUILD_WARNINGS=deny`.
- Name the crate with `-p` in each `cargo` command.
- On a dev machine run `.github/scripts/dev-cargo` once, and again when `rust-toolchain.toml` changes. It sets a nightly
  Cargo with the stable compiler for this checkout, so each `-p` uses the same library features. Stable Cargo builds all
  crates again for each set of features and keeps the old ones: `target/` grew to 235 GB in a day.
- Share one `target/`. Logs and scratch files go in `/tmp`, never in `~/.cache`.
- Companion tests mock only the edges: browser, Capacitor and network. Never mock our own modules to skip them.
  - Gateway: `mockGateway({ settings: ... })` from `src/test-gateway.ts`. Name routes, never write `/v1/...` in a test.
    A new route goes in `ROUTES`; a test checks it against the contract. Leave old `fetch` stubs until you edit the test.
  - Phone: `vi.mock('@capacitor/core')` with no factory, then set `phone` from `src/test-phone.ts`.
  - Rows: `src/test-wire.ts`. Storage is there for each test. Waits: `skipWaits()` from `src/test-clock.ts`.
  - A mock that a second file needs moves to `__mocks__/` or `src/test-*.ts`.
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
