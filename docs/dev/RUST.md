# Rust, contract and runtimes

## Layout
- One Cargo workspace. Crates: `crates/<group>/<crate>`. Membership: `.github/scripts/check-layout`.
  Owners: `docs/subsystems/README.md`.
- Vis TUI paused. Last version: `git show 5f9a2209bf60fc84081d972ba27fe0f974c3930f:apps/vis-tui/`.
- `contract/` owns wire keys, vocabulary, bounds and fixtures. Test wire values against it.
  Update gateway, Companion and SDK together on contract changes.
- Typed durations (human or model): `timeout` (Council: `reply_timeout`), float seconds.
  Wire, JSON and storage: integer milliseconds, durations `_ms`, instants `_at`. Migrate old rows on key renames.
- `vis-gateway-server` supplies sockets, files, clocks and processes to `vis-gateway-core` and `vis-contract` via ports.
- Python runtime and SDK: `crates/gateway/vis-python-runtime`. Runtimes run blocks, keep state, show
  values, bind tools and interrupt. Gateway owns supervision, tasks, shells, checkpoints and validation.
  The SDK uses its generated types, never `dict[str, Any]`.
- All languages have the same tool calls: `vis_lang::CALLS`. The prompt describes them once
  (`vis_lang::GUIDE`), and a test checks each language. Other arguments are only in the `doc` of a tool.
- Shared types live in `crates/wire/vis-contract`, generated from `contract/schema/`. No other types crate.
  Code that uses them lives in its own crate.
  Known shapes are structs and enums. Never read them as `row["status"]`. Translate a database row in one place.
  `ast-grep scan` refuses such reads and `json!({"status": ...})`.
- An object of `contract/schema/` names its keys. For data of someone else, its description says
  "The <owner> chooses ..." or "The <owner> defines ...". `vis-gen` refuses any other open object.
- Known names are enums too: `routes::{Param, QueryKey}`, `header::Header`, `env::Var`. Their `name()` gives the text.
  Never write a bare string for a known status, header, query key or environment variable.
  JSON of a person, an extension or a foreign server stays `Value`. Say why at that place.
- `vis-tools` has the code: host tools, extension workers (`worker`) and the jail (`jail`).
- Write JSON with `vis_codec::json`, count it with `vis_codec::wire::json_len`. Never make a text only to measure it.
- A type lives in the module of its domain, never of a layer or a file. Name it in `crates/tools/vis-dev/src/shapes/list.rs`.
- Merge two types only when they are one concept: the same meaning of `None` and the same reason to change.
- One interface. Drop the old one at cutover. No version names or compatibility shims.
- No migrations and no readers for old data. A change of a stored shape raises `GENERATION`: Vis refuses an older store and leaves it as it is.

## Work
- User-visible bug: first write a failing test. Snapshot failure: fix the code.
- New dependency: record why and size cost in `docs/deps/<crate>.md`.
- Lint exception: `#[expect(lint, reason = "...")]`. Name the invariant.
- Runtime repo paths: find workspace `Cargo.toml` from the current directory. Never use `env!("CARGO_MANIFEST_DIR")`.
- External runtime or `vis-jail`: push upstream before updating its pin in `contract/engine/`.

## Checks
Use these tools, not `cargo test` or `npm test` in the shell. Use named arguments for `check` and `run_tests`.

| Target | Tools | Arguments |
| --- | --- | --- |
| Rust | `rs.check`, `rs.run_tests` | `package` for each touched crate |
| Companion | `js.check`, `js.run_tests` | `cwd="apps/vis-companion"` |
| Python runtime | `py.check`, `py.run_tests` | `cwd="crates/gateway/vis-python-runtime"` |

- The tools prepare what they need and say so: `py.run_tests` makes the `.venv` of the project. `rs.*` installs a
  missing toolchain or component. The linked toolchain `vis-dev` is only made by `.github/scripts/dev-cargo`.
- Run `rs.format(paths=...)` on changed `.rs` files. For a test target, pass a root from
  `rs.workspace()` (`test_paths`) as `paths`.
- `js.check` runs `npm run typecheck` and `npm run lint` of the Companion too, and `rs.check` is Clippy on all targets.
  Outside a Vis session run them yourself: CI does.
- Before a push run `cargo run -q --bin vis-lint-packages <crate>...` for the touched crates (1-2 s when
  they are built). `rs.check` does not show the counted lints (`docs/LINT.md`), and CI fails when a count goes up.
  A Mac run compares the macOS counts only: it misses findings in code for Linux, such as `cfg(target_os = "linux")`.
- Push only after the checks pass.
- Changed `vis-gen` inputs (including `contract/schema/` or `contract/engine/`): run
  `cargo run --bin vis-gen` in `bash`. Commit outputs with inputs.
- Leave workspace checks and `.github/scripts/` to CI. Each `main` run finishes.
  The next covers all commits pushed during it.
- Clippy in the shell: `cargo clippy -p <crate> --all-targets`. No `--no-deps` and nothing after `--`: each other
  form makes the next one check all crates again (13-22 s, not 0.2 s). To fail on warnings, set `CARGO_BUILD_WARNINGS=deny`.
- Name the crate with `-p` in each `cargo` command.
- Use only the `vis-dev` toolchain through rustup: plain `cargo` in this checkout. Homebrew Cargo is an error, and so is
  `rustup run <version> cargo`: both skip `cargo-gc`, and another compiler breaks the shared `target/` (`E0514`).
  Check it with `rustup which cargo` and `cargo --version`: a path in `toolchains/vis-dev` and no `(Homebrew)`.
- On a dev machine run `.github/scripts/dev-cargo` once, and again when `rust-toolchain.toml` changes. It sets a nightly
  Cargo with the stable compiler for this checkout, so each `-p` uses the same library features. Stable Cargo builds all
  crates again for each set of features and keeps the old ones: `target/` grew to 235 GB in a day.
  The script also puts `cargo-gc` behind `build`, `check`, `clippy`, `test` and `bench`. It deletes builds that no recent
  command used, so never clean `target/` by hand. It also gives the compiler 8 threads for each crate.
  If the compiler itself crashes or hangs, run `dev-cargo off` and try again.
- Share one `target/`. Logs and scratch files go in `/tmp`, never in `~/.cache`.
- Never commit ad hoc tests. Use `tests/local/` or list exact paths in `.git/info/exclude` if they must live elsewhere.
