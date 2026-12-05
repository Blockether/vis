# vis-tui-rs guidance

The Rust terminal client of Vis. It replaces `apps/vis-tui/` (Clojure, Lanterna) when it is at parity.

## Invariants
- A gateway consumer over HTTP and SSE, like `apps/vis-tui/`. No engine code, no JVM, no Java, no Clojure at run time.
- Parity is the target: for the same gateway data, terminal size, theme and keys, each screen cell has the same
  character, foreground, background and style as `apps/vis-tui/`. The Clojure TUI is the reference until cutover.
  A difference is a defect of this project, unless the lead accepts it in `docs/DIFFERENCES.md`.
- Proof of parity is a golden grid (`docs/GRID.md`) that the Clojure TUI writes and a Rust test compares.
  Never write a golden grid by hand. Never change a golden grid to make a Rust test pass.
- Wire keys, vocabulary and bounds come from `packages/vis-contract/`. No second catalog in Rust.
- Shared dependency versions are in the workspace `Cargo.toml` only.
- Crates: `vis-tui-grid` (golden grid format and compare), `vis-tui-theme`, `vis-tui-wire` (gateway client),
  `vis-tui-text` (width, wrap, markdown, tables), `vis-tui-syntax` (code colors), `vis-tui-mermaid`,
  `vis-tui` (the program), `tuidiff` (end-to-end pty harness, development only).
- Do not change the behavior of `apps/vis-tui/`. A golden exporter goes on its test path
  (`apps/vis-tui/test/com/blockether/vis/tui/golden/`).

## Commands
Run from `apps/vis-tui-rs/`.
- `cargo test --workspace`, `cargo clippy --workspace --all-targets -- -D warnings`, `cargo fmt --all --check`.
- Golden export: see `docs/GRID.md`.
