# vis-tui-rs guidance

The Rust terminal client of Vis. The [accepted reference](docs/REFERENCE.md) records the old client and its exporters.

## Invariants
- A gateway consumer over HTTP and SSE, with no engine code, JVM, Java, or Clojure at run time.
- Parity is the target: for the same gateway data, terminal size, theme and keys, each screen cell has the same
  character, foreground, background and style as the accepted reference.
  A difference is a defect of this project, unless the lead accepts it in `docs/KEYGAP.md`.
- Proof of parity is a golden grid (`docs/GRID.md`) that the Clojure TUI writes and a Rust test compares.
  Never write a golden grid by hand. Never change a golden grid to make a Rust test pass.
- Wire keys, vocabulary and bounds come from `packages/vis-contract/`. No second catalog in Rust.
- Shared dependency versions are in the workspace `Cargo.toml` only.
- Crates: `vis-tui-grid` (golden grid format and compare), `vis-tui-theme`, `vis-tui-wire` (gateway client),
  `vis-tui-text` (width, wrap, markdown, tables), `vis-tui-syntax` (code colors), `vis-tui-mermaid`,
  `vis-tui` (the program), `tuidiff` (end-to-end pty harness, development only).
- Use the pinned worktree for an old export. Make PNGs with the production painters.

## Commands
Run from `apps/vis-tui-rs/`.
- `cargo test --locked --workspace`, `cargo clippy --locked --workspace --all-targets -- -D warnings`, `cargo fmt --all --check`.
- PNG capture: see `docs/CAPTURE.md`.
- Grid tests: see `docs/GRID.md`.
