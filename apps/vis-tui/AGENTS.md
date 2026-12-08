# vis-tui guidance

The terminal client of Vis. Only decisions that the code cannot show.

## Invariants
- A gateway consumer over HTTP and SSE. No engine code at run time.
- Check behavior and invariants across terminal sizes and themes. Keep few inline text snapshots.
  Give a reason in the commit if you change an inline snapshot to make a test pass.
- Wire keys, vocabulary and bounds come from `contract/`. No second catalog in Rust.
- One Cargo workspace for the repository. Shared dependency versions of the TUI crates are in the root
  `Cargo.toml` (`[workspace.dependencies]`). The TUI crates keep their own lint table.
- Crates: `vis-tui-grid` (grid capture and review), `vis-tui-theme`, `vis-tui-wire` (gateway client),
  `vis-tui-text` (width, wrap, markdown, tables), `vis-tui-width`, `vis-tui-syntax` (code colors),
  `vis-tui-mermaid`, `vis-tui` (the program), `tuidiff` (end-to-end PTY harness, development only).

## Commands
Run from the repository root.
- `CARGO_INCREMENTAL=0 cargo test --locked -j2 -p vis-tui -p vis-tui-grid -p vis-tui-theme -p vis-tui-wire -p vis-tui-text`
  `-p vis-tui-width -p vis-tui-syntax -p vis-tui-mermaid -p tuidiff`.
- `CARGO_INCREMENTAL=0 cargo clippy --locked -j2 -p vis-tui --all-targets -- -D warnings`, `cargo fmt --all --check`.
- Replay checks: `apps/vis-tui/e2e/candidate.sh` and `apps/vis-tui/e2e/turn.sh` (`docs/TUIDIFF.md`).
- Render tests: `docs/GRID.md`.
