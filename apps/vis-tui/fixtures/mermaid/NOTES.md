# Mermaid golden grids

The smoke test checks the diagrams listed in `smoke.txt` at 40, 80, and 120 columns in the Vis dark and light themes.
`tests/goldens.rs` uses the full grid cell comparator. The examples include wide text, long labels, cycles,
and diagrams that fall back to their source.

Compare the grids from the repository root:

```sh
cargo test -p vis-tui-mermaid
cargo run --release -p vis-tui-mermaid --example corpus -- apps/vis-tui/golden/mermaid
```

Each file has the theme role colors for that grid. The comparator fails on a different cell, style,
row count, or fallback reason. The timing excludes file input and cell comparison.
Only the smoke grids and their inputs are in the repository. A change to a golden grid needs review.
