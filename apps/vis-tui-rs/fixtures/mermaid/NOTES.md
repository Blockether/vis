# Mermaid reference grids

The smoke test checks the diagrams listed in `smoke.txt` at 40, 80, and 120 columns in the Vis dark and light themes.
`tests/goldens.rs` uses the full grid cell comparator. The examples include wide text, long labels, cycles,
and diagrams that fall back to their source.

From `apps/vis-tui`, export the full corpus with the test class path:

```sh
clojure -X:deps prep
clojure -Sdeps '{:aliases {:export {:replace-paths ["src" "resources" "test"]}}}' -M:export -e \
  "(require 'com.blockether.vis.tui.golden.mermaid) (com.blockether.vis.tui.golden.mermaid/export! \"../vis-tui-rs/golden/mermaid\")"
```

From `apps/vis-tui-rs`, compare the output:

```sh
cargo test -p vis-tui-mermaid
cargo run --release -p vis-tui-mermaid --example parity -- golden/mermaid
```

The exporter reads the Mermaid examples in the reference tests and looks for Mermaid fences in the manual.
It uses the ten built-in themes. Each file has the theme role colors for that grid. The comparator fails
on a different cell, style, row count, or fallback reason. The timing excludes file input and cell comparison.
The full export stays local. Only the smoke grids and their inputs are in the repository.
