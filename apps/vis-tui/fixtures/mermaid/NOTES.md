# Mermaid diagram inputs

`smoke.txt` lists the diagrams in `inputs/`. The examples cover wide text,
long labels, cycles and invalid input. The tests check that the diagrams fit
at 40, 80, and 120 columns in both themes. They also check narrow widths and
fallback messages.

Run the render checks from the repository root.

```sh
CARGO_INCREMENTAL=0 cargo test --locked -j2 -p vis-tui-mermaid
CARGO_INCREMENTAL=0 cargo run --locked -j2 --release -p vis-tui-mermaid --example corpus
```
