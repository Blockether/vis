mod support;

use std::fs;

#[test]
fn smoke_goldens() {
    let root = support::golden_root();
    let manifest = fs::read_to_string(root.join("smoke.txt")).unwrap();
    let mut count = 0;
    let mut errors = Vec::new();
    for input in manifest.lines() {
        for cols in [40, 80, 120] {
            for theme in ["vis-dark", "vis-light"] {
                let file = root.join(format!("{input}-{cols}-{theme}.json"));
                let grid =
                    support::read_grid(&file).unwrap_or_else(|e| panic!("{}: {e}", file.display()));
                let source = fs::read_to_string(support::input_path(&root, &grid)).unwrap();
                let result =
                    vis_tui_mermaid::draw(&source, cols, |role| support::color(&grid, role));
                if let Err(e) = support::check(&grid, result) {
                    errors.push(format!("{}: {e}", grid.id));
                }
                count += 1;
            }
        }
    }
    eprintln!(
        "Mermaid smoke: {}/{count} grids matched",
        count - errors.len()
    );
    assert!(count > 0);
    assert!(errors.is_empty(), "{}", errors.join("\n"));
}

#[test]
fn lanterna_width() {
    let root = support::golden_root();
    let corpus: Vec<(String, usize)> =
        serde_json::from_slice(&fs::read(root.join("inputs/width.json")).unwrap()).unwrap();
    eprintln!("Mermaid widths: {} strings", corpus.len());
    for (text, width) in corpus {
        assert_eq!(vis_tui_width::width(&text), width, "{text:?}");
    }
}

#[test]
fn narrow_diagrams_do_not_panic() {
    let root = support::golden_root();
    let manifest = fs::read_to_string(root.join("smoke.txt")).unwrap();
    for id in manifest.lines() {
        let source = fs::read_to_string(root.join("inputs").join(format!("{id}.mmd"))).unwrap();
        for cols in [0, 1, 4, 8, 16, 24] {
            let draw = std::panic::catch_unwind(|| vis_tui_mermaid::draw(&source, cols, |_| None));
            assert!(draw.is_ok(), "a width of {cols} panicked for {id}");
        }
    }
}
