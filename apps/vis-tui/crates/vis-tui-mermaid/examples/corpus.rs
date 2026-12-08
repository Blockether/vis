//! Check the Mermaid source corpus and measure the run time.
#[path = "../tests/support/mod.rs"]
mod support;

use std::time::Instant;
use vis_tui_theme::Theme;

fn main() {
    let filters: Vec<_> = std::env::args().skip(1).collect();
    let start = Instant::now();
    let mut checked = 0;
    for (id, source) in support::corpus() {
        if !filters.is_empty() && !filters.iter().any(|filter| id.contains(filter)) {
            continue;
        }
        for cols in [40, 80, 120] {
            for theme in ["vis-dark", "vis-light"] {
                support::check(&id, &source, cols, Theme::by_id(theme).unwrap());
                checked += 1;
            }
        }
    }
    assert!(checked > 0, "No Mermaid sources match");
    println!(
        "{checked} renders checked in {:.1} ms",
        start.elapsed().as_secs_f64() * 1000.0
    );
}
