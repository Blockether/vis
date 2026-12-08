mod support;

use vis_tui_theme::Theme;

#[test]
fn diagrams_fit_and_invalid_sources_report_why() {
    let corpus = support::corpus();
    assert_eq!(corpus.len(), 56);
    for (id, source) in corpus {
        for cols in [40, 80, 120] {
            for theme in ["vis-dark", "vis-light"] {
                support::check(&id, &source, cols, Theme::by_id(theme).unwrap());
            }
        }
    }
}

#[test]
fn narrow_diagrams_do_not_panic() {
    for (id, source) in support::corpus() {
        for cols in [0, 1, 4, 8, 16, 24] {
            let draw = std::panic::catch_unwind(|| vis_tui_mermaid::draw(&source, cols, |_| None));
            assert!(draw.is_ok(), "a width of {cols} panicked for {id}");
        }
    }
}
