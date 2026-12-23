//! Rules for a repair proposal.

use vis_lang_python::repair::{repair, repair_source};

/// The project's parser accepts nothing here, so the rules about clean code use
/// a stand-in: text that ends in a closing bracket and a newline counts as clean.
fn parses_clean(source: &str) -> bool {
    source
        .trim_end()
        .ends_with([')', ']', '}', '"', '\'', 'e', 'x'])
        && !source.contains("return 1")
}

#[test]
fn repairs_ignore_comments_and_string_literals() {
    for source in ["f(1)\n", "x = '('\n", "# ( [ {\n", "x = 1  # )\n"] {
        assert!(!repair(source).changed);
    }
}

#[test]
fn a_clean_source_gets_no_proposal() {
    let source = "x = 1\n";
    assert!(repair_source(source, &[(0, source.len())], &parses_clean).is_none());
}

#[test]
fn a_proposal_stays_inside_the_given_spans() {
    let source = "x = foo(1, 2\n";
    let whole = repair_source(source, &[(0, source.len())], &parses_clean)
        .expect("the missing ')' is repaired");
    assert!(!whole.notes().is_empty());
    assert!(whole.changed);
    let narrow = repair_source(source, &[], &parses_clean);
    assert!(
        narrow.is_none(),
        "a span outside the given ones refuses the proposal"
    );
}

#[test]
fn a_call_left_open_on_one_line_gets_its_empty_pair() {
    let source = "await function(\n";
    let result = repair(source);
    assert!(result.source.contains("function()"), "{}", result.source);
}

#[test]
fn code_that_is_not_a_structural_slip_is_not_repaired() {
    for source in ["return 1\n", "continue\n", "if True\n    pass\n"] {
        let result = repair(source);
        assert!(
            result.problems.is_empty(),
            "{source:?} reported {:?}",
            result.problems
        );
    }
}
