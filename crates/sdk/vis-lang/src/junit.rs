//! JUnit XML shared by pytest, Node and Bun. Reporters count cases differently.

pub use roxmltree::{Document, Node};

/// Direct failure and error elements in report order.
pub fn problems<'a, 'input: 'a>(case: Node<'a, 'input>) -> impl Iterator<Item = Node<'a, 'input>> {
    case.children()
        .filter(|child| matches!(child.tag_name().name(), "failure" | "error"))
}

/// Preserve adjacent text, escaped characters and CDATA.
pub fn body(problem: Node<'_, '_>) -> String {
    problem
        .children()
        .filter(Node::is_text)
        .filter_map(|node| node.text())
        .collect()
}
