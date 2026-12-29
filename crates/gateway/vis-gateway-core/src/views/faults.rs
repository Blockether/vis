//! The fault lines of a node that breaks its component form, in the wording of
//! the contract message table. A line names a path, a rule and schema limits,
//! never a value that a person wrote.

use super::rules::{self, Messages, component, rules};
use serde_json::Value;

/// One broken rule: the path in the value, the keyword and the words for its message.
pub(super) struct Fault {
    pub(super) path: String,
    pub(super) keyword: &'static str,
    pub(super) values: Vec<(&'static str, String)>,
}

/// The sorted, distinct lines of node `node` against the form of its type. The
/// faults of a child belong to the child, which the caller checks on its own.
pub(super) fn node_lines(node: &Value) -> Vec<String> {
    let Some(form) = component(super::node::Node::new(node).type_name()) else {
        return Vec::new();
    };
    let messages = &rules().messages;
    let mut lines: Vec<String> = rules::faults(form, node)
        .iter()
        .filter(|fault| !fault.path.starts_with("/children/"))
        .map(|fault| line(messages, fault))
        .collect();
    lines.sort();
    lines.dedup();
    lines
}

/// `node <id> <lines>`, with at most the shown number of lines.
pub(super) fn node_text(id: &str, lines: &[String]) -> String {
    let messages = &rules().messages;
    let most = messages.most_shown;
    let mut shown = lines.get(..most).unwrap_or(lines).join("; ");
    let left = lines.len().saturating_sub(most);
    if left > 0 {
        shown.push_str("; ");
        shown.push_str(&render(&messages.more, &[("count", &left.to_string())]));
    }
    let id = clip(messages, id);
    render(&messages.node, &[("id", id), ("lines", &shown)])
}

fn line(messages: &Messages, fault: &Fault) -> String {
    let (rule, template) = if fault.keyword == "blank" {
        ("pattern", &messages.blank)
    } else {
        let template = messages.keywords.get(fault.keyword);
        (fault.keyword, template.unwrap_or(&messages.default))
    };
    let value = |(key, value): &'_ (&'static str, String)| match *key {
        "property" => (*key, clip(messages, value).to_owned()),
        _ => (*key, value.clone()),
    };
    let values: Vec<_> = fault.values.iter().map(value).collect();
    let mut values: Vec<_> = values.iter().map(|(key, value)| (*key, &**value)).collect();
    values.push(("rule", rule));
    let message = render(template, &values);
    let path = if fault.path.is_empty() {
        "/"
    } else {
        &fault.path
    };
    render(
        &messages.line,
        &[("path", path), ("message", &message), ("rule", rule)],
    )
}

/// `template` with a value for each `{key}`.
fn render(template: &str, values: &[(&str, &str)]) -> String {
    let mut out = String::new();
    let mut rest = template;
    while let Some((before, tail)) = rest.split_once('{') {
        out.push_str(before);
        match tail.split_once('}') {
            Some((key, after)) if key.bytes().all(|b| b.is_ascii_lowercase() || b == b'_') => {
                let value = values.iter().find(|(name, _)| *name == key);
                out.push_str(value.map_or("", |(_, value)| value));
                rest = after;
            }
            _ => {
                out.push('{');
                rest = tail;
            }
        }
    }
    out + rest
}

fn clip<'a>(messages: &Messages, name: &'a str) -> &'a str {
    let end = name.char_indices().nth(messages.most_name_chars);
    end.and_then(|(at, _)| name.get(..at)).unwrap_or(name)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_node_refusal_names_the_path_and_rule_of_the_contract() {
        let node = json!({"id":"bad","type":"canvas","cards":[],"flow":"back"});
        let lines = node_lines(&node);
        assert_eq!(
            node_text("bad", &lines),
            "node bad /flow - the value is not one of auto, right, down (enum)"
        );
        let node = json!({"id":"b","type":"button","label":7,"extra":true});
        let text = node_text("b", &node_lines(&node));
        assert!(
            text.contains("/label - expected string, got integer (type)"),
            "{text}"
        );
        assert!(
            text.contains("/ - unknown property \"extra\" (additionalProperties)"),
            "{text}"
        );
    }

    #[test]
    fn a_node_refusal_shows_at_most_five_lines() {
        let lines: Vec<String> = (0..7).map(|i| format!("/{i} - x (type)")).collect();
        assert!(node_text("n", &lines).ends_with("/4 - x (type); and 2 more"));
    }
}

#[cfg(test)]
mod fixture {
    use super::*;

    fn find<'a>(nodes: &'a Value, id: &str) -> Option<&'a Value> {
        nodes.as_array()?.iter().find_map(|node| {
            if node["id"] == id {
                Some(node)
            } else {
                find(&node["children"], id)
            }
        })
    }

    // Each node fault of the shared fixture that a schema rule gives has the
    // same text in every host. This test does not check the faults of hand rules.
    #[test]
    fn schema_node_faults_match_the_live_view_checks() {
        let checks: Value = serde_json::from_str(include_str!(
            "../../../../../contract/fixtures/live-view-checks.json"
        ))
        .unwrap();
        let mut compared = 0;
        for case in checks["cases"].as_array().unwrap() {
            let expect = &case["expect"];
            if expect["class"] != "node" {
                continue;
            }
            for (i, id) in expect["cards"].as_array().unwrap().iter().enumerate() {
                let id = id.as_str().unwrap();
                let mut node = find(&case["view"]["nodes"], id).unwrap().clone();
                super::super::materialize::live_defaults(&mut node);
                let lines = node_lines(&node);
                if !lines.is_empty() {
                    compared += 1;
                    assert_eq!(node_text(id, &lines), expect["text"][i], "{}", case["name"]);
                }
            }
        }
        assert!(compared >= 42, "{compared}");
    }

    #[test]
    fn inputs_and_list_items_take_the_contract_defaults() {
        for mut node in [
            serde_json::json!({"id":"g","type":"toggle","options":[{"value":"a","label":"A"},{"value":"b","label":"B"}]}),
            serde_json::json!({"id":"sp","type":"steps","steps":[{"id":"a","label":"One"},{"id":"b","label":"Two"}]}),
        ] {
            super::super::materialize::live_defaults(&mut node);
            assert!(super::super::rules::Shape::Component.fits(&node), "{node}");
        }
    }
}
