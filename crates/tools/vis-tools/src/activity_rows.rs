//! The Activity rows of the built-in verbs. A file or search row is quiet: the digest
//! counts it by its signal, and a client draws it as `verb · object`. A command row
//! shows its terminal, as the shell gallery of the contract does.

use crate::{Error, listing::Listing, page::Replay};
use serde_json::{Map, Value, json};

/// Most terminal lines that a command row keeps, by the Activity schema.
const TERMINAL_LINES: usize = 400;
/// Most characters of one terminal line, by the Activity schema.
const LINE_CHARS: usize = 4096;

/// The row of one `show`, `edit` or `grep` call, or `None` for another verb.
pub(crate) fn call(replay: &Replay, error: Option<&Error>) -> Option<Value> {
    let path = || replay.arg(0).as_str().unwrap_or_default().to_owned();
    let (operation, signal, verb, object, file) = match replay.tool.as_str() {
        "show" => ("cat", "observation", "Read", path(), true),
        "edit" => ("patch", "mutation", "Edited", path(), true),
        "grep" => ("grep", "observation", "Searched", query(replay), false),
        _ => return None,
    };
    let mut row = quiet(operation, signal, verb, &object);
    if file && !object.is_empty() {
        put(
            &mut row,
            "resources",
            json!([{"type": "file", "id": object}]),
        );
    }
    if let Some(error) = error {
        put(&mut row, "state", json!("failed"));
        put(&mut row, "error_summary", json!(error.message));
        put(
            &mut row,
            "evidence",
            json!([{"kind": "error", "text": error.message}]),
        );
    }
    Some(row)
}

/// The row of one `ls` call.
#[cfg_attr(not(feature = "native"), allow(dead_code))]
pub(crate) fn listing(listings: &[Listing]) -> Value {
    let paths: Vec<&str> = listings.iter().map(|l| l.path.as_str()).collect();
    quiet("ls", "observation", "Listed", &paths.join(", "))
}

/// The row of one finished shell command.
#[cfg_attr(not(feature = "native"), allow(dead_code))]
pub(crate) fn shell(snapshot: &Value) -> Value {
    let command = snapshot["command"].as_str().unwrap_or_default().trim();
    let head = command.lines().next().unwrap_or("bash");
    let exit = snapshot["exit"].as_i64();
    let out = snapshot["out"].as_str().unwrap_or_default();
    let mut lines: Vec<Value> = out
        .lines()
        .map(|line| json!({"text": clean(line), "stream": "stdout"}))
        .collect();
    let omitted = lines.len().saturating_sub(TERMINAL_LINES);
    lines.drain(..omitted);
    let mut terminal = json!({
        "type": "terminal",
        "command": command.lines().filter(|l| !l.trim().is_empty()).map(clean).collect::<Vec<_>>(),
        "lines": lines,
    });
    if terminal
        .get("command")
        .and_then(Value::as_array)
        .is_none_or(Vec::is_empty)
    {
        put(&mut terminal, "command", json!(["bash"]));
    }
    if omitted > 0 {
        put(&mut terminal, "omitted_lines", json!(omitted));
    }
    let mut presentation = json!({"headline": clean(head), "summary": "", "content": [terminal]});
    let mut row = quiet("bash", "external", "Ran", command);
    put(&mut row, "presenter", json!("bash"));
    if let Some(exit) = exit {
        if let Some(terminal) = presentation
            .get_mut("content")
            .and_then(Value::as_array_mut)
            .and_then(|rows| rows.first_mut())
        {
            put(terminal, "exit", json!(exit));
        }
        put(
            &mut presentation,
            "verdict",
            json!(if exit == 0 { "passed" } else { "failed" }),
        );
        if exit != 0 {
            // A failed command is a failed call: the digest counts it with the others.
            put(&mut row, "state", json!("failed"));
            if let Some(last) = out.lines().rev().find(|l| !l.trim().is_empty()) {
                put(&mut presentation, "outcome", json!(clean(last)));
            }
        }
    }
    if let Some(ms) = snapshot["duration_ms"].as_u64() {
        put(&mut row, "duration_ms", json!(ms));
    }
    if let Some(id) = snapshot["id"].as_str().filter(|id| !id.is_empty()) {
        put(&mut row, "handle_id", json!(id));
    }
    put(&mut row, "presentation", presentation);
    row.as_object_mut().map(|r| r.remove("fallback"));
    row
}

/// The Activity projection of the rows of one block, in call order.
#[cfg_attr(not(feature = "native"), allow(dead_code))]
pub(crate) fn projection(rows: Vec<Value>) -> Option<Value> {
    if rows.is_empty() {
        return None;
    }
    let mut counts = Map::from_iter(
        ["running", "succeeded", "failed", "cancelled"].map(|key| (key.to_owned(), json!(0))),
    );
    let rows: Vec<Value> = (1..)
        .zip(rows)
        .map(|(sequence, mut row)| {
            put(&mut row, "id", json!(format!("call-{sequence}")));
            put(&mut row, "sequence", json!(sequence));
            let state = row
                .get("state")
                .and_then(Value::as_str)
                .unwrap_or("succeeded")
                .to_owned();
            if let Some(n) = counts.get_mut(&state) {
                *n = json!(n.as_u64().unwrap_or_default().saturating_add(1));
            }
            row
        })
        .collect();
    let count = |key: &str| counts.get(key).and_then(Value::as_u64).unwrap_or_default();
    let state = ["running", "failed", "cancelled"]
        .into_iter()
        .find(|key| count(key) > 0)
        .unwrap_or("succeeded");
    Some(json!({"state": state, "counts": counts, "rows": rows}))
}

fn quiet(operation: &str, signal: &str, verb: &str, object: &str) -> Value {
    let mut row = json!({
        "id": "", "sequence": 0, "operation": operation, "presenter": "generic",
        "signal": signal, "state": "succeeded", "summary": object,
        "resources": [], "evidence": [], "fallback": {"headline": verb},
    });
    if !object.trim().is_empty() {
        if let Some(fallback) = row.get_mut("fallback") {
            put(fallback, "object", json!(object));
        }
    }
    row
}

/// The words a `grep` call looked for.
fn query(replay: &Replay) -> String {
    let spec = replay.arg(0).as_object().unwrap_or(&replay.options);
    match spec.get("query") {
        Some(Value::String(text)) => text.clone(),
        Some(Value::Array(items)) => items
            .iter()
            .filter_map(Value::as_str)
            .collect::<Vec<_>>()
            .join(" | "),
        _ => String::new(),
    }
}

/// One terminal line: no control characters but tab, and at most `LINE_CHARS`.
fn clean(line: &str) -> String {
    line.chars()
        .filter(|c| *c == '\t' || !(c.is_control() || matches!(c, '\u{2028}' | '\u{2029}')))
        .take(LINE_CHARS)
        .collect()
}

fn put(value: &mut Value, key: &str, field: Value) {
    if let Some(row) = value.as_object_mut() {
        row.insert(key.into(), field);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_read_is_a_quiet_observation_of_its_file() {
        let row = call(
            &Replay::new("show", vec![json!("src/queue.rs")], Map::new()),
            None,
        )
        .unwrap();
        assert_eq!(row["signal"], "observation");
        assert_eq!(
            row["fallback"],
            json!({"headline": "Read", "object": "src/queue.rs"})
        );
        assert_eq!(
            row["resources"],
            json!([{"type": "file", "id": "src/queue.rs"}])
        );
        assert!(row.get("presentation").is_none());
    }

    #[test]
    fn a_refused_edit_is_a_failed_mutation() {
        let error = Error::tool("old text not found");
        let replay = Replay::new(
            "edit",
            vec![json!("a.rs"), json!("x"), json!("y")],
            Map::new(),
        );
        let row = call(&replay, Some(&error)).unwrap();
        assert_eq!(
            (row["signal"].as_str(), row["state"].as_str()),
            (Some("mutation"), Some("failed"))
        );
        assert_eq!(row["error_summary"], "old text not found");
    }

    #[test]
    fn a_search_names_its_query() {
        let spec = json!({"query": ["Raw execution", "raw_execution"], "paths": ["."]});
        let row = call(&Replay::new("grep", vec![spec], Map::new()), None).unwrap();
        assert_eq!(row["fallback"]["object"], "Raw execution | raw_execution");
    }

    // User report: a failed `git push` did not count as failed in the digest.
    #[test]
    fn a_command_that_exits_nonzero_is_a_failed_row() {
        let row = shell(
            &json!({"command": "git push", "exit": 1, "out": "error: rejected\n", "id": "job-1"}),
        );
        assert_eq!(row["state"], "failed");
        assert_eq!(row["presentation"]["verdict"], "failed");
        assert_eq!(row["presentation"]["outcome"], "error: rejected");
        let passed = shell(&json!({"command": "git status", "exit": 0, "out": ""}));
        assert_eq!(
            (
                passed["state"].as_str(),
                passed["presentation"]["verdict"].as_str()
            ),
            (Some("succeeded"), Some("passed"))
        );
    }

    #[test]
    fn a_projection_counts_its_rows_and_numbers_them() {
        let failed = call(
            &Replay::new("edit", vec![json!("a.rs")], Map::new()),
            Some(&Error::tool("no")),
        )
        .unwrap();
        let read = call(&Replay::new("show", vec![json!("a.rs")], Map::new()), None).unwrap();
        let p = projection(vec![read, failed]).unwrap();
        assert_eq!(p["state"], "failed");
        assert_eq!(
            p["counts"],
            json!({"running": 0, "succeeded": 1, "failed": 1, "cancelled": 0})
        );
        assert_eq!(p["rows"][1]["id"], "call-2");
        assert!(projection(vec![]).is_none());
    }
}
