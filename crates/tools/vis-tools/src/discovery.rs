//! `apropos(pattern)` and `doc(target)` over the facts that the session sends.
//!
//! Only the runtime knows what a session can reach: its callable names, the
//! docs, signatures and kinds of its tools, and the gists of its own `def`s.
//! It sends these facts with each call. The host ranks and formats them.

use crate::{Error, matcher};
use serde_json::{Map, Value, json};

const BODY: usize = 160;

struct Entry {
    name: String,
    kind: String,
    text: String,
    call: Option<String>,
}

/// One line for each built-in verb. The runtime sends names, not prose.
const BUILTINS: &[(&str, &str)] = &[
    (
        "apropos",
        "Search the tools of this session by a regular expression.",
    ),
    (
        "doc",
        "Print the whole page of one tool, or the list of tools.",
    ),
    (
        "defs",
        "List the helpers and values that this session defined.",
    ),
    ("ls", "List workspace files and folders."),
    ("show", "Read a file or a part of it, with line numbers."),
    ("edit", "Replace exact text in a file, or write a new file."),
    ("grep", "Search workspace text with a regular expression."),
    ("bash", "Run a shell command as a task in the workspace."),
    ("wait", "Wait for a task and return its snapshot."),
    ("wait_first", "Wait for the first of some tasks to finish."),
    ("result", "Wait for a task and return its value."),
    ("snapshot", "Read the current state of a task."),
    ("cancel", "Stop a task."),
    ("send", "Send input to a running task."),
    ("logs", "Read the output log of a task."),
    (
        "gather",
        "Run some calls at the same time and return each result.",
    ),
    ("next_page", "Read the next page of a paged result."),
    ("pages", "Read some pages of a paged result."),
    ("all", "Read every page of a paged result as one text."),
    ("attach", "Attach a file, bytes or a figure to the reply."),
    ("attachments", "List the attachments of this session."),
    ("attachment", "Read the metadata of one attachment."),
    ("read_attachment", "Read the bytes of one attachment."),
    (
        "show_attachment",
        "Read the id, name, media type and size of one attachment.",
    ),
    ("list_attachments", "List the attachments of this session."),
    ("get_attachment", "Read one attachment."),
    ("council", "Start subagents and collect their answers."),
    (
        "vis",
        "The Vis SDK: sessions, settings, views, providers and more.",
    ),
];

fn builtin(name: &str) -> Option<&'static str> {
    BUILTINS
        .iter()
        .find(|(known, _)| *known == name)
        .map(|(_, text)| *text)
}

fn table<'a>(facts: &'a Value, key: &str) -> Option<&'a Map<String, Value>> {
    facts.get(key).and_then(Value::as_object)
}

fn text(facts: &Value, key: &str, name: &str) -> String {
    table(facts, key)
        .and_then(|rows| rows.get(name))
        .and_then(Value::as_str)
        .unwrap_or_default()
        .to_owned()
}

fn corpus(facts: &Value) -> Vec<Entry> {
    let mut names: Vec<String> = facts
        .get("names")
        .and_then(Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(Value::as_str)
        .map(str::to_owned)
        .collect();
    let mut documented: Vec<String> = table(facts, "docs")
        .into_iter()
        .flat_map(|rows| rows.keys().cloned())
        .collect();
    documented.sort();
    for name in documented {
        if !names.contains(&name) {
            names.push(name);
        }
    }
    names
        .into_iter()
        .map(|name| {
            let registered = Some(text(facts, "docs", &name))
                .filter(|doc| !doc.is_empty())
                .or_else(|| builtin(&name).map(str::to_owned))
                .unwrap_or_default();
            // A name with a def gist is the session's own helper.
            let own_def = table(facts, "def_docs").is_some_and(|rows| rows.contains_key(&name));
            let kind = Some(text(facts, "kinds", &name))
                .filter(|kind| !kind.is_empty())
                .unwrap_or_else(|| if own_def { "local" } else { "tool" }.to_owned());
            let own = if registered.is_empty() {
                text(facts, "def_docs", &name)
            } else {
                registered
            };
            let call = [
                text(facts, "calls", &name),
                Some(text(facts, "sigs", &name))
                    .filter(|sig| !sig.is_empty())
                    .map(|sig| format!("{name}{sig}"))
                    .unwrap_or_default(),
                text(facts, "def_calls", &name),
            ]
            .into_iter()
            .find(|call| !call.is_empty());
            Entry {
                name,
                kind,
                text: own,
                call,
            }
        })
        .collect()
}

/// The first prose line, cut to one display row.
fn body(text: &str) -> String {
    let line = text
        .lines()
        .map(str::trim)
        .find(|line| !line.is_empty())
        .unwrap_or_default();
    match line.char_indices().nth(BODY) {
        Some((at, _)) => format!("{}…", line.get(..at).unwrap_or(line)),
        None => line.to_owned(),
    }
}

/// `apropos` lists tools, not the session's own `def`s or private names.
fn visible(entry: &Entry) -> bool {
    entry.kind != "local" && !entry.name.starts_with('_')
}

pub(crate) fn apropos(facts: &Value, pattern: &str) -> Result<Value, Error> {
    let regex = matcher::build(pattern, true)
        .or_else(|| matcher::build(&regex_escape(pattern), true))
        .ok_or_else(|| Error::tool("apropos: use a valid pattern."))?;
    let mut hits: Vec<(bool, Entry)> = corpus(facts)
        .into_iter()
        .filter(visible)
        .filter_map(|entry| {
            let named = regex.is_match(entry.name.as_str());
            (named || regex.is_match(entry.text.as_str())).then_some((named, entry))
        })
        .collect();
    // Name matches first; the corpus order stays inside each group.
    hits.sort_by_key(|(named, _)| !named);
    let rows: Vec<Value> = hits
        .iter()
        .map(|(_, entry)| json!({"name":entry.name,"kind":entry.kind,"body":body(&entry.text)}))
        .collect();
    let lines: Vec<String> = hits
        .iter()
        .map(|(_, entry)| match body(&entry.text) {
            text if text.is_empty() => format!("{} {}", entry.kind, entry.name),
            text => format!("{} {} — {text}", entry.kind, entry.name),
        })
        .collect();
    let display = if lines.is_empty() {
        "apropos: no matches".to_owned()
    } else {
        lines.join("\n")
    };
    Ok(json!({"value":rows,"row_displays":lines,"__vis_display__":display}))
}

fn regex_escape(text: &str) -> String {
    text.chars()
        .flat_map(|c| {
            let special = "\\.+*?()|[]{}^$#&-~".contains(c);
            special.then_some('\\').into_iter().chain([c])
        })
        .collect()
}

pub(crate) fn doc(facts: &Value, target: &str, live: &Value) -> Value {
    let entries = corpus(facts);
    let target = target.trim();
    if target.is_empty() {
        let rows: Vec<String> = entries
            .iter()
            .filter(|entry| visible(entry))
            .map(|entry| format!("  {} — {}", entry.name, body(&entry.text)))
            .collect();
        return json!(format!(
            "Tools of this session. Call doc(\"name\") for one page, apropos(\"pattern\") to search.\n{}",
            rows.join("\n")
        ));
    }
    let lower = target.to_lowercase();
    let found = entries
        .iter()
        .find(|entry| entry.name == target)
        .or_else(|| {
            entries
                .iter()
                .find(|entry| entry.name.to_lowercase() == lower)
        });
    if let Some(entry) = found.filter(|entry| !entry.text.is_empty()) {
        let head = entry.call.clone().unwrap_or_else(|| entry.name.clone());
        return json!(format!("{head}\n\n{}", entry.text));
    }
    if let Some(prose) = live
        .get("doc")
        .and_then(Value::as_str)
        .filter(|doc| !doc.is_empty())
    {
        let signature = live
            .get("signature")
            .and_then(Value::as_str)
            .unwrap_or_default();
        return json!(format!("{target}{signature}\n\n{prose}"));
    }
    if let Some(entry) = found {
        return json!(format!(
            "{}\n\nThis session defined it and it carries no docstring. defs(\"{}\") returns its source.",
            entry.call.clone().unwrap_or_else(|| entry.name.clone()),
            entry.name
        ));
    }
    json!(format!(
        "doc: no entry for {target:?}. Search with apropos({:?}).",
        target
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn facts() -> Value {
        json!({
            "names": ["grep", "show", "helper", "_hidden", "ls", "mystery"],
            "docs": {"grep": "Search workspace text.\nMore.", "show": "Read a file.", "_hidden": "x"},
            "sigs": {"grep": "(spec)"},
            "kinds": {"show": "tool"},
            "def_docs": {"helper": "My helper."}
        })
    }

    #[test]
    fn apropos_finds_tools_by_name_and_text() {
        let reply = apropos(&facts(), "file|search|myst").unwrap();
        assert_eq!(
            reply["value"],
            json!([
                {"name":"mystery","kind":"tool","body":""},
                {"name":"grep","kind":"tool","body":"Search workspace text."},
                {"name":"show","kind":"tool","body":"Read a file."},
                {"name":"ls","kind":"tool","body":"List workspace files and folders."}
            ])
        );
        assert_eq!(reply["row_displays"][0], "tool mystery");
        assert_eq!(
            reply["row_displays"][1],
            "tool grep — Search workspace text."
        );
        assert_eq!(
            apropos(&facts(), "helper").unwrap()["__vis_display__"],
            "apropos: no matches"
        );
        assert_eq!(apropos(&facts(), "(").unwrap()["value"], json!([]));
    }

    #[test]
    fn doc_prints_the_call_and_the_whole_text() {
        assert_eq!(
            doc(&facts(), "grep", &Value::Null),
            "grep(spec)\n\nSearch workspace text.\nMore."
        );
        assert!(
            doc(&facts(), "", &Value::Null)
                .as_str()
                .unwrap()
                .contains("  show — Read a file.")
        );
        assert_eq!(
            doc(
                &facts(),
                "json.dumps",
                &json!({"doc":"Serialize.","signature":"(obj)"})
            ),
            "json.dumps(obj)\n\nSerialize."
        );
        assert!(
            doc(&facts(), "nope", &Value::Null)
                .as_str()
                .unwrap()
                .starts_with("doc: no entry")
        );
    }
}
