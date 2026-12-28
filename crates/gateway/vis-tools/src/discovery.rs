//! `apropos(pattern)` and `doc(target)` over the facts that the session sends.
//!
//! Only the runtime knows what a session can reach: its callable names, the
//! docs, signatures and kinds of its tools, and the gists of its own `def`s.
//! It sends these facts with each call. The host ranks and formats them.

use crate::{Error, Guide, matcher};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{borrow::Cow, collections::BTreeMap};
use vis_contract::{foreign, runtime::DisplayEnvelope};

const BODY: usize = 160;

struct Entry {
    name: String,
    kind: String,
    text: String,
    call: Option<String>,
    /// A guide or a skill: its summary and the text that `apropos` searches.
    guide: Option<(String, String)>,
}

impl Entry {
    fn summary(&self) -> String {
        self.guide
            .as_ref()
            .map_or_else(|| body(&self.text), |(summary, _)| body(summary))
    }
    fn searched(&self) -> &str {
        self.guide
            .as_ref()
            .map_or(self.text.as_str(), |(_, search)| search.as_str())
    }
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
    ("ls", "List files and folders in the session root."),
    ("show", "Read a file or a part of it, with line numbers."),
    ("edit", "Replace exact text in a file, or write a new file."),
    (
        "grep",
        "Search text in the session root with a regular expression.",
    ),
    ("bash", "Run a shell command as a task in the session root."),
    ("wait", "Wait for a task and return its snapshot."),
    ("wait_first", "Wait for the first of some tasks to finish."),
    ("result", "Wait for a task and return its value."),
    ("snapshot", "Read the current state of a task."),
    ("cancel", "Stop a task."),
    ("send", "Send input to a running task."),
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

/// Empty for a value of another type.
#[derive(Default, Deserialize)]
struct Text<'a>(#[serde(borrow, deserialize_with = "foreign::text")] Cow<'a, str>);

/// One text for each name.
#[derive(Default, Deserialize)]
#[serde(transparent)]
struct Table<'a>(#[serde(borrow)] BTreeMap<String, Text<'a>>);

impl Table<'_> {
    /// Empty when the table does not have the name.
    fn text(&self, name: &str) -> &str {
        self.0.get(name).map_or("", |text| &text.0)
    }
}

/// What the runtime knows of its session.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Facts<'a> {
    #[serde(borrow, deserialize_with = "foreign::texts")]
    names: Vec<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    docs: Table<'a>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    kinds: Table<'a>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    calls: Table<'a>,
    /// The arguments of a tool. They follow its name.
    #[serde(borrow, deserialize_with = "foreign::object")]
    sigs: Table<'a>,
    /// The helpers that the session defined itself.
    #[serde(borrow, deserialize_with = "foreign::object")]
    def_docs: Table<'a>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    def_calls: Table<'a>,
}

/// What the runtime found at the name itself.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Live<'a> {
    #[serde(borrow, deserialize_with = "foreign::text")]
    doc: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::text")]
    signature: Cow<'a, str>,
}

/// The tools of the session, then the guides and skills that the host reads.
/// A tool name wins over a guide or a skill with the same name.
fn corpus(facts: &Value, guides: Vec<Guide>) -> Vec<Entry> {
    let mut entries = tools(&foreign::view(facts));
    for guide in guides {
        if entries.iter().any(|entry| entry.name == guide.name) {
            continue;
        }
        entries.push(Entry {
            name: guide.name,
            kind: guide.kind.to_owned(),
            text: guide.text,
            call: None,
            guide: Some((guide.summary, guide.search)),
        });
    }
    entries
}

fn tools(facts: &Facts<'_>) -> Vec<Entry> {
    let mut names: Vec<&str> = facts.names.iter().map(Cow::as_ref).collect();
    for name in facts.docs.0.keys() {
        if !names.contains(&name.as_str()) {
            names.push(name);
        }
    }
    let filled = |text: &str| Some(text.to_owned()).filter(|text| !text.is_empty());
    names
        .into_iter()
        .map(|name| {
            // A name with a def gist is the session's own helper.
            let is_own = facts.def_docs.0.contains_key(name);
            let kind = filled(facts.kinds.text(name));
            let text = filled(facts.docs.text(name)).or_else(|| builtin(name).map(str::to_owned));
            let signed = || filled(facts.sigs.text(name)).map(|sig| format!("{name}{sig}"));
            Entry {
                name: name.to_owned(),
                kind: kind.unwrap_or_else(|| if is_own { "local" } else { "tool" }.to_owned()),
                text: text.unwrap_or_else(|| facts.def_docs.text(name).to_owned()),
                call: filled(facts.calls.text(name))
                    .or_else(signed)
                    .or_else(|| filled(facts.def_calls.text(name))),
                guide: None,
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

/// One tool, guide or skill that `apropos` finds.
#[derive(Serialize)]
struct Hit<'a> {
    name: &'a str,
    kind: &'a str,
    body: String,
}

pub(crate) fn apropos(facts: &Value, pattern: &str, guides: Vec<Guide>) -> Result<Value, Error> {
    let regex = matcher::build(pattern, true)
        .or_else(|| matcher::build(&regex_escape(pattern), true))
        .ok_or_else(|| Error::tool("apropos: use a valid pattern."))?;
    let mut hits: Vec<(bool, Entry)> = corpus(facts, guides)
        .into_iter()
        .filter(visible)
        .filter_map(|entry| {
            let named = regex.is_match(entry.name.as_str());
            (named || regex.is_match(entry.searched())).then_some((named, entry))
        })
        .collect();
    // Name matches first; the corpus order stays inside each group.
    hits.sort_by_key(|(named, _)| !named);
    let hits: Vec<Hit<'_>> = hits
        .iter()
        .map(|(_, entry)| Hit {
            name: &entry.name,
            kind: &entry.kind,
            body: entry.summary(),
        })
        .collect();
    let lines: Vec<String> = hits
        .iter()
        .map(|Hit { name, kind, body }| match body.as_str() {
            "" => format!("{kind} {name}"),
            text => format!("{kind} {name} — {text}"),
        })
        .collect();
    let display = if lines.is_empty() {
        "apropos: no matches".to_owned()
    } else {
        lines.join("\n")
    };
    Ok(json!(DisplayEnvelope {
        vis_display__: display,
        value: Some(json!(hits)),
    }))
}

fn regex_escape(text: &str) -> String {
    text.chars()
        .flat_map(|c| {
            let special = "\\.+*?()|[]{}^$#&-~".contains(c);
            special.then_some('\\').into_iter().chain([c])
        })
        .collect()
}

/// The tools of the session, then the names of the guides and the skills.
fn index(entries: &[Entry]) -> String {
    let rows: Vec<String> = entries
        .iter()
        .filter(|entry| visible(entry) && entry.guide.is_none())
        .map(|entry| format!("  {} — {}", entry.name, entry.summary()))
        .collect();
    let mut out = format!(
        "Functions bound inside this session. Call `doc` with a name to read one page or `apropos` with a pattern to search.\n{}",
        rows.join("\n")
    );
    for (kind, title) in [("guide", "Guides"), ("skill", "Skills")] {
        let names: Vec<&str> = entries
            .iter()
            .filter(|entry| entry.kind == kind && entry.guide.is_some())
            .map(|entry| entry.name.as_str())
            .collect();
        if !names.is_empty() {
            out.push_str(&format!("\n{title}: {}", names.join(", ")));
        }
    }
    out
}

pub(crate) fn doc(facts: &Value, target: &str, live: &Value, guides: Vec<Guide>) -> Value {
    let entries = corpus(facts, guides);
    let target = target.trim();
    if target.is_empty() {
        return json!(index(&entries));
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
    if let Some(entry) = found.filter(|entry| entry.guide.is_some()) {
        return json!(entry.text);
    }
    if let Some(entry) = found.filter(|entry| !entry.text.is_empty()) {
        let head = entry.call.clone().unwrap_or_else(|| entry.name.clone());
        return json!(format!("{head}\n\n{}", entry.text));
    }
    let Live { doc, signature } = foreign::view(live);
    if !doc.is_empty() {
        return json!(format!("{target}{signature}\n\n{doc}"));
    }
    if let Some(entry) = found {
        return json!(format!(
            "{}\n\nThis session defined it and it carries no docstring. defs(\"{}\") returns its source.",
            entry.call.clone().unwrap_or_else(|| entry.name.clone()),
            entry.name
        ));
    }
    json!(format!(
        "doc: no entry for {target:?}. Call `apropos` with {:?} to search.",
        target
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn facts() -> Value {
        json!({
            "names": ["grep", "show", "helper", "_hidden", "ls", "mystery"],
            "docs": {"grep": "Search text in the session root.\nMore.", "show": "Read a file.", "_hidden": "x"},
            "sigs": {"grep": "(spec)"},
            "kinds": {"show": "tool"},
            "def_docs": {"helper": "My helper."}
        })
    }

    #[test]
    fn apropos_finds_tools_by_name_and_text() {
        let reply = apropos(&facts(), "file|search|myst", vec![]).unwrap();
        assert_eq!(
            reply["value"],
            json!([
                {"name":"mystery","kind":"tool","body":""},
                {"name":"grep","kind":"tool","body":"Search text in the session root."},
                {"name":"show","kind":"tool","body":"Read a file."},
                {"name":"ls","kind":"tool","body":"List files and folders in the session root."}
            ])
        );
        let display = reply["__vis_display__"].as_str().unwrap();
        assert!(
            display.starts_with("tool mystery\ntool grep — Search text in the session root.\n")
        );
        assert_eq!(
            apropos(&facts(), "helper", vec![]).unwrap()["__vis_display__"],
            "apropos: no matches"
        );
        assert_eq!(apropos(&facts(), "(", vec![]).unwrap()["value"], json!([]));
    }

    #[test]
    fn doc_prints_the_call_and_the_whole_text() {
        assert_eq!(
            doc(&facts(), "grep", &Value::Null, vec![]),
            "grep(spec)\n\nSearch text in the session root.\nMore."
        );
        assert!(
            doc(&facts(), "", &Value::Null, vec![])
                .as_str()
                .unwrap()
                .contains("  show — Read a file.")
        );
        assert_eq!(
            doc(
                &facts(),
                "json.dumps",
                &json!({"doc":"Serialize.","signature":"(obj)"}),
                vec![]
            ),
            "json.dumps(obj)\n\nSerialize."
        );
        assert!(
            doc(&facts(), "nope", &Value::Null, vec![])
                .as_str()
                .unwrap()
                .starts_with("doc: no entry")
        );
    }

    #[test]
    fn apropos_and_doc_reach_guides_and_skills() {
        let guides = || {
            vec![
                Guide::page(
                    "jail",
                    "Process jail",
                    "# Process jail\n\nThe jail limits files.\n\n## When to use\n\n- Untrusted code.\n",
                ),
                Guide::page("grep", "Grep guide", "# Grep guide\n\nShadowed.\n"),
                Guide::skill(
                    "release",
                    "~/.agents/skills/release/SKILL.md",
                    "# Release\n\nShip it.\n",
                )
                .unwrap(),
            ]
        };
        let reply = apropos(&facts(), "untrusted|ship", guides()).unwrap();
        assert_eq!(
            reply["value"],
            json!([
                {"name":"jail","kind":"guide","body":"The jail limits files."},
                {"name":"release","kind":"skill","body":"Ship it."}
            ])
        );
        assert_eq!(
            doc(&facts(), "jail", &Value::Null, guides()),
            "# Process jail\n\nThe jail limits files.\n\n## When to use\n\n- Untrusted code.\n"
        );
        assert_eq!(
            doc(&facts(), "grep", &Value::Null, guides()),
            "grep(spec)\n\nSearch text in the session root.\nMore."
        );
        let index = doc(&facts(), "", &Value::Null, guides());
        assert!(
            index
                .as_str()
                .unwrap()
                .ends_with("\nGuides: jail\nSkills: release"),
            "{index}"
        );
    }
}
