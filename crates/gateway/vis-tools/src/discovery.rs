//! `apropos(pattern)` and `doc(target)` over the facts that the session sends.
//!
//! Only the runtime knows what a session can reach: its callable names, the
//! docs, signatures and kinds of its tools, and the gists of its own `def`s.
//! It sends these facts with each call. The host ranks and formats them.

use crate::{Error, Guide, matcher};
use std::borrow::Cow;
use vis_guest::runtime::services::{
    Displayed,
    discovery::{Apropos, Doc, Facts, Hit},
};

const BODY: usize = 160;

struct Entry<'a> {
    name: &'a str,
    kind: &'a str,
    text: &'a str,
    call: Call<'a>,
    /// The page of a guide or a skill.
    guide: Option<&'a Guide>,
}

/// How a session calls an entry.
enum Call<'a> {
    Whole(&'a str),
    /// The arguments. They follow the name.
    Signed(&'a str),
    Bare,
}

impl Entry<'_> {
    fn summary(&self) -> String {
        body(self.guide.map_or(self.text, |guide| &guide.summary))
    }
    fn searched(&self) -> &str {
        self.guide.map_or(self.text, |guide| &guide.search)
    }
    fn call(&self) -> Cow<'_, str> {
        match self.call {
            Call::Whole(call) => call.into(),
            Call::Signed(arguments) => format!("{}{arguments}", self.name).into(),
            Call::Bare => self.name.into(),
        }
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

/// The tools of the session, then the guides and skills that the host reads.
/// A tool name wins over a guide or a skill with the same name.
fn corpus<'a>(facts: &'a Facts, guides: &'a [Guide]) -> Vec<Entry<'a>> {
    let mut entries = tools(facts);
    for guide in guides {
        if entries.iter().any(|entry| entry.name == guide.name) {
            continue;
        }
        entries.push(Entry {
            name: &guide.name,
            kind: guide.kind,
            text: &guide.text,
            call: Call::Bare,
            guide: Some(guide),
        });
    }
    entries
}

fn tools(facts: &Facts) -> Vec<Entry<'_>> {
    let mut names: Vec<&str> = facts.names.iter().map(String::as_str).collect();
    for name in facts.docs.names() {
        if !names.contains(&name) {
            names.push(name);
        }
    }
    let entry = |name| {
        // A name with a def gist is the session's own helper.
        let kind = if facts.def_docs.has(name) {
            "local"
        } else {
            "tool"
        };
        let text = facts.docs.get(name).or_else(|| builtin(name));
        let call = facts.calls.get(name).map(Call::Whole);
        let call = call.or_else(|| facts.sigs.get(name).map(Call::Signed));
        let call = call.or_else(|| facts.def_calls.get(name).map(Call::Whole));
        Entry {
            name,
            kind: facts.kinds.get(name).unwrap_or(kind),
            text: text
                .or_else(|| facts.def_docs.get(name))
                .unwrap_or_default(),
            call: call.unwrap_or(Call::Bare),
            guide: None,
        }
    };
    names.into_iter().map(entry).collect()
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
fn visible(entry: &Entry<'_>) -> bool {
    entry.kind != "local" && !entry.name.starts_with('_')
}

pub(crate) fn apropos(call: &Apropos, guides: &[Guide]) -> Result<Displayed<Vec<Hit>>, Error> {
    let regex = matcher::build(&call.pattern, true)
        .or_else(|| matcher::build(&regex_escape(&call.pattern), true))
        .ok_or_else(|| Error::tool("apropos: use a valid pattern."))?;
    let entries = corpus(&call.facts, guides);
    // Name matches first; the corpus order stays inside each group.
    let (named, others): (Vec<_>, Vec<_>) = entries
        .iter()
        .filter(|entry| visible(entry))
        .partition(|entry| regex.is_match(entry.name));
    let others = others
        .into_iter()
        .filter(|entry| regex.is_match(entry.searched()));
    let hits: Vec<Hit> = named
        .into_iter()
        .chain(others)
        .map(|entry| Hit {
            name: entry.name.to_owned(),
            kind: entry.kind.to_owned(),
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
    Ok(Displayed {
        text: if lines.is_empty() {
            "apropos: no matches".to_owned()
        } else {
            lines.join("\n")
        },
        value: hits,
    })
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
fn index(entries: &[Entry<'_>]) -> String {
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
            .map(|entry| entry.name)
            .collect();
        if !names.is_empty() {
            out.push_str(&format!("\n{title}: {}", names.join(", ")));
        }
    }
    out
}

pub(crate) fn doc(call: &Doc, guides: &[Guide]) -> String {
    let entries = corpus(&call.facts, guides);
    let target = call.target.trim();
    if target.is_empty() {
        return index(&entries);
    }
    let lower = target.to_lowercase();
    let found = entries.iter().find(|entry| entry.name == target);
    let alike = |entry: &&Entry<'_>| entry.name.to_lowercase() == lower;
    let found = found.or_else(|| entries.iter().find(alike));
    if let Some(entry) = found.filter(|entry| entry.guide.is_some()) {
        return entry.text.to_owned();
    }
    if let Some(entry) = found.filter(|entry| !entry.text.is_empty()) {
        return format!("{}\n\n{}", entry.call(), entry.text);
    }
    if !call.live.doc.is_empty() {
        return format!("{target}{}\n\n{}", call.live.signature, call.live.doc);
    }
    if let Some(entry) = found {
        return format!(
            "{}\n\nThis session defined it and it carries no docstring. defs(\"{}\") returns its source.",
            entry.call(),
            entry.name
        );
    }
    format!("doc: no entry for {target:?}. Call `apropos` with {target:?} to search.")
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};
    use vis_guest::runtime::services::{Service, SessionCall};

    fn call(service: Service, arguments: Value) -> SessionCall {
        let Value::Object(arguments) = arguments else {
            panic!("arguments have names");
        };
        SessionCall::read(service, arguments).unwrap()
    }

    fn doc(target: &str, live: Value, guides: &[Guide]) -> String {
        let arguments = json!({"facts":facts(),"target":target,"live":live});
        let SessionCall::Doc(call) = call(Service::Doc, arguments) else {
            panic!("a page");
        };
        super::doc(&call, guides)
    }

    /// The text and the hits of a search.
    fn apropos(pattern: &str, guides: &[Guide]) -> (String, Value) {
        let arguments = json!({"facts":facts(),"pattern":pattern});
        let SessionCall::Apropos(call) = call(Service::Apropos, arguments) else {
            panic!("a search");
        };
        let found = super::apropos(&call, guides).unwrap();
        (found.text, json!(found.value))
    }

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
        let (display, hits) = apropos("file|search|myst", &[]);
        assert_eq!(
            hits,
            json!([
                {"name":"mystery","kind":"tool","body":""},
                {"name":"grep","kind":"tool","body":"Search text in the session root."},
                {"name":"show","kind":"tool","body":"Read a file."},
                {"name":"ls","kind":"tool","body":"List files and folders in the session root."}
            ])
        );
        assert!(
            display.starts_with("tool mystery\ntool grep — Search text in the session root.\n")
        );
        assert_eq!(apropos("helper", &[]).0, "apropos: no matches");
        assert_eq!(apropos("(", &[]).1, json!([]));
    }

    #[test]
    fn doc_prints_the_call_and_the_whole_text() {
        assert_eq!(
            doc("grep", Value::Null, &[]),
            "grep(spec)\n\nSearch text in the session root.\nMore."
        );
        assert!(doc("", Value::Null, &[]).contains("  show — Read a file."));
        let live = json!({"doc":"Serialize.","signature":"(obj)"});
        assert_eq!(
            doc("json.dumps", live, &[]),
            "json.dumps(obj)\n\nSerialize."
        );
        assert!(doc("nope", Value::Null, &[]).starts_with("doc: no entry"));
    }

    #[test]
    fn apropos_and_doc_reach_guides_and_skills() {
        let guides = [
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
        ];
        assert_eq!(
            apropos("untrusted|ship", &guides).1,
            json!([
                {"name":"jail","kind":"guide","body":"The jail limits files."},
                {"name":"release","kind":"skill","body":"Ship it."}
            ])
        );
        assert_eq!(
            doc("jail", Value::Null, &guides),
            "# Process jail\n\nThe jail limits files.\n\n## When to use\n\n- Untrusted code.\n"
        );
        assert_eq!(
            doc("grep", Value::Null, &guides),
            "grep(spec)\n\nSearch text in the session root.\nMore."
        );
        let index = doc("", Value::Null, &guides);
        assert!(
            index.ends_with("\nGuides: jail\nSkills: release"),
            "{index}"
        );
    }
}
