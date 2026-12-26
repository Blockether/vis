//! `apropos(pattern)` and `doc(target)` over the facts that the session sends.
//!
//! Only the runtime knows what a session can reach: its callable names, the
//! docs, signatures and kinds of its tools, and the gists of its own `def`s.
//! It sends these facts with each call. The host ranks and formats them.

use crate::{Error, Guide, matcher};
use serde_json::{Map, Value, json};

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

/// The tools of the session, then the guides and skills that the host reads.
/// A tool name wins over a guide or a skill with the same name. The page of a
/// tool goes after the text of that tool; the page of a group is an entry.
fn corpus(facts: &Value, guides: Vec<Guide>) -> Vec<Entry> {
    let mut entries = tools(facts);
    for guide in guides {
        let of_tool = guide.kind == Guide::TOOL;
        if let Some(entry) = entries
            .iter_mut()
            .find(|entry| spelling(&entry.name) == spelling(&guide.name))
        {
            if of_tool {
                entry.text = format!("{}\n\n{}", entry.text, guide.text)
                    .trim_start()
                    .to_owned();
            }
            continue;
        }
        entries.push(Entry {
            name: guide.name,
            kind: guide.kind.to_owned(),
            text: guide.text,
            call: None,
            guide: (!of_tool).then_some((guide.summary, guide.search)),
        });
    }
    entries
}

/// Runtimes spell one name in their own way: `read_session` or `read-session`,
/// `council.run` or `council/run`.
fn spelling(name: &str) -> String {
    name.to_lowercase().replace('-', "_").replace('/', ".")
}

/// Where a tool such as `council.run` has its examples: on the page of its group.
fn group_hint(entries: &[Entry], tool: &Entry) -> Option<String> {
    let name = spelling(&tool.name);
    let (group, _) = name.split_once('.')?;
    let page = entries
        .iter()
        .find(|entry| spelling(&entry.name) == group)?;
    (page.kind == Guide::TOOL).then(|| format!("Examples: doc {:?}.", page.name))
}

/// The tools of a group such as `council` or `rs`, one on each line.
fn members(entries: &[Entry], group: &str) -> Option<String> {
    let prefix = format!("{}.", spelling(group));
    let rows: Vec<String> = entries
        .iter()
        .filter(|entry| visible(entry) && spelling(&entry.name).starts_with(&prefix))
        .map(|entry| format!("  {} — {}", entry.name, entry.summary()))
        .collect();
    (!rows.is_empty()).then(|| format!("Tools:\n{}", rows.join("\n")))
}

fn tools(facts: &Value) -> Vec<Entry> {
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
    let rows: Vec<Value> = hits
        .iter()
        .map(|(_, entry)| json!({"name":entry.name,"kind":entry.kind,"body":entry.summary()}))
        .collect();
    let lines: Vec<String> = hits
        .iter()
        .map(|(_, entry)| match entry.summary() {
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
    let found = entries
        .iter()
        .find(|entry| entry.name == target)
        .or_else(|| {
            entries
                .iter()
                .find(|entry| spelling(&entry.name) == spelling(target))
        });
    if let Some(entry) = found.filter(|entry| entry.guide.is_some()) {
        return json!(entry.text);
    }
    let members = members(&entries, target);
    if let Some(entry) = found.filter(|entry| !entry.text.is_empty()) {
        let head = entry.call.clone().unwrap_or_else(|| entry.name.clone());
        let parts = [
            Some(head),
            Some(entry.text.clone()),
            members,
            group_hint(&entries, entry),
        ];
        return json!(parts.into_iter().flatten().collect::<Vec<_>>().join("\n\n"));
    }
    if let Some(members) = members {
        return json!(format!("{target}\n\n{members}"));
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
    // A verb of the runtime itself, such as `gather`, is not in its facts.
    if let Some(text) = builtin(target) {
        return json!(format!("{target}\n\n{text}"));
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
        assert_eq!(reply["row_displays"][0], "tool mystery");
        assert_eq!(
            reply["row_displays"][1],
            "tool grep — Search text in the session root."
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
    fn a_group_and_a_tool_have_the_page_that_the_prompt_does_not_have() {
        let facts = json!({
            "names": ["bash", "read-session", "council.run", "council.publish", "mcp/linear/list"],
            "docs": {"bash": "Start a command.", "read-session": "Read history.",
                "council.run": "Start children.", "council.publish": "Post or reply."},
            "sigs": {"bash": "(command)"},
        });
        let pages = || {
            vec![
                Guide::tool("bash", "Long output: print a slice of r.stdout."),
                Guide::tool("read_session", "A turn has blocks."),
                Guide::tool("council", "Subagents: start them and read their results."),
            ]
        };
        let page = |name: &str| doc(&facts, name, &Value::Null, pages());
        assert_eq!(
            page("bash"),
            "bash(command)\n\nStart a command.\n\nLong output: print a slice of r.stdout."
        );
        assert_eq!(
            page("read_session"),
            "read-session\n\nRead history.\n\nA turn has blocks."
        );
        assert_eq!(
            page("council"),
            "council\n\nSubagents: start them and read their results.\n\nTools:\n  \
             council.run — Start children.\n  council.publish — Post or reply."
        );
        assert_eq!(
            page("council/run"),
            "council.run\n\nStart children.\n\nExamples: doc \"council\"."
        );
        // A group without a page still lists its tools, and a runtime verb has its line.
        assert_eq!(page("mcp"), "mcp\n\nTools:\n  mcp/linear/list — ");
        assert!(
            page("gather")
                .as_str()
                .unwrap()
                .contains("at the same time")
        );
        assert!(page("nope").as_str().unwrap().starts_with("doc: no entry"));
        let found = |pattern: &str| {
            let reply = apropos(&facts, pattern, pages()).unwrap();
            reply["__vis_display__"].as_str().unwrap().to_owned()
        };
        assert_eq!(
            found("subagent"),
            "tool council — Subagents: start them and read their results."
        );
        assert_eq!(found("slice"), "tool bash — Start a command.");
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
