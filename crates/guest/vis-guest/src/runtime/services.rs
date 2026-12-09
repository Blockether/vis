//! Declarations of the services of a session runtime.

use super::{Object, ToolBinding};
use serde_json::{Value, json};

pub const SESSION_ASK_FORM: &str = "session.ask_form";
pub type FileService = (
    &'static str,
    &'static str,
    &'static [&'static str],
    &'static [&'static str],
);

pub const FILES: &[FileService] = &[
    ("session.ls", "ls", &[], &["paths", "options"]),
    (
        "session.show",
        "show",
        &["path"],
        &["start", "end", "limit"],
    ),
    ("session.edit", "edit", &["path", "old"], &["new"]),
    ("session.doc", "doc", &["facts", "target"], &["live"]),
    ("session.apropos", "apropos", &["facts", "pattern"], &[]),
    ("session.page", "__vis_page_call__", &["request"], &[]),
    (
        "session.attach",
        "__vis_attach_page__",
        &["source"],
        &["options"],
    ),
    (
        "session.list_attachments",
        "list_attachments",
        &[],
        &["filename"],
    ),
    (
        "session.get_attachment",
        "__vis_get_attachment__",
        &["target"],
        &["version"],
    ),
    (
        "session.read_attachment",
        "__vis_read_attachment__",
        &["target"],
        &["version"],
    ),
    (
        "session.show_attachment",
        "__vis_reinspect_attachment__",
        &["target"],
        &["version"],
    ),
];

pub fn binding(tool: &str, required: &[&str], optional: &[&str], summary: &str) -> ToolBinding {
    let fields = required
        .iter()
        .map(|name| json!({"name":name,"required":true}))
        .chain(
            optional
                .iter()
                .map(|name| json!({"name":name,"required":false})),
        )
        .collect();
    ToolBinding {
        tool: tool.into(),
        contract: Object::from_iter([("parameters".into(), Value::Array(fields))]),
        summary: summary.into(),
        public_contract: None,
    }
}

pub fn input_binding() -> ToolBinding {
    binding(
        SESSION_ASK_FORM,
        &["request"],
        &[],
        "Show an input form in this session and wait for an answer.",
    )
}

/// The text search of the session root. Its options are the keys of one search spec.
pub const SESSION_GREP: &str = "session.grep";

/// The page of `doc("grep")`. Each key that the search reads is listed.
pub const GREP_DOC: &str = "Search text in the session root.

grep({\"query\": [r\"def \\w+\"], \"paths\": [\"src\"], \"include\": [\"*.py\"]})
A query is a regex. A line matches when any query matches.
A query without capitals ignores case.

Keys:
- query: a regex or a list of them.
- paths: files or folders to search; default \".\".
- include, exclude: globs on the path or the file name.
- is_literal: True matches the exact text, not a regex.
- is_files_only: True lists the files with their hit counts.
- context: lines around each hit, default 1; before, after set one side.
- limit: hits on a page, default 50 (500 files); offset: where the page starts.
- is_hidden: True also searches dot files; is_ignored: True also searches ignored files.
- max_pages: read that many pages as one text.";

/// The search takes the open set of spec keys as named arguments.
pub fn grep_binding() -> ToolBinding {
    ToolBinding {
        tool: SESSION_GREP.into(),
        contract: Object::from_iter([(
            "parameters".into(),
            json!([{"name":"spec","kind":"var_keyword","required":false}]),
        )]),
        summary: GREP_DOC.into(),
        public_contract: None,
    }
}

/// Bind only services backed by the local dispatcher.
pub fn file_bindings() -> Vec<ToolBinding> {
    FILES
        .iter()
        .map(|(service, _, required, optional)| {
            binding(
                service,
                required,
                optional,
                "Use an admitted session file service.",
            )
        })
        .chain([grep_binding()])
        .collect()
}

pub fn activity_presentation(value: &Value) -> bool {
    let text = |value: &Value| value.as_str().is_some_and(|s| s.len() <= 16_384);
    value.as_object().is_some_and(|row| {
        row.keys().all(|key| {
            [
                "headline",
                "summary",
                "summary_format",
                "trail",
                "outcome",
                "aside",
                "content",
                "sections",
                "handle_id",
                "verdict",
            ]
            .contains(&key.as_str())
        })
    }) && text(&value["headline"])
        && text(&value["summary"])
        && value["content"].is_array()
}

pub const ACTIVITY_PUBLISH: &str = "activity-publish";

type CouncilRead = (
    &'static str,
    &'static [&'static str],
    &'static [&'static str],
);

const COUNCIL_READS: &[CouncilRead] = &[
    ("council.threads", &[], &["group_id", "after", "limit"]),
    (
        "council.read",
        &[],
        &["group_id", "thread_id", "after", "limit"],
    ),
    ("council.get", &["entry_id"], &["group_id"]),
    ("council.members", &[], &["group_id"]),
];

pub fn council_read_options(name: &str) -> Option<&'static [&'static str]> {
    COUNCIL_READS
        .iter()
        .find_map(|&(service, _, optional)| (name == service).then_some(optional))
}
