//! Declarations of the services of a session runtime.

use super::ToolBinding;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use vis_contract::runtime::{FileError, FileErrorKind, ToolParameter, ToolParameterKind};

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
    (
        "session.edit",
        "edit",
        &["path", "old"],
        &["new", "verbose"],
    ),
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
        "session.visualize",
        "__vis_attach_page__",
        &["html"],
        &["name"],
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
    let required = required.iter().map(|name| ToolParameter::new(*name, true));
    let optional = optional.iter().map(|name| ToolParameter::new(*name, false));
    ToolBinding {
        tool: tool.into(),
        parameters: required.chain(optional).collect(),
        summary: summary.into(),
    }
}

pub fn input_binding() -> ToolBinding {
    binding(SESSION_ASK_FORM, &["request"], &[], ASK_FORM_DOC)
}

/// The text search of the session root. Its options are the keys of one search spec.
pub const SESSION_GREP: &str = "session.grep";

/// The page of `doc("ask_form")`. A model cannot guess the shape of a form.
pub const ASK_FORM_DOC: &str = r#"Show an input form in this session and wait for an answer.

request: {"title": "Deploy", "nodes": [{"id": "env", "type": "plaintext", "label": "Which environment?"}]}
type of a node: plaintext, multiline, password, otp, checkbox, toggle, select, range, datetime.
toggle and select take options: [{"value": "prod", "label": "Production"}].
Optional in a node: description, placeholder, default, is_required.
Optional in the request: description, submit_label, cancel_label, is_cancellable, timeout_ms.
Returns is_submitted, reason and values by the id of each node."#;

/// The page of `doc("grep")`. Each key that the search reads is listed.
pub const GREP_DOC: &str = "Search text in the session root.

query: regex or list; any match wins. Lowercase query ignores case.
is_literal: match plain text, not a regex.
paths: files or directories (default \".\").
include/exclude: globs on path or file name.
is_files_only: files with hit counts.
context: lines per side (default 0). Set before or after for one side.
limit: hits per page (50; 500 files with is_files_only). offset: first hit (0).
is_hidden/is_ignored: also search hidden or ignored files.
max_pages: join that many pages as one text.";

/// The search takes the open set of spec keys as named arguments.
pub fn grep_binding() -> ToolBinding {
    ToolBinding {
        tool: SESSION_GREP.into(),
        parameters: vec![ToolParameter {
            kind: ToolParameterKind::VarKeyword,
            ..ToolParameter::new("spec", false)
        }],
        summary: GREP_DOC.into(),
    }
}

/// The shared description. The runtime supplies the call syntax.
fn file_summary(service: &str) -> &'static str {
    match service {
        "session.ls" => "List files and folders at the given path.",
        "session.show" => {
            "Read numbered lines from path. Optional start and end are 1-based and inclusive; limit defaults to 250."
        }
        "session.edit" => {
            "Edit an existing file. Pass path, old, new or path and a list of (old, new) pairs. Returns a diffstat and @@ hunk ranges. Set verbose to true for a full unified diff with three context lines. Each old text must be nonempty and match exactly once."
        }
        "session.doc" => "Read a tool, guide or skill by name.",
        "session.apropos" => "Search tools, guides and skills by regex.",
        "session.attach" => "Attach a file, bytes or a figure to the reply.",
        "session.visualize" => include_str!("visualize.md"),
        "session.list_attachments" => "List the attachments of this session.",
        "session.get_attachment" => "Read the metadata of one attachment.",
        "session.read_attachment" => "Read the bytes of one attachment.",
        "session.show_attachment" => "Read the id, name, media type and size of one attachment.",
        _ => "Read one page of a paged result.",
    }
}

/// Bind only services backed by the local dispatcher.
pub fn file_bindings() -> Vec<ToolBinding> {
    FILES
        .iter()
        .map(|(service, _, required, optional)| {
            binding(service, required, optional, file_summary(service))
        })
        .chain([grep_binding()])
        .collect()
}

/// The required fields of an activity card.
#[derive(Deserialize)]
struct ActivityText<'a> {
    headline: &'a str,
    summary: &'a str,
    content: Value,
}

pub fn activity_presentation(value: &Value) -> bool {
    let text = |text: &str| text.len() <= 16_384;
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
    }) && ActivityText::deserialize(value)
        .is_ok_and(|card| text(card.headline) && text(card.summary) && card.content.is_array())
}

/// The answer of the attachment door when it refuses a file.
#[derive(Debug, Deserialize, Serialize)]
pub struct RefusedAttachment {
    pub error: FileError,
}

/// The answer of an attachment read for a version that is no number.
#[derive(Debug, Deserialize, Serialize)]
pub struct RefusedVersion {
    pub version_error: FileErrorKind,
    pub message: String,
}

pub const ACTIVITY_PUBLISH: &str = "activity-publish";

type CouncilRead = (
    &'static str,
    &'static [&'static str],
    &'static [&'static str],
);

const COUNCIL_READS: &[CouncilRead] = &[
    ("council.threads", &[], &["space_id", "after", "limit"]),
    (
        "council.read",
        &[],
        &["space_id", "thread_id", "after", "limit"],
    ),
    ("council.get", &["entry_id"], &["space_id"]),
    ("council.members", &[], &["space_id"]),
];

pub fn council_read_options(name: &str) -> Option<&'static [&'static str]> {
    COUNCIL_READS
        .iter()
        .find_map(|&(service, _, optional)| (name == service).then_some(optional))
}
