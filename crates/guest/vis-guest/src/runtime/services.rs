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
        .collect()
}

pub const SESSION_SETTING: &str = "session.setting";
pub const SESSION_READ: &str = "session.read";
pub const SESSION_LIVE: &str = "session.live";

pub fn read_bindings() -> [ToolBinding; 2] {
    [
        binding(
            SESSION_SETTING,
            &["id"],
            &[],
            "Read a public setting of this session.",
        ),
        binding(SESSION_READ, &[], &[], "Read metadata of this session."),
    ]
}

pub fn live_binding() -> ToolBinding {
    binding(
        SESSION_LIVE,
        &["request"],
        &[],
        "Open or change an inline View of this session.",
    )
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

pub fn activity_binding() -> ToolBinding {
    binding(
        ACTIVITY_PUBLISH,
        &["presentation"],
        &[],
        "Publish an Activity of the active block.",
    )
}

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

pub fn council_read_bindings() -> impl Iterator<Item = ToolBinding> {
    COUNCIL_READS.iter().map(|&(name, required, optional)| {
        binding(
            name,
            required,
            optional,
            "Read Council data of this session.",
        )
    })
}
