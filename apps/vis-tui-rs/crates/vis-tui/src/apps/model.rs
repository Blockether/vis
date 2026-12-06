//! App placement, lifecycle and the shared action model.

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::sync::LazyLock;

pub(super) fn text<'a>(v: &'a Value, key: &str) -> &'a str {
    v[key].as_str().unwrap_or_default()
}
pub(super) fn flag(v: &Value, key: &str) -> bool {
    v[key].as_bool().unwrap_or_default()
}
pub(super) fn items<'a>(v: &'a Value, key: &str) -> &'a [Value] {
    v[key].as_array().map_or(&[], Vec::as_slice)
}

pub(super) static SCHEMA: LazyLock<Value> = LazyLock::new(|| {
    serde_json::from_str(include_str!(
        "../../../../../../packages/vis-contract/resources/vis-contract/schema/view.json"
    ))
    .expect("View contract schema")
});

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Status {
    Live,
    Away,
    Stale,
    Archived,
    Closed,
}

impl Status {
    pub fn from_wire(view: &Value) -> Self {
        if flag(view, "is_closed") {
            Self::Closed
        } else if flag(view, "is_archived") {
            Self::Archived
        } else if !flag(view, "is_stale") {
            Self::Live
        } else if flag(view, "is_reconnectable") {
            Self::Away
        } else {
            Self::Stale
        }
    }
    pub fn read_only(self) -> bool {
        matches!(self, Self::Archived | Self::Closed)
    }
    pub fn waits(self) -> bool {
        matches!(self, Self::Away | Self::Stale)
    }
    pub fn label(self) -> &'static str {
        match self {
            Self::Stale => "Disconnected",
            Self::Archived => "Archived",
            Self::Closed => "Closed",
            _ => "",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Placement {
    Sidebar,
    Chat,
    Global,
    Inline,
}

pub fn inline(view: &Value) -> bool {
    view["surfaces"]["inline"].as_bool().unwrap_or_else(|| {
        SCHEMA["$defs"]["app_surfaces"]["properties"]["inline"]["default"]
            .as_bool()
            .unwrap_or(true)
    })
}

pub fn session_target(view: &Value) -> Option<Placement> {
    let target = |value| match value {
        "off" => Some(None),
        "sidebar" => Some(Some(Placement::Sidebar)),
        "chat" => Some(Some(Placement::Chat)),
        _ => None,
    };
    target(text(&view["surfaces"], "session"))
        .or_else(|| {
            target(text(
                &SCHEMA["$defs"]["app_surfaces"]["properties"]["session"],
                "default",
            ))
        })
        .unwrap_or(Some(Placement::Sidebar))
}

pub fn picker_views<'a>(session: &'a [Value], global: &'a [Value]) -> Vec<(&'a Value, Placement)> {
    fn matching(views: &[Value], global: bool) -> Vec<(&Value, Placement)> {
        let mut rows: Vec<_> = views
            .iter()
            .filter_map(|view| {
                let status = Status::from_wire(view);
                if text(view, "id").trim().is_empty() || status == Status::Closed {
                    return None;
                }
                let place = if global {
                    matches!(status, Status::Live | Status::Away).then_some(Placement::Global)
                } else if status != Status::Stale {
                    session_target(view)
                } else {
                    None
                }?;
                Some((view, place))
            })
            .collect();
        rows.sort_by_cached_key(|(v, _)| (text(v, "title").to_lowercase(), text(v, "id")));
        rows
    }
    matching(session, false)
        .into_iter()
        .chain(matching(global, true))
        .collect()
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PickerItem {
    pub id: String,
    pub label: String,
    pub description: &'static str,
    pub hint: String,
    pub placement: Placement,
}

pub fn picker_items(session: &[Value], global: &[Value]) -> Vec<PickerItem> {
    picker_views(session, global)
        .into_iter()
        .map(|(view, placement)| {
            let description = match placement {
                Placement::Sidebar => "Opens in the side panel",
                Placement::Chat => "Opens in the chat area",
                Placement::Global => "Opens over the terminal",
                Placement::Inline => unreachable!("Inline apps do not enter the picker"),
            };
            let title = text(view, "title");
            let status = Status::from_wire(view).label();
            let hint = if placement == Placement::Global {
                if status.is_empty() {
                    "global".into()
                } else {
                    format!("global · {status}")
                }
            } else {
                status.into()
            };
            PickerItem {
                id: text(view, "id").into(),
                label: format!(
                    "{}  {}",
                    icon(view),
                    if title.is_empty() { "App" } else { title }
                ),
                description,
                hint,
                placement,
            }
        })
        .collect()
}

pub fn preview_lines(view: &Value, limit: usize) -> Vec<&str> {
    nodes(view)
        .filter_map(|node| {
            ["label", "title", "text", "value", "body"]
                .into_iter()
                .find_map(|key| node[key].as_str())?
                .lines()
                .next()
                .map(str::trim)
                .filter(|s| !s.is_empty())
        })
        .take(limit)
        .collect()
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PickerState {
    Blocked,
    Empty,
    Ready,
}

pub fn picker_state(
    dialog: bool,
    count: usize,
    needs_session: bool,
    session: Option<&str>,
) -> PickerState {
    if dialog {
        PickerState::Blocked
    } else if count == 0 || (needs_session && session.is_none()) {
        PickerState::Empty
    } else {
        PickerState::Ready
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Reveal {
    pub session_id: String,
    pub extension: String,
    pub key: String,
    pub until_ms: u64,
}
impl Reveal {
    pub fn new(session_id: &str, view: &Value, node: &Value, now_ms: u64) -> Option<Self> {
        let (sid, extension, key) = (
            session_id.trim(),
            text(view, "extension"),
            text(node, "reveals").trim(),
        );
        (!sid.is_empty() && !extension.is_empty() && !key.is_empty()).then(|| Self {
            session_id: sid.into(),
            extension: extension.into(),
            key: key.into(),
            until_ms: now_ms.saturating_add(10_000),
        })
    }
    pub fn step(&self, session: &str, views: &[Value], now_ms: u64) -> RevealStep {
        if now_ms > self.until_ms {
            return RevealStep::Drop;
        }
        let Some(view) = views.iter().find(|view| {
            session == self.session_id
                && !matches!(Status::from_wire(view), Status::Closed | Status::Stale)
                && !text(view, "id").trim().is_empty()
                && text(view, "extension") == self.extension
                && text(view, "key") == self.key
        }) else {
            return RevealStep::Wait;
        };
        session_target(view).map_or(RevealStep::Drop, |placement| {
            RevealStep::Show(text(view, "id").into(), placement)
        })
    }
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RevealStep {
    Wait,
    Drop,
    Show(String, Placement),
}

pub(super) fn icon(view: &Value) -> &str {
    let rule = &SCHEMA["$defs"]["app_icon"];
    rule["x-vis-terminal"][text(view, "icon")]
        .as_str()
        .unwrap_or_else(|| text(&rule["x-vis-terminal"], text(rule, "default")))
}

pub fn nodes(view: &Value) -> impl Iterator<Item = &Value> {
    let mut stack = vec![items(view, "nodes").iter()];
    std::iter::from_fn(move || {
        loop {
            let at = stack.last_mut()?;
            if let Some(node) = at.next() {
                if !items(node, "children").is_empty() {
                    stack.push(items(node, "children").iter());
                }
                return Some(node);
            }
            stack.pop();
        }
    })
}

pub fn find_node<'a>(view: &'a Value, id: &str) -> Option<&'a Value> {
    nodes(view).find(|node| text(node, "id") == id)
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Side {
    Old,
    #[default]
    New,
}
impl Side {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Old => "old",
            Self::New => "new",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct Anchor {
    pub path: String,
    pub side: Side,
    pub line: u64,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Target {
    pub node_id: String,
    pub thread_id: Option<String>,
    pub anchor: Option<Anchor>,
    pub item_id: Option<String>,
    pub draft: Option<String>,
}
impl Target {
    pub fn label(&self) -> String {
        self.anchor.as_ref().map_or_else(
            || "Comment".into(),
            |a| format!("Comment on {}:{} ({})", a.path, a.line, a.side.name()),
        )
    }
}

pub fn draft_action(
    view: &Value,
    target: &Target,
    body: Option<&str>,
    base_seq: Option<u64>,
) -> Value {
    let mut request = json!({
        "action": "draft", "node_id": target.node_id, "body": body,
        "base_seq": base_seq.map_or_else(|| view["seq"].clone(), Value::from),
    });
    if let Some(thread) = &target.thread_id {
        request["thread_id"] = json!(thread);
    } else {
        if let Some(item) = &target.item_id {
            request["item_id"] = json!(item);
        }
        if let Some(anchor) = &target.anchor {
            request["anchor"] = json!(anchor);
        }
    }
    if let Some(node) = find_node(view, &target.node_id).filter(|n| text(n, "type") == "diff")
        && let Some(revision) = node["new_revision"].as_str()
    {
        request["revision"] = json!(revision);
    }
    request
}

pub fn submit_action(view: &Value, key: &str, values: Value) -> Value {
    json!({"action": "submit", "idempotency_key": key, "base_seq": view["seq"],
           "values": if values.is_object() { values } else { json!({}) }})
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Outcome {
    Accepted,
    Offline,
    Conflict,
    Closed,
    Invalid,
    Failed,
}
impl Outcome {
    pub fn from_wire(outcome: &Value) -> Self {
        if flag(outcome, "is_accepted") {
            return Self::Accepted;
        }
        match text(outcome, "reason") {
            "offline" => Self::Offline,
            "conflict" | "stale_revision" => Self::Conflict,
            "closed" => Self::Closed,
            "invalid" => Self::Invalid,
            _ => Self::Failed,
        }
    }
}

pub fn pending_drafts(view: &Value) -> usize {
    nodes(view)
        .filter(|n| matches!(text(n, "type"), "canvas" | "diff" | "thread"))
        .flat_map(|node| items(node, "threads"))
        .filter(|t| t["draft"].is_string())
        .count()
}

pub fn receipt_text(receipt: &Value) -> String {
    let mut line = format!("Sent · {}", text(receipt, "status"));
    let counts = [
        (items(receipt, "comments").len(), "comment"),
        (
            receipt["values"].as_object().map_or(0, |v| v.len()),
            "value",
        ),
    ];
    for (count, label) in counts {
        if count > 0 {
            line.push_str(&format!(
                " · {count} {label}{}",
                if count == 1 { "" } else { "s" }
            ));
        }
    }
    line.push_str(" · ");
    line.push_str(text(receipt, "id"));
    line
}

pub(super) fn canvas_draft_limit() -> Option<usize> {
    SCHEMA["$defs"]["canvas"]["properties"]["threads"]["items"]["allOf"][1]["properties"]["draft"]["maxLength"].as_u64().map(|n| n as usize)
}
