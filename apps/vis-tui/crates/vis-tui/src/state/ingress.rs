//! Project the event envelope to local actions. Only this module knows the
//! names and field layout of gateway events; the reader stays in `vis-tui-wire`.

use super::{
    TurnStatus, ViewMsg,
    iteration::{self, Chunk, Progress, ProgressPhase, string},
};
use serde_json::{Value, json};
use std::collections::BTreeMap;

#[derive(Clone, Debug, PartialEq)]
pub struct Event {
    pub session_id: String,
    pub seq: Option<i64>,
    pub action: EventAction,
}

#[derive(Clone, Debug, PartialEq)]
pub enum EventAction {
    Detail(Value),
    Elided(Value),
    TurnStarted(Value),
    TurnTerminal {
        data: Value,
        status: TurnStatus,
    },
    Queued(Value),
    QueueRemoved {
        turn_id: String,
        data: Value,
        restore: bool,
    },
    QueueMoved(Vec<String>),
    QueuePaused(Option<Value>),
    Activity {
        turn_id: Option<String>,
        position: Option<usize>,
        delta: IterationDelta,
        metadata: Value,
    },
    AttachmentWords {
        turn_id: String,
    },
    Team(Value),
    Task {
        ended: bool,
        data: Value,
    },
    View(ViewMsg),
    PromptSuggested {
        turn_id: String,
        text: String,
    },
    Title {
        id: String,
        title: Option<String>,
    },
    Deleted,
    Model(Value),
    AgentName(Option<String>),
    Vc(Value),
    Goal(Option<String>),
    ProviderLimits(Option<String>),
    Reload(Option<String>),
    Notice(Value),
    Metadata(Value),
    Unknown,
}

#[derive(Clone, Debug, PartialEq)]
pub enum IterationDelta {
    Chunk(Chunk),
    Text {
        block: String,
        offset: usize,
        text: String,
        kind: TextKind,
    },
    TextDone(String),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TextKind {
    Reasoning,
    AssistantProse,
    Content,
}

pub fn refresh_fleet(event: &Value) -> bool {
    // A status delta does not change the picker head. Read the head on open.
    matches!(
        event["type"].as_str(),
        Some("session.title_updated" | "session.created" | "session.deleted" | "event.elided")
    )
}

#[cfg(test)]
#[test]
fn fleet_status_does_not_reload_recent_sessions() {
    assert!(!refresh_fleet(&serde_json::json!({
        "type": "session.status", "session_id": "other", "is_live": false,
        "is_awaiting_input": false, "awaiting_input_count": 0
    })));
    assert!(refresh_fleet(
        &serde_json::json!({"type": "session.created"})
    ));
    assert!(refresh_fleet(&serde_json::json!({"type": "event.elided"})));
}

// Rust gateway report: a retry with no `error` showed
// {"attempt":0,"delay_ms":18498,"type":"provider-retry"} in the transcript.
#[cfg(test)]
#[test]
fn a_retry_without_an_error_has_a_readable_message() {
    let data = json!({"turn_id":"t","iteration":1,"attempt":0,"delay_ms":18498,
        "event":{"provider":"golden","next_provider":"golden","category":"stream_interrupted"}});
    let Some(IterationDelta::Chunk(Chunk::Retry { error, .. })) = delta("provider.retry", &data, 0)
    else {
        panic!("expected a retry chunk");
    };
    assert_eq!(
        error["message"],
        "The provider request failed (stream interrupted). Retrying."
    );
}

pub fn decode(raw: Value, now_ms: u64) -> Event {
    let action = action(&raw, now_ms);
    Event {
        session_id: string(&raw["session_id"]).unwrap_or_default(),
        seq: raw["seq"].as_i64(),
        action,
    }
}

/// A fleet frame counts on the fleet cursor, not on the session cursor. Its `seq`
/// must not move the session cursor, or the session drops its next frames as old.
pub fn decode_fleet(raw: Value, now_ms: u64) -> Event {
    Event {
        seq: None,
        ..decode(raw, now_ms)
    }
}

fn action(raw: &Value, now_ms: u64) -> EventAction {
    let turn_id = string(&raw["turn_id"]);
    let kind = raw["type"].as_str().unwrap_or_default();
    match kind {
        "session.detail" => EventAction::Detail(raw.clone()),
        "event.elided" => EventAction::Elided(raw.clone()),
        "turn.started" => EventAction::TurnStarted(raw.clone()),
        "turn.completed" | "turn.failed" | "turn.cancelled" => EventAction::TurnTerminal {
            data: raw.clone(),
            status: TurnStatus::from_wire(&raw["status"])
                .filter(|s| s.is_terminal())
                .unwrap_or(match kind {
                    "turn.failed" => TurnStatus::Failed,
                    "turn.cancelled" => TurnStatus::Cancelled,
                    _ => TurnStatus::Completed,
                }),
        },
        "turn.queued" | "turn.queued.updated" => EventAction::Queued(raw.clone()),
        "turn.queued.deleted" | "turn.queued.drained" | "turn.queued.sent" => {
            turn_id.map_or(EventAction::Unknown, |turn_id| EventAction::QueueRemoved {
                turn_id,
                data: raw.clone(),
                restore: kind == "turn.queued.deleted" && raw["reason"] == "cancelled",
            })
        }
        "turn.queued.moved" => EventAction::QueueMoved(
            iteration::array(&raw["queue"])
                .iter()
                .filter_map(string)
                .collect(),
        ),
        "queue.paused" => EventAction::QueuePaused(Some(raw.clone())),
        "queue.resumed" => EventAction::QueuePaused(None),
        "turn.attachment_updated" if raw["change"] == "words" => turn_id
            .map_or(EventAction::Unknown, |turn_id| {
                EventAction::AttachmentWords { turn_id }
            }),
        "session.prompt_suggested" => EventAction::PromptSuggested {
            turn_id: turn_id.unwrap_or_default(),
            text: string(&raw["text"]).unwrap_or_default(),
        },
        "session.title_updated" => EventAction::Title {
            id: string(&raw["titled_session_id"])
                .or_else(|| string(&raw["session_id"]))
                .unwrap_or_default(),
            title: string(&raw["title"]),
        },
        "session.deleted" => EventAction::Deleted,
        "provider.limits_changed" => EventAction::ProviderLimits(string(&raw["provider_id"])),
        "extensions.reloaded" => EventAction::Reload(string(&raw["reload_id"])),
        "session.model_updated" => {
            let mut model = json!({"provider":raw["provider"],"model":raw["model"]});
            if let Some(account) = raw["account"].as_str() {
                model["account"] = json!(account);
            }
            EventAction::Model(model)
        }
        "session.agent_name_updated" => EventAction::AgentName(string(&raw["agent_name"])),
        "session.vc" => EventAction::Vc(raw.clone()),
        "session.goal_updated" => EventAction::Goal(string(&raw["goal"])),
        "session.team_updated" => EventAction::Team(raw.clone()),
        "task.started" | "task.updated" | "task.ended" => EventAction::Task {
            ended: kind == "task.ended",
            data: raw["task"].clone(),
        },
        "notification" => EventAction::Notice(raw.clone()),
        "view.open" => {
            let mut view = raw["view"].clone();
            if view.is_object() && !raw["view_id"].is_null() {
                view["view_id"] = raw["view_id"].clone();
            }
            EventAction::View(ViewMsg::Open {
                kind: string(&raw["kind"])
                    .or_else(|| string(&raw["view_kind"]))
                    .or_else(|| string(&view["kind"]))
                    .unwrap_or_default(),
                data: view,
            })
        }
        "view.patch" => {
            let patch = raw["patch"].clone();
            match string(&raw["view_id"]).or_else(|| string(&patch["view_id"])) {
                Some(id) => EventAction::View(ViewMsg::Patch {
                    id,
                    patch,
                    first_seq: raw["first_seq"].as_i64(),
                    last_seq: raw["last_seq"].as_i64(),
                    elided: raw["is_elided"] == true || raw["elided"] == true,
                }),
                None => EventAction::Unknown,
            }
        }
        "view.close" => string(&raw["view_id"]).map_or(EventAction::Unknown, |id| {
            EventAction::View(ViewMsg::Close {
                id,
                result: raw["result"].clone(),
            })
        }),
        _ => {
            let mut metadata = json!({"turn_id":raw["turn_id"],"position":raw["position"],"created_at":raw["created_at"]});
            if raw["run"].is_object() {
                metadata["run"] = raw["run"].clone();
            }
            // Avoid cloning the complete payload a second time for each text receipt.
            if let Some(delta) = delta(kind, raw, now_ms) {
                let position = raw["iteration"]
                    .as_u64()
                    .and_then(|n| usize::try_from(n.saturating_sub(1)).ok());
                EventAction::Activity {
                    turn_id,
                    position,
                    delta,
                    metadata,
                }
            } else if turn_id.is_some()
                && (raw["position"].is_number() || raw["created_at"].is_number())
            {
                EventAction::Metadata(std::mem::take(&mut metadata))
            } else {
                EventAction::Unknown
            }
        }
    }
}

fn delta(kind: &str, data: &Value, now_ms: u64) -> Option<IterationDelta> {
    let index = || {
        data["form_index"]
            .as_u64()
            .and_then(|n| usize::try_from(n).ok())
    };
    let chunk = match kind {
        "content.block.delta" => {
            let block = string(&data["block_id"])?;
            let kind = if data["field"] == "text" {
                TextKind::Reasoning
            } else if block.contains(":assistant-prose:") {
                TextKind::AssistantProse
            } else {
                TextKind::Content
            };
            return Some(IterationDelta::Text {
                block,
                offset: data["offset"]
                    .as_u64()
                    .and_then(|n| usize::try_from(n).ok())
                    .unwrap_or_default(),
                text: string(&data["text"]).unwrap_or_default(),
                kind,
            });
        }
        "content.block.completed" => {
            return Some(IterationDelta::TextDone(string(&data["block_id"])?));
        }
        "content.block.started"
            if matches!(
                data["block"]["type"].as_str(),
                Some("conversation" | "visual" | "silence")
            ) =>
        {
            Chunk::Presentation(data["block"].clone())
        }
        "block.preview" => Chunk::Preview(data.clone()),
        "block.started" => Chunk::FormStart {
            index: index()?,
            data: data.clone(),
        },
        "block.activity" if data["activity"].is_object() => Chunk::FormActivity {
            index: index()?,
            activity: data["activity"].clone(),
        },
        "block.output" => Chunk::FormResult {
            index: index()?,
            data: data.clone(),
        },
        "iteration.completed" => Chunk::Final(data.clone()),
        "iteration.error" => {
            let mut error = iteration::present(&data["error_data"])
                .or_else(|| iteration::present(&data["error"]));
            if let Some(Value::Object(error)) = &mut error
                && data["provider_error_data"].is_object()
            {
                error.insert(
                    "provider_error_info".into(),
                    data["provider_error_data"].clone(),
                );
            }
            Chunk::Error {
                thinking: string(&data["thinking"]),
                error,
            }
        }
        "turn.input" => Chunk::Input(iteration::user_input(&data["messages"])),
        "provider.retry" => {
            let raw = &data["error"];
            let reason = data["event"]["reason"]
                .as_str()
                .or_else(|| raw["type"].as_str())
                .unwrap_or("provider-retry");
            let mut error = json!({"type":raw["type"].as_str().unwrap_or(reason)});
            let mut route = json!({"type":"llm.routing/provider-retry", "reason":reason});
            copy_fields(&mut error, raw, &["message"]);
            if error["message"].is_null() {
                // The contract makes `error` optional. Without it the step painted the
                // raw retry object as JSON. Companion shows "retrying" there.
                error["message"] = json!(match data["event"]["category"].as_str() {
                    Some(category) => format!(
                        "The provider request failed ({}). Retrying.",
                        category.replace('_', " ")
                    ),
                    None => "Retrying the provider request.".into(),
                });
            }
            copy_fields(&mut error, data, &["attempt", "max_retries", "delay_ms"]);
            copy_fields(&mut route, data, &["attempt", "delay_ms"]);
            copy_fields(&mut route, &data["event"], &["provider", "model"]);
            Chunk::Retry {
                error,
                route,
                received_ms: now_ms,
            }
        }
        "turn.progress" => Chunk::Progress(progress(data, now_ms)?),
        _ => return None,
    };
    Some(IterationDelta::Chunk(chunk))
}

fn copy_fields(dst: &mut Value, src: &Value, keys: &[&str]) {
    for &key in keys {
        if !src[key].is_null() {
            dst[key] = src[key].clone();
        }
    }
}

fn progress(raw: &Value, now_ms: u64) -> Option<Progress> {
    let name = raw["progress"].as_str()?;
    let phase = match name {
        "starting" | "extension-readiness" => ProgressPhase::ExtensionReadiness,
        "attachment-transcription" => ProgressPhase::AttachmentTranscription,
        "provider-call" => ProgressPhase::ProviderCall,
        "provider-wait" => ProgressPhase::ProviderWait,
        "running-block" | "python" => ProgressPhase::RunningBlock,
        "response-parse" => ProgressPhase::ResponseParse,
        "bash-run" => ProgressPhase::BashRun,
        "bash-bg" => ProgressPhase::BashBackground,
        "tool" => ProgressPhase::Tool,
        _ => return None,
    };
    let mut data = raw.clone();
    if name == "python" && data["display_language"].is_null() {
        data["display_language"] = json!("Python");
    }
    if matches!(
        phase,
        ProgressPhase::BashRun | ProgressPhase::BashBackground
    ) && data["cmd"].is_null()
    {
        data["cmd"] = raw["op"].clone();
    }
    if name == "extension-readiness" {
        let wait = &raw["extension_wait"];
        let since = wait["started_at"].as_u64()?;
        if !matches!(wait["stage"].as_str(), Some("waiting" | "preparing")) {
            return None;
        }
        if let Some(ts) = raw["ts"].as_u64() {
            data["extension_wait"]["started_at"] =
                json!(now_ms.saturating_sub(ts.saturating_sub(since)));
        }
    }
    Some(Progress {
        phase,
        data,
        received_ms: now_ms,
    })
}

#[derive(Clone, Debug, Default, PartialEq)]
pub(crate) struct TextBlocks(BTreeMap<String, (usize, Vec<u16>)>);

impl TextBlocks {
    pub fn apply(&mut self, delta: IterationDelta) -> Option<Chunk> {
        match delta {
            IterationDelta::Chunk(chunk) => {
                if matches!(chunk, Chunk::Retry { .. }) {
                    self.0.clear();
                }
                Some(chunk)
            }
            IterationDelta::TextDone(block) => {
                self.0.remove(&block);
                None
            }
            IterationDelta::Text {
                block,
                offset,
                text,
                kind,
            } => {
                let (base, span) = self.0.entry(block).or_insert((offset, Vec::new()));
                if let Some(index) = offset
                    .checked_sub(*base)
                    .filter(|index| *index <= span.len())
                {
                    span.truncate(index);
                } else {
                    *base = offset;
                    span.clear();
                }
                span.extend(text.encode_utf16());
                let full = String::from_utf16_lossy(span);
                Some(match kind {
                    TextKind::Reasoning => Chunk::Reasoning(full),
                    TextKind::AssistantProse => Chunk::Prose(full),
                    TextKind::Content => Chunk::Content(full),
                })
            }
        }
    }
}
