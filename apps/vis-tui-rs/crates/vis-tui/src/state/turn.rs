use super::iteration::{IterationEntry, Trace, array, resume, string};
use serde_json::{Value, json};

pub(crate) const TERMINAL_GRACE_MS: u64 = 500;
pub(crate) const CANCEL_RETRY_MS: u64 = 8000;
pub(crate) const PROBE_ARM_MS: u64 = 10000;
pub(crate) const STREAM_SILENCE_MS: u64 = 15000;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum TurnStatus {
    Queued,
    #[default]
    Running,
    Completed,
    Failed,
    Cancelled,
    Deleted,
    Sent,
}

impl TurnStatus {
    pub fn from_wire(value: &Value) -> Option<Self> {
        match value.as_str()? {
            "queued" => Some(Self::Queued),
            "running" | "started" | "cancelling" => Some(Self::Running),
            "completed" => Some(Self::Completed),
            "failed" => Some(Self::Failed),
            "cancelled" => Some(Self::Cancelled),
            "deleted" => Some(Self::Deleted),
            "sent" => Some(Self::Sent),
            _ => None,
        }
    }

    pub fn is_terminal(self) -> bool {
        !matches!(self, Self::Running | Self::Queued)
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Turn {
    pub id: Option<String>,
    pub client_id: Option<String>,
    pub request: String,
    pub request_preview: Option<String>,
    pub request_kind: Option<String>,
    pub council: Option<Value>,
    pub attachments: Vec<Value>,
    pub content: Vec<Value>,
    pub status: TurnStatus,
    pub position: Option<u64>,
    pub created_ms: Option<u64>,
    pub started_ms: Option<u64>,
    pub trace: Vec<IterationEntry>,
    /// Original turn metadata (usage, routing and additional display fields).
    pub wire: Value,
    /// A terminal reply that waits for its stored result. Only paint reads it.
    pub parked: bool,
}

impl Turn {
    pub fn from_wire(row: &Value, status: TurnStatus) -> Self {
        let content: Vec<_> = array(&row["content"])
            .into_iter()
            .filter(Value::is_object)
            .collect();
        let mut trace = resume(
            &array(&row["iterations"]),
            status == TurnStatus::Completed && !content.is_empty(),
        );
        for entry in &mut trace {
            entry.remove_answer_prose(&content);
        }
        Self {
            id: string(&row["turn_id"]).or_else(|| string(&row["id"])),
            client_id: string(&row["idempotency_key"]),
            request: row["request"].as_str().unwrap_or_default().into(),
            request_preview: string(&row["request_preview"])
                .or_else(|| string(&row["display_request"])),
            request_kind: string(&row["request_kind"]),
            council: super::iteration::present(&row["council"]),
            attachments: array(&row["attachments"]),
            content,
            status,
            trace,
            position: row["position"].as_u64(),
            created_ms: row["created_at"].as_u64(),
            started_ms: row["started_at"].as_u64(),
            wire: row.clone(),
            parked: false,
        }
    }

    pub fn matches(&self, turn_id: Option<&str>, client_id: Option<&str>) -> bool {
        if let (Some(a), Some(b)) = (self.id.as_deref(), turn_id) {
            return a == b;
        }
        client_id.is_some_and(|id| self.client_id.as_deref() == Some(id))
    }

    /// The reference placeholder of a reply that has no stored result yet.
    pub fn pending_notice(&self) -> Value {
        let text = self.request.trim_start();
        let bash = text
            .strip_prefix('!')
            .is_some_and(|tail| !tail.trim_start_matches('&').trim().is_empty());
        let message = if bash {
            "Running Bash command..."
        } else if self.is_command() {
            "Running command..."
        } else {
            "Sending request to provider..."
        };
        serde_json::json!({"id": "pending", "type": "notice", "code": "turn_pending", "message": message})
    }

    pub fn is_command(&self) -> bool {
        self.request_kind.as_deref() == Some("slash")
    }

    /// Add data supplied by a later view of this same turn. Sparse SSE rows
    /// cannot erase the request or attachments that have already been painted.
    pub fn merge(&mut self, next: Self) {
        if next.id.is_some() {
            self.id = next.id;
        }
        if next.client_id.is_some() {
            self.client_id = next.client_id;
        }
        if !next.request.is_empty() {
            self.request = next.request;
        }
        if next.request_preview.is_some() {
            self.request_preview = next.request_preview;
        }
        if next.request_kind.is_some() {
            self.request_kind = next.request_kind;
        }
        if next.council.is_some() {
            self.council = next.council;
        }
        if !next.attachments.is_empty() {
            self.attachments = next.attachments;
        }
        if !next.content.is_empty() {
            self.content = next.content;
        }
        if !self.status.is_terminal() || next.status.is_terminal() {
            self.status = next.status;
        }
        self.position = next.position.or(self.position);
        self.created_ms = next.created_ms.or(self.created_ms);
        self.started_ms = next.started_ms.or(self.started_ms);
        if covers_trace(&next.trace, &self.trace) {
            self.trace = next.trace;
        }
        if let Some(fields) = next.wire.as_object() {
            let mut merged = self.wire.as_object().cloned().unwrap_or_default();
            merged.extend(fields.clone());
            self.wire = Value::Object(merged);
        }
    }

    pub(crate) fn finish_content(&mut self) {
        if self.content.is_empty() {
            let id = format!("terminal-{}", self.id.as_deref().unwrap_or("turn"));
            let prose = (self.status == TurnStatus::Completed)
                .then(|| {
                    self.trace.iter().rev().find_map(|e| {
                        e.assistant_prose.as_deref().or_else(|| {
                            e.forms
                                .is_empty()
                                .then_some(e.content_stream.as_deref())
                                .flatten()
                        })
                    })
                })
                .flatten();
            self.content = match (self.status, prose) {
                (_, Some(text)) => vec![json!({"id":id,"type":"prose","markdown":text})],
                (TurnStatus::Failed, _) => {
                    vec![json!({"id":id,"type":"error","code":"turn_failed",
                        "message":self.wire["error"].as_str().unwrap_or("turn failed"), "retryable":false})]
                }
                (TurnStatus::Cancelled, _) => vec![
                    json!({"id":id,"type":"notice","code":"turn_cancelled","message":"Cancelled by user."}),
                ],
                (TurnStatus::Sent, _) => {
                    let message = self.wire["iteration"].as_u64().map_or_else(
                        || "Sent into the running turn.".into(),
                        |n| format!("Sent into the running turn · step {n}"),
                    );
                    vec![json!({"id":id,"type":"notice","code":"turn_sent","message":message})]
                }
                (TurnStatus::Completed, _) => vec![
                    json!({"id":id,"type":"notice","code":"turn_completed","message":"Turn completed."}),
                ],
                _ => Vec::new(),
            };
        }
        if self.is_command() {
            self.trace.clear();
        }
        for entry in &mut self.trace {
            entry.remove_answer_prose(&self.content);
        }
    }
}

pub(crate) fn covers_trace(new: &[IterationEntry], old: &[IterationEntry]) -> bool {
    !new.is_empty()
        && old.iter().all(|e| {
            new.iter().any(|other| {
                other.position == e.position
                    && e.forms.iter().all(|f| {
                        other.forms.iter().any(|g| {
                            g.position == f.position
                                && (f.activity.is_none() || g.activity.is_some())
                        })
                    })
                    && (e.thinking.is_none() || other.thinking.is_some())
                    && (e.assistant_prose.is_none() || other.assistant_prose.is_some())
            })
        })
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct ActiveTurn {
    pub turn: Turn,
    pub trace: Trace,
    pub generation: u64,
    pub(crate) synced_start_ms: Option<u64>,
    pub local_started_ms: u64,
    pub last_probe_ms: Option<u64>,
    pub cancelling_since_ms: Option<u64>,
    pub needs_cancel: bool,
}

pub(crate) fn complete_trace(turn: &Value, trace: &Value) -> bool {
    trace["iterations"].as_array().is_some_and(|rows| {
        !rows.is_empty()
            && turn["iteration_count"]
                .as_u64()
                .is_none_or(|n| rows.len() as u64 == n)
            && rows.iter().enumerate().all(|(i, row)| {
                row["position"].as_u64() == Some(i as u64 + 1) && row["is_partial"] != true
            })
    })
}
