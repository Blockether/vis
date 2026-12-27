//! Turn admission and the session queue. Hosts own durable commits and launch.

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    sync::Arc,
};
use vis_contract::{
    content::Block,
    event::{
        Payload, QueuePaused as Paused, QueueResumed, TurnDeleted, TurnDrained, TurnEdited,
        TurnMoved, TurnQueued, TurnSent,
    },
    gateway::{
        self, AttachmentPreview, QueuePaused, RequestKind, StepUserInput, TurnEditHold, TurnRole,
    },
    nullable::Nullable,
};
use vis_gateway_core::ApiError;

mod preview;
pub use preview::{attachment_previews, format_bytes, request_previews};

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AdmissionError {
    pub status: u16,
    pub code: &'static str,
    pub message: &'static str,
}

fn invalid(message: &'static str) -> AdmissionError {
    AdmissionError {
        status: 400,
        code: "invalid-request",
        message,
    }
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct Submission {
    /// Private queue metadata. Set after parsing an untrusted request.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub author_person_id: Option<String>,
    /// Set by the scheduler, including when it targets an existing web session.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub automation: bool,
    pub request: String,
    pub idempotency_key: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub reasoning_default: Value,
    pub extra_body: Option<serde_json::Map<String, Value>>,
    pub turn_features: Option<serde_json::Map<String, Value>>,
    pub attachments: Vec<serde_json::Map<String, Value>>,
    pub comments: Vec<serde_json::Map<String, Value>>,
    pub display_request: Option<String>,
    /// The root of this turn when it is not the session root. Only the gateway
    /// sets it: a `/skill:` turn of a skill of a nested project runs in that
    /// project. It is not a wire key.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub turn_root: Option<String>,
}

impl Submission {
    pub fn live_voice(&self) -> bool {
        self.turn_features.as_ref().is_some_and(|features| {
            features.get("voice_projection") == Some(&Value::Bool(true))
                && features.get("voice_segments") == Some(&Value::Bool(true))
        })
    }
}

fn reject_authorship(body: &Value) -> Result<(), AdmissionError> {
    if [
        "author",
        "author_kind",
        "author_person_id",
        "author_session_id",
    ]
    .iter()
    .any(|key| body.get(*key).is_some())
    {
        return Err(invalid("The gateway sets the message author."));
    }
    Ok(())
}

/// The host checks archive status and resolves uploads and comments before admission.
/// Pass resolved comment text here; the host clears the drafts after acceptance.
pub fn validate_submission(
    mut body: Value,
    comments: Option<&str>,
) -> Result<Submission, AdmissionError> {
    reject_authorship(&body)?;
    let input = body
        .as_object_mut()
        .ok_or_else(|| invalid("invalid request"))?;
    if let Some(comments) = comments.filter(|s| !blank(s)) {
        let with_comments = |text: Option<&Value>| -> Result<String, AdmissionError> {
            match text {
                None | Some(Value::Null) => Ok(comments.into()),
                Some(Value::String(s)) if blank(s) => Ok(comments.into()),
                Some(Value::String(s)) => Ok(format!("{s}\n\n{comments}")),
                _ => Err(invalid("request must be a non-blank string")),
            }
        };
        let request = with_comments(input.get("request"))?;
        if input.get("display_request").is_some_and(|v| !v.is_null()) {
            let display = with_comments(input.get("display_request"))?;
            input.insert("display_request".into(), json!(display));
        }
        input.insert("request".into(), json!(request));
    }
    if !input
        .get("request")
        .and_then(Value::as_str)
        .is_some_and(|s| !blank(s))
    {
        return Err(invalid("request must be a non-blank string"));
    }
    input.remove("automation");
    serde_json::from_value(body).map_err(|_| invalid("invalid request"))
}

pub(crate) use vis_gateway_core::prompt::{blank, whitespace};

pub use vis_contract::gateway::{TurnDelivery as Deliver, TurnStatus as Status};

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Turn {
    pub turn_id: String,
    pub session_id: String,
    pub status: Status,
    pub request_kind: RequestKind,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub council_entry_id: Option<i64>,
    pub created_at: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub queued_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub position: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub started_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cancelling_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub completed_at: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub iteration_count: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub into_turn_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub iteration: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sent_at: Option<u64>,
    #[serde(
        default,
        deserialize_with = "vis_contract::open::or_default",
        skip_serializing_if = "Option::is_none"
    )]
    pub content: Option<Vec<Block>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub deliver: Option<Deliver>,
    #[serde(flatten)]
    pub presentation: Presentation,
    #[serde(skip)]
    pub input: Submission,
    #[serde(skip)]
    epoch: u64,
}

/// How long a client holds a queued turn for editing before the queue takes it
/// back, in milliseconds. A client that stays open refreshes the hold.
pub const EDIT_HOLD_MS: u64 = 60_000;

/// The client that holds a queued turn open in its editor. The row does not
/// start while the hold is live, and keeps its ID, place and delivery mode.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct EditHold {
    pub token: String,
    pub expires_at: u64,
}

/// Contains no resolved attachment bytes. This is safe to use at the wire boundary.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct Presentation {
    pub request: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub idempotency_key: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub display_request: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub request_preview: Option<String>,
    #[serde(
        default,
        deserialize_with = "vis_contract::open::or_default",
        skip_serializing_if = "Vec::is_empty"
    )]
    pub attachment_previews: Vec<AttachmentPreview>,
    /// The editor that holds this queued turn, while the hold is live.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub edit: Option<EditHold>,
}

impl EditHold {
    /// The hold for other clients: its end, without its token.
    const fn shown(&self) -> TurnEditHold {
        TurnEditHold {
            expires_at: self.expires_at,
        }
    }
}

impl Presentation {
    fn previews(&self) -> Option<Vec<AttachmentPreview>> {
        let rows = &self.attachment_previews;
        (!rows.is_empty()).then(|| rows.clone())
    }
}

impl Turn {
    /// The event of a turn that waits for its `deliver`.
    fn queued(&self, deliver: Deliver) -> Payload {
        let shown = &self.presentation;
        let mut row = TurnQueued::new(self.turn_id.as_str().into(), shown.request.clone(), deliver);
        row.idempotency_key.clone_from(&shown.idempotency_key);
        row.display_request.clone_from(&shown.display_request);
        row.request_preview.clone_from(&shown.request_preview);
        row.attachment_previews = shown.previews();
        Payload::TurnQueued(row)
    }

    /// The event of a change of this queued turn. Another client must not learn the token that
    /// owns the hold.
    fn edited(&self) -> Payload {
        let shown = &self.presentation;
        let mut row = TurnEdited::new(
            self.turn_id.as_str().into(),
            shown.request.clone(),
            self.deliver.unwrap_or_default(),
        );
        row.display_request.clone_from(&shown.display_request);
        row.request_preview.clone_from(&shown.request_preview);
        row.attachment_previews = shown.previews();
        row.edit = shown.edit.as_ref().map(EditHold::shown);
        Payload::TurnQueuedUpdated(row)
    }

    /// The turn as the routes give it. The edit hold names its end, never its token.
    pub fn wire(&self) -> gateway::Turn {
        let shown = &self.presentation;
        gateway::Turn {
            role: Some(TurnRole::Assistant),
            content: Some(self.content.clone().unwrap_or_default()),
            council_entry_id: self.council_entry_id.and_then(|id| id.try_into().ok()),
            queued_at: self.queued_at,
            position: self.position,
            started_at: self.started_at,
            cancelling_at: self.cancelling_at,
            completed_at: self.completed_at.map_or(Nullable::Absent, Nullable::Value),
            iteration_count: self.iteration_count,
            into_turn_id: self.into_turn_id.as_deref().map(Into::into),
            iteration: self.iteration,
            sent_at: self.sent_at,
            deliver: self.deliver,
            request: Nullable::Value(shown.request.clone()),
            idempotency_key: shown.idempotency_key.clone(),
            display_request: shown.display_request.clone(),
            request_preview: shown.request_preview.clone(),
            attachment_previews: shown.previews(),
            edit: shown.edit.as_ref().map(EditHold::shown),
            ..gateway::Turn::new(
                self.turn_id.as_str().into(),
                self.session_id.as_str().into(),
                self.status,
                self.request_kind,
                self.created_at,
            )
        }
    }

    fn ready_for_iteration(&self, cancel_floor: Option<u64>, now: u64) -> bool {
        self.deliver == Some(Deliver::NextIteration)
            && cancel_floor.is_none_or(|floor| self.epoch >= floor)
            && !self.edit_held(now)
    }

    /// True while a client holds this queued turn for editing.
    pub fn edit_held(&self, now: u64) -> bool {
        self.presentation
            .edit
            .as_ref()
            .is_some_and(|hold| hold.expires_at > now)
    }

    /// Apply the fields of an edit to this queued row, and take the hold when
    /// the client released it. True when the row changed.
    fn apply(&mut self, edit: &mut QueueEdit, hold: Option<EditHold>, release: bool) -> bool {
        let held = hold.is_some();
        if let Some(hold) = hold {
            self.presentation.edit = Some(hold);
        }
        let sent = edit.request.is_some();
        let named = edit.display_request.is_some();
        if sent || named || edit.attachments.is_some() {
            self.input.author_person_id = edit.author_person_id.take();
        }
        if let Some(request) = edit.request.take() {
            self.input.request = request.clone();
            self.presentation.request = request;
            self.presentation.request_preview = edit.previews.request.take();
        }
        if sent || named {
            let display = edit.display_request.take().filter(|value| !blank(value));
            self.input.display_request = display.clone();
            self.presentation.display_request = display;
        }
        let files = edit.attachments.is_some();
        if let Some(attachments) = edit.attachments.take() {
            self.input.attachments = attachments;
        }
        // The chips follow the text that names them, and the files that arrived.
        if sent || files {
            self.presentation.attachment_previews = std::mem::take(&mut edit.previews.attachments);
        }
        if let Some(deliver) = edit.deliver {
            self.deliver = Some(deliver);
        }
        // A hold that already ran out is only a stale marker.
        let released = release && self.presentation.edit.take().is_some();
        let text = sent || named;
        held || text || files || edit.deliver.is_some() || released
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Previews {
    pub request: Option<String>,
    pub attachments: Vec<AttachmentPreview>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RoutePick {
    pub provider: Option<String>,
    pub model: Option<String>,
}

/// The caller supplies a unique ID, current time and session pick.
#[derive(Clone, Debug, PartialEq)]
pub struct Admission {
    pub turn_id: String,
    pub now: u64,
    pub pick: RoutePick,
    pub input: Submission,
    pub previews: Previews,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Accepted {
    pub turn: Turn,
    pub is_replay: bool,
    pub effects: QueueEffects,
}

impl Accepted {
    pub fn http_status(&self) -> u16 {
        if self.is_replay { 200 } else { 202 }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueEffects {
    pub events: Vec<Payload>,
    /// Launch after committing this transition. The queue holds the running slot.
    pub launch: Option<String>,
}

pub use vis_contract::gateway::QueuePauseReason as HoldReason;

/// The pause marker of a held queue: the reason, a counter
/// that goes up for each pause, and the pause time.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Hold {
    pub reason: HoldReason,
    pub generation: u64,
    pub at: u64,
}

impl Hold {
    /// A stored marker. A marker that an older gateway saved has only a
    /// reason: it is the first pause.
    pub fn stored(value: &Value) -> Self {
        let number = |key: &str| value.get(key).and_then(Value::as_u64);
        let reason = value.get("reason").and_then(Value::as_str);
        Self {
            reason: reason
                .and_then(HoldReason::from_wire)
                .unwrap_or(HoldReason::TurnFailed),
            generation: number("gen").unwrap_or(1),
            at: number("at").unwrap_or_default(),
        }
    }
    /// The marker to store.
    pub fn store(&self) -> Value {
        json!({"reason":self.reason,"gen":self.generation,"at":self.at})
    }
    /// The wire marker, with the number of held turns.
    pub fn marker(&self, held: usize) -> QueuePaused {
        QueuePaused {
            r#gen: Some(self.generation),
            at: i64::try_from(self.at).ok(),
            ..QueuePaused::new(self.reason, u64::try_from(held).unwrap_or(u64::MAX))
        }
    }
}

#[derive(Debug, Default, Clone, PartialEq)]
struct Settled {
    order: VecDeque<(String, usize)>,
    bytes: usize,
    turns: BTreeMap<String, Turn>,
    keys: BTreeMap<String, String>,
}

const SETTLED_COUNT: usize = 16;
const SETTLED_BYTES: usize = 1024 * 1024;

// Count the wire size without making another copy of the receipt.
fn receipt_size(turn: &Turn) -> usize {
    #[derive(Default)]
    struct Size(usize);
    impl std::io::Write for Size {
        fn write(&mut self, data: &[u8]) -> std::io::Result<usize> {
            self.0 = self.0.saturating_add(data.len());
            Ok(data.len())
        }
        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }
    let mut size = Size::default();
    serde_json::to_writer(&mut size, turn).map_or(usize::MAX, |()| size.0)
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct SessionQueue {
    settled: Arc<Settled>,
    session_id: String,
    turns: BTreeMap<String, Turn>,
    queue: VecDeque<String>,
    keys: BTreeMap<String, String>,
    running: Option<String>,
    draining: bool,
    paused: Option<Hold>,
    epoch: u64,
    cancel_floor: Option<u64>,
}

/// What the editing client asks of a queued turn besides its new text.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum EditAction {
    /// Acquire the hold, or extend the one this client owns.
    Hold,
    /// Release the hold and leave the turn queued.
    Cancel,
    /// Apply the edit and release the hold.
    Save,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueEdit {
    pub author_person_id: Option<String>,
    pub request: Option<String>,
    pub display_request: Option<String>,
    pub attachments: Option<Vec<serde_json::Map<String, Value>>>,
    /// Previews of the new request and attachments, resolved by the host.
    pub previews: Previews,
    pub deliver: Option<Deliver>,
    pub queue_position: Option<usize>,
    pub action: Option<EditAction>,
    /// The random UUID of the client that holds the row.
    pub token: Option<String>,
}

impl QueueEdit {
    /// Parse the queue body before resolving any new preview data.
    pub fn parse(body: &Value) -> Result<Self, AdmissionError> {
        reject_authorship(body)?;
        if !QUEUE_EDIT_FIELDS.iter().any(|key| body.get(*key).is_some()) {
            return Err(invalid(
                "request, display_request, attachments, deliver, queue_position or edit_action is required",
            ));
        }
        let action = edit_action(body)?;
        let token = edit_token(body)?;
        if matches!(action, Some(EditAction::Hold | EditAction::Cancel)) && token.is_none() {
            return Err(invalid(
                "edit_token is required to hold or drop a queued turn",
            ));
        }
        Ok(Self {
            author_person_id: None,
            request: request_field(body)?,
            display_request: display_request_field(body)?,
            attachments: attachments_field(body)?,
            previews: Previews::default(),
            deliver: deliver_field(body)?,
            queue_position: position_field(body)?,
            action,
            token,
        })
    }
}

/// The body keys of an edit. One of them must be present.
const QUEUE_EDIT_FIELDS: [&str; 6] = [
    "request",
    "display_request",
    "attachments",
    "deliver",
    "queue_position",
    "edit_action",
];

fn edit_action(body: &Value) -> Result<Option<EditAction>, AdmissionError> {
    body.get("edit_action")
        .map(|value| match value.as_str() {
            Some("hold") => Ok(EditAction::Hold),
            Some("cancel") => Ok(EditAction::Cancel),
            Some("save") => Ok(EditAction::Save),
            _ => Err(invalid("edit_action must be hold, cancel or save")),
        })
        .transpose()
}

fn edit_token(body: &Value) -> Result<Option<String>, AdmissionError> {
    let Some(value) = body.get("edit_token") else {
        return Ok(None);
    };
    value
        .as_str()
        .filter(|text| !blank(text))
        .map(str::to_owned)
        .map(Some)
        .ok_or_else(|| invalid("edit_token must be a non-blank string"))
}

fn request_field(body: &Value) -> Result<Option<String>, AdmissionError> {
    let Some(value) = body.get("request") else {
        return Ok(None);
    };
    value
        .as_str()
        .filter(|text| !blank(text))
        .map(str::to_owned)
        .map(Some)
        .ok_or_else(|| invalid("request must be a non-blank string"))
}

fn display_request_field(body: &Value) -> Result<Option<String>, AdmissionError> {
    let Some(value) = body.get("display_request") else {
        return Ok(None);
    };
    value
        .as_str()
        .map(str::to_owned)
        .map(Some)
        .ok_or_else(|| invalid("display_request must be a string"))
}

fn attachments_field(
    body: &Value,
) -> Result<Option<Vec<serde_json::Map<String, Value>>>, AdmissionError> {
    let Some(value) = body.get("attachments") else {
        return Ok(None);
    };
    let rows = value
        .as_array()
        .ok_or_else(|| invalid("attachments must be an array"))?;
    rows.iter()
        .map(|row| {
            row.as_object()
                .cloned()
                .ok_or_else(|| invalid("each attachment must be an object"))
        })
        .collect::<Result<Vec<_>, _>>()
        .map(Some)
}

fn deliver_field(body: &Value) -> Result<Option<Deliver>, AdmissionError> {
    body.get("deliver")
        .map(|value| match value.as_str() {
            Some(word) if let Some(deliver) = Deliver::from_wire(word) => Ok(deliver),
            _ => Err(invalid("deliver must be turn_end or next_iteration")),
        })
        .transpose()
}

fn position_field(body: &Value) -> Result<Option<usize>, AdmissionError> {
    let Some(value) = body.get("queue_position") else {
        return Ok(None);
    };
    value
        .as_u64()
        .filter(|place| *place > 0)
        .map(|place| usize::try_from(place).unwrap_or(usize::MAX))
        .map(Some)
        .ok_or_else(|| invalid("queue_position must be a positive integer"))
}

/// Refuse an edit that names nothing, or a hold without the client that takes it.
fn validate_edit(edit: &QueueEdit) -> Result<(), QueueError> {
    if edit.queue_position == Some(0)
        || edit.request.as_deref().is_some_and(blank)
        || (edit.request.is_none()
            && edit.display_request.is_none()
            && edit.attachments.is_none()
            && edit.deliver.is_none()
            && edit.queue_position.is_none()
            && edit.action.is_none())
        || (matches!(edit.action, Some(EditAction::Hold | EditAction::Cancel))
            && edit.token.is_none())
    {
        return Err(QueueError::InvalidEdit);
    }
    Ok(())
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum QueueError {
    Missing,
    NotQueued(Status),
    NotSteerable,
    NotOwner,
    EditHeld,
    EditExpired,
    InvalidEdit,
}

impl QueueError {
    /// The wire error for a refused operation on the turn `tid`.
    pub fn api_error(self, tid: &str) -> ApiError {
        match self {
            Self::Missing => ApiError::turn_not_found(tid),
            Self::NotQueued(status) => ApiError::new(409, "not-queued", "turn is not queued")
                .extra("turn_id", tid)
                .extra(
                    "turn_status",
                    if status == Status::Streaming {
                        json!("running")
                    } else {
                        json!(status)
                    },
                ),
            Self::NotOwner => ApiError::new(
                409,
                "not-owner",
                "the running turn was submitted by another client",
            ),
            // The turn stays queued.
            Self::NotSteerable => ApiError::new(
                409,
                "not-steerable",
                "a slash or bang command runs only as its own turn",
            )
            .extra("turn_status", "queued"),
            // The turn stays queued and the other client keeps the row.
            Self::EditHeld => ApiError::new(
                409,
                "edit-held",
                "another client is editing this queued turn",
            )
            .extra("turn_status", "queued"),
            // The editor stayed open past its hold and the row moved on.
            Self::EditExpired => ApiError::new(
                409,
                "edit-expired",
                "the edit hold on this queued turn ran out",
            )
            .extra("turn_status", "queued"),
            Self::InvalidEdit => ApiError::new(400, "invalid-request", "invalid queued turn edit"),
        }
        .extra("turn_id", tid)
    }
}

/// How a Council wake enters this session while the caller holds its lock.
#[derive(Debug, PartialEq, Eq)]
pub enum CouncilTarget<'a> {
    Bind(&'a str),
    /// The running turn ends soon and takes no new input.
    Cancelling(&'a str),
    Wait,
    Submit,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Landing {
    Completed,
    Failed,
    Suspended,
    UserCancelled,
    Shutdown,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Delivery {
    pub turn_id: String,
    pub input: Submission,
    pub presentation: Presentation,
}

impl Delivery {
    /// The `user_input` row of the step that gets this input.
    pub fn user_input(&self) -> StepUserInput {
        let shown = &self.presentation;
        let previews = shown.attachment_previews.clone();
        StepUserInput {
            queued_turn_id: self.turn_id.as_str().into(),
            request: shown.request.clone(),
            display_request: shown.display_request.clone(),
            author: None,
            attachment_previews: Some(previews).filter(|rows| !rows.is_empty()),
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct SendNow {
    pub marked: Vec<String>,
    pub skipped: Vec<(String, &'static str)>,
    pub events: Vec<Payload>,
}

pub fn command_request(text: &str) -> bool {
    let text = trim_command_start(text);
    text.strip_prefix('/')
        .and_then(|s| s.as_bytes().first())
        .is_some_and(u8::is_ascii_alphabetic)
        || text.strip_prefix('!').is_some_and(|s| !blank(s))
}

pub(crate) fn trim_command_start(text: &str) -> &str {
    text.trim_start_matches(|c: char| blank(c.encode_utf8(&mut [0; 4])))
}

#[derive(Clone, Debug, PartialEq)]
pub struct Cancellation {
    pub http_status: u16,
    pub response: Value,
    pub turn_to_signal: Option<String>,
    pub events: Vec<Payload>,
}

impl SessionQueue {
    pub fn new(session_id: String) -> Self {
        Self {
            session_id,
            ..Self::default()
        }
    }
    /// Rebuild the ordered queue and its submit keys after the host opens the store.
    pub fn restore(&mut self, turns: Vec<Turn>, paused: Option<Hold>) {
        self.paused = paused;
        for mut turn in turns {
            if turn.session_id != self.session_id
                || turn.status != Status::Queued
                || self.get(&turn.turn_id).is_some()
            {
                continue;
            }
            self.epoch = self.epoch.saturating_add(1);
            turn.epoch = self.epoch;
            turn.queued_at.get_or_insert(turn.created_at);
            let id = turn.turn_id.clone();
            if let Some(key) = &turn.presentation.idempotency_key {
                self.keys.insert(key.clone(), id.clone());
            }
            self.queue.push_back(id.clone());
            self.turns.insert(id, turn);
        }
    }
    /// Reclaim a durable running turn before launching the queue head.
    pub fn restore_running(&mut self, mut turn: Turn) -> bool {
        if self.running.is_some()
            || turn.session_id != self.session_id
            || turn.status != Status::Streaming
            || self.get(&turn.turn_id).is_some()
        {
            return false;
        }
        self.epoch = self.epoch.saturating_add(1);
        // A later cancel must still see older queued turns before its fence.
        turn.epoch = self.epoch;
        let id = turn.turn_id.clone();
        if let Some(key) = &turn.presentation.idempotency_key {
            self.keys.insert(key.clone(), id.clone());
        }
        self.running = Some(id.clone());
        self.turns.insert(id, turn);
        true
    }

    /// Reverse a reservation made just before drain started. Do not lose its position.
    pub fn defer_launch(&mut self, now: u64, effects: &mut QueueEffects) {
        let Some(id) = effects.launch.take() else {
            return;
        };
        let Some(turn) = self.turns.get_mut(&id) else {
            return;
        };
        self.running = None;
        self.draining = true;
        self.queue.push_front(id.clone());
        turn.status = Status::Queued;
        turn.started_at = None;
        turn.queued_at.get_or_insert(now);
        turn.deliver = Some(Deliver::TurnEnd);
        effects.events.push(turn.queued(Deliver::TurnEnd));
    }

    /// True while a client holds the queued turn `id` for editing.
    fn edit_held(&self, id: &str, now: u64) -> bool {
        self.turns.get(id).is_none_or(|turn| turn.edit_held(now))
    }

    /// True when the queued turn `id` sits behind the cancel fence.
    fn fenced(&self, id: &str) -> bool {
        self.cancel_floor
            .is_some_and(|floor| self.turns.get(id).is_some_and(|turn| turn.epoch < floor))
    }

    pub fn set_running_position(&mut self, position: Option<u64>) {
        if let Some(turn) = self.running.as_ref().and_then(|id| self.turns.get_mut(id)) {
            turn.position = position;
        }
    }
    pub fn get(&self, id: &str) -> Option<&Turn> {
        self.turns.get(id).or_else(|| self.settled.turns.get(id))
    }
    pub fn by_submit_key(&self, key: &str) -> Option<&Turn> {
        self.keys
            .get(key)
            .or_else(|| self.settled.keys.get(key))
            .and_then(|id| self.get(id))
    }

    /// Run after replacing the staged queue. Copies for the next transition
    /// share settled receipts instead of cloning the transcript.
    pub fn keep_committed_receipts(&mut self) {
        let mut done: Vec<_> = self
            .turns
            .iter()
            .filter(|(_, row)| !matches!(row.status, Status::Streaming | Status::Queued))
            .map(|(id, row)| (row.completed_at.or(row.sent_at), id.clone()))
            .collect();
        done.sort_unstable();
        if done.is_empty() {
            return;
        }
        let settled = Arc::make_mut(&mut self.settled);
        for (_, id) in done {
            let Some(mut turn) = self.turns.remove(&id) else {
                continue;
            };
            let key = turn.presentation.idempotency_key.as_ref();
            if let Some(key) = key {
                self.keys.remove(key);
            }
            turn.input = Submission::default();
            let bytes = receipt_size(&turn);
            if bytes > SETTLED_BYTES {
                continue;
            }
            if let Some(key) = key {
                settled.keys.insert(key.clone(), id.clone());
            }
            settled.order.push_back((id.clone(), bytes));
            settled.bytes = settled.bytes.saturating_add(bytes);
            settled.turns.insert(id, turn);
        }
        while settled.order.len() > SETTLED_COUNT || settled.bytes > SETTLED_BYTES {
            let Some((id, bytes)) = settled.order.pop_front() else {
                break;
            };
            settled.bytes = settled.bytes.saturating_sub(bytes);
            if let Some(turn) = settled.turns.remove(&id)
                && let Some(key) = turn.presentation.idempotency_key
            {
                settled.keys.remove(&key);
            }
        }
    }
    pub fn running(&self) -> Option<&str> {
        self.running.as_deref()
    }
    pub fn queued(&self) -> impl Iterator<Item = &Turn> {
        self.queue.iter().filter_map(|id| self.turns.get(id))
    }
    pub fn is_paused(&self) -> bool {
        self.paused.is_some()
    }
    pub fn hold_reason(&self) -> Option<HoldReason> {
        self.paused.map(|hold| hold.reason)
    }
    pub fn hold(&self) -> Option<Hold> {
        self.paused
    }
    pub fn set_draining(&mut self, draining: bool) {
        self.draining = draining;
    }

    /// Commit queue state and its receipt together before exposing the new turn.
    /// During drain, use a copy and discard it if the durable write fails.
    pub fn submit(&mut self, admission: Admission) -> Result<Accepted, AdmissionError> {
        self.submit_with_source(admission, None)
    }

    pub fn council_target(&self) -> CouncilTarget<'_> {
        let is_cancelling = |id| {
            let turn = self.turns.get(id);
            turn.is_some_and(|turn| turn.cancelling_at.is_some())
        };
        match self.running() {
            Some(active) if is_cancelling(active) => CouncilTarget::Cancelling(active),
            Some(active) => CouncilTarget::Bind(active),
            None if self.is_paused() => CouncilTarget::Wait,
            None => CouncilTarget::Submit,
        }
    }

    /// Admit a host-owned Council request. HTTP user submissions cannot set its source.
    /// A second admission of the same entry replays the turn that took it.
    pub fn submit_council(
        &mut self,
        admission: Admission,
        entry: i64,
    ) -> Result<Accepted, AdmissionError> {
        let taken = self
            .turns
            .values()
            .chain(self.settled.turns.values())
            .find(|turn| turn.council_entry_id == Some(entry));
        if let Some(turn) = taken {
            return Ok(Accepted {
                turn: turn.clone(),
                is_replay: true,
                effects: QueueEffects::default(),
            });
        }
        self.submit_with_source(admission, Some(entry))
    }

    fn submit_with_source(
        &mut self,
        admission: Admission,
        council_entry_id: Option<i64>,
    ) -> Result<Accepted, AdmissionError> {
        let Admission {
            turn_id,
            now,
            pick,
            mut input,
            previews,
        } = admission;
        if blank(&input.request) {
            return Err(invalid("request must be a non-blank string"));
        }
        if let Some(turn) = input
            .idempotency_key
            .as_ref()
            .and_then(|k| self.by_submit_key(k))
        {
            return Ok(Accepted {
                turn: turn.clone(),
                is_replay: true,
                effects: QueueEffects::default(),
            });
        }
        if turn_id.is_empty() || self.get(&turn_id).is_some() {
            return Err(invalid("invalid turn id"));
        }
        if input.provider.is_none() && input.model.is_none() {
            input.provider = pick.provider;
            input.model = pick.model;
        }
        let queued = self.running.is_some() || self.draining;
        let deliver =
            if self.running.is_some() && input.live_voice() && !command_request(&input.request) {
                Deliver::NextIteration
            } else {
                Deliver::TurnEnd
            };
        let turn = Turn {
            turn_id: turn_id.clone(),
            session_id: self.session_id.clone(),
            status: if queued {
                Status::Queued
            } else {
                Status::Streaming
            },
            request_kind: if council_entry_id.is_some() {
                RequestKind::Council
            } else {
                RequestKind::User
            },
            council_entry_id,
            created_at: now,
            queued_at: queued.then_some(now),
            position: None,
            started_at: (!queued).then_some(now),
            cancelling_at: None,
            completed_at: None,
            iteration_count: None,
            into_turn_id: None,
            iteration: None,
            sent_at: None,
            content: None,
            deliver: queued.then_some(deliver),
            epoch: self.epoch,
            presentation: Presentation {
                request: input.request.clone(),
                idempotency_key: input.idempotency_key.clone(),
                display_request: input.display_request.clone().filter(|s| !blank(s)),
                request_preview: previews.request,
                attachment_previews: previews.attachments,
                edit: None,
            },
            input,
        };
        if let Some(key) = &turn.presentation.idempotency_key {
            self.keys.insert(key.clone(), turn_id.clone());
        }
        let mut effects = QueueEffects::default();
        if queued {
            self.queue.push_back(turn_id.clone());
            effects.events.push(turn.queued(deliver));
        } else {
            if self.paused.take().is_some() {
                effects
                    .events
                    .push(Payload::QueueResumed(QueueResumed { is_auto: true }));
            }
            self.running = Some(turn_id.clone());
            effects.launch = Some(turn_id.clone());
        }
        self.turns.insert(turn_id, turn.clone());
        Ok(Accepted {
            turn,
            is_replay: false,
            effects,
        })
    }

    fn queued_turn_mut(&mut self, id: &str) -> Result<&mut Turn, QueueError> {
        if let Some(row) = self.settled.turns.get(id) {
            return Err(QueueError::NotQueued(row.status));
        }
        let turn = self.turns.get_mut(id).ok_or(QueueError::Missing)?;
        if turn.status != Status::Queued {
            return Err(QueueError::NotQueued(turn.status));
        }
        Ok(turn)
    }

    /// Apply an edit of the queued turn `id` at `now`: new text, attachments,
    /// delivery mode, place and the editing client's hold. The turn keeps its
    /// ID, place and delivery mode unless the edit names a new one.
    pub fn edit(
        &mut self,
        id: &str,
        mut edit: QueueEdit,
        now: u64,
    ) -> Result<Vec<Payload>, QueueError> {
        validate_edit(&edit)?;
        self.guard_edit(
            id,
            edit.action,
            edit.token.as_deref(),
            edit.request.as_deref(),
            edit.deliver,
            now,
        )?;
        let hold = (edit.action == Some(EditAction::Hold)).then(|| EditHold {
            token: edit.token.clone().unwrap_or_default(),
            expires_at: now.saturating_add(EDIT_HOLD_MS),
        });
        let release = matches!(edit.action, Some(EditAction::Cancel | EditAction::Save));
        let mut events = Vec::new();
        let changed = self.queued_turn_mut(id)?.apply(&mut edit, hold, release);
        if changed && let Some(turn) = self.turns.get(id) {
            events.push(turn.edited());
        }
        if let Some(position) = edit.queue_position
            && let Some(from) = self.queue.iter().position(|v| v == id)
        {
            let to = (position - 1).min(self.queue.len() - 1);
            if from != to
                && let Some(moved) = self.queue.remove(from)
            {
                self.queue.insert(to, moved);
                let queue = self.queue.iter().map(|id| id.as_str().into()).collect();
                let moved = TurnMoved::new(id.into(), queue);
                events.push(Payload::TurnQueuedMoved(moved));
            }
        }
        Ok(events)
    }

    /// Refuse an edit the row cannot take at `now`: a live hold belongs to one
    /// client, and a save needs the live hold it belongs to. A hold that ran out
    /// leaves only a stale marker, which a refused save drops.
    fn guard_edit(
        &mut self,
        id: &str,
        action: Option<EditAction>,
        token: Option<&str>,
        request: Option<&str>,
        deliver: Option<Deliver>,
        now: u64,
    ) -> Result<(), QueueError> {
        let turn = self.queued_turn_mut(id)?;
        let live = turn
            .presentation
            .edit
            .as_ref()
            .filter(|hold| hold.expires_at > now)
            .map(|hold| hold.token.clone());
        if live.as_deref().is_some_and(|held| Some(held) != token) {
            return Err(QueueError::EditHeld);
        }
        if action == Some(EditAction::Save) && token.is_some() && live.is_none() {
            turn.presentation.edit = None;
            return Err(QueueError::EditExpired);
        }
        let text = request.unwrap_or(&turn.presentation.request);
        let deliver = deliver.or(turn.deliver).unwrap_or_default();
        if deliver == Deliver::NextIteration && command_request(text) {
            return Err(QueueError::NotSteerable);
        }
        Ok(())
    }
    /// Release the edit holds that outlived their client, one event per row.
    pub fn expire_edits(&mut self, now: u64) -> Vec<Payload> {
        let held: Vec<String> = self
            .queue
            .iter()
            .filter(|id| {
                self.turns.get(*id).is_some_and(|turn| {
                    turn.presentation
                        .edit
                        .as_ref()
                        .is_some_and(|hold| hold.expires_at <= now)
                })
            })
            .cloned()
            .collect();
        let mut events = Vec::new();
        for id in held {
            if let Some(turn) = self.turns.get_mut(&id) {
                turn.presentation.edit = None;
                events.push(turn.edited());
            }
        }
        events
    }

    /// Mark every queued turn for the next iteration, except commands, the
    /// turns a cancel fenced off and the rows a client holds for editing.
    pub fn send_now(&mut self, now: u64) -> SendNow {
        let mut result = SendNow::default();
        for id in &self.queue {
            let Some(turn) = self.turns.get_mut(id) else {
                continue;
            };
            if command_request(&turn.input.request) {
                result.skipped.push((id.clone(), "not_steerable"));
            } else if self.cancel_floor.is_some_and(|floor| turn.epoch < floor) {
                result.skipped.push((id.clone(), "held_by_cancel"));
            } else if turn.edit_held(now) {
                result.skipped.push((id.clone(), "held_by_edit"));
            } else {
                result.marked.push(id.clone());
                if turn.deliver != Some(Deliver::NextIteration) {
                    turn.deliver = Some(Deliver::NextIteration);
                    result.events.push(turn.edited());
                }
            }
        }
        result
    }

    /// Check the same delivery rules as `take_marked` without consuming input.
    pub fn has_marked(&self, into: &str, now: u64) -> bool {
        self.running() == Some(into)
            && self
                .queued()
                .any(|turn| turn.ready_for_iteration(self.cancel_floor, now))
    }

    pub fn take_marked(
        &mut self,
        into: &str,
        iteration: u64,
        now: u64,
    ) -> (Vec<Delivery>, Vec<Payload>) {
        let (mut deliveries, mut events) = (Vec::new(), Vec::new());
        if self.running() != Some(into) || iteration == 0 {
            return (deliveries, events);
        }
        self.queue.retain(|id| {
            let Some(turn) = self.turns.get_mut(id) else {
                return true;
            };
            if !turn.ready_for_iteration(self.cancel_floor, now) {
                return true;
            }
            deliveries.push(Delivery {
                turn_id: id.clone(),
                input: std::mem::take(&mut turn.input),
                presentation: turn.presentation.clone(),
            });
            turn.status = Status::Sent;
            turn.into_turn_id = Some(into.into());
            turn.iteration = Some(iteration);
            turn.sent_at = Some(now);
            turn.deliver = None;
            turn.content = Some(Vec::new());
            let mut sent = TurnSent::new(id.as_str().into(), into.into());
            sent.iteration = Some(iteration);
            events.push(Payload::TurnQueuedSent(sent));
            false
        });
        (deliveries, events)
    }

    fn remove_row(&mut self, id: &str) -> Option<Turn> {
        self.queue.retain(|v| v != id);
        let turn = self.turns.remove(id)?;
        if let Some(key) = &turn.presentation.idempotency_key {
            self.keys.remove(key);
        }
        Some(turn)
    }

    pub fn delete(&mut self, id: &str) -> Result<Payload, QueueError> {
        self.queued_turn_mut(id)?;
        self.remove_row(id);
        Ok(Payload::TurnQueuedDeleted(TurnDeleted::new(id.into())))
    }

    /// Mark a stop and decide the result for POST /turns/:tid/cancel.
    /// A caller must first check the session's role (a child stops with its leader).
    pub fn cancel_turn(&mut self, id: &str, now: u64) -> Result<Cancellation, QueueError> {
        let turn = self.get(id).ok_or(QueueError::Missing)?;
        if self.running() != Some(id) {
            return Ok(Cancellation {
                http_status: 200,
                response: json!({"accepted":false,"reason":"not_running","turn_id":id,"turn_status":turn.status}),
                turn_to_signal: None,
                events: Vec::new(),
            });
        }
        let events = self.interrupt(id, None)?;
        if let Some(turn) = self.turns.get_mut(id) {
            turn.cancelling_at.get_or_insert(now);
        }
        Ok(Cancellation {
            http_status: 202,
            response: json!({"status":"cancelling","turn_id":id}),
            turn_to_signal: Some(id.into()),
            events,
        })
    }

    /// Mark a stop for the current turn if the submit key owns that turn.
    pub fn cancel_current(&mut self, owner: &str, now: u64) -> Result<Cancellation, QueueError> {
        let Some(id) = self.running().map(str::to_owned) else {
            return Ok(Cancellation {
                http_status: 200,
                response: json!({"accepted":false,"reason":"no_running_turn"}),
                turn_to_signal: None,
                events: Vec::new(),
            });
        };
        if self
            .turns
            .get(&id)
            .and_then(|turn| turn.presentation.idempotency_key.as_deref())
            != Some(owner)
        {
            return Err(QueueError::NotOwner);
        }
        self.cancel_turn(&id, now)
    }

    /// If there is a running turn, advance its user-stop fence once.
    /// Signal the run token after committing the returned deletions.
    pub fn interrupt(
        &mut self,
        id: &str,
        owner_key: Option<&str>,
    ) -> Result<Vec<Payload>, QueueError> {
        if self.running() != Some(id) {
            return Ok(Vec::new());
        }
        if let Some(key) = owner_key
            && self
                .turns
                .get(id)
                .and_then(|turn| turn.presentation.idempotency_key.as_deref())
                != Some(key)
        {
            return Err(QueueError::NotOwner);
        }
        if self
            .cancel_floor
            .is_some_and(|floor| self.turns.get(id).is_some_and(|turn| turn.epoch < floor))
        {
            return Ok(Vec::new());
        }
        self.epoch += 1;
        self.cancel_floor = Some(self.epoch);
        Ok(self.drop_before_floor())
    }

    fn drop_before_floor(&mut self) -> Vec<Payload> {
        let Some(floor) = self.cancel_floor else {
            return Vec::new();
        };
        let stale: Vec<_> = self
            .queue
            .iter()
            .filter(|id| self.turns.get(*id).is_some_and(|turn| turn.epoch < floor))
            .cloned()
            .collect();
        let rows = stale.into_iter().filter_map(|id| self.remove_row(&id));
        rows.map(|turn| {
            let mut gone = TurnDeleted::new(turn.turn_id.into());
            gone.attachments = turn.presentation.previews();
            gone.request = Some(turn.presentation.request);
            gone.reason = Some("cancelled".to_owned());
            Payload::TurnQueuedDeleted(gone)
        })
        .collect()
    }

    /// `id` must name the active turn; a late completion has no effect.
    pub fn settle(
        &mut self,
        id: &str,
        landing: Landing,
        now: u64,
        count: u64,
        content: Vec<Block>,
    ) -> QueueEffects {
        let mut effects = QueueEffects::default();
        if self.running() != Some(id) {
            return effects;
        }
        self.running = None;
        let Some(turn) = self.turns.get_mut(id) else {
            return effects;
        };
        turn.status = match landing {
            Landing::Completed => Status::Completed,
            Landing::Failed => Status::Failed,
            Landing::Suspended => Status::Suspended,
            Landing::UserCancelled => Status::Cancelled,
            Landing::Shutdown => Status::Interrupted,
        };
        turn.completed_at = Some(now);
        turn.iteration_count = Some(count);
        turn.content = Some(content);
        match landing {
            Landing::Shutdown => return effects,
            Landing::UserCancelled => effects.events.extend(self.drop_before_floor()),
            Landing::Failed if !self.queue.is_empty() => {
                self.paused = Some(Hold {
                    reason: HoldReason::TurnFailed,
                    generation: self
                        .paused
                        .map_or(0, |hold| hold.generation)
                        .saturating_add(1),
                    at: now,
                });
                effects.events.push(Payload::QueuePaused(Paused {
                    reason: HoldReason::TurnFailed,
                    held: u64::try_from(self.queue.len()).unwrap_or(u64::MAX),
                }));
                return effects;
            }
            _ => {}
        }
        let next = self.drain_idle(now);
        effects.events.extend(next.events);
        effects.launch = next.launch;
        effects
    }

    pub fn resume(&mut self, now: u64, is_auto: bool) -> QueueEffects {
        if !is_auto {
            self.cancel_floor = None;
        }
        if self.paused.take().is_none() {
            return QueueEffects::default();
        }
        let mut effects = self.drain_idle(now);
        effects
            .events
            .insert(0, Payload::QueueResumed(QueueResumed { is_auto }));
        effects
    }

    /// Start the first queued turn that is neither held for editing nor behind a
    /// cancel fence. The queue stays idle while every row waits.
    pub fn drain_idle(&mut self, now: u64) -> QueueEffects {
        let mut effects = QueueEffects {
            events: self.expire_edits(now),
            launch: None,
        };
        if self.running.is_some() || self.draining || self.is_paused() {
            return effects;
        }
        // The first row no editor holds is the head. A fence behind it keeps
        // the whole queue waiting; an editor never reorders a cancellation.
        let Some(index) = self.queue.iter().position(|id| !self.edit_held(id, now)) else {
            return effects;
        };
        if self.queue.get(index).is_some_and(|id| self.fenced(id)) {
            return effects;
        }
        let Some(id) = self.queue.remove(index) else {
            return effects;
        };
        let Some(turn) = self.turns.get_mut(&id) else {
            return effects;
        };
        turn.deliver = None;
        turn.status = Status::Streaming;
        turn.started_at = Some(now);
        self.running = Some(id.clone());
        let drained = TurnDrained::new(id.as_str().into());
        effects.events.push(Payload::TurnQueuedDrained(drained));
        effects.launch = Some(id);
        effects
    }
}

#[cfg(test)]
mod staged_tests {
    use super::*;

    #[test]
    fn only_the_host_sets_a_message_author() {
        for field in [
            "author",
            "author_kind",
            "author_person_id",
            "author_session_id",
        ] {
            let forged = json!({"request":"run",(field):"forged"});
            assert!(validate_submission(forged.clone(), None).is_err());
            assert!(QueueEdit::parse(&forged).is_err());
        }
        let mut input = validate_submission(json!({"request":"run"}), None).unwrap();
        assert_eq!(input.author_person_id, None);
        input.author_person_id = Some("member".into());
        assert_eq!(
            serde_json::from_value::<Submission>(json!(input)).unwrap(),
            input
        );
    }
    #[test]
    fn moving_keeps_the_author_but_replacing_text_uses_the_editor() {
        let mut queue = SessionQueue::new("session".into());
        for id in ["run", "one", "two"] {
            queue
                .submit(Admission {
                    turn_id: id.into(),
                    now: 1,
                    pick: Default::default(),
                    previews: Default::default(),
                    input: Submission {
                        request: id.into(),
                        author_person_id: Some("first".into()),
                        ..Default::default()
                    },
                })
                .unwrap();
        }
        let editor = || QueueEdit {
            author_person_id: Some("editor".into()),
            ..Default::default()
        };
        queue
            .edit(
                "two",
                QueueEdit {
                    queue_position: Some(1),
                    ..editor()
                },
                2,
            )
            .unwrap();
        queue
            .edit(
                "one",
                QueueEdit {
                    request: Some("revised".into()),
                    ..editor()
                },
                3,
            )
            .unwrap();
        queue.send_now(4);
        let (sent, _) = queue.take_marked("run", 1, 5);
        assert_eq!(
            sent.iter()
                .map(|d| d.input.author_person_id.as_deref())
                .collect::<Vec<_>>(),
            [Some("first"), Some("editor")]
        );
        assert!(
            !serde_json::to_string(&sent[0].user_input())
                .unwrap()
                .contains("author_person_id")
        );
    }

    #[test]
    fn only_the_scheduler_marks_a_submission_as_automated() {
        let mut input =
            validate_submission(json!({"request":"run","automation":true}), None).unwrap();
        assert!(!input.automation);
        assert!(
            serde_json::to_value(&input)
                .unwrap()
                .get("automation")
                .is_none()
        );
        input.automation = true;
        let saved = serde_json::to_value(&input).unwrap();
        assert_eq!(serde_json::from_value::<Submission>(saved).unwrap(), input);
    }

    #[test]
    fn queue_errors_name_the_turn_and_its_status() {
        let envelope = |error: QueueError| error.api_error("t1").envelope();
        assert_eq!(
            envelope(QueueError::Missing),
            json!({"error":{"type":"turn-not-found","message":"unknown turn","turn_id":"t1"}})
        );
        let not_queued = envelope(QueueError::NotQueued(Status::Streaming));
        assert_eq!(
            not_queued["error"]
                .as_object()
                .unwrap()
                .keys()
                .collect::<Vec<_>>(),
            ["type", "message", "turn_id", "turn_status"]
        );
        assert_eq!(not_queued["error"]["turn_status"], "running");
        assert_eq!(
            envelope(QueueError::NotSteerable),
            json!({"error":{"type":"not-steerable",
                "message":"a slash or bang command runs only as its own turn",
                "turn_status":"queued","turn_id":"t1"}})
        );
        for (error, status, kind) in [
            (QueueError::NotOwner, 409, "not-owner"),
            (QueueError::NotSteerable, 409, "not-steerable"),
            (QueueError::InvalidEdit, 400, "invalid-request"),
        ] {
            let error = error.api_error("t1");
            assert_eq!(error.status, status);
            assert_eq!(error.envelope()["error"]["type"], kind);
            assert_eq!(error.envelope()["error"]["turn_id"], "t1");
        }
    }

    #[test]
    fn settled_turns_drop_inputs_and_evict_old_receipts_with_their_keys() {
        let mut queue = SessionQueue::new("session".into());
        for (now, id) in (0..=SETTLED_COUNT).map(|n| (n as u64, format!("turn-{n}"))) {
            queue
                .submit(Admission {
                    turn_id: id.clone(),
                    now,
                    pick: Default::default(),
                    previews: Default::default(),
                    input: Submission {
                        request: "A question".into(),
                        idempotency_key: Some(id.clone()),
                        ..Default::default()
                    },
                })
                .unwrap();
            queue.settle(&id, Landing::Completed, now, 1, vec![]);
            queue.keep_committed_receipts();
        }
        assert_eq!(queue.settled.turns.len(), SETTLED_COUNT);
        assert!(queue.get("turn-0").is_none());
        assert!(queue.by_submit_key("turn-0").is_none());
        assert!(
            queue
                .by_submit_key("turn-1")
                .unwrap()
                .input
                .request
                .is_empty()
        );

        let mut turn = queue.get("turn-1").unwrap().clone();
        turn.turn_id = "large".into();
        turn.presentation.idempotency_key = Some("large".into());
        turn.content = Some(vec![Block::Prose {
            id: "answer".into(),
            markdown: "x".repeat(SETTLED_BYTES),
        }]);
        queue.turns.insert("large".into(), turn);
        queue.keep_committed_receipts();
        assert!(queue.get("large").is_none());
        assert!(!queue.settled.keys.contains_key("large"));
    }

    #[test]
    fn staging_shares_settled_receipts() {
        let mut live = SessionQueue::new("session".into());
        let input = |n: u64| Admission {
            turn_id: format!("turn-{n}"),
            now: n,
            pick: Default::default(),
            previews: Default::default(),
            input: Submission {
                request: "A question".into(),
                idempotency_key: Some(format!("key-{n}")),
                ..Default::default()
            },
        };
        for n in 1..=3 {
            let mut staged = live.clone();
            assert_eq!(staged.settled.turns.len() as u64, n - 1);
            assert!(Arc::ptr_eq(&staged.settled, &live.settled));
            assert!(staged.turns.is_empty());
            let accepted = staged.submit(input(n)).unwrap();
            let id = accepted.turn.turn_id;
            staged.settle(&id, Landing::Completed, n, 1, vec![]);
            assert!(live.get(&id).is_none());
            live = staged;
            live.keep_committed_receipts();
        }
        let replay = live.submit(input(1)).unwrap();
        assert!(replay.is_replay);
        assert_eq!(replay.turn.status, Status::Completed);
        assert_eq!(
            live.delete("turn-1"),
            Err(QueueError::NotQueued(Status::Completed))
        );
    }
}
