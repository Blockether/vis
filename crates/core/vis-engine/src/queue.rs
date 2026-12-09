//! Turn admission and the session queue. Hosts own durable commits and launch.

use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, VecDeque},
    rc::Rc,
};
use vis_core::ApiError;

mod preview;
pub use preview::{attachment_previews, format_bytes, request_previews};

#[derive(Clone, Debug, PartialEq)]
pub struct Event {
    pub kind: &'static str,
    pub payload: Value,
}

impl Event {
    pub fn new(kind: &'static str, payload: Value) -> Self {
        Self { kind, payload }
    }
}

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

/// The host checks archive status and resolves uploads and comments before admission.
/// Pass resolved comment text here; the host clears the drafts after acceptance.
pub fn validate_submission(
    mut body: Value,
    comments: Option<&str>,
) -> Result<Submission, AdmissionError> {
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
    serde_json::from_value(body).map_err(|_| invalid("invalid request"))
}

pub(crate) use vis_core::prompt::{blank, whitespace};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Deliver {
    #[default]
    TurnEnd,
    NextIteration,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Status {
    Streaming,
    Queued,
    Completed,
    Failed,
    Cancelled,
    Suspended,
    Sent,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Turn {
    pub turn_id: String,
    pub session_id: String,
    pub status: Status,
    pub request_kind: String,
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
    #[serde(skip_serializing_if = "Option::is_none")]
    pub content: Option<Vec<Value>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub deliver: Option<Deliver>,
    #[serde(flatten)]
    pub presentation: Presentation,
    #[serde(skip)]
    pub input: Submission,
    #[serde(skip)]
    epoch: u64,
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
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachment_previews: Vec<Value>,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Previews {
    pub request: Option<String>,
    pub attachments: Vec<Value>,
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
    pub events: Vec<Event>,
    /// Launch after committing this transition. The queue holds the running slot.
    pub launch: Option<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum HoldReason {
    TurnFailed,
    TurnInterrupted,
}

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
        Self {
            reason: if value.get("reason").and_then(Value::as_str) == Some("turn_interrupted") {
                HoldReason::TurnInterrupted
            } else {
                HoldReason::TurnFailed
            },
            generation: number("gen").unwrap_or(1),
            at: number("at").unwrap_or_default(),
        }
    }
    /// The marker to store.
    pub fn store(&self) -> Value {
        json!({"reason":self.reason,"gen":self.generation,"at":self.at})
    }
    /// The wire marker, with the number of held turns.
    pub fn marker(&self, held: usize) -> Value {
        json!({"reason":self.reason,"held":held,"gen":self.generation,"at":self.at})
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
    settled: Rc<Settled>,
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

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueEdit {
    pub request: Option<(String, Previews)>,
    pub deliver: Option<Deliver>,
    pub queue_position: Option<usize>,
}

impl QueueEdit {
    /// Parse the queue body before resolving any new preview data.
    pub fn parse(body: &Value) -> Result<Self, AdmissionError> {
        if !["request", "deliver", "queue_position"]
            .iter()
            .any(|k| body.get(k).is_some())
        {
            return Err(invalid("request, deliver or queue_position is required"));
        }
        let queue_position = body
            .get("queue_position")
            .map(|v| {
                v.as_u64()
                    .filter(|n| *n > 0)
                    .map(|n| usize::try_from(n).unwrap_or(usize::MAX))
                    .ok_or_else(|| invalid("queue_position must be a positive integer"))
            })
            .transpose()?;
        let request = body
            .get("request")
            .map(|v| {
                v.as_str()
                    .filter(|s| !blank(s))
                    .map(|s| (s.into(), Previews::default()))
                    .ok_or_else(|| invalid("request must be a non-blank string"))
            })
            .transpose()?;
        let deliver = body
            .get("deliver")
            .map(|v| match v.as_str() {
                Some("turn_end") => Ok(Deliver::TurnEnd),
                Some("next_iteration") => Ok(Deliver::NextIteration),
                _ => Err(invalid("deliver must be turn_end or next_iteration")),
            })
            .transpose()?;
        Ok(Self {
            request,
            deliver,
            queue_position,
        })
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum QueueError {
    Missing,
    NotQueued(Status),
    NotSteerable,
    NotOwner,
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
            Self::InvalidEdit => ApiError::new(400, "invalid-request", "invalid queued turn edit"),
        }
        .extra("turn_id", tid)
    }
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

#[derive(Clone, Debug, Default, PartialEq)]
pub struct SendNow {
    pub marked: Vec<String>,
    pub skipped: Vec<(String, &'static str)>,
    pub events: Vec<Event>,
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
    pub events: Vec<Event>,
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
        let mut payload = presentation_json(&turn.presentation);
        payload["turn_id"] = json!(id);
        payload["deliver"] = json!(Deliver::TurnEnd);
        effects.events.push(Event::new("turn.queued", payload));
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
        let settled = Rc::make_mut(&mut self.settled);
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

    /// Admit a host-owned Council request. HTTP user submissions cannot set its source.
    pub fn submit_council(
        &mut self,
        admission: Admission,
        entry: i64,
    ) -> Result<Accepted, AdmissionError> {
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
        let turn = Turn {
            turn_id: turn_id.clone(),
            session_id: self.session_id.clone(),
            status: if queued {
                Status::Queued
            } else {
                Status::Streaming
            },
            request_kind: if council_entry_id.is_some() {
                "council"
            } else {
                "user"
            }
            .into(),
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
            deliver: queued.then_some(Deliver::TurnEnd),
            epoch: self.epoch,
            presentation: Presentation {
                request: input.request.clone(),
                idempotency_key: input.idempotency_key.clone(),
                display_request: input.display_request.clone().filter(|s| !blank(s)),
                request_preview: previews.request,
                attachment_previews: previews.attachments,
            },
            input,
        };
        if let Some(key) = &turn.presentation.idempotency_key {
            self.keys.insert(key.clone(), turn_id.clone());
        }
        let mut effects = QueueEffects::default();
        if queued {
            self.queue.push_back(turn_id.clone());
            let mut payload = presentation_json(&turn.presentation);
            payload["turn_id"] = json!(turn_id);
            payload["deliver"] = json!(Deliver::TurnEnd);
            effects.events.push(Event::new("turn.queued", payload));
        } else {
            if self.paused.take().is_some() {
                effects
                    .events
                    .push(Event::new("queue.resumed", json!({"is_auto": true})));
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

    pub fn edit(&mut self, id: &str, edit: QueueEdit) -> Result<Vec<Event>, QueueError> {
        if edit.queue_position == Some(0)
            || edit.request.as_ref().is_some_and(|(s, _)| blank(s))
            || (edit.request.is_none() && edit.deliver.is_none() && edit.queue_position.is_none())
        {
            return Err(QueueError::InvalidEdit);
        }
        let turn = self.queued_turn_mut(id)?;
        let text = edit
            .request
            .as_ref()
            .map_or(&turn.presentation.request, |(s, _)| s);
        let deliver = edit.deliver.or(turn.deliver).unwrap_or_default();
        if deliver == Deliver::NextIteration && command_request(text) {
            return Err(QueueError::NotSteerable);
        }
        let mut events = Vec::new();
        if edit.request.is_some() || edit.deliver.is_some() {
            turn.deliver = Some(deliver);
            if let Some((request, previews)) = edit.request {
                turn.input.request = request.clone();
                turn.input.display_request = None;
                turn.presentation.request = request;
                turn.presentation.display_request = None;
                turn.presentation.request_preview = previews.request;
                turn.presentation.attachment_previews = previews.attachments;
            }
            events.push(updated(turn));
        }
        if let Some(position) = edit.queue_position
            && let Some(from) = self.queue.iter().position(|v| v == id)
        {
            let to = (position - 1).min(self.queue.len() - 1);
            if from != to
                && let Some(moved) = self.queue.remove(from)
            {
                self.queue.insert(to, moved);
                events.push(Event::new(
                    "turn.queued.moved",
                    json!({"turn_id": id, "queue": self.queue}),
                ));
            }
        }
        Ok(events)
    }

    pub fn send_now(&mut self) -> SendNow {
        let mut result = SendNow::default();
        for id in &self.queue {
            let Some(turn) = self.turns.get_mut(id) else {
                continue;
            };
            if command_request(&turn.input.request) {
                result.skipped.push((id.clone(), "not_steerable"));
            } else if self.cancel_floor.is_some_and(|floor| turn.epoch < floor) {
                result.skipped.push((id.clone(), "held_by_cancel"));
            } else {
                result.marked.push(id.clone());
                if turn.deliver != Some(Deliver::NextIteration) {
                    turn.deliver = Some(Deliver::NextIteration);
                    result.events.push(updated(turn));
                }
            }
        }
        result
    }

    pub fn take_marked(
        &mut self,
        into: &str,
        iteration: u64,
        now: u64,
    ) -> (Vec<Delivery>, Vec<Event>) {
        let (mut deliveries, mut events) = (Vec::new(), Vec::new());
        if self.running() != Some(into) || iteration == 0 {
            return (deliveries, events);
        }
        self.queue.retain(|id| {
            let Some(turn) = self.turns.get_mut(id) else {
                return true;
            };
            if turn.deliver != Some(Deliver::NextIteration)
                || self.cancel_floor.is_some_and(|floor| turn.epoch < floor)
            {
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
            events.push(Event::new(
                "turn.queued.sent",
                json!({"turn_id": id, "into_turn_id": into, "iteration": iteration}),
            ));
            false
        });
        if !deliveries.is_empty() {
            let messages: Vec<_> = deliveries
                .iter()
                .map(|d| {
                    let mut m =
                        json!({"queued_turn_id": d.turn_id, "request": d.presentation.request});
                    if let Some(s) = &d.presentation.display_request {
                        m["display_request"] = json!(s);
                    }
                    if !d.presentation.attachment_previews.is_empty() {
                        m["attachment_previews"] = json!(d.presentation.attachment_previews);
                    }
                    m
                })
                .collect();
            events.push(Event::new(
                "turn.input",
                json!({"turn_id": into,"iteration": iteration,"messages": messages}),
            ));
        }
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

    pub fn delete(&mut self, id: &str) -> Result<Event, QueueError> {
        self.queued_turn_mut(id)?;
        self.remove_row(id);
        Ok(Event::new("turn.queued.deleted", json!({"turn_id": id})))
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
    ) -> Result<Vec<Event>, QueueError> {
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

    fn drop_before_floor(&mut self) -> Vec<Event> {
        let Some(floor) = self.cancel_floor else {
            return Vec::new();
        };
        let stale: Vec<_> = self
            .queue
            .iter()
            .filter(|id| self.turns.get(*id).is_some_and(|turn| turn.epoch < floor))
            .cloned()
            .collect();
        stale.into_iter().filter_map(|id| self.remove_row(&id)).map(|t| {
            let mut payload = json!({"turn_id": t.turn_id, "request": t.presentation.request, "reason": "cancelled"});
            if !t.presentation.attachment_previews.is_empty() { payload["attachments"] = json!(t.presentation.attachment_previews); }
            Event::new("turn.queued.deleted", payload)
        }).collect()
    }

    /// `id` must name the active turn; a late completion has no effect.
    pub fn settle(
        &mut self,
        id: &str,
        landing: Landing,
        now: u64,
        count: u64,
        content: Vec<Value>,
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
            Landing::UserCancelled | Landing::Shutdown => Status::Cancelled,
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
                effects.events.push(Event::new(
                    "queue.paused",
                    json!({"reason":"turn_failed","held":self.queue.len()}),
                ));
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
            .insert(0, Event::new("queue.resumed", json!({"is_auto":is_auto})));
        effects
    }

    pub fn drain_idle(&mut self, now: u64) -> QueueEffects {
        let mut effects = QueueEffects::default();
        if self.running.is_some() || self.draining || self.is_paused() {
            return effects;
        }
        let Some(head) = self.queue.front() else {
            return effects;
        };
        if self
            .cancel_floor
            .is_some_and(|floor| self.turns.get(head).is_some_and(|turn| turn.epoch < floor))
        {
            return effects;
        }
        let Some(id) = self.queue.pop_front() else {
            return effects;
        };
        let Some(turn) = self.turns.get_mut(&id) else {
            return effects;
        };
        turn.deliver = None;
        turn.status = Status::Streaming;
        turn.started_at = Some(now);
        self.running = Some(id.clone());
        effects
            .events
            .push(Event::new("turn.queued.drained", json!({"turn_id": id})));
        effects.launch = Some(id);
        effects
    }
}

#[expect(
    clippy::expect_used,
    reason = "Presentation has only string map keys, so it always serializes"
)]
fn presentation_json(presentation: &Presentation) -> Value {
    serde_json::to_value(presentation).expect("presentation is JSON")
}

fn updated(turn: &Turn) -> Event {
    let mut payload =
        json!({"turn_id":turn.turn_id, "request":turn.presentation.request,"deliver":turn.deliver});
    if let Some(preview) = &turn.presentation.request_preview {
        payload["request_preview"] = json!(preview);
    }
    if !turn.presentation.attachment_previews.is_empty() {
        payload["attachment_previews"] = json!(turn.presentation.attachment_previews);
    }
    Event::new("turn.queued.updated", payload)
}

#[cfg(test)]
mod staged_tests {
    use super::*;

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
        turn.content = Some(vec![json!("x".repeat(SETTLED_BYTES))]);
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
            assert!(Rc::ptr_eq(&staged.settled, &live.settled));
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
