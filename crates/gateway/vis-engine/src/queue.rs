//! Turn admission and the session queue. Hosts own durable commits and launch.

use serde::{Deserialize, Serialize};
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
    nullable::Nullable,
    steps::StepUserInput,
    turns::{
        AttachmentPreview, QueueHold, QueuePauseReason, QueueSendNow, RequestKind, TurnCancel,
        TurnCancelStatus, TurnEditAction, TurnEditHold, TurnRole, TurnSkipReason, TurnSkipped,
    },
};
use vis_gateway_core::{
    ApiError,
    turns::{Previews, QueueEdit, Submission},
};

pub(crate) mod preview;
pub use preview::{attachment_previews, format_bytes, request_previews};

fn invalid(message: &'static str) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

pub(crate) use vis_gateway_core::prompt::{blank, command_request, trim_command_start, whitespace};

pub use vis_contract::turns::{TurnDelivery as Deliver, TurnStatus as Status};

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
    pub fn wire(&self) -> vis_contract::turns::Turn {
        let shown = &self.presentation;
        vis_contract::turns::Turn {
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
            ..vis_contract::turns::Turn::new(
                self.turn_id.as_str().into(),
                self.session_id.as_str().into(),
                self.status,
                self.request_kind,
                self.created_at,
            )
        }
    }

    /// Provenance controls isolation even when a restored proof has no authority.
    fn is_shared(&self) -> bool {
        self.input.sharing.is_some()
    }

    fn ready_for_iteration(&self, cancel_floor: Option<u64>, now: u64) -> bool {
        !self.is_shared()
            && self.deliver == Some(Deliver::NextIteration)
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

/// The caller supplies a unique ID and the current time.
#[derive(Clone, Debug, PartialEq)]
pub struct Admission {
    pub turn_id: String,
    pub now: u64,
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

#[derive(Debug, Default, Clone, PartialEq)]
struct Settled {
    order: VecDeque<(String, usize)>,
    bytes: usize,
    turns: BTreeMap<String, Turn>,
    keys: BTreeMap<String, String>,
}

const SETTLED_COUNT: usize = 16;
const SETTLED_BYTES: usize = 1024 * 1024;

#[derive(Clone, Debug, Default, PartialEq)]
pub struct SessionQueue {
    settled: Arc<Settled>,
    session_id: String,
    turns: BTreeMap<String, Turn>,
    queue: VecDeque<String>,
    keys: BTreeMap<String, String>,
    running: Option<String>,
    draining: bool,
    paused: Option<QueueHold>,
    epoch: u64,
    cancel_floor: Option<u64>,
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
        || (matches!(
            edit.action,
            Some(TurnEditAction::Hold | TurnEditAction::Cancel)
        ) && edit.token.is_none())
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
    SharedTurn,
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
                .detail(|error| error.turn_status = Some(status)),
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
            .detail(|error| error.turn_status = Some(Status::Queued)),
            Self::SharedTurn => {
                ApiError::new(409, "not-editable", "a shared turn cannot be edited")
                    .detail(|error| error.turn_status = Some(Status::Queued))
            }
            // The turn stays queued and the other client keeps the row.
            Self::EditHeld => ApiError::new(
                409,
                "edit-held",
                "another client is editing this queued turn",
            )
            .detail(|error| error.turn_status = Some(Status::Queued)),
            // The editor stayed open past its hold and the row moved on.
            Self::EditExpired => ApiError::new(
                409,
                "edit-expired",
                "the edit hold on this queued turn ran out",
            )
            .detail(|error| error.turn_status = Some(Status::Queued)),
            Self::InvalidEdit => ApiError::new(400, "invalid-request", "invalid queued turn edit"),
        }
        .detail(|error| error.turn_id = Some(tid.into()))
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

#[derive(Clone, Debug, PartialEq)]
pub struct SendNow {
    pub answer: QueueSendNow,
    pub events: Vec<Payload>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Cancellation {
    pub http_status: u16,
    pub response: TurnCancel,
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
    pub fn restore(&mut self, turns: Vec<Turn>, paused: Option<QueueHold>) {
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
            if turn.is_shared() {
                turn.deliver = Some(Deliver::TurnEnd);
                turn.presentation.edit = None;
            }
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
        let runs_alone = self
            .get(&id)
            .is_some_and(|turn| turn.is_shared() || command_request(&turn.input.request));
        let has_joined = self
            .queued()
            .any(|turn| !turn.is_shared() && turn.deliver == Some(Deliver::NextIteration));
        let deliver = if has_joined && !runs_alone {
            Deliver::NextTurn
        } else {
            Deliver::TurnEnd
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
        // Rows that joined this start wait for its first step. Keep them with it.
        turn.deliver = Some(deliver);
        effects.events.push(turn.queued(deliver));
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
            let bytes = vis_codec::wire::json_len(&turn);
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

    fn running_shared(&self) -> bool {
        self.running()
            .and_then(|id| self.turns.get(id))
            .is_some_and(Turn::is_shared)
    }
    pub fn queued(&self) -> impl Iterator<Item = &Turn> {
        self.queue.iter().filter_map(|id| self.turns.get(id))
    }

    /// Staged receipts for shared turns removed without claiming a run.
    pub fn removed_shared(&self) -> impl Iterator<Item = &Turn> {
        self.turns.values().filter(|turn| {
            turn.is_shared() && turn.status == Status::Cancelled && turn.started_at.is_none()
        })
    }
    pub fn is_paused(&self) -> bool {
        self.paused.is_some()
    }
    pub fn hold(&self) -> Option<QueueHold> {
        self.paused
    }
    pub fn set_draining(&mut self, draining: bool) {
        self.draining = draining;
    }

    /// Commit queue state and its receipt together before exposing the new turn.
    /// During drain, use a copy and discard it if the durable write fails.
    pub fn submit(&mut self, admission: Admission) -> Result<Accepted, ApiError> {
        self.submit_with_source(admission, None)
    }

    pub fn council_target(&self) -> CouncilTarget<'_> {
        let is_cancelling = |id| {
            let turn = self.turns.get(id);
            turn.is_some_and(|turn| turn.cancelling_at.is_some())
        };
        match self.running() {
            Some(_) if self.running_shared() => CouncilTarget::Wait,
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
    ) -> Result<Accepted, ApiError> {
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
    ) -> Result<Accepted, ApiError> {
        let Admission {
            turn_id,
            now,
            input,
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
        let shared = input.sharing.is_some();
        let queued = self.running.is_some() || self.draining || (shared && self.is_paused());
        let deliver = if self.running.is_some()
            && !self.running_shared()
            && !shared
            && input.live_voice()
            && !command_request(&input.request)
        {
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
        let hold = (edit.action == Some(TurnEditAction::Hold)).then(|| EditHold {
            token: edit.token.clone().unwrap_or_default(),
            expires_at: now.saturating_add(EDIT_HOLD_MS),
        });
        let release = matches!(
            edit.action,
            Some(TurnEditAction::Cancel | TurnEditAction::Save)
        );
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
        action: Option<TurnEditAction>,
        token: Option<&str>,
        request: Option<&str>,
        deliver: Option<Deliver>,
        now: u64,
    ) -> Result<(), QueueError> {
        let turn = self.queued_turn_mut(id)?;
        if turn.is_shared() {
            return Err(QueueError::SharedTurn);
        }
        let live = turn
            .presentation
            .edit
            .as_ref()
            .filter(|hold| hold.expires_at > now)
            .map(|hold| hold.token.clone());
        if live.as_deref().is_some_and(|held| Some(held) != token) {
            return Err(QueueError::EditHeld);
        }
        if action == Some(TurnEditAction::Save) && token.is_some() && live.is_none() {
            turn.presentation.edit = None;
            return Err(QueueError::EditExpired);
        }
        let text = request.unwrap_or(&turn.presentation.request);
        let deliver = deliver.or(turn.deliver).unwrap_or_default();
        if deliver != Deliver::TurnEnd && command_request(text) {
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

    /// Mark queued turns for the next iteration, except standalone turns, the
    /// turns a cancel fenced off and rows held for editing. A shared run takes no input.
    pub fn send_now(&mut self, now: u64) -> SendNow {
        let mut answer = QueueSendNow {
            marked: Vec::new(),
            skipped: Vec::new(),
        };
        let mut events = Vec::new();
        let running_shared = self.running_shared();
        for id in &self.queue {
            let Some(turn) = self.turns.get_mut(id) else {
                continue;
            };
            let reason =
                if running_shared || turn.is_shared() || command_request(&turn.input.request) {
                    Some(TurnSkipReason::NotSteerable)
                } else if self.cancel_floor.is_some_and(|floor| turn.epoch < floor) {
                    Some(TurnSkipReason::HeldByCancel)
                } else if turn.edit_held(now) {
                    Some(TurnSkipReason::HeldByEdit)
                } else {
                    None
                };
            if let Some(reason) = reason {
                answer.skipped.push(TurnSkipped {
                    turn_id: id.clone().into(),
                    reason,
                });
            } else {
                answer.marked.push(id.clone());
                if turn.deliver != Some(Deliver::NextIteration) {
                    turn.deliver = Some(Deliver::NextIteration);
                    events.push(turn.edited());
                }
            }
        }
        SendNow { answer, events }
    }

    /// Check the same delivery rules as `take_marked` without consuming input.
    pub fn has_marked(&self, into: &str, now: u64) -> bool {
        self.running() == Some(into)
            && !self.running_shared()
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
        if self.running() != Some(into) || self.running_shared() || iteration == 0 {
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

    fn remove_row(&mut self, id: &str, fenced: bool) -> Option<Payload> {
        self.queue.retain(|v| v != id);
        let mut turn = self.turns.remove(id)?;
        let mut gone = TurnDeleted::new(id.into());
        if fenced {
            gone.attachments = turn.presentation.previews();
            gone.request = Some(turn.presentation.request.clone());
            gone.reason = Some("cancelled".to_owned());
        }
        if let Some(key) = &turn.presentation.idempotency_key {
            if turn.is_shared() {
                // Keep the submit key and provenance until the receipt is durable.
                turn.status = Status::Cancelled;
                turn.deliver = None;
                self.turns.insert(id.to_owned(), turn);
            } else {
                self.keys.remove(key);
            }
        }
        Some(Payload::TurnQueuedDeleted(gone))
    }

    pub fn delete(&mut self, id: &str) -> Result<Payload, QueueError> {
        self.queued_turn_mut(id)?;
        self.remove_row(id, false).ok_or(QueueError::Missing)
    }

    /// Mark a stop and decide the result for POST /turns/:tid/cancel.
    /// A caller must first check the session's role (a child stops with its leader).
    pub fn cancel_turn(&mut self, id: &str, now: u64) -> Result<Cancellation, QueueError> {
        let mut cancellation = self.cancel_exact(id, now)?;
        if cancellation.turn_to_signal.is_some() {
            cancellation.events = self.interrupt(id, None)?;
        }
        Ok(cancellation)
    }

    /// Stop only the named running turn without fencing queued work.
    pub fn cancel_exact(&mut self, id: &str, now: u64) -> Result<Cancellation, QueueError> {
        let turn = self.get(id).ok_or(QueueError::Missing)?;
        if self.running() != Some(id) {
            return Ok(Cancellation {
                http_status: 200,
                response: TurnCancel::not_running(id.into(), turn.status),
                turn_to_signal: None,
                events: Vec::new(),
            });
        }
        if let Some(turn) = self.turns.get_mut(id) {
            turn.cancelling_at.get_or_insert(now);
        }
        Ok(Cancellation {
            http_status: 202,
            response: TurnCancel::of(TurnCancelStatus::Cancelling, Some(id.into())),
            turn_to_signal: Some(id.into()),
            events: Vec::new(),
        })
    }

    /// Mark a stop for the running turn. An `owner` stops only the turn that its submit key
    /// started.
    pub fn cancel_current(
        &mut self,
        owner: Option<&str>,
        now: u64,
    ) -> Result<Cancellation, QueueError> {
        let Some(id) = self.running().map(str::to_owned) else {
            return Ok(Cancellation {
                http_status: 200,
                response: TurnCancel::no_running_turn(),
                turn_to_signal: None,
                events: Vec::new(),
            });
        };
        let key = self
            .turns
            .get(&id)
            .and_then(|turn| turn.presentation.idempotency_key.as_deref());
        if owner.is_some() && owner != key {
            return Err(QueueError::NotOwner);
        }
        self.cancel_turn(&id, now)
    }

    /// Advance the user-stop fence once for an ordinary running turn.
    /// Stop a shared turn without fencing its unrelated queued work.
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
        if self.running_shared() || self.fenced(id) {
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
        stale
            .into_iter()
            .filter_map(|id| self.remove_row(&id, true))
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
        let shared = turn.is_shared();
        match landing {
            Landing::Shutdown => return effects,
            Landing::UserCancelled if !shared && self.fenced(id) => {
                effects.events.extend(self.drop_before_floor());
            }
            Landing::Failed if !shared && !self.queue.is_empty() => {
                self.paused = Some(QueueHold {
                    reason: QueuePauseReason::TurnFailed,
                    generation: self
                        .paused
                        .map_or(0, |hold| hold.generation)
                        .saturating_add(1),
                    at: now,
                });
                effects.events.push(Payload::QueuePaused(Paused {
                    reason: QueuePauseReason::TurnFailed,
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
        // The messages for one next turn go before the ones that wait for their own turn.
        let has_group = self.queued().any(|turn| {
            !turn.is_shared() && turn.deliver == Some(Deliver::NextTurn) && !turn.edit_held(now)
        });
        let index = self
            .queue
            .iter()
            .position(|id| has_group && !self.fenced(id) && self.joins_start(id, now))
            .unwrap_or(index);
        let Some(id) = self.queue.remove(index) else {
            return effects;
        };
        let is_group = self.joins_start(&id, now);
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
        if is_group {
            effects.events.extend(self.gather_next_turn(now));
        }
        effects
    }

    /// True when the queued turn `id` starts in one turn with the other marked rows.
    fn joins_start(&self, id: &str, now: u64) -> bool {
        self.turns.get(id).is_some_and(|turn| {
            !turn.is_shared()
                && !turn.edit_held(now)
                && turn.deliver.is_some_and(|mode| mode != Deliver::TurnEnd)
        })
    }

    /// Send the other `next_turn` rows into the first step of the turn that starts now.
    fn gather_next_turn(&mut self, now: u64) -> Vec<Payload> {
        let mut events = Vec::new();
        for id in &self.queue {
            let Some(turn) = self.turns.get_mut(id) else {
                continue;
            };
            if !turn.is_shared() && turn.deliver == Some(Deliver::NextTurn) && !turn.edit_held(now)
            {
                turn.deliver = Some(Deliver::NextIteration);
                events.push(turn.edited());
            }
        }
        events
    }
}

#[cfg(test)]
mod staged_tests {
    use super::*;
    use serde_json::json;

    fn admission(id: &str) -> Admission {
        Admission {
            turn_id: id.into(),
            now: 1,
            previews: Default::default(),
            input: Submission::spoken(id.into(), id.into()),
        }
    }

    fn restored_sharing() -> vis_gateway_core::turns::Sharing {
        serde_json::from_str(r#"{"space":"space","message":1}"#).unwrap()
    }

    // Simulate a live proof without exposing a production route for issuing one.
    struct TestApproval;
    impl vis_gateway_core::turns::Handoff for TestApproval {
        fn guarded(&self, _: &mut dyn FnMut()) {
            panic!("the queue cannot check sharing authority");
        }

        fn publish(
            &self,
            _: String,
            _: Vec<vis_gateway_core::turns::CopyFile>,
        ) -> vis_codec::future::BoxFuture<'_, ()> {
            panic!("the queue cannot publish a shared result");
        }
    }

    fn shared_admission(id: &str) -> Admission {
        let mut admission = admission(id);
        admission.input.sharing = Some(vis_gateway_core::turns::Sharing::new(
            "space".into(),
            1,
            Arc::new(TestApproval),
        ));
        admission
    }

    #[test]
    fn removed_shared_turn_replays_as_cancelled() {
        for cancel_owner in [false, true] {
            let mut queue = SessionQueue::new("session".into());
            queue.submit(admission("owner")).unwrap();
            queue.submit(shared_admission("shared")).unwrap();
            queue.submit(admission("ordinary")).unwrap();
            if cancel_owner {
                queue.cancel_turn("owner", 2).unwrap();
            } else {
                queue.delete("shared").unwrap();
                queue.delete("ordinary").unwrap();
            }
            queue.keep_committed_receipts();
            let mut retry = shared_admission("shared");
            retry.turn_id = "new-turn".into();
            let replay = queue.submit(retry).unwrap();
            assert!(replay.is_replay);
            assert_eq!(replay.turn.turn_id, "shared");
            assert_eq!(replay.turn.status, Status::Cancelled);
            assert!(queue.by_submit_key("ordinary").is_none());
            assert_eq!(queue.queued().count(), 0);
        }
    }

    #[test]
    fn queued_shared_input_cannot_be_edited_and_starts_alone() {
        let mut queue = SessionQueue::new("session".into());
        queue.submit(admission("ordinary")).unwrap();
        let shared = queue.submit(shared_admission("shared")).unwrap().turn;
        assert_eq!(shared.deliver, Some(Deliver::TurnEnd));
        for edit in [
            QueueEdit {
                request: Some("replace".into()),
                ..Default::default()
            },
            QueueEdit {
                deliver: Some(Deliver::NextTurn),
                ..Default::default()
            },
            QueueEdit {
                deliver: Some(Deliver::NextIteration),
                ..Default::default()
            },
            QueueEdit {
                queue_position: Some(1),
                ..Default::default()
            },
            QueueEdit {
                action: Some(TurnEditAction::Hold),
                token: Some("edit".into()),
                ..Default::default()
            },
        ] {
            assert_eq!(queue.edit("shared", edit, 2), Err(QueueError::SharedTurn));
        }
        assert_eq!(queue.get("shared"), Some(&shared));
        assert!(queue.send_now(2).answer.marked.is_empty());
        // Even a row marked before isolation took effect cannot join an iteration.
        queue.turns.get_mut("shared").unwrap().deliver = Some(Deliver::NextIteration);
        assert!(!queue.has_marked("ordinary", 2));
        assert!(queue.take_marked("ordinary", 1, 2).0.is_empty());
        queue.submit(admission("group")).unwrap();
        queue.turns.get_mut("group").unwrap().deliver = Some(Deliver::NextTurn);
        queue.turns.get_mut("shared").unwrap().deliver = Some(Deliver::NextTurn);
        assert_eq!(
            queue
                .settle("ordinary", Landing::Completed, 3, 1, vec![])
                .launch
                .as_deref(),
            Some("group")
        );
        assert!(!queue.has_marked("group", 3));
        assert!(queue.take_marked("group", 1, 3).0.is_empty());
        assert_eq!(
            queue
                .settle("group", Landing::Completed, 4, 1, vec![])
                .launch
                .as_deref(),
            Some("shared")
        );
    }

    #[test]
    fn shared_run_cannot_take_ordinary_steering_or_a_council_wake() {
        let mut queue = SessionQueue::new("session".into());
        let mut effects = queue.submit(shared_admission("shared")).unwrap().effects;
        let ordinary = queue.submit(admission("ordinary")).unwrap().turn;
        assert_eq!(ordinary.deliver, Some(Deliver::TurnEnd));
        assert_eq!(queue.council_target(), CouncilTarget::Wait);
        assert!(queue.send_now(2).answer.marked.is_empty());
        queue.turns.get_mut("ordinary").unwrap().deliver = Some(Deliver::NextIteration);
        assert!(!queue.has_marked("shared", 2));
        assert!(queue.take_marked("shared", 1, 2).0.is_empty());
        // A reservation that loses its launch slot must not be requeued as a group.
        queue.defer_launch(2, &mut effects);
        assert_eq!(queue.get("shared").unwrap().deliver, Some(Deliver::TurnEnd));
        queue.set_draining(false);
        assert_eq!(queue.drain_idle(2).launch.as_deref(), Some("shared"));
        assert!(!queue.has_marked("shared", 2));
        assert_eq!(
            queue
                .settle("shared", Landing::Completed, 3, 1, vec![])
                .launch
                .as_deref(),
            Some("ordinary")
        );
        assert_eq!(queue.council_target(), CouncilTarget::Bind("ordinary"));
    }

    #[test]
    fn shared_failure_leaves_owner_work_running() {
        let mut queue = SessionQueue::new("session".into());
        queue.submit(shared_admission("shared")).unwrap();
        queue.submit(admission("owner")).unwrap();
        let effects = queue.settle("shared", Landing::Failed, 2, 1, vec![]);
        assert_eq!(queue.get("shared").unwrap().status, Status::Failed);
        assert!(!queue.is_paused());
        assert_eq!(effects.launch.as_deref(), Some("owner"));
        assert!(
            !effects
                .events
                .iter()
                .any(|e| matches!(e, Payload::QueuePaused(_)))
        );
    }

    #[test]
    fn cancelling_shared_work_does_not_cancel_owner_work() {
        let mut queue = SessionQueue::new("session".into());
        queue.submit(shared_admission("shared")).unwrap();
        queue.submit(admission("owner")).unwrap();
        let cancel = queue.cancel_turn("shared", 2).unwrap();
        assert_eq!(cancel.turn_to_signal.as_deref(), Some("shared"));
        assert!(cancel.events.is_empty());
        let effects = queue.settle("shared", Landing::UserCancelled, 3, 0, vec![]);
        assert_eq!(queue.get("shared").unwrap().status, Status::Cancelled);
        assert_eq!(effects.launch.as_deref(), Some("owner"));
    }

    #[test]
    fn cancel_exact_preserves_unrelated_work_after_a_private_turn_settles() {
        let mut queue = SessionQueue::new("session".into());
        queue.submit(admission("private")).unwrap();
        queue.submit(admission("before")).unwrap();
        let original = queue.clone();
        let queued = queue.cancel_exact("before", 2).unwrap();
        assert_eq!(queued.http_status, 200);
        assert!(queued.turn_to_signal.is_none());
        assert!(queued.events.is_empty());
        assert_eq!(queue.cancel_exact("missing", 2), Err(QueueError::Missing));
        assert_eq!(queue, original);

        let cancel = queue.cancel_exact("private", 3).unwrap();
        assert_eq!(cancel.http_status, 202);
        assert_eq!(cancel.turn_to_signal.as_deref(), Some("private"));
        assert!(cancel.events.is_empty());
        assert_eq!(queue.cancel_floor, original.cancel_floor);
        assert_eq!(queue.get("before"), original.get("before"));
        assert_eq!(queue.council_target(), CouncilTarget::Cancelling("private"));
        queue.submit(admission("after")).unwrap();

        let settled = queue.settle("private", Landing::UserCancelled, 4, 0, vec![]);
        assert_eq!(queue.get("private").unwrap().status, Status::Cancelled);
        assert_eq!(settled.launch.as_deref(), Some("before"));
        assert_eq!(queue.get("after").unwrap().status, Status::Queued);
        let committed = queue.clone();
        let late = queue.cancel_exact("private", 5).unwrap();
        assert_eq!(late.http_status, 200);
        assert!(late.turn_to_signal.is_none());
        assert!(late.events.is_empty());
        assert_eq!(queue, committed);
    }

    #[test]
    fn shared_admission_does_not_resume_a_paused_owner_queue() {
        let mut queue = SessionQueue::new("session".into());
        queue.submit(admission("run")).unwrap();
        queue.submit(admission("owner")).unwrap();
        queue.settle("run", Landing::Failed, 2, 1, vec![]);
        let hold = queue.hold().unwrap();
        let accepted = queue.submit(shared_admission("shared")).unwrap();
        assert_eq!(queue.hold(), Some(hold));
        assert_eq!(accepted.turn.status, Status::Queued);
        assert_eq!(accepted.effects.launch, None);
        assert_eq!(queue.resume(3, false).launch.as_deref(), Some("owner"));
    }

    #[test]
    fn restored_shared_rows_stay_isolated_for_the_host_to_settle() {
        let mut queue = SessionQueue::new("session".into());
        let mut running = queue.submit(shared_admission("running")).unwrap().turn;
        let mut queued = queue.submit(shared_admission("queued")).unwrap().turn;
        let mut owner = queue.submit(admission("owner")).unwrap().turn;
        running.input.sharing = Some(restored_sharing());
        queued.input.sharing = Some(restored_sharing());
        queued.deliver = Some(Deliver::NextTurn);
        queued.presentation.edit = Some(EditHold {
            token: "old".into(),
            expires_at: 20,
        });
        owner.deliver = Some(Deliver::NextIteration);
        let mut restored = SessionQueue::new("session".into());
        restored.restore(vec![queued, owner], None);
        assert!(restored.restore_running(running));
        assert_eq!(restored.council_target(), CouncilTarget::Wait);
        let row = restored.get("queued").unwrap();
        assert_eq!(row.deliver, Some(Deliver::TurnEnd));
        assert!(row.presentation.edit.is_none());
        assert!(restored.take_marked("running", 1, 2).0.is_empty());
        let effects = restored.settle("running", Landing::Failed, 2, 0, vec![]);
        assert_eq!(effects.launch.as_deref(), Some("queued"));
        let proof = restored
            .get("queued")
            .unwrap()
            .input
            .sharing
            .as_ref()
            .unwrap();
        assert!(!proof.current());
        assert_eq!(restored.council_target(), CouncilTarget::Wait);
        assert!(!restored.has_marked("queued", 2));
        assert!(restored.take_marked("queued", 1, 2).0.is_empty());
        let effects = restored.settle("queued", Landing::Failed, 3, 0, vec![]);
        assert_eq!(effects.launch.as_deref(), Some("owner"));
        assert!(!restored.is_paused());
    }

    #[test]
    fn moving_keeps_the_author_but_replacing_text_uses_the_editor() {
        let mut queue = SessionQueue::new("session".into());
        for id in ["run", "one", "two"] {
            queue
                .submit(Admission {
                    turn_id: id.into(),
                    now: 1,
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
        assert_eq!(not_queued["error"]["turn_status"], "streaming");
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
