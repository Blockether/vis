use super::{
    ActiveTurn, Draft, Effect, History, QueueCommand, QueueMsg, QueueRow, QueueState, SessionMsg,
    SessionRequest, TaskState, TeamState, Turn, TurnRead, TurnStatus, Update, ViewMsg, ViewsState,
    ingress::{Event, EventAction, TextBlocks},
    iteration::{array, present, resume, string},
    turn::{
        CANCEL_RETRY_MS, PROBE_ARM_MS, STREAM_SILENCE_MS, TERMINAL_GRACE_MS, complete_trace,
        covers_trace,
    },
};
use serde_json::{Value, json};
use std::{
    borrow::{Borrow, Cow},
    collections::{BTreeMap, BTreeSet, VecDeque},
    sync::{
        Arc,
        atomic::{AtomicU8, Ordering},
    },
};
use vis_tui_wire::{
    events::{Ack, ReplayFloor, ResumeStatus, Stamp},
    model::Session,
};

fn view_id(data: &Value) -> Option<&str> {
    data["view_id"]
        .as_str()
        .or_else(|| data["request_id"].as_str())
        .or_else(|| data["id"].as_str())
}

fn full_view(data: &Value) -> bool {
    data["is_summary"] != true && (data["is_closed"] == true || data["nodes"].is_array())
}

const HISTORY_PAGE_SIZE: u64 = 10;
const REPAIR_RETRY_MS: u64 = 500;
const REPAIR_TURN_LIMIT: usize = 4;
const REPAIR_TURN_ATTEMPTS: u8 = 3;
const LIMITS_REFRESH_MS: u64 = 60_000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RepairPart {
    Queue = 1,
    History = 2,
    Live = 4,
    Input = 16,
}

const COLD_PARTS: u8 = 23;

#[derive(Clone, Debug, Default, PartialEq)]
struct ColdViews {
    revision: u64,
    live: Vec<Value>,
    input: Vec<Value>,
    live_seen: Option<u64>,
    input_seen: Option<u64>,
}

/// Shared with the queued request so proof can retire a read before it starts.
#[derive(Clone, Debug, Default)]
pub struct ReadPermit(Arc<AtomicU8>);

const READ_QUEUED: u8 = 0;
const READ_DISPATCHED: u8 = 1;
const READ_CANCELLED: u8 = 2;

impl PartialEq for ReadPermit {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for ReadPermit {}

impl ReadPermit {
    pub(crate) fn needed(&self) -> bool {
        self.0.load(Ordering::Acquire) != READ_CANCELLED
    }

    pub(crate) fn begin_dispatch(&self) -> bool {
        self.0
            .compare_exchange(
                READ_QUEUED,
                READ_DISPATCHED,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok()
    }

    fn cancel(&self) -> bool {
        self.0.swap(READ_CANCELLED, Ordering::AcqRel) == READ_QUEUED
    }
}

#[derive(Clone, Debug, PartialEq)]
struct ViewRead {
    permit: ReadPermit,
    gaps: Vec<(u64, u64)>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RepairBaseline {
    pub token: u64,
    pub queue: u64,
    parts: u8,
    epoch: u64,
    seen: i64,
    model_revision: u64,
    extension_revision: u64,
    pub queue_only: bool,
    permit: ReadPermit,
}

impl RepairBaseline {
    pub fn needs(&self, part: RepairPart) -> bool {
        self.parts & part as u8 != 0
    }

    pub fn needed(&self) -> bool {
        self.permit.needed()
    }

    fn cancel(&self) {
        self.permit.cancel();
    }
}

#[derive(Clone, Debug, PartialEq)]
struct PendingTerminal {
    turn: Turn,
    generation: u64,
    proof: TerminalProof,
}

#[derive(Clone, Debug, PartialEq)]
enum TerminalProof {
    Event {
        deadline: u64,
    },
    Missing {
        attempts: u8,
        attempted_at: Option<Stamp>,
        read: Option<ReadPermit>,
    },
}

#[derive(Clone, Debug, PartialEq)]
struct Gap {
    kind: String,
    turn: Option<String>,
    view: Option<String>,
    parked: bool,
    tries: u8,
}

impl Gap {
    fn trace(&self) -> bool {
        vis_tui_wire::model::TURN_STREAM_EVENTS.contains(&self.kind.as_str())
            || vis_tui_wire::model::TERMINAL_TURN_EVENTS.contains(&self.kind.as_str())
    }

    fn queue(&self) -> bool {
        self.kind == "turn.queued"
            || self.kind.starts_with("turn.queued.")
            || self.kind.starts_with("queue.")
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct SessionState {
    pub id: String,
    pub unread: bool,
    pub(crate) focused: bool,
    attach_not_live: bool,
    agent_is_subagent: bool,
    pub summary: Session,
    pub epoch: u64,
    pub cursor: i64,
    pub(super) replay_floor: Option<ReplayFloor>,
    pub draft: Draft,
    pub history: History,
    pub queue: QueueState,
    pub active_turn: Option<ActiveTurn>,
    pub team: TeamState,
    pub subagents_enabled: bool,
    pub tasks: TaskState,
    pub views: ViewsState,
    pub group_id: Option<String>,
    pub project_id: Option<String>,
    /// The session root folder from the session row or the resume answer.
    pub root: Option<String>,
    pub archived: bool,
    pub group_archived: bool,
    pub goal: Option<String>,
    pub model: Option<Value>,
    pub no_provider: bool,
    pub provider_limits: BTreeMap<String, Value>,
    pub slashes: Value,
    /// The `session_vc` answer or event. Null until the first answer.
    pub vc: Value,
    /// The `secret_info` rows this session keeps. No answer carries a value.
    pub secrets: Vec<Value>,
    pub keybindings: Vec<Value>,
    pub notice: Option<String>,
    pub turns: Vec<Turn>,
    pub has_older: bool,
    pub reading_older: bool,
    pending: VecDeque<PendingTerminal>,
    text: TextBlocks,
    generation: u64,
    // Repairs carry an epoch and a baseline. No read can overwrite a newer
    // event or another tab's session, even if requests finish out of order.
    repair_token: u64,
    repair_in_flight: Option<RepairBaseline>,
    repair_retry: Option<(u64, bool)>,
    queue_trailing: bool,
    queue_unconfirmed: bool,
    repair_failures: u8,
    gaps: BTreeMap<(u64, u64), Gap>,
    gap_epoch: u64,
    accepted: BTreeSet<String>,
    cold_seq: Option<u64>,
    cold_missed_turn: Option<u64>,
    automatic_recovery: bool,
    cold_remaining: u8,
    cold_views: ColdViews,
    trace_reads: BTreeSet<String>,
    trace_trailing: BTreeMap<String, (Stamp, u64)>,
    view_reads: BTreeMap<String, ViewRead>,
    stamp: Option<Stamp>,
    attach_epoch: Option<String>,
    cold_pending: bool,
    cold_catalogs: bool,
    agent_name_changed: bool,
    open_step: usize,
    earlier_before: Option<usize>,
    earlier_reading: bool,
    truncated_step: Option<usize>,
    last_stream_ms: Option<u64>,
    oldest_offset: Option<u64>,
    history_loaded: bool,
    limits_revision: BTreeMap<String, u64>,
    limits_poll: Option<(String, u64)>,
    model_revision: u64,
    subagents_revision: u64,
    extension_revision: u64,
    attachment_words: BTreeMap<String, (i64, Vec<Value>)>,
    attachment_requests: BTreeMap<String, i64>,
    queue_deletes: BTreeMap<String, (usize, QueueRow)>,
    queue_delivery: BTreeMap<String, super::Delivery>,
    deferred_starts: VecDeque<Turn>,
}

impl SessionState {
    pub fn new(summary: Session) -> Self {
        Self {
            id: summary.id.clone(),
            unread: false,
            focused: false,
            attach_not_live: false,
            agent_is_subagent: false,
            summary,
            epoch: 0,
            cursor: -1,
            replay_floor: None,
            draft: Draft::default(),
            history: History::default(),
            queue: QueueState::default(),
            active_turn: None,
            team: TeamState::default(),
            subagents_enabled: false,
            tasks: TaskState::default(),
            views: ViewsState::default(),
            group_id: None,
            project_id: None,
            root: None,
            archived: false,
            group_archived: false,
            goal: None,
            model: None,
            no_provider: false,
            provider_limits: BTreeMap::new(),
            slashes: Value::Null,
            vc: Value::Null,
            secrets: Vec::new(),
            keybindings: Vec::new(),
            notice: None,
            turns: Vec::new(),
            has_older: false,
            reading_older: false,
            pending: VecDeque::new(),
            text: TextBlocks::default(),
            generation: 0,
            repair_token: 0,
            repair_in_flight: None,
            repair_retry: None,
            queue_trailing: false,
            queue_unconfirmed: false,
            repair_failures: 0,
            gaps: BTreeMap::new(),
            gap_epoch: 0,
            accepted: BTreeSet::new(),
            cold_seq: None,
            cold_missed_turn: None,
            automatic_recovery: false,
            cold_remaining: 0,
            cold_views: ColdViews::default(),
            trace_reads: BTreeSet::new(),
            trace_trailing: BTreeMap::new(),
            view_reads: BTreeMap::new(),
            stamp: None,
            attach_epoch: None,
            cold_pending: false,
            cold_catalogs: false,
            agent_name_changed: false,
            open_step: 0,
            earlier_before: None,
            earlier_reading: false,
            truncated_step: None,
            last_stream_ms: None,
            oldest_offset: None,
            history_loaded: false,
            limits_revision: BTreeMap::new(),
            limits_poll: None,
            model_revision: 0,
            subagents_revision: 0,
            extension_revision: 0,
            attachment_words: BTreeMap::new(),
            attachment_requests: BTreeMap::new(),
            queue_deletes: BTreeMap::new(),
            queue_delivery: BTreeMap::new(),
            deferred_starts: VecDeque::new(),
        }
    }

    pub fn history_enabled(&self) -> bool {
        !self.archived && !self.group_archived
    }
    pub fn set_group_archived(&mut self, archived: bool) {
        self.group_archived = archived;
        self.clear_archived_history();
    }

    fn clear_archived_history(&mut self) {
        if !self.history_enabled() {
            self.history.clear();
        }
    }

    fn metadata(&mut self, data: &Value) {
        let Some(row) = data.as_object() else {
            return;
        };
        if let Some(value) = row.get("agent") {
            self.agent_is_subagent = value["role"] == "subagent";
        }
        if let Some(value) = row.get("archived_at") {
            self.archived = !value.is_null();
        }
        if let Some(value) = row.get("group_id") {
            let id = string(value);
            if self.group_id != id {
                self.group_archived = false;
            }
            self.group_id = id;
        }
        if let Some(value) = row.get("group_archived_at") {
            self.group_archived = !value.is_null();
        }
        if let Some(value) = row.get("project_id") {
            self.project_id = string(value);
        }
        if let Some(value) = row.get("root") {
            self.root = string(value);
        }
        if let Some(value) = row.get("goal") {
            self.goal = string(value);
        }
        if let Some(value) = row.get("model_pref") {
            self.model = present(value);
        }
        self.clear_archived_history();
    }

    pub fn latest_turn(&self) -> Option<&Turn> {
        self.active_turn
            .as_ref()
            .map(|a| &a.turn)
            .or_else(|| self.turns.last())
    }
    /// The parked trace is still visible after the spinner stops and before
    /// the grace read returns. It belongs to its original turn, not a resend.
    pub fn transcript_turns(&self) -> Vec<Turn> {
        self.transcript_turns_for_view()
            .into_iter()
            .map(Cow::into_owned)
            .collect()
    }

    /// Most turns are already in display order. Only parked and active turns need
    /// an owned display snapshot.
    pub(crate) fn transcript_turns_for_view(&self) -> Vec<Cow<'_, Turn>> {
        let mut turns: Vec<_> = self.turns.iter().map(Cow::Borrowed).collect();
        for pending in &self.pending {
            // Like the reference, show the parked trace and the request placeholder,
            // not a reply without its stored metadata.
            let mut turn = pending.turn.clone();
            turn.content = vec![turn.pending_notice()];
            turn.parked = true;
            insert_in_order(&mut turns, Cow::Owned(turn));
        }
        if let Some(active) = &self.active_turn {
            let mut turn = active.turn.clone();
            turn.trace = active.trace.entries();
            turn.started_ms = Some(active.local_started_ms);
            turns.push(Cow::Owned(turn));
        }
        turns
    }

    /// A submit the gateway has not answered yet. Send takes the draft at once,
    /// so this keeps an untitled session in the list overlay until then.
    pub fn is_sending(&self) -> bool {
        self.active_turn
            .as_ref()
            .is_some_and(|a| a.turn.id.is_none() && a.turn.client_id.is_some())
            || self.queue.rows.iter().any(|row| row.awaiting_ack)
    }

    pub fn cancelling(&self) -> bool {
        self.active_turn
            .as_ref()
            .is_some_and(|a| a.cancelling_since_ms.is_some())
    }
    pub fn is_loading(&self) -> bool {
        self.active_turn.is_some()
    }

    fn send(&self, out: &mut Update, request: SessionRequest) {
        out.effects.push(Effect::Session {
            id: self.id.clone(),
            epoch: self.epoch,
            request,
        });
    }

    fn send_queue(&self, commands: impl IntoIterator<Item = QueueCommand>, out: &mut Update) {
        for command in commands {
            let request = match command {
                QueueCommand::Enqueue(row) => SessionRequest::Submit { row },
                command => SessionRequest::Queue(command),
            };
            self.send(out, request);
        }
    }

    pub(crate) fn open(&mut self, data: Value, known_archived: bool, out: &mut Update) {
        self.metadata(&data);
        if let Some(root) = data["resume"]["root"].as_str() {
            self.root = Some(root.to_owned());
        }
        if known_archived {
            self.set_group_archived(true);
        }
        self.cancel_repair();
        self.repair_retry = None;
        self.queue_unconfirmed = false;
        self.reading_older = false;
        self.last_stream_ms = None;
        self.stamp = None;
        self.replay_floor = ReplayFloor::from_snapshot(&data);
        self.attach_epoch = self.replay_floor.as_ref().map(|floor| floor.epoch.clone());
        if let Some(floor) = &self.replay_floor {
            self.cursor = floor.cursor as i64;
        }
        self.cold_pending = false;
        if data["model_settings"].is_object() {
            self.apply_catalogs(&data, (self.model_revision, self.extension_revision), out);
        } else {
            self.refresh_extensions(out);
        }
        self.read_history(&data["transcript"], false, crate::clock::now_ms(), out);
        if let (Some(live), Some(input)) = (
            data["live_views"]["views"].as_array(),
            data["input_views"]["requests"].as_array(),
        ) {
            self.views.repair(live, input, self.views.revision);
        }
        let queue = if data["resume"].is_object() && !data["queued_turns"].is_array() {
            &data["resume"]
        } else {
            &data
        };
        if queue.get("queue_paused").is_some() {
            self.queue.paused = present(&queue["queue_paused"]);
        }
        if queue["queued_turns"].is_array() {
            let commands = self
                .queue
                .repair(&array(&queue["queued_turns"]), self.queue.revision);
            self.send_queue(commands, out);
        }
        if self.active_turn.is_none() && !self.queue.rows.is_empty() {
            self.send(out, SessionRequest::DrainIdle);
        }
        self.refresh_subagents(out);
        // Create and open answer without version-control facts. The gateway
        // answers this read from its cache and sends session.vc on each change.
        self.send(out, SessionRequest::Vc);
    }

    pub(crate) fn refresh_subagents(&mut self, out: &mut Update) {
        self.subagents_revision = self.subagents_revision.wrapping_add(1);
        self.send(
            out,
            SessionRequest::Subagents {
                revision: self.subagents_revision,
            },
        );
    }

    pub fn thinking_summary_available(&self) -> bool {
        self.model
            .as_ref()
            .is_some_and(|model| model["thinking_summary"].is_boolean())
    }

    pub(crate) fn refresh_model(&mut self, out: &mut Update) {
        self.model_revision = self.model_revision.wrapping_add(1);
        self.send(
            out,
            SessionRequest::RefreshModel {
                revision: self.model_revision,
            },
        );
    }

    pub(crate) fn refresh_extensions(&mut self, out: &mut Update) {
        self.refresh_model(out);
        self.extension_revision = self.extension_revision.wrapping_add(1);
        self.slashes = Value::Null;
        self.history.saveable.clear();
        self.send(
            out,
            SessionRequest::Slashes {
                revision: self.extension_revision,
            },
        );
        self.send(
            out,
            SessionRequest::Keybindings {
                revision: self.extension_revision,
            },
        );
    }

    fn apply_catalogs(&mut self, data: &Value, revisions: (u64, u64), out: &mut Update) {
        if revisions.0 == self.model_revision {
            self.model_revision = self.model_revision.wrapping_add(1);
            self.apply_model(&data["model_settings"], true, out);
        }
        if revisions.1 == self.extension_revision {
            self.extension_revision = self.extension_revision.wrapping_add(1);
            self.apply_slashes(data["slashes"].clone());
            self.keybindings = array(&data["keybindings"]["keybindings"]);
        }
    }

    fn apply_model(&mut self, data: &Value, bundled: bool, out: &mut Update) {
        self.no_provider = data["no_provider"] == true;
        self.model = present(&data["model"]).or_else(|| present(&data["default"]));
        if self.model.is_some() || bundled {
            self.send(
                out,
                SessionRequest::ModelDetails {
                    revision: self.model_revision,
                    route: self.model.clone().unwrap_or_default(),
                },
            );
        }
    }

    fn apply_slashes(&mut self, data: Value) {
        self.history.saveable = array(&data["commands"])
            .into_iter()
            .filter(|c| c["is_saveable"] == true || c["saveable"] == true)
            .filter_map(|c| string(&c["name"]))
            .map(|name| {
                if name.starts_with('/') {
                    name
                } else {
                    format!("/{name}")
                }
            })
            .collect();
        self.slashes = data;
    }

    fn cancel_task(&mut self, id: String, out: &mut Update) {
        if let Some(row) = self.tasks.rows.iter().find(|row| row["id"] == id)
            && row["cancel_reason"].is_null()
            && self.tasks.pending.insert(id.clone())
        {
            self.send(
                out,
                SessionRequest::CancelTask {
                    id,
                    before: row.clone(),
                },
            );
        }
    }

    pub(crate) fn action(&mut self, action: SessionMsg, out: &mut Update) {
        match action {
            SessionMsg::ToggleThinkingSummary => {
                if self.thinking_summary_available() {
                    self.send(out, SessionRequest::ToggleThinkingSummary);
                }
            }
            SessionMsg::SetDraft(draft) => {
                self.draft = draft;
                self.history.finish_recall();
            }
            SessionMsg::ClearDraft => {
                self.draft = Draft::default();
                self.history.finish_recall();
            }
            SessionMsg::HistoryPrevious => {
                if self.draft.text.is_empty()
                    && self.history.index().is_none()
                    && !self.queue.rows.is_empty()
                {
                    self.queue_action(QueueMsg::Edit(None), out);
                } else if self.history_enabled() {
                    self.history.previous(&mut self.draft);
                }
            }
            SessionMsg::HistoryNext => {
                if self.history_enabled() {
                    self.history.next(&mut self.draft);
                }
            }
            SessionMsg::SetSaveableCommands(commands) => self.history.saveable = commands,
            SessionMsg::RememberInput(text) => {
                if self.history_enabled() {
                    self.history.remember(&text);
                }
            }
            SessionMsg::Metadata(data) => self.metadata(&data),
            SessionMsg::Model(model) => {
                self.model_revision = self.model_revision.wrapping_add(1);
                self.model = Some(model);
            }
            SessionMsg::Queue(msg) => self.queue_action(msg, out),
            SessionMsg::Submit { client_id, now_ms } => self.submit(client_id, now_ms, None, out),
            SessionMsg::SubmitCommand {
                text,
                client_id,
                now_ms,
            } => {
                self.submit(
                    client_id,
                    now_ms,
                    Some(Draft {
                        text,
                        ..Draft::default()
                    }),
                    out,
                );
            }
            SessionMsg::Cancel { now_ms } => self.cancel(now_ms, out),
            SessionMsg::TaskStopPending { id, pending } => {
                if pending && self.tasks.rows.iter().any(|row| row["id"] == id) {
                    self.tasks.pending.insert(id);
                } else {
                    self.tasks.pending.remove(&id);
                }
            }
            SessionMsg::CancelTask(id) => self.cancel_task(id, out),
            SessionMsg::StopAllTasks(mut ids) => {
                ids.extend(
                    self.tasks
                        .rows
                        .iter()
                        .filter(|row| row["kind"] == "subagent")
                        .filter_map(|row| row["id"].as_str().map(str::to_owned)),
                );
                for id in ids {
                    self.cancel_task(id, out);
                }
            }
            SessionMsg::RestoreOwnedQueue => self.restore_owned_queue(out),
            SessionMsg::ReadOlder => {
                if self.has_older
                    && !self.reading_older
                    && let Some(oldest) = self.oldest_offset.filter(|offset| *offset > 0)
                {
                    self.reading_older = true;
                    let limit = HISTORY_PAGE_SIZE.min(oldest);
                    self.send(
                        out,
                        SessionRequest::History {
                            offset: oldest - limit,
                            limit,
                        },
                    );
                }
            }
            SessionMsg::View(msg) => self.view(msg, None, out),
            SessionMsg::RequestRepair { .. } => self.request_repair(false, out),
        }
        out.repaint = true;
    }

    fn queue_action(&mut self, msg: QueueMsg, out: &mut Update) {
        let durable = matches!(
            msg,
            QueueMsg::ToggleDelivery(_)
                | QueueMsg::ToggleDeliveryFor(_)
                | QueueMsg::DeliverSelected(_)
                | QueueMsg::SetFocusedDelivery(_)
                | QueueMsg::SendNow
                | QueueMsg::Edit(_)
                | QueueMsg::EditSelected
                | QueueMsg::EditRow(_)
                | QueueMsg::DeleteSelected { .. }
                | QueueMsg::RemoveRow { .. }
        );
        let edit = matches!(
            msg,
            QueueMsg::Edit(_) | QueueMsg::EditSelected | QueueMsg::EditRow(_)
        );
        let before = durable.then(|| self.queue.rows.clone());
        let composer = edit.then(|| self.draft.clone());
        let mut commands = self.queue.update(msg, &mut self.draft);
        if let (Some(before), Some(composer)) = (&before, composer)
            && before.iter().any(QueueRow::needs_bytes)
        {
            // Nothing from a row without its bytes enters the composer before they arrive.
            let position = self.draft.queue_edit_position;
            self.draft = composer;
            self.draft.queue_edit_position = position;
            for command in &mut commands {
                let QueueCommand::Delete(id) = command else {
                    continue;
                };
                let Some(row) = before.iter().find(|row| row.turn_id.as_deref() == Some(id)) else {
                    continue;
                };
                if row.needs_bytes() {
                    *command = QueueCommand::FetchThenDelete(std::mem::take(id));
                } else {
                    self.draft.append_queued(row.draft.clone());
                }
            }
        }
        if let Some(before) = before {
            self.remember_deletes(&before, &commands);
            for command in &commands {
                for row in &before {
                    if let Some(id) = row.turn_id.as_deref()
                        && (matches!(command, QueueCommand::Deliver { turn_id, .. } if turn_id == id)
                            || matches!(command, QueueCommand::SendNow))
                    {
                        self.queue_delivery.insert(id.into(), row.delivery);
                    }
                }
            }
        }
        self.send_queue(commands, out);
    }

    fn remember_deletes(&mut self, before: &[QueueRow], commands: &[QueueCommand]) {
        for command in commands {
            if let QueueCommand::Delete(id) | QueueCommand::FetchThenDelete(id) = command
                && let Some((index, row)) = before
                    .iter()
                    .enumerate()
                    .find(|(_, row)| row.turn_id.as_ref() == Some(id))
            {
                self.queue_deletes.insert(id.clone(), (index, row.clone()));
                self.queue.remove(id);
            }
        }
    }

    fn submit(&mut self, client_id: String, now: u64, bare: Option<Draft>, out: &mut Update) {
        let draft = bare.as_ref().unwrap_or(&self.draft);
        if !draft.is_dirty() || client_id.is_empty() {
            return;
        }
        if self.cancelling() {
            self.notice = Some("Wait for the cancel to finish.".into());
            return;
        }
        if self.queue.duplicate(draft, now) {
            self.notice = Some("This message is already queued.".into());
            return;
        }
        let words = draft.text.trim().to_owned();
        let secrets = super::secrets::command(&words);
        if secrets.is_some() || super::secrets::malformed(&words) {
            if bare.is_none() {
                self.draft = Draft::default();
            }
            match secrets {
                Some(command) => self.secrets_command(command, out),
                None => self.notice = Some(super::secrets::USAGE.to_owned()),
            }
            return;
        }
        let draft = bare.unwrap_or_else(|| {
            let draft = std::mem::take(&mut self.draft);
            self.history.finish_recall();
            if self.history_enabled() {
                self.history.remember(&draft.text);
            }
            draft
        });
        let command = self.is_command(&draft.text);
        let row = QueueRow {
            client_id: Some(client_id.clone()),
            draft,
            owned: true,
            awaiting_ack: true,
            command,
            created_ms: Some(now),
            ..QueueRow::default()
        };
        self.queue.remember_owner(&client_id);
        if self.active_turn.is_some() || !self.queue.rows.is_empty() || self.queue.paused.is_some()
        {
            self.queue.enqueue_local(row.clone());
        } else {
            let turn = Turn {
                client_id: Some(client_id),
                request: row.draft.text.clone(),
                attachments: row.draft.attachments.clone(),
                request_kind: command.then(|| "slash".into()),
                created_ms: Some(now),
                ..Turn::default()
            };
            self.start_local(turn, now, None);
        }
        self.send(out, SessionRequest::Submit { row: Box::new(row) });
    }

    fn is_command(&self, text: &str) -> bool {
        let trimmed = text.trim_start();
        let bash = trimmed
            .strip_prefix('!')
            .is_some_and(|tail| !tail.trim_start_matches('&').trim().is_empty());
        bash || array(&self.slashes["commands"]).iter().any(|command| {
            let name = crate::composer::suggest::command_name(command);
            trimmed.strip_prefix('/').is_some_and(|rest| {
                !name.is_empty()
                    && rest.get(..name.len()).is_some_and(|head| {
                        head.eq_ignore_ascii_case(name)
                            && rest[name.len()..]
                                .chars()
                                .next()
                                .is_none_or(char::is_whitespace)
                    })
            })
        })
    }

    fn start_local(&mut self, turn: Turn, now: u64, synced_start_ms: Option<u64>) {
        self.generation = self.generation.wrapping_add(1);
        self.text = TextBlocks::default();
        self.active_turn = Some(ActiveTurn {
            turn,
            generation: self.generation,
            local_started_ms: now,
            synced_start_ms,
            ..ActiveTurn::default()
        });
    }

    fn start(&mut self, mut turn: Turn, now: u64, out: &mut Update) {
        let Some(id) = turn.id.clone() else {
            return;
        };
        if self.turns.iter().any(|t| t.id.as_deref() == Some(&id))
            || self
                .pending
                .iter()
                .any(|p| p.turn.id.as_deref() == Some(&id))
        {
            return;
        }
        let started_here = turn
            .started_ms
            .zip(turn.wire["ts"].as_u64())
            .map(|(start, sampled)| (start, now.saturating_sub(sampled.saturating_sub(start))));
        let cid = turn.client_id.clone();
        if let Some(row) = self.queue.remove_for_start(&id, cid.as_deref()) {
            if turn.request.is_empty() {
                turn.request = row.draft.text;
            }
            if turn.attachments.is_empty() {
                turn.attachments = row.draft.attachments;
            }
            if row.command {
                turn.request_kind = Some("slash".into());
            }
        }
        if self.queue.is_retracted(cid.as_deref()) {
            self.send(
                out,
                SessionRequest::Cancel {
                    turn_id: id,
                    generation: 0,
                },
            );
            return;
        }
        if let Some(active) = &mut self.active_turn {
            if active.turn.matches(Some(&id), cid.as_deref()) {
                active.turn.merge(turn);
                if let Some((start, local)) = started_here
                    && active.synced_start_ms != Some(start)
                {
                    // The mirror and the blocking reader can both report the same start.
                    active.synced_start_ms = Some(start);
                    active.local_started_ms = local;
                }
                if active.needs_cancel {
                    active.needs_cancel = false;
                    let generation = active.generation;
                    self.send(
                        out,
                        SessionRequest::Cancel {
                            turn_id: id,
                            generation,
                        },
                    );
                }
            } else if !self
                .deferred_starts
                .iter()
                .any(|started| started.id.as_deref() == Some(&id))
            {
                self.deferred_starts.push_back(turn);
            }
        } else {
            let (start, local) = started_here.unzip();
            self.start_local(turn, local.unwrap_or(now), start);
        }
    }

    fn cancel(&mut self, now: u64, out: &mut Update) {
        if self.agent_is_subagent {
            return;
        }
        let Some(active) = &mut self.active_turn else {
            self.send(out, SessionRequest::CancelDetached);
            return;
        };
        if active.cancelling_since_ms.is_some() {
            return;
        }
        active.cancelling_since_ms = Some(now);
        let generation = active.generation;
        if let Some(id) = active.turn.id.clone() {
            self.send(
                out,
                SessionRequest::Cancel {
                    turn_id: id,
                    generation,
                },
            );
        } else if let Some(owner_key) = active
            .turn
            .client_id
            .clone()
            .filter(|id| self.queue.owns(Some(id)))
        {
            self.send(
                out,
                SessionRequest::CancelCurrent {
                    owner_key,
                    generation,
                },
            );
        } else {
            active.needs_cancel = true;
        }
    }

    pub(super) fn mark_not_live(&mut self) {
        self.attach_not_live = true;
        self.team.stale = true;
        self.cancel_repair();
        self.cancel_view_reads();
        self.repair_retry = None;
    }

    pub(crate) fn begin_attach(&mut self, stamp: Stamp, frame: &Value, recovery: bool) {
        self.automatic_recovery = recovery;
        let epoch = string(&frame["epoch"]);
        let changed_epoch = self.attach_epoch != epoch;
        self.cold_pending = frame["reset"] == true;
        self.cold_catalogs = self.cold_pending;
        self.attach_epoch = epoch;
        self.stamp = Some(stamp);
        self.attach_not_live = false;
        self.agent_name_changed = false;
        self.tasks.begin_attach(changed_epoch);
        self.team.begin_attach(changed_epoch);
        self.text = TextBlocks::default();
        self.cold_missed_turn = None;
        self.cold_remaining = if self.cold_pending { COLD_PARTS } else { 0 };
        self.cold_views = ColdViews {
            revision: self.views.revision,
            ..ColdViews::default()
        };
        self.cold_seq = if self.cold_pending {
            frame["seq"].as_u64()
        } else {
            None
        };
        self.repair_failures = 0;
        self.cancel_repair();
        self.repair_retry = None;
        self.cancel_view_reads();
        if changed_epoch {
            self.cursor = -1;
            // The new cold queue is the baseline; old pause and order changes
            // cannot be compared to sequence numbers in this epoch.
            self.gaps.retain(|_, gap| !gap.queue());
            self.gap_epoch = self.gap_epoch.wrapping_add(1);
        }
        if self.cold_pending {
            self.queue.reset_mirror();
            self.views
                .live
                .retain(|_, view| view.data["is_closed"] == true);
            self.views.input.clear();
        }
    }

    pub(crate) fn apply_snapshot(&mut self, mut frame: Value, now: u64, out: &mut Update) {
        self.cursor = self.cursor.max(frame["seq"].as_i64().unwrap_or(-1));
        self.last_stream_ms = Some(now);
        let turn = &mut frame["turn"];
        let id = string(&turn["turn_id"]);
        let iteration = turn["iteration"].as_u64().unwrap_or_default();
        let before = usize::try_from(iteration.saturating_sub(1)).unwrap_or(usize::MAX);
        self.open_step = before;
        self.earlier_before = None;
        self.earlier_reading = false;
        self.truncated_step = (turn["is_truncated"] == true).then_some(before);
        self.deferred_starts.clear();
        if let Some(active) = &self.active_turn
            && active.turn.id != id
            && let Some(previous) = active.turn.id.clone()
        {
            let generation = active.generation;
            if id.is_none() {
                if self.cold_pending {
                    self.cold_missed_turn = Some(generation);
                }
                // A direct submit may still be queued. Only the stored row can
                // tell it apart from a turn that ended while disconnected.
                self.send(
                    out,
                    SessionRequest::Turn {
                        turn_id: previous,
                        purpose: TurnRead::Probe { generation },
                    },
                );
            } else {
                let active = self.active_turn.take().unwrap();
                let mut ended = active.turn;
                ended.trace = active.trace.entries();
                let permit = ReadPermit::default();
                self.pending.push_back(PendingTerminal {
                    turn: ended,
                    generation,
                    proof: TerminalProof::Missing {
                        attempts: 1,
                        attempted_at: self.stamp,
                        read: Some(permit.clone()),
                    },
                });
                self.send(
                    out,
                    SessionRequest::Turn {
                        turn_id: previous,
                        purpose: TurnRead::Terminal {
                            generation,
                            pending: Some(permit),
                        },
                    },
                );
            }
        }
        if id.is_some() && self.active_turn.as_ref().is_some_and(|a| a.turn.id == id) {
            self.active_turn
                .as_mut()
                .unwrap()
                .trace
                .replace_open_step(before);
        }
        let mut stream_proof = BTreeMap::new();
        if let Some(values) = turn["frames"].as_array_mut() {
            for raw in values.iter_mut().map(Value::take) {
                if self.truncated_step.is_none()
                    && let (Some(tid), Some(seq), Some(kind)) =
                        (id.as_deref(), raw["seq"].as_u64(), raw["type"].as_str())
                    && raw["turn_id"] == tid
                    && vis_tui_wire::model::TURN_STREAM_EVENTS.contains(&kind)
                {
                    stream_proof.insert(seq, kind.to_owned());
                }
                let event = super::ingress::decode(raw, now);
                // Seed data sets state. It cannot emit notices, close a pane or
                // execute queue effects from a replayed turn lifecycle event.
                match event.action {
                    EventAction::TurnStarted(data) => {
                        self.prove_turn(&data, TurnStatus::Running, false);
                        self.start(Turn::from_wire(&data, TurnStatus::Running), now, out)
                    }
                    EventAction::Activity { .. } | EventAction::Metadata(_) => {
                        self.event(event.action, None, now, out)
                    }
                    _ => {}
                }
            }
        }
        if let Some(active) = &self.active_turn
            && let Some(tid) = id.filter(|id| active.turn.id.as_ref() == Some(id))
        {
            self.gaps.retain(|&(epoch, seq), gap| {
                epoch != self.gap_epoch
                    || gap.turn.as_deref().is_some_and(|id| id != tid)
                    || stream_proof.get(&seq) != Some(&gap.kind)
            });
            let generation = active.generation;
            if before
                > active
                    .trace
                    .entries()
                    .iter()
                    .filter(|e| e.position < before && e.done)
                    .count()
            {
                self.earlier_before = Some(before);
            }
            if self.truncated_step.is_some() {
                self.send(
                    out,
                    SessionRequest::Turn {
                        turn_id: tid,
                        purpose: TurnRead::Seed { generation },
                    },
                );
            }
            self.read_earlier(out);
        }
        if self.cold_pending {
            self.request_repair(false, out);
        } else {
            self.retry_missed_terminals(out);
            if let Ok(seq) = u64::try_from(self.cursor) {
                self.recover_held_turns(seq, None, out);
            }
            if self.needs_queue_repair() {
                self.request_repair(true, out);
            }
            self.update_resume(out);
        }
        out.repaint = true;
    }

    fn read_earlier(&mut self, out: &mut Update) {
        if !self.earlier_reading
            && let Some(before) = self.earlier_before
            && let Some(active) = &self.active_turn
            && let Some(turn_id) = active.turn.id.clone()
        {
            let generation = active.generation;
            self.earlier_reading = true;
            self.send(
                out,
                SessionRequest::Turn {
                    turn_id,
                    purpose: TurnRead::Earlier { generation, before },
                },
            );
        }
    }

    pub(crate) fn accepts(&mut self, event: &Event, now: u64) -> bool {
        if let Some(seq) = event.seq {
            if seq <= self.cursor {
                return false;
            }
            self.cursor = seq;
            self.last_stream_ms = Some(now);
        }
        true
    }

    pub(crate) fn event(
        &mut self,
        action: EventAction,
        seq: Option<i64>,
        now: u64,
        out: &mut Update,
    ) {
        let was_blocked = self.resume_blocked();
        match action {
            EventAction::Detail(data) => self.detail(&data),
            EventAction::Elided(data) => self.elided(&data, out),
            EventAction::TurnStarted(data) => {
                self.prove_turn(&data, TurnStatus::Running, false);
                if self.active_turn.as_ref().and_then(|a| a.turn.id.as_deref())
                    != data["turn_id"].as_str()
                {
                    self.text = TextBlocks::default();
                    self.open_step = 0;
                    self.earlier_before = None;
                    self.earlier_reading = false;
                    self.truncated_step = None;
                }
                self.start(Turn::from_wire(&data, TurnStatus::Running), now, out)
            }
            EventAction::TurnTerminal { data, status } => {
                self.prove_turn(&data, status, data["content"].is_array());
                self.terminal(Turn::from_wire(&data, status), now, out)
            }
            EventAction::Queued(data) => {
                self.prove_turn(&data, TurnStatus::Queued, false);
                self.queued(&data, out);
            }
            EventAction::QueueRemoved {
                turn_id,
                data,
                restore,
            } => {
                self.accepted.remove(&turn_id);
                self.gaps
                    .retain(|_, gap| !gap.queue() || gap.turn.as_deref() != Some(&turn_id));
                self.queue_deletes.remove(&turn_id);
                if let Some(mut row) = self.queue.remove(&turn_id)
                    && restore
                {
                    if let Some(text) = data["request"].as_str().filter(|s| !s.is_empty())
                        && row.draft.pastes.is_empty()
                    {
                        row.draft.text = text.into();
                    }
                    let attachments = array(&data["attachments"]);
                    if !attachments.is_empty() {
                        row.draft.attachments = attachments;
                    }
                    self.draft.append_queued(row.draft);
                }
            }
            EventAction::QueueMoved(order) => self.queue.remote_order(&order),
            EventAction::QueuePaused(marker) => self.queue.paused = marker,
            EventAction::Activity {
                turn_id,
                position,
                delta,
                metadata,
            } => {
                self.turn_metadata(&metadata);
                if let Some(active) = &mut self.active_turn
                    && (turn_id.is_none() || active.turn.id.as_ref() == turn_id.as_ref())
                {
                    let position = position.unwrap_or(self.open_step);
                    if position >= self.open_step {
                        if position > self.open_step {
                            self.text = TextBlocks::default();
                            self.open_step = position;
                        }
                        if metadata["run"].is_object() {
                            active.trace.set_run(position, metadata["run"].clone());
                        }
                        if let Some(chunk) = self.text.apply(delta) {
                            let finished = matches!(
                                chunk,
                                super::iteration::Chunk::Final(_)
                                    | super::iteration::Chunk::Error { .. }
                            );
                            active.trace.apply(position, chunk);
                            if finished {
                                self.read_earlier(out);
                            }
                        }
                    }
                }
            }
            EventAction::AttachmentWords { turn_id } => {
                let seq = seq.unwrap_or_default();
                self.attachment_requests.insert(turn_id.clone(), seq);
                self.send(out, SessionRequest::AttachmentWords { turn_id, seq });
            }
            EventAction::Team(data) => self.team.apply(&data),
            EventAction::Task { ended, data } => {
                if let Some(seq) = seq {
                    self.tasks.apply(&self.id, seq, ended, data);
                }
            }
            EventAction::View(msg) => self.view(msg, seq, out),
            EventAction::Model(model) => {
                let current = self.model.as_ref();
                if current.is_none_or(|current| {
                    current["provider"] != model["provider"] || current["model"] != model["model"]
                }) {
                    self.model_revision = self.model_revision.wrapping_add(1);
                    self.model = model["provider"]
                        .as_str()
                        .zip(model["model"].as_str())
                        .map(|_| model.clone());
                    self.send(
                        out,
                        SessionRequest::RefreshModel {
                            revision: self.model_revision,
                        },
                    );
                }
            }
            EventAction::Vc(vc) => self.vc = vc,
            EventAction::AgentName(name) => {
                self.agent_name_changed = true;
                self.summary.agent_name = name.unwrap_or_default();
            }
            EventAction::Goal(goal) => self.goal = goal,
            EventAction::ProviderLimits(provider) => {
                let provider =
                    provider.or_else(|| self.model.as_ref().and_then(|m| string(&m["provider"])));
                if let Some(provider) = provider {
                    self.read_provider_limits(provider, now, out);
                }
            }
            EventAction::SecretsStored(data) => self.secrets_stored(&data),
            EventAction::Metadata(data) => self.turn_metadata(&data),
            EventAction::Unknown
            | EventAction::Title { .. }
            | EventAction::Deleted
            | EventAction::Reload(_)
            | EventAction::Notice(_) => return,
        }
        self.retire_satisfied_queue();
        if was_blocked && !self.resume_blocked() {
            self.update_resume(out);
        }
        out.repaint = true;
    }

    fn turn_metadata(&mut self, data: &Value) {
        let Some(id) = data["turn_id"].as_str() else {
            return;
        };
        let next = Turn::from_wire(data, TurnStatus::Running);
        if let Some(active) = &mut self.active_turn
            && active.turn.id.as_deref() == Some(id)
        {
            active.turn.merge(next);
        } else if let Some(turn) = self.turns.iter_mut().find(|t| t.id.as_deref() == Some(id)) {
            turn.merge(next);
        }
    }

    fn queued(&mut self, data: &Value, out: &mut Update) {
        let row = QueueRow::from_wire(data);
        if self.active_turn.as_ref().is_some_and(|a| {
            a.turn
                .matches(row.turn_id.as_deref(), row.client_id.as_deref())
        }) || self
            .turns
            .iter()
            .any(|t| t.matches(row.turn_id.as_deref(), row.client_id.as_deref()))
            || self.pending.iter().any(|p| {
                p.turn
                    .matches(row.turn_id.as_deref(), row.client_id.as_deref())
            })
        {
            return;
        }
        if let Some(command) = self.queue.upsert(data) {
            self.send_queue([command], out);
        }
    }

    fn view(&mut self, msg: ViewMsg, seq: Option<i64>, out: &mut Update) {
        let proof = match &msg {
            ViewMsg::Open { data, .. } if full_view(data) => view_id(data),
            ViewMsg::Close { id, .. } => Some(id.as_str()),
            _ => None,
        };
        if let (Some(id), Some(seq)) = (proof, seq.and_then(|seq| u64::try_from(seq).ok())) {
            self.prove_view(
                id,
                self.gap_epoch,
                seq,
                matches!(msg, ViewMsg::Close { .. }),
            );
        }
        if let Some((id, since)) = self.views.apply(msg) {
            self.send(
                out,
                SessionRequest::View {
                    id,
                    since,
                    revision: self.views.revision,
                },
            );
        }
    }

    fn detail(&mut self, data: &Value) {
        let not_live = self.attach_not_live;
        self.team.ready(data);
        self.team.stale = not_live;
        self.tasks.ready(&self.id, data, false);
        if !self.agent_name_changed
            && let Some(name) = string(&data["agent_name"])
        {
            self.summary.agent_name = name;
        }
        self.goal = string(&data["goal"]);
    }

    fn needs_queue_repair(&self) -> bool {
        self.queue_unconfirmed || !self.accepted.is_empty() || self.gaps.values().any(Gap::queue)
    }

    fn resume_blocked(&self) -> bool {
        self.cold_pending || self.queue_unconfirmed || self.gaps.values().any(|gap| !gap.parked)
    }

    fn update_resume(&mut self, out: &mut Update) {
        self.retire_satisfied_queue();
        self.resume_status(
            if self.resume_blocked() {
                ResumeStatus::Blocked
            } else {
                ResumeStatus::Ready
            },
            out,
        );
    }

    fn prove_turn(&mut self, data: &Value, status: TurnStatus, settled_body: bool) {
        let Some(id) = data["turn_id"].as_str().or_else(|| data["id"].as_str()) else {
            return;
        };
        self.accepted.remove(id);
        let settled = settled_body && status.is_terminal();
        let trace_body = settled && complete_trace(data, data);
        self.gaps.retain(|_, gap| {
            if gap.turn.as_deref() != Some(id) {
                return true;
            }
            if gap.queue() {
                let removed = matches!(
                    gap.kind.as_str(),
                    "turn.queued.deleted" | "turn.queued.drained" | "turn.queued.sent"
                );
                return removed && status == TurnStatus::Queued;
            }
            if gap.kind == "turn.started" {
                return !(status == TurnStatus::Running || settled);
            }
            let trace = vis_tui_wire::model::TURN_STREAM_EVENTS.contains(&gap.kind.as_str());
            !(gap.trace() && if trace { trace_body } else { settled })
        });
    }

    fn elided(&mut self, data: &Value, out: &mut Update) {
        let Some(seq) = data["seq"].as_u64() else {
            return;
        };
        let kind = data["event_type"].as_str().unwrap_or_default().to_owned();
        let gap = Gap {
            view: kind
                .starts_with("view.")
                .then(|| string(&data["view_id"]))
                .flatten(),
            kind,
            turn: string(&data["turn_id"]),
            parked: false,
            tries: 0,
        };
        let queue = gap.queue();
        let view = gap.view.clone();
        self.gaps.insert((self.gap_epoch, seq), gap);
        if queue {
            self.resume_status(ResumeStatus::Blocked, out);
            self.request_queue_repair(out);
        } else {
            if let Some(id) = view {
                self.read_view_gap(&id, seq, out);
            }
            self.resume_status(ResumeStatus::Recover, out);
        }
    }

    fn prove_view(&mut self, id: &str, epoch: u64, through: u64, closed: bool) {
        self.gaps.retain(|&(at_epoch, seq), gap| {
            gap.view.as_deref() != Some(id)
                || at_epoch == epoch && seq > through
                || gap.kind == "view.close" && !closed
        });
        self.retire_view_read(id);
    }

    fn retire_view_read(&mut self, id: &str) {
        if !self
            .gaps
            .values()
            .any(|gap| gap.view.as_deref() == Some(id))
            && let Some(read) = self.view_reads.remove(id)
        {
            read.permit.cancel();
        }
    }

    fn cancel_view_reads(&mut self) {
        for read in std::mem::take(&mut self.view_reads).into_values() {
            // A queued effect can be cancelled without spending a read attempt.
            if read.permit.cancel() {
                for key in read.gaps {
                    if let Some(gap) = self.gaps.get_mut(&key) {
                        gap.tries -= 1;
                    }
                }
            }
        }
    }

    fn read_view_gap(&mut self, id: &str, through: u64, out: &mut Update) {
        let Some(stamp) = self.stamp else { return };
        if self.attach_not_live || self.view_reads.contains_key(id) {
            return;
        }
        let epoch = self.gap_epoch;
        let mut charged = Vec::new();
        for (&key @ (at_epoch, seq), gap) in &mut self.gaps {
            if gap.view.as_deref() == Some(id)
                && (at_epoch != epoch || seq <= through)
                && gap.tries < REPAIR_TURN_ATTEMPTS
            {
                gap.tries += 1;
                charged.push(key);
            }
        }
        if !charged.is_empty() {
            let permit = ReadPermit::default();
            self.view_reads.insert(
                id.into(),
                ViewRead {
                    permit: permit.clone(),
                    gaps: charged,
                },
            );
            self.send(
                out,
                SessionRequest::RecoverView {
                    id: id.into(),
                    stamp,
                    epoch,
                    through,
                    permit,
                },
            );
        }
    }

    fn retry_missed_terminals(&mut self, out: &mut Update) {
        if self.automatic_recovery || self.attach_not_live {
            return;
        }
        let stamp = self.stamp;
        let requests = self
            .pending
            .iter_mut()
            .filter_map(|pending| {
                let TerminalProof::Missing {
                    attempts,
                    attempted_at,
                    read,
                } = &mut pending.proof
                else {
                    return None;
                };
                if read.is_some() || *attempted_at == stamp || *attempts >= REPAIR_TURN_ATTEMPTS {
                    return None;
                }
                let turn_id = pending.turn.id.clone()?;
                let permit = ReadPermit::default();
                *read = Some(permit.clone());
                *attempted_at = stamp;
                *attempts += 1;
                Some(SessionRequest::Turn {
                    turn_id,
                    purpose: TurnRead::Terminal {
                        generation: pending.generation,
                        pending: Some(permit),
                    },
                })
            })
            .take(REPAIR_TURN_LIMIT)
            .collect::<Vec<_>>();
        for request in requests {
            self.send(out, request);
        }
    }

    fn recover_held_turns(&mut self, through: u64, only: Option<&str>, out: &mut Update) {
        let Some(stamp) = self.stamp else { return };
        let active = self.active_turn.as_ref().and_then(|a| a.turn.id.as_deref());
        // An unsettled replacement row already has a terminal recovery path.
        let held = self.turns.iter().map(|t| &t.id).chain(
            self.pending
                .iter()
                .filter(|p| matches!(p.proof, TerminalProof::Event { .. }))
                .map(|p| &p.turn.id),
        );
        let rows = held.filter_map(Option::as_deref).collect::<BTreeSet<_>>();
        let eligible = |(epoch, seq): (u64, u64), gap: &Gap, id: &str| {
            (epoch != self.gap_epoch || seq <= through)
                && gap.tries < REPAIR_TURN_ATTEMPTS
                && (!gap.parked || !self.automatic_recovery)
                && (gap.kind == "turn.started" && (rows.contains(id) || active == Some(id))
                    || gap.trace() && rows.contains(id) && active != Some(id))
        };
        let mut candidates = self
            .gaps
            .iter()
            .filter_map(|(&key, gap)| {
                let id = gap.turn.as_deref()?;
                (eligible(key, gap, id) && only.is_none_or(|only| only == id))
                    .then_some((gap.tries, key, id, gap.parked))
            })
            .collect::<Vec<_>>();
        candidates.sort_unstable();
        let mut selected = BTreeMap::<String, Vec<(u64, u64)>>::new();
        for (_, key, id, parked) in candidates {
            if self.trace_reads.contains(id) {
                if parked && !self.automatic_recovery {
                    self.trace_trailing.insert(id.into(), (stamp, through));
                }
                continue;
            }
            if selected.len() < REPAIR_TURN_LIMIT || selected.contains_key(id) {
                selected.entry(id.into()).or_default().push(key);
            }
        }
        for (id, keys) in selected {
            let mut trace = false;
            for key in keys {
                let gap = self.gaps.get_mut(&key).expect("selected recovery mark");
                gap.tries += 1;
                trace |= vis_tui_wire::model::TURN_STREAM_EVENTS.contains(&gap.kind.as_str());
            }
            self.trace_reads.insert(id.clone());
            self.send(
                out,
                SessionRequest::Turn {
                    turn_id: id,
                    purpose: TurnRead::Recovery { stamp, trace },
                },
            );
        }
    }

    fn restore_owned_queue(&mut self, out: &mut Update) {
        let before = self.queue.rows.clone();
        let commands = self.queue.restore_owned(&mut self.draft);
        self.remember_deletes(&before, &commands);
        self.send_queue(commands, out);
    }

    fn terminal(&mut self, turn: Turn, now: u64, out: &mut Update) {
        self.settle(turn, now, true, out);
    }

    fn settle(&mut self, turn: Turn, now: u64, read_if_empty: bool, out: &mut Update) {
        let Some(id) = turn.id.clone() else {
            return;
        };
        self.queue.remove(&id);
        if let Some(active) = &self.active_turn
            && active.turn.matches(Some(&id), turn.client_id.as_deref())
        {
            let active = self.active_turn.take().unwrap();
            let mut settled = active.turn;
            settled.trace = active.trace.entries();
            settled.merge(turn);
            if settled.status == TurnStatus::Completed
                && settled.request_kind.as_deref() != Some("council")
                && !self.agent_is_subagent
                && settled.wire["subagent"] != true
            {
                if self.focused {
                    out.effects.push(Effect::MarkSessionRead(self.id.clone()));
                } else {
                    self.unread = true;
                }
            }
            let generation = active.generation;
            if settled.status == TurnStatus::Cancelled && self.queue.rows.iter().any(|r| r.owned) {
                self.restore_owned_queue(out);
                out.notices.push(json!({
                    "notice_id": format!("queue-restored:{id}"),
                    "text": "Queue restored to input — not sent",
                    "ttl_ms": 2000,
                }));
            }
            // The reference keeps a completed turn as a parked trace until the stored
            // result arrives. The terminal event can carry the reply but omit usage and
            // trace metadata, and a reply without them is a partial frame.
            if read_if_empty
                && (settled.status == TurnStatus::Completed
                    || (settled.content.is_empty() && settled.status == TurnStatus::Failed))
            {
                self.pending.push_back(PendingTerminal {
                    turn: settled,
                    generation,
                    proof: TerminalProof::Event {
                        deadline: now.saturating_add(TERMINAL_GRACE_MS),
                    },
                });
                self.send(
                    out,
                    SessionRequest::Turn {
                        turn_id: id,
                        purpose: TurnRead::Terminal {
                            generation,
                            pending: None,
                        },
                    },
                );
            } else {
                self.commit_live_turn(settled, out);
            }
            self.text = TextBlocks::default();
            if let Some(next) = self.deferred_starts.pop_front() {
                self.start(next, now, out);
            }
            return;
        }
        if let Some(index) = self
            .pending
            .iter()
            .position(|p| p.turn.id.as_deref() == Some(&id))
        {
            let pending = &mut self.pending[index];
            pending.turn.merge(turn);
            if !pending.turn.content.is_empty() {
                let pending = self.take_pending(index);
                self.commit_live_turn(pending.turn, out);
            }
            return;
        }
        if let Some(index) = self
            .deferred_starts
            .iter()
            .position(|t| t.id.as_deref() == Some(&id))
        {
            let mut deferred = self.deferred_starts.remove(index).unwrap();
            deferred.merge(turn);
            self.commit_live_turn(deferred, out);
        } else if !turn.request.is_empty()
            || !turn.content.is_empty()
            || self.turns.iter().any(|t| t.id.as_deref() == Some(&id))
        {
            self.commit_turn(turn);
        } else {
            self.send(
                out,
                SessionRequest::Turn {
                    turn_id: id,
                    purpose: TurnRead::Terminal {
                        generation: 0,
                        pending: None,
                    },
                },
            );
        }
    }

    fn take_pending(&mut self, index: usize) -> PendingTerminal {
        let pending = self.pending.remove(index).unwrap();
        if let TerminalProof::Missing {
            read: Some(permit), ..
        } = &pending.proof
        {
            permit.cancel();
        }
        pending
    }

    fn commit_live_turn(&mut self, mut turn: Turn, out: &mut Update) {
        if !self.agent_is_subagent {
            turn.finish_content();
            if let Some(answer) = super::voice::live_answer(&turn) {
                out.voice_answers.push((self.id.clone(), answer));
            }
        }
        self.commit_turn(turn);
    }

    fn commit_turn(&mut self, mut turn: Turn) {
        let Some(id) = turn.id.as_deref() else {
            if turn.client_id.is_some() && turn.status == TurnStatus::Failed {
                self.turns.push(turn);
            }
            return;
        };
        if let Some((_, words)) = self.attachment_words.get(id) {
            merge_words(&mut turn.attachments, words);
        }
        if let Some(old) = self.turns.iter_mut().find(|t| t.id.as_deref() == Some(id)) {
            old.merge(turn);
            old.finish_content();
        } else {
            turn.finish_content();
            insert_in_order(&mut self.turns, turn);
        }
    }

    fn resume_status(&self, resume: ResumeStatus, out: &mut Update) {
        if let Some(stamp) = self.stamp {
            out.effects.push(Effect::Applied(Ack {
                session: self.id.clone(),
                stamp,
                seq: u64::try_from(self.cursor).ok(),
                resume,
            }));
        }
    }

    fn cancel_repair(&mut self) {
        self.queue_trailing = false;
        if let Some(base) = self.repair_in_flight.take() {
            base.cancel();
        }
    }

    fn retire_satisfied_queue(&mut self) {
        if !self.needs_queue_repair()
            && self
                .repair_in_flight
                .as_ref()
                .is_some_and(|base| base.queue_only)
        {
            self.cancel_repair();
            self.repair_failures = 0;
        }
    }

    fn request_queue_repair(&mut self, out: &mut Update) {
        if self.repair_in_flight.is_some() {
            self.queue_trailing = true;
        } else {
            self.request_repair(!self.cold_pending, out);
        }
    }

    fn request_repair(&mut self, queue_only: bool, out: &mut Update) {
        if self.attach_not_live || self.repair_in_flight.is_some() {
            return;
        }
        self.repair_token = self.repair_token.wrapping_add(1);
        self.repair_retry = None;
        let base = RepairBaseline {
            token: self.repair_token,
            queue: self.queue.revision,
            parts: if queue_only {
                RepairPart::Queue as u8
            } else {
                self.cold_remaining
                    | if self.needs_queue_repair() {
                        RepairPart::Queue as u8
                    } else {
                        0
                    }
            },
            epoch: self.gap_epoch,
            seen: self.cursor,
            model_revision: self.model_revision,
            extension_revision: self.extension_revision,
            queue_only,
            permit: ReadPermit::default(),
        };
        self.repair_in_flight = Some(base.clone());
        self.send(out, SessionRequest::Repair(base));
    }

    fn read_history(&mut self, page: &Value, older: bool, now: u64, out: &mut Update) {
        if !page["turns"].is_array() {
            return;
        }
        let rows = array(&page["turns"]);
        let texts = rows
            .iter()
            .filter(|row| row["request_kind"] != "council")
            .filter_map(|row| row["request"].as_str().filter(|s| !s.is_empty()));
        if self.history_enabled() {
            if older {
                self.history.prepend(texts);
            } else if !self.history_loaded {
                if self.history.entries().is_empty() {
                    self.history.hydrate(texts);
                } else {
                    self.history.prepend(texts);
                }
                self.history_loaded = true;
            }
        }
        if older || self.oldest_offset.is_none() {
            let offset = page["offset"].as_u64().unwrap_or_default();
            self.oldest_offset = Some(offset);
            self.has_older = offset > 0 && page["has_more"] == true;
        }
        let was_blocked = self.resume_blocked();
        let mut window = Vec::new();
        let mut first = None;
        for row in rows {
            let status = TurnStatus::from_wire(&row["status"]).unwrap_or(TurnStatus::Completed);
            self.prove_turn(&row, status, true);
            if !status.is_terminal() {
                continue;
            }
            let mut turn = Turn::from_wire(&row, status);
            let id = turn.id.as_deref();
            let client_id = turn.client_id.as_deref();
            if let Some(active) = self
                .active_turn
                .as_ref()
                .filter(|a| a.turn.matches(id, client_id))
            {
                if older || self.cold_missed_turn != Some(active.generation) {
                    continue;
                }
                // A cold transcript can prove a missed terminal even if the
                // snapshot's stored-turn probe failed. Keep its window order.
                self.settle(turn.clone(), now, false, out);
            }
            if let Some(index) = self
                .pending
                .iter()
                .position(|p| p.turn.matches(id, client_id))
            {
                if older || id.is_none() {
                    continue;
                }
                if matches!(self.pending[index].proof, TerminalProof::Missing { .. }) {
                    // A replacement snapshot moves the prior running turn out of the
                    // active slot. The cold page can prove it ended without the by-ID read.
                    let mut pending = self.take_pending(index).turn;
                    pending.merge(turn);
                    turn = pending;
                } else {
                    // A parked live reply: the stored row gives its metadata. Keep
                    // the live body and the window order.
                    let pending = self.take_pending(index).turn;
                    turn.merge(pending);
                    if !self.agent_is_subagent
                        && let Some(answer) = super::voice::live_answer(&turn)
                    {
                        out.voice_answers.push((self.id.clone(), answer));
                    }
                }
            }
            let id = turn.id.as_deref();
            let client_id = turn.client_id.as_deref();
            if let Some(index) = self.turns.iter().position(|t| t.matches(id, client_id)) {
                first = Some(first.map_or(index, |previous: usize| previous.min(index)));
                let old = self.turns.remove(index);
                // A page may have started before this row settled on the stream.
                // Preserve the live body; use canonical data to fill missing data.
                turn.merge(old);
            }
            turn.finish_content();
            window.push(turn);
        }
        // The gateway window is oldest first. Positions repeat after a state
        // boundary and must not be used to sort a transcript.
        let at = first.unwrap_or(if older { 0 } else { self.turns.len() });
        self.turns.splice(at..at, window);
        if was_blocked && !self.resume_blocked() {
            self.update_resume(out);
        }
    }

    fn repair(
        &mut self,
        base: RepairBaseline,
        result: Result<Value, String>,
        now: u64,
        out: &mut Update,
    ) {
        if self
            .repair_in_flight
            .as_ref()
            .is_none_or(|current| current.token != base.token)
        {
            return;
        }
        self.repair_in_flight = None;
        let mut data = result.unwrap_or_default();
        let mut base = base;
        if let Some(floor) = ReplayFloor::from_snapshot(&data) {
            if self.attach_epoch.as_deref() == Some(&floor.epoch) {
                // The baseline proves only events already seen on this stream.
                base.seen = base.seen.min(floor.cursor as i64);
            } else {
                data = Value::Null;
            }
        }
        if self.cold_catalogs && !base.queue_only && data["model_settings"].is_object() {
            self.cold_catalogs = false;
            self.apply_catalogs(&data, (base.model_revision, base.extension_revision), out);
        }
        let mut failed = base.parts;
        if base.needs(RepairPart::History) && data["history"]["turns"].is_array() {
            self.read_history(&data["history"], false, now, out);
            failed &= !(RepairPart::History as u8);
        }
        for (part, key, saved) in [
            (RepairPart::Live, "live", &mut self.cold_views.live),
            (RepairPart::Input, "input", &mut self.cold_views.input),
        ] {
            if base.needs(part)
                && let Some(rows) = data[key].as_array()
            {
                saved.clone_from(rows);
                failed &= !(part as u8);
            }
        }
        let through = u64::try_from(base.seen).ok();
        for (part, seen) in [
            (RepairPart::Live, &mut self.cold_views.live_seen),
            (RepairPart::Input, &mut self.cold_views.input_seen),
        ] {
            if base.needs(part) && failed & part as u8 == 0 {
                *seen = through;
            }
        }
        let queue = if base.queue_only {
            &data
        } else {
            &data["queue"]
        };
        if base.needs(RepairPart::Queue) && queue["turns"].is_array() {
            failed &= !(RepairPart::Queue as u8);
            if self.queue.revision == base.queue {
                self.queue.paused = present(&queue["queue_paused"]);
            }
            let rows = array(&queue["turns"]);
            for row in &rows {
                self.prove_turn(row, TurnStatus::Queued, false);
            }
            // The queue read started after this mark. Absence proves an
            // elided removal, not an elided enqueue or start.
            let queued = rows
                .iter()
                .filter_map(|row| row["turn_id"].as_str().or_else(|| row["id"].as_str()))
                .collect::<BTreeSet<_>>();
            self.gaps.retain(|(epoch, seq), gap| {
                if *epoch == base.epoch && base.seen >= 0 && *seq <= base.seen as u64 {
                    if matches!(
                        gap.kind.as_str(),
                        "turn.queued.deleted" | "turn.queued.drained" | "turn.queued.sent"
                    ) {
                        return gap.turn.as_deref().is_none_or(|id| queued.contains(id));
                    }
                    if matches!(
                        gap.kind.as_str(),
                        "queue.paused" | "queue.resumed" | "turn.queued.moved"
                    ) {
                        return false;
                    }
                }
                true
            });
            let rows = rows
                .into_iter()
                .filter(|row| {
                    let id = row["turn_id"].as_str().or_else(|| row["id"].as_str());
                    !self
                        .turns
                        .iter()
                        .any(|turn| id.is_some() && turn.id.as_deref() == id)
                        && !self.active_turn.as_ref().is_some_and(|active| {
                            active.turn.matches(id, row["idempotency_key"].as_str())
                        })
                })
                .collect::<Vec<_>>();
            let commands = self.queue.repair(&rows, base.queue);
            self.send_queue(commands, out);
            self.queue_unconfirmed = false;
        }
        if self.cold_pending && !base.queue_only {
            self.cold_remaining &= !(base.parts & !failed);
            let views = (RepairPart::Live as u8) | (RepairPart::Input as u8);
            if base.parts & views & !failed != 0 && self.cold_remaining & views == 0 {
                let views = std::mem::take(&mut self.cold_views);
                self.views.repair(&views.live, &views.input, views.revision);
                if let Some(through) = views.live_seen {
                    self.prove_cold_views(&views.live, through);
                }
                if let Some(through) = views.input_seen {
                    self.prove_input_opens(&views.input, through);
                }
            }
            if self.cold_remaining == 0 {
                self.finish_cold_baseline(out);
            }
        }
        // A trigger during the flight needs at most one trailing read. Do
        // not run it if another source already supplied the proof.
        let trailing = std::mem::take(&mut self.queue_trailing) && self.needs_queue_repair();
        if trailing && failed == 0 {
            self.repair_failures = 0;
            self.request_repair(!self.cold_pending, out);
        } else if (failed != 0 || self.needs_queue_repair())
            && (self.repair_failures < 2 || trailing)
        {
            self.repair_failures = self.repair_failures.saturating_add(1).min(2);
            self.repair_retry = Some((
                now.saturating_add(REPAIR_RETRY_MS << (self.repair_failures - 1)),
                !self.cold_pending,
            ));
        } else if failed == 0 && !self.needs_queue_repair() {
            self.repair_failures = 0;
        }
        if failed == 0 {
            self.update_resume(out);
            if !self.cold_pending
                && !self.automatic_recovery
                && self.gaps.values().any(|gap| {
                    !gap.parked && !gap.queue() && gap.kind != "turn.started" && gap.view.is_none()
                })
            {
                self.resume_status(ResumeStatus::Recover, out);
            }
        }
        out.repaint = true;
    }

    fn prove_input_opens(&mut self, rows: &[Value], through: u64) {
        let ids = rows.iter().filter_map(view_id).collect::<BTreeSet<_>>();
        self.gaps.retain(|&(epoch, seq), gap| {
            gap.kind != "view.open"
                || (epoch == self.gap_epoch && seq > through)
                || gap.view.as_deref().is_none_or(|id| !ids.contains(id))
        });
        for id in ids {
            self.retire_view_read(id);
        }
    }

    fn prove_cold_views(&mut self, rows: &[Value], through: u64) {
        for row in rows {
            if let Some(id) = view_id(row)
                && full_view(row)
                && self
                    .views
                    .live
                    .get(id)
                    .is_some_and(|view| !view.behind && &view.data == row)
            {
                self.prove_view(id, self.gap_epoch, through, row["is_closed"] == true);
            }
        }
    }

    fn finish_cold_baseline(&mut self, out: &mut Update) {
        self.cold_pending = false;
        self.cold_missed_turn = None;
        self.retry_missed_terminals(out);
        if let Some(seq) = self.cold_seq.take() {
            self.recover_held_turns(seq, None, out);
            let views = self
                .gaps
                .iter()
                .filter_map(|(&(epoch, at), gap)| {
                    (epoch != self.gap_epoch || at <= seq)
                        .then_some(gap.view.as_deref())
                        .flatten()
                })
                .collect::<BTreeSet<_>>()
                .into_iter()
                .map(str::to_owned)
                .collect::<Vec<_>>();
            for id in views {
                self.read_view_gap(&id, seq, out);
            }
            let active = self
                .active_turn
                .as_ref()
                .and_then(|turn| turn.turn.id.as_deref());
            let loaded = self
                .turns
                .iter()
                .chain(self.pending.iter().map(|pending| &pending.turn))
                .filter_map(|turn| turn.id.as_deref())
                .collect::<BTreeSet<_>>();
            self.gaps.retain(|(epoch, at), gap| {
                if (*epoch == self.gap_epoch && *at > seq)
                    || gap.queue()
                    || gap.kind == "turn.started"
                    || gap.view.is_some()
                {
                    return true;
                }
                if !gap.trace() {
                    return true; // A baseline is not proof of an unrelated frame.
                }
                let Some(id) = gap.turn.as_deref() else {
                    return true; // Missing identity is not proof of an off-window turn.
                };
                if Some(id) == active {
                    return true; // An active turn can still supply stream proof.
                }
                if loaded.contains(id) {
                    gap.parked = true;
                    return true;
                }
                false // The identified settled row is outside the loaded window.
            });
        }
    }

    fn read_provider_limits(&mut self, provider: String, now: u64, out: &mut Update) {
        let revision = self.limits_revision.entry(provider.clone()).or_default();
        *revision = revision.wrapping_add(1);
        let revision = *revision;
        if self.model.as_ref().and_then(|m| m["provider"].as_str()) == Some(provider.as_str()) {
            self.limits_poll = Some((provider.clone(), now));
        }
        self.send(out, SessionRequest::ProviderLimits { provider, revision });
    }

    /// Run a local `/secrets` command: ask the gateway for the rows, or delete one.
    fn secrets_command(&mut self, command: super::secrets::Command, out: &mut Update) {
        match command {
            super::secrets::Command::List => self.send(out, SessionRequest::Secrets),
            super::secrets::Command::Delete(name) => {
                self.send(out, SessionRequest::SecretDelete { name });
            }
        }
    }

    /// Keep the `secret_info` rows of an answer or an event, newest row per name.
    fn keep_secrets(&mut self, rows: &[Value]) {
        for row in rows {
            let Some(name) = row["name"].as_str() else {
                continue;
            };
            match self
                .secrets
                .iter_mut()
                .find(|have| have["name"].as_str() == Some(name))
            {
                Some(have) => *have = row.clone(),
                None => self.secrets.push(row.clone()),
            }
        }
    }

    /// Masking took something out of a request or a tool result: keep the rows and
    /// name what was taken, so the person sees what the model no longer holds.
    fn secrets_stored(&mut self, data: &Value) {
        let Some(rows) = data["secrets"].as_array() else {
            return;
        };
        self.keep_secrets(rows);
        if let Some(text) = super::secrets::kept(rows) {
            self.notice = Some(text);
        }
    }

    fn limits_deadline(&self, now: u64) -> Option<(&str, u64)> {
        let provider = self.model.as_ref()?.get("provider")?.as_str()?;
        self.focused.then(|| {
            let at = self.limits_poll.as_ref().map_or(now, |(last, when)| {
                if last == provider {
                    when.saturating_add(LIMITS_REFRESH_MS)
                } else {
                    now
                }
            });
            (provider, at)
        })
    }

    fn repair_deadline(&self) -> Option<u64> {
        self.repair_retry
            .filter(|_| {
                self.repair_in_flight.is_none() && (self.cold_pending || self.needs_queue_repair())
            })
            .map(|(at, _)| at)
    }

    fn probe_deadline(&self, active: &ActiveTurn) -> Option<u64> {
        // The watchdog checks only a known active turn after a silent stream.
        // Unlike elision recovery it does not refresh the attach or transcript.
        active.turn.id.as_ref()?;
        Some(
            active
                .local_started_ms
                .saturating_add(PROBE_ARM_MS)
                .max(
                    self.last_stream_ms
                        .unwrap_or_default()
                        .max(active.local_started_ms)
                        .saturating_add(STREAM_SILENCE_MS),
                )
                .max(
                    active
                        .last_probe_ms
                        .map_or(0, |at| at.saturating_add(STREAM_SILENCE_MS)),
                ),
        )
    }

    pub(super) fn next_tick_ms(&self, now: u64) -> Option<u64> {
        let turn = self.active_turn.as_ref().and_then(|active| {
            if let Some(since) = active.cancelling_since_ms {
                Some(since.saturating_add(CANCEL_RETRY_MS))
            } else {
                self.probe_deadline(active)
            }
        });
        self.pending
            .iter()
            .filter_map(|pending| match pending.proof {
                TerminalProof::Event { deadline } => Some(deadline),
                TerminalProof::Missing { .. } => None,
            })
            .chain(turn)
            .chain(self.repair_deadline())
            .chain(self.limits_deadline(now).map(|(_, at)| at))
            .min()
    }

    pub(crate) fn tick(&mut self, now: u64, out: &mut Update) {
        if let Some((provider, at)) = self.limits_deadline(now)
            && now >= at
        {
            self.read_provider_limits(provider.to_owned(), now, out);
        }
        if let Some((at, queue_only)) = self.repair_retry
            && now >= at
            && self.repair_in_flight.is_none()
        {
            self.repair_retry = None;
            if self.cold_pending || self.needs_queue_repair() {
                self.request_repair(queue_only, out);
            }
        }
        let mut i = 0;
        while i < self.pending.len() {
            if matches!(self.pending[i].proof, TerminalProof::Event { deadline } if now >= deadline)
            {
                let pending = self.take_pending(i);
                self.commit_live_turn(pending.turn, out);
                out.repaint = true;
            } else {
                i += 1;
            }
        }
        let probe_due = self
            .active_turn
            .as_ref()
            .and_then(|active| self.probe_deadline(active))
            .is_some_and(|at| now >= at);
        if let Some(active) = &mut self.active_turn {
            let generation = active.generation;
            if let Some(since) = active.cancelling_since_ms {
                if now.saturating_sub(since) >= CANCEL_RETRY_MS {
                    active.cancelling_since_ms = Some(now);
                    let request = active
                        .turn
                        .id
                        .clone()
                        .map(|turn_id| SessionRequest::Cancel {
                            turn_id,
                            generation,
                        })
                        .or_else(|| {
                            active
                                .turn
                                .client_id
                                .clone()
                                .filter(|id| self.queue.owns(Some(id)))
                                .map(|owner_key| SessionRequest::CancelCurrent {
                                    owner_key,
                                    generation,
                                })
                        });
                    if let Some(request) = request {
                        self.send(out, request);
                    }
                }
            } else if probe_due && let Some(id) = active.turn.id.clone() {
                active.last_probe_ms = Some(now);
                self.send(
                    out,
                    SessionRequest::Turn {
                        turn_id: id,
                        purpose: TurnRead::Probe { generation },
                    },
                );
            }
        }
    }

    fn refused_cancel(data: &Value) -> bool {
        data["accepted"] == false
            || matches!(
                data["cancel_error"].as_str(),
                Some("turn-not-found" | "not-running" | "no-running-turn")
            )
    }

    pub(crate) fn response(
        &mut self,
        request: SessionRequest,
        result: Result<Value, String>,
        now: u64,
        out: &mut Update,
    ) {
        match request {
            SessionRequest::Repair(base) => self.repair(base, result, now, out),
            SessionRequest::Vc => {
                // A session.vc event can be newer than this answer.
                if let Ok(vc) = result
                    && vc.is_object()
                    && vc["computed_at"].as_u64() >= self.vc["computed_at"].as_u64()
                {
                    self.vc = vc;
                }
            }
            SessionRequest::Secrets => {
                if let Ok(list) = result
                    && let Some(rows) = list["secrets"].as_array()
                {
                    self.secrets.clear();
                    self.keep_secrets(rows);
                    self.notice = Some(super::secrets::line(&self.secrets));
                }
            }
            SessionRequest::SecretDelete { name } => match result {
                Ok(Value::Bool(true)) => {
                    self.secrets
                        .retain(|row| row["name"].as_str() != Some(name.as_str()));
                    self.notice = Some(format!("secret removed: {name}"));
                }
                Ok(_) => self.notice = Some(format!("No secret named {name}.")),
                Err(error) => self.notice = Some(error),
            },
            SessionRequest::ProbeOwnedTurn {
                owner_key,
                generation,
            } => {
                if self.active_turn.as_ref().is_some_and(|active| {
                    active.generation == generation
                        && active.turn.client_id.as_deref() == Some(&owner_key)
                }) && let Ok(row) = result
                    && let Some(
                        status @ (TurnStatus::Completed
                        | TurnStatus::Failed
                        | TurnStatus::Cancelled),
                    ) = TurnStatus::from_wire(&row["status"])
                {
                    self.terminal(Turn::from_wire(&row, status), now, out);
                }
            }
            SessionRequest::History { .. } => {
                self.reading_older = false;
                if let Ok(page) = result {
                    self.read_history(&page, true, now, out);
                }
            }
            SessionRequest::Submit { row } => self.submitted(*row, result, now, out),
            SessionRequest::Queue(command) => self.queue_response(command, result, out),
            SessionRequest::Cancel {
                turn_id,
                generation,
            } => {
                let matches = self.active_turn.as_ref().is_some_and(|active| {
                    active.generation == generation && active.turn.id.as_deref() == Some(&turn_id)
                });
                if matches {
                    match result {
                        Ok(data)
                            if data["status"] == "cancelling" || data["status"] == "deleted" =>
                        {
                            let row = json!({"turn_id":turn_id});
                            self.terminal(Turn::from_wire(&row, TurnStatus::Cancelled), now, out);
                        }
                        Ok(data) if Self::refused_cancel(&data) => {
                            if let Some(active) = &mut self.active_turn {
                                active.cancelling_since_ms = None;
                            }
                            self.send(
                                out,
                                SessionRequest::Turn {
                                    turn_id,
                                    purpose: TurnRead::Probe { generation },
                                },
                            );
                        }
                        _ => {}
                    }
                }
            }
            SessionRequest::CancelCurrent {
                owner_key,
                generation,
            } => {
                if let Some(active) = &mut self.active_turn
                    && active.generation == generation
                {
                    match result {
                        Ok(data) if data["status"] == "cancelling" => {
                            if let Some(id) = string(&data["turn_id"]) {
                                // The owner key already proved this is our turn. The receipt gives its id.
                                active.turn.id = Some(id.clone());
                                self.response(
                                    SessionRequest::Cancel {
                                        turn_id: id,
                                        generation,
                                    },
                                    Ok(data),
                                    now,
                                    out,
                                );
                            }
                        }
                        Ok(data) if Self::refused_cancel(&data) => {
                            active.cancelling_since_ms = None;
                            self.send(
                                out,
                                SessionRequest::ProbeOwnedTurn {
                                    owner_key,
                                    generation,
                                },
                            );
                        }
                        _ => {}
                    }
                }
            }
            SessionRequest::CancelTask { id, before } => {
                if let Some(index) = self.tasks.rows.iter().position(|row| row["id"] == id)
                    && !result.as_ref().is_ok_and(|value| value["accepted"] == true)
                {
                    self.tasks.pending.remove(&id);
                    let current = &self.tasks.rows[index];
                    match result {
                        Ok(value) if *current == before => {
                            if let Some(row) = value.get("row") {
                                if row["state"] == "running" {
                                    self.tasks.rows[index] = row.clone();
                                } else {
                                    self.tasks.rows.remove(index);
                                }
                            }
                        }
                        Err(_) if current["cancel_reason"].is_null() => {
                            let name = before["name"].as_str().unwrap_or(&id);
                            self.notice = Some(format!("Could not cancel {name}"));
                        }
                        _ => {}
                    }
                }
            }
            SessionRequest::CancelDetached | SessionRequest::DrainIdle => {}
            SessionRequest::Turn { turn_id, purpose } => {
                self.turn_read(&turn_id, purpose, result, now, out)
            }
            SessionRequest::AttachmentWords { turn_id, seq } => {
                if self.attachment_requests.get(&turn_id) == Some(&seq)
                    && let Ok(data) = result
                {
                    let words = array(&data["attachments"]);
                    self.attachment_words
                        .insert(turn_id.clone(), (seq, words.clone()));
                    self.attachment_requests.remove(&turn_id);
                    if let Some(active) = &mut self.active_turn
                        && active.turn.id.as_deref() == Some(&turn_id)
                    {
                        merge_words(&mut active.turn.attachments, &words);
                    }
                    if let Some(turn) = self
                        .turns
                        .iter_mut()
                        .find(|t| t.id.as_deref() == Some(&turn_id))
                    {
                        merge_words(&mut turn.attachments, &words);
                    }
                    if let Some(row) = self
                        .queue
                        .rows
                        .iter_mut()
                        .find(|t| t.turn_id.as_deref() == Some(&turn_id))
                    {
                        merge_words(&mut row.draft.attachments, &words);
                    }
                }
            }
            SessionRequest::RecoverView {
                id,
                stamp,
                epoch,
                through,
                permit,
            } => {
                if self.stamp != Some(stamp)
                    || self.view_reads.get(&id).map(|read| &read.permit) != Some(&permit)
                {
                    return;
                }
                self.view_reads.remove(&id);
                let still_needed = self.gaps.iter().any(|(&(e, seq), gap)| {
                    gap.view.as_deref() == Some(id.as_str()) && (e != epoch || seq <= through)
                });
                if still_needed && let Ok(data) = result {
                    let view = &data["view"];
                    if full_view(view) && view_id(view) == Some(id.as_str()) {
                        self.views.apply(ViewMsg::Open {
                            kind: "live".into(),
                            data: view.clone(),
                        });
                        self.prove_view(&id, epoch, through, view["is_closed"] == true);
                        self.update_resume(out);
                    }
                }
                // A later mark may have arrived while this view read was running.
                if let Some(later) = self
                    .gaps
                    .iter()
                    .filter_map(|(&(e, seq), gap)| {
                        (e == epoch && seq > through && gap.view.as_deref() == Some(&id))
                            .then_some(seq)
                    })
                    .max()
                {
                    self.read_view_gap(&id, later, out);
                }
            }
            SessionRequest::View {
                id,
                revision,
                since,
            } => {
                if revision == self.views.revision
                    && (since < 0 || self.views.live.contains_key(&id))
                    && let Ok(mut data) = result
                {
                    if data.is_object() && data["view_id"].is_null() {
                        data["view_id"] = json!(id);
                    }
                    self.views.apply(ViewMsg::Open {
                        kind: "live".into(),
                        data,
                    });
                }
            }
            SessionRequest::ProviderLimits { provider, revision } => {
                if self.limits_revision.get(&provider) == Some(&revision) {
                    match result {
                        Ok(data) => {
                            let data = data.get("report").unwrap_or(&data).clone();
                            self.provider_limits.insert(provider, data);
                        }
                        Err(_) => {
                            self.provider_limits.entry(provider).or_insert_with(|| json!({"status":"error","error":{"message":"could not load limits"}}));
                        }
                    }
                }
            }
            SessionRequest::RefreshModel { revision } => {
                if revision == self.model_revision
                    && let Ok(data) = result
                {
                    self.apply_model(&data, false, out);
                }
            }
            SessionRequest::ModelDetails { revision, route } => {
                if revision == self.model_revision
                    && self.model.as_ref().unwrap_or(&Value::Null) == &route
                    && let Ok(details) = result
                {
                    if route.is_null() {
                        self.no_provider = details["no_provider"] == true;
                    } else {
                        self.model = Some(details);
                    }
                }
            }
            SessionRequest::Subagents { revision } => {
                if revision == self.subagents_revision
                    && let Ok(row) = result
                {
                    self.subagents_enabled = row["enabled"] == true;
                }
            }
            SessionRequest::ToggleThinkingSummary => {
                if let Ok(row) = result
                    && let Some(enabled) =
                        row["value"].as_bool().or_else(|| row["enabled"].as_bool())
                    && let Some(model) = self
                        .model
                        .as_mut()
                        .filter(|model| model["thinking_summary"].is_boolean())
                {
                    model["thinking_summary"] = Value::Bool(enabled);
                }
            }
            SessionRequest::Keybindings { revision } => {
                if revision == self.extension_revision
                    && let Ok(Value::Array(rows)) = result
                {
                    self.keybindings = rows;
                }
            }
            SessionRequest::Slashes { revision } => {
                if revision == self.extension_revision
                    && let Ok(data) = result
                {
                    self.apply_slashes(data);
                }
            }
        }
        out.repaint = true;
    }

    fn submitted(
        &mut self,
        row: QueueRow,
        result: Result<Value, String>,
        now: u64,
        out: &mut Update,
    ) {
        let Some(cid) = row.client_id.clone() else {
            return;
        };
        let direct = self
            .active_turn
            .as_ref()
            .is_some_and(|a| a.turn.client_id.as_deref() == Some(&cid));
        let mut data = match result {
            Ok(value) => value,
            Err(error) => {
                if self.queue.is_retracted(Some(&cid))
                    || self
                        .turns
                        .iter()
                        .any(|t| t.client_id.as_deref() == Some(&cid))
                {
                    return;
                }
                if direct {
                    let active = self
                        .active_turn
                        .take()
                        .expect("direct submit has an active turn");
                    let mut turn = active.turn;
                    turn.status = TurnStatus::Failed;
                    turn.content = vec![error_block(&cid, &error)];
                    turn.wire["duration_ms"] = json!(now.saturating_sub(active.local_started_ms));
                    turn.wire["client_completed_at"] = json!(now);
                    self.commit_turn(turn);
                    if !self.draft.is_dirty() {
                        self.draft = row.draft;
                    }
                    self.text = TextBlocks::default();
                    return;
                } else if let Some(found) = self
                    .queue
                    .rows
                    .iter_mut()
                    .find(|r| r.client_id.as_deref() == Some(&cid))
                {
                    found.awaiting_ack = false;
                }
                self.notice = Some(error);
                return;
            }
        };
        if !data.is_object() {
            return;
        }
        if data["idempotency_key"].is_null() {
            data["idempotency_key"] = json!(cid);
        }
        let status = TurnStatus::from_wire(&data["status"]).unwrap_or(TurnStatus::Running);
        let accepted_id = data["turn_id"]
            .as_str()
            .or_else(|| data["id"].as_str())
            .map(str::to_owned);
        if let Some(id) = accepted_id.as_ref() {
            let known = self.turns.iter().any(|turn| turn.id.as_ref() == Some(id))
                || self
                    .queue
                    .rows
                    .iter()
                    .any(|row| row.turn_id.as_ref() == Some(id) && !row.awaiting_ack)
                || (status != TurnStatus::Queued
                    && self
                        .active_turn
                        .as_ref()
                        .is_some_and(|active| active.turn.id.as_ref() == Some(id)));
            if !known {
                self.accepted.insert(id.clone());
            }
        }
        let complete = data["request"].is_string() && !(status == TurnStatus::Queued && direct);
        if complete {
            self.prove_turn(
                &data,
                status,
                status.is_terminal() && data["content"].is_array(),
            );
        }
        if accepted_id
            .as_ref()
            .is_some_and(|id| self.accepted.contains(id))
        {
            if self.repair_in_flight.is_some() {
                self.queue_trailing = true;
            } else if self.repair_retry.is_none() {
                self.repair_retry = Some((now.saturating_add(REPAIR_RETRY_MS), !self.cold_pending));
            }
        }
        match status {
            TurnStatus::Running => {
                self.start(Turn::from_wire(&data, status), now, out);
            }
            TurnStatus::Queued if direct => {
                if let Some(id) = data["turn_id"].as_str() {
                    let active = self
                        .active_turn
                        .as_mut()
                        .expect("direct submit has an active turn");
                    // A direct submit owns the answer placeholder even before the gateway starts it.
                    if active.turn.id.is_none() {
                        active.turn.id = Some(id.to_owned());
                    }
                }
            }
            TurnStatus::Queued => self.queued(&data, out),
            _ => self.terminal(Turn::from_wire(&data, status), now, out),
        }
    }

    fn queue_response(
        &mut self,
        command: QueueCommand,
        result: Result<Value, String>,
        out: &mut Update,
    ) {
        let failed = !result.as_ref().is_ok_and(|data| data["accepted"] != false);
        if let QueueCommand::FetchThenDelete(id) = &command {
            if let Ok(data) = &result
                && let Some((_, row)) = self.queue_deletes.get(id)
            {
                let mut restored = row.draft.clone();
                restored.attachments = array(&data["attachments"])
                    .into_iter()
                    .filter(|a| a["base64"].as_str().is_some_and(|b| !b.is_empty()))
                    .collect();
                self.draft.append_queued(restored);
            } else if result.is_err() {
                self.notice =
                    Some("The images of this message did not load. It stays queued.".into());
            }
            let id = id.clone();
            return self.queue_response(
                QueueCommand::Delete(id),
                result.map(|d| d["deleted"].clone()),
                out,
            );
        }
        match command {
            QueueCommand::Delete(id) => {
                if let Some((position, row)) = self.queue_deletes.remove(&id)
                    && failed
                {
                    let terminal = result.as_ref().is_ok_and(|data| {
                        matches!(
                            data["turn_status"].as_str(),
                            Some(
                                "running"
                                    | "completed"
                                    | "failed"
                                    | "cancelled"
                                    | "sent"
                                    | "deleted"
                            )
                        )
                    });
                    if !terminal {
                        self.queue.refuse_delete(&id);
                        self.queue
                            .rows
                            .insert(position.min(self.queue.rows.len()), row);
                    }
                }
            }
            QueueCommand::Deliver { turn_id, delivery } => {
                if let Some(old) = self.queue_delivery.remove(&turn_id)
                    && failed
                    && let Some(row) = self.queue.rows.iter_mut().find(|row| {
                        row.turn_id.as_deref() == Some(&turn_id) && row.delivery == delivery
                    })
                {
                    row.delivery = old;
                }
            }
            QueueCommand::Move { .. } if failed => {
                // A failed write does not prove that the gateway kept the old order.
                self.queue_unconfirmed = true;
                self.resume_status(ResumeStatus::Blocked, out);
                self.request_queue_repair(out);
            }
            QueueCommand::SendNow if failed => {
                for row in &mut self.queue.rows {
                    if let Some(old) = row
                        .turn_id
                        .as_deref()
                        .and_then(|id| self.queue_delivery.remove(id))
                    {
                        row.delivery = old;
                    }
                }
            }
            _ => {}
        }
    }

    fn recover_stored_turn(&mut self, id: &str, data: Value, out: &mut Update) {
        let Some(status) = TurnStatus::from_wire(&data["status"]).filter(|s| s.is_terminal())
        else {
            return;
        };
        let restored = Turn::from_wire(&data, status);
        if restored.id.as_deref() != Some(id) {
            return;
        }
        if let Some(row) = self
            .turns
            .iter_mut()
            .find(|row| row.id.as_deref() == Some(id))
        {
            row.merge(restored);
            row.finish_content();
        } else if let Some(pending) = self
            .pending
            .iter_mut()
            .find(|row| row.turn.id.as_deref() == Some(id))
        {
            pending.turn.merge(restored);
        } else if let Some(active) = self
            .active_turn
            .as_mut()
            .filter(|row| row.turn.id.as_deref() == Some(id))
        {
            active.trace.repair(restored.trace.clone());
            active.turn.merge(restored);
        } else {
            return; // A by-ID recovery is not a transcript row insertion.
        }
        self.prove_turn(&data, status, true);
        self.update_resume(out);
        out.repaint = true;
    }

    fn turn_read(
        &mut self,
        id: &str,
        purpose: TurnRead,
        result: Result<Value, String>,
        now: u64,
        out: &mut Update,
    ) {
        if let TurnRead::Recovery { stamp, .. } = purpose {
            // Keep the slot until its result arrives, also across attach changes.
            // Stale data must not replace the current generation.
            if !self.trace_reads.remove(id) {
                return;
            }
            let trailing = self.trace_trailing.remove(id);
            if self.stamp == Some(stamp)
                && !self.attach_not_live
                && let Ok(data) = result
            {
                self.recover_stored_turn(id, data, out);
            }
            if let Some((stamp, through)) = trailing
                && self.stamp == Some(stamp)
                && !self.attach_not_live
            {
                self.recover_held_turns(through, Some(id), out);
            }
            return;
        }
        if let TurnRead::Terminal {
            generation,
            pending: Some(permit),
        } = &purpose
        {
            let proof = self
                .pending
                .iter_mut()
                .find(|p| p.generation == *generation && p.turn.id.as_deref() == Some(id))
                .map(|p| &mut p.proof);
            let Some(TerminalProof::Missing { read, .. }) = proof else {
                return;
            };
            if read.as_ref() != Some(permit) {
                return;
            }
            *read = None;
        }
        let Ok(data) = result else {
            if matches!(purpose, TurnRead::Earlier { generation, before } if self.earlier_before == Some(before) && self.active_turn.as_ref().is_some_and(|a| a.generation == generation))
            {
                self.earlier_reading = false;
            }
            return;
        };
        match purpose {
            TurnRead::Recovery { .. } => unreachable!(),
            TurnRead::Earlier { generation, before } => {
                if let Some(active) = &mut self.active_turn
                    && active.generation == generation
                    && active.turn.id.as_deref() == Some(id)
                    && self.earlier_before == Some(before)
                {
                    let entries = resume(&array(&data["iterations"]), false)
                        .into_iter()
                        .filter(|entry| entry.position < before)
                        .collect();
                    active.trace.repair(entries);
                    self.earlier_reading = false;
                    if active
                        .trace
                        .entries()
                        .iter()
                        .filter(|e| e.position < before && e.done)
                        .count()
                        >= before
                    {
                        self.earlier_before = None;
                    }
                }
            }
            TurnRead::Seed { generation } => {
                if let Some(active) = &mut self.active_turn
                    && active.generation == generation
                    && active.turn.id.as_deref() == Some(id)
                {
                    let restored = Turn::from_wire(&data, TurnStatus::Running);
                    if data["request"].is_string() {
                        active.turn.request = restored.request;
                        active.turn.request_preview = restored.request_preview;
                    }
                    if data["attachments"].is_array() {
                        active.turn.attachments = restored.attachments;
                    }
                    if data["council"].is_object() {
                        active.turn.council = restored.council;
                    }
                }
            }
            TurnRead::Probe { generation } => {
                if generation != 0
                    && !self.active_turn.as_ref().is_some_and(|a| {
                        a.generation == generation && a.turn.id.as_deref() == Some(id)
                    })
                {
                    return;
                }
                if let Some(status) = TurnStatus::from_wire(&data["status"]) {
                    let turn = Turn::from_wire(&data, status);
                    let was_blocked = self.resume_blocked();
                    if status.is_terminal() || (status == TurnStatus::Running && generation == 0) {
                        self.prove_turn(&data, status, true);
                    }
                    if status.is_terminal() {
                        self.terminal(turn, now, out);
                    } else if status == TurnStatus::Running && generation == 0 {
                        self.start(turn, now, out);
                    }
                    if was_blocked && !self.resume_blocked() {
                        self.update_resume(out);
                    }
                }
            }
            TurnRead::Terminal { generation, .. } => {
                let Some(status) =
                    TurnStatus::from_wire(&data["status"]).filter(|s| s.is_terminal())
                else {
                    return;
                };
                let row = Turn::from_wire(&data, status);
                if row.id.as_deref() != Some(id) {
                    return;
                }
                let was_blocked = self.resume_blocked();
                self.prove_turn(&data, status, true);
                if let Some(index) = self
                    .pending
                    .iter()
                    .position(|p| p.generation == generation && p.turn.id.as_deref() == Some(id))
                {
                    let mut pending = self.take_pending(index);
                    let trace = pending.turn.trace.clone();
                    pending.turn.merge(row);
                    if !covers_trace(&pending.turn.trace, &trace) {
                        pending.turn.trace = trace;
                    }
                    self.commit_live_turn(pending.turn, out);
                } else {
                    self.commit_turn(row);
                }
                if was_blocked && !self.resume_blocked() {
                    self.update_resume(out);
                }
            }
        }
    }
}

fn error_block(id: &str, error: &str) -> Value {
    let message = error.strip_prefix("ERROR:").unwrap_or(error).trim_start();
    json!({"id":format!("error-{id}"), "type":"error", "code":"turn_failed", "message":format!("ERROR: {message}")})
}

fn merge_words(attachments: &mut [Value], words: &[Value]) {
    for row in attachments {
        if let Some(next) = words
            .iter()
            .find(|w| !w["id"].is_null() && w["id"] == row["id"])
            && let (Some(row), Some(next)) = (row.as_object_mut(), next.as_object())
        {
            row.extend(next.clone());
        }
    }
}

/// Put a turn before the first later turn. A stored result that lands after newer
/// turns settled keeps its own place in the transcript.
fn insert_in_order<T: Borrow<Turn>>(turns: &mut Vec<T>, turn: T) {
    let index = turn.borrow().position.and_then(|position| {
        turns
            .iter()
            .position(|t| t.borrow().position.is_some_and(|other| other > position))
    });
    match index {
        Some(index) => turns.insert(index, turn),
        None => turns.push(turn),
    }
}

#[cfg(test)]
mod command_tests {
    use super::*;

    fn fixture() -> SessionState {
        SessionState::new(Session {
            id: "fixture".into(),
            channel: Some("tui".into()),
            title: None,
            agent_name: String::new(),
            turn_count: 0,
            status: "idle".into(),
            live: false,
            created_at: None,
            modified_at: None,
            favorite_rank: None,
            runtime_id: None,
        })
    }

    #[test]
    fn thinking_summary_toggle_uses_the_scoped_value_not_the_settings_catalog() {
        let mut session = fixture();
        let mut update = Update::default();
        session.action(SessionMsg::ToggleThinkingSummary, &mut update);
        assert!(update.effects.is_empty());

        session.model =
            Some(json!({"provider":"fixture", "model":"fixture", "thinking_summary":true}));
        session.action(SessionMsg::ToggleThinkingSummary, &mut update);
        assert!(matches!(update.effects.as_slice(), [Effect::Session {
            id, request: SessionRequest::ToggleThinkingSummary, ..
        }] if id == "fixture"));

        for enabled in [false, true] {
            let mut painted = Update::default();
            session.response(
                SessionRequest::ToggleThinkingSummary,
                Ok(json!({"id":"thinking_summary", "value":enabled, "enabled":enabled})),
                1,
                &mut painted,
            );
            assert!(painted.repaint);
            assert!(session.thinking_summary_available());
            assert_eq!(session.model.as_ref().unwrap()["thinking_summary"], enabled);
        }
    }

    #[test]
    fn reload_discards_old_catalog_and_ignores_out_of_order_replies() {
        let mut session = fixture();
        let mut update = Update::default();
        let old = json!({"commands":[{"name":"/old", "saveable":true}]});
        let new = json!({"commands":[{"name":"/fixture inspect", "saveable":true}]});
        session.refresh_extensions(&mut update);
        let first = SessionRequest::Slashes { revision: 1 };
        session.response(first.clone(), Ok(old.clone()), 1, &mut update);
        assert!(session.is_command("/old argument"));
        assert!(session.history.saveable.contains("/old"));
        session.refresh_extensions(&mut update);
        assert!(!session.is_command("/old"));
        assert!(session.history.saveable.is_empty());
        session.response(
            SessionRequest::Slashes { revision: 2 },
            Ok(new),
            2,
            &mut update,
        );
        session.response(first, Ok(old), 3, &mut update);
        assert!(session.is_command("/fixture inspect explicit argument"));
        assert!(!session.is_command("/fixture inspector"));
        assert!(!session.is_command("/old"));
        assert!(session.history.saveable.contains("/fixture inspect"));
    }
}
