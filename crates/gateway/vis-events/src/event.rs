//! The events of the session log: an envelope and the payload that the contract gives each kind.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value, json};
use std::borrow::Cow;
use vis_contract::{
    agents::{Agent, TeamClock},
    event::{EventElided, EventElidedReason, SubscriptionReady, TurnProgress},
    foreign,
    gateway::{SessionGoal, StepStatus},
    task::Task,
};

pub use vis_contract::event::{Kind, Payload};

type Fields = Map<String, Value>;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum JobKind {
    Speech,
    Voice,
}

impl JobKind {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Speech => "speech.job",
            Self::Voice => "voice.job",
        }
    }

    pub fn frame(self, job: &Value) -> Result<Vec<u8>, vis_codec::sse::Error> {
        vis_codec::sse::encode_job_frame(self.name(), job)
    }
}

pub const TURN_END_PUSH: &str = "turn.end";

/// Canonical session event. The journal reader also accepts legacy names, which have no `Kind`.
#[derive(Clone, Debug, PartialEq)]
pub struct Event {
    wire: Value,
    // Read once from `wire`: the hub asks for them many times under its lock.
    envelope: Envelope,
    kind: Option<Kind>,
}

/// The keys that every event has beside its payload.
#[derive(Clone, Debug, Deserialize, PartialEq)]
struct Envelope {
    schema: u64,
    seq: u64,
    ts: u64,
    session_id: String,
    #[serde(rename = "type")]
    name: String,
}

/// What a frame is about. A frame of another shape is about nothing.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Subject<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    pub turn_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    step_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    pub view_id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    step: Part<'a>,
    #[serde(borrow, deserialize_with = "foreign::object")]
    pub block: Part<'a>,
}

/// A step or a block by its id.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Part<'a> {
    #[serde(borrow, deserialize_with = "foreign::word")]
    pub id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    status: Option<Cow<'a, str>>,
}

impl Part<'_> {
    pub(crate) fn is_running(&self) -> bool {
        self.status.as_deref() == Some(StepStatus::Running.wire())
    }
}

/// A clock tick says only that time went by.
pub(crate) const fn is_tick(progress: &TurnProgress) -> bool {
    progress.silent_ms.is_some() || progress.busy_ms.is_some() || progress.deadline_in_ms.is_some()
}

/// The payload as the fields of a frame.
fn fields(payload: &impl Serialize) -> Fields {
    match serde_json::to_value(payload) {
        Ok(Value::Object(fields)) => fields,
        // Each payload of the contract is an object.
        _ => Fields::new(),
    }
}

/// A frame of a stream that is no event of the session log.
pub(crate) fn frame(kind: Kind, payload: &impl Serialize) -> Value {
    let mut frame = fields(payload);
    frame.insert("type".into(), json!(kind));
    hash_map_order(&mut frame);
    Value::Object(frame)
}

/// A frame of the fleet stream. Its numbers are not those of a session.
pub(crate) fn fleet_frame(sid: Option<&str>, seq: u64, ts: u64, payload: &Payload) -> Value {
    let mut frame = fields(payload);
    frame.insert("schema".into(), json!(1));
    frame.insert("type".into(), json!(payload.kind()));
    if let Some(sid) = sid {
        frame.insert("session_id".into(), json!(sid));
    }
    frame.insert("seq".into(), json!(seq));
    frame.insert("ts".into(), json!(ts));
    frame.insert("scope".into(), json!("fleet"));
    hash_map_order(&mut frame);
    Value::Object(frame)
}

impl Event {
    pub fn new(sid: &str, seq: u64, ts: u64, payload: &Payload) -> Self {
        let kind = payload.kind();
        let mut wire = fields(payload);
        wire.insert("schema".into(), json!(1));
        wire.insert("seq".into(), json!(seq));
        wire.insert("ts".into(), json!(ts));
        wire.insert("session_id".into(), json!(sid));
        wire.insert("type".into(), json!(kind));
        hash_map_order(&mut wire);
        Self {
            wire: Value::Object(wire),
            envelope: Envelope {
                schema: 1,
                seq,
                ts,
                session_id: sid.to_owned(),
                name: kind.wire().to_owned(),
            },
            kind: Some(kind),
        }
    }

    pub fn from_wire(wire: Value) -> Option<Self> {
        let envelope = Envelope::deserialize(&wire).ok()?;
        let is_whole =
            envelope.schema == 1 && !envelope.name.is_empty() && !envelope.session_id.is_empty();
        is_whole.then(|| Self {
            kind: Kind::from_wire(&envelope.name),
            wire,
            envelope,
        })
    }

    pub fn as_wire(&self) -> &Value {
        &self.wire
    }

    pub fn into_wire(self) -> Value {
        self.wire
    }

    pub fn seq(&self) -> u64 {
        self.envelope.seq
    }

    pub fn ts(&self) -> u64 {
        self.envelope.ts
    }

    pub fn sid(&self) -> &str {
        &self.envelope.session_id
    }

    pub fn name(&self) -> &str {
        &self.envelope.name
    }

    pub fn kind(&self) -> Option<Kind> {
        self.kind
    }

    /// `None` for a row of an older gateway that does not fit the contract.
    pub fn payload(&self) -> Option<Payload> {
        Payload::read(self.kind?, &self.wire).ok()
    }

    /// The id of the turn that the event names.
    pub fn turn_id(&self) -> Option<Cow<'_, str>> {
        self.subject().turn_id
    }

    pub(crate) fn subject(&self) -> Subject<'_> {
        foreign::view(&self.wire)
    }

    pub(crate) fn resequence(&mut self, seq: u64) {
        if let Some(fields) = self.wire.as_object_mut() {
            fields.insert("seq".into(), json!(seq));
        }
        self.envelope.seq = seq;
    }

    pub(crate) fn replay_elision(&self) -> Self {
        let subject = self.subject();
        let step = subject.step_id.or(subject.step.id);
        let marker = EventElided {
            turn_id: subject.turn_id.map(|id| id.as_ref().into()),
            step_id: step.map(|id| id.as_ref().into()),
            view_id: subject.view_id.map(Cow::into_owned),
            ..EventElided::new(self.name().to_owned(), EventElidedReason::ReplayUnavailable)
        };
        let marker = Payload::EventElided(marker);
        Self::new(self.sid(), self.seq(), self.ts(), &marker)
    }

    pub fn gap(sid: &str, seq: u64, ts: u64) -> Self {
        let gap = EventElided::new("replay".to_owned(), EventElidedReason::ReplayUnavailable);
        Self::new(sid, seq, ts, &Payload::EventElided(gap))
    }
}

pub const AUDIT_AFTER_MS: u64 = 300_000;

/// Metadata from the session, team and Task owners. `tasks` pairs the Task
/// snapshot with its publication cursor. `None` omits both fields.
#[derive(Clone, Debug, Default)]
pub struct ReadyMetadata {
    pub goal: Option<SessionGoal>,
    pub agent_name: Option<String>,
    pub agents: Vec<Agent>,
    pub team_clocks: Vec<TeamClock>,
    pub tasks: Option<(u64, Vec<Task>)>,
}

/// The first frame of a raw stream, and the page that repairs the Task rows.
pub(crate) fn ready_frame(sid: &str, ready: &SubscriptionReady) -> Value {
    let mut ready = frame(Kind::SubscriptionReady, ready);
    if let Some(fields) = ready.as_object_mut() {
        fields.insert("session_id".into(), json!(sid));
        hash_map_order(fields);
    }
    ready
}

// A stored string map becomes a hash trie after eight entries. Its sequence
// walks five-bit hash groups from the least significant group first. Equal
// hashes keep admission order. Journal lines and frames keep this wire order.
pub(crate) fn hash_map_order(fields: &mut Fields) {
    if fields.len() <= 8 {
        return;
    }
    let mut entries: Vec<_> = std::mem::take(fields).into_iter().collect();
    entries.sort_by_cached_key(|(name, _)| {
        let hash = name
            .encode_utf16()
            .fold(0u32, |h, c| h.wrapping_mul(31).wrapping_add(c.into()));
        let mut h = if hash == 0 {
            0
        } else {
            let k = hash
                .wrapping_mul(0xcc9e2d51)
                .rotate_left(15)
                .wrapping_mul(0x1b873593);
            let mut h = k.rotate_left(13).wrapping_mul(5).wrapping_add(0xe6546b64) ^ 4;
            h = (h ^ (h >> 16)).wrapping_mul(0x85ebca6b);
            h = (h ^ (h >> 13)).wrapping_mul(0xc2b2ae35);
            h ^ (h >> 16)
        };
        let mut order = 0u64;
        for _ in 0..7 {
            order = (order << 5) | u64::from(h & 31);
            h >>= 5;
        }
        order
    });
    fields.extend(entries);
}
