//! The events of the session log, and the frames that carry them to a client.

use serde::{Serialize, Serializer};
use std::sync::Arc;
use vis_codec::sse;
use vis_contract::{
    agents::{Agent, TeamClock},
    event::{
        EventElided, EventElidedReason, EventElidedScope, SubscriptionReady, TurnProgress,
        ViewOpened,
    },
    sessions::SessionGoal,
    task::Task,
    view::LiveViewSummary,
};

pub use vis_contract::event::{Kind, Payload};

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
}

pub const TURN_END_PUSH: &str = "turn.end";

/// An event of the session log.
#[derive(Clone, Debug, PartialEq)]
pub struct Event {
    sid: Arc<str>,
    seq: u64,
    ts: u64,
    payload: Arc<Payload>,
}

/// A clock tick says only that time went by.
pub(crate) const fn is_tick(progress: &TurnProgress) -> bool {
    progress.silent_ms.is_some() || progress.busy_ms.is_some() || progress.deadline_in_ms.is_some()
}

impl Event {
    pub fn new(sid: &str, seq: u64, ts: u64, payload: impl Into<Arc<Payload>>) -> Self {
        Self {
            sid: sid.into(),
            seq,
            ts,
            payload: payload.into(),
        }
    }

    pub fn seq(&self) -> u64 {
        self.seq
    }

    pub fn ts(&self) -> u64 {
        self.ts
    }

    pub fn sid(&self) -> &str {
        &self.sid
    }

    pub fn kind(&self) -> Kind {
        self.payload.kind()
    }

    pub fn payload(&self) -> &Payload {
        &self.payload
    }

    /// The marker that stands for this event when the log no longer gives it.
    pub(crate) fn replay_elision(&self) -> Self {
        let marker = elision(&self.payload, EventElidedReason::ReplayUnavailable);
        Self::new(&self.sid, self.seq, self.ts, marker)
    }

    pub fn gap(sid: &str, seq: u64, ts: u64) -> Self {
        let gap = EventElided::new("replay".to_owned(), EventElidedReason::ReplayUnavailable);
        Self::new(sid, seq, ts, Payload::EventElided(gap))
    }
}

/// The marker names what the client reads again.
fn elision(payload: &Payload, reason: EventElidedReason) -> Payload {
    Payload::EventElided(EventElided {
        turn_id: payload.turn_id().cloned(),
        step_id: payload.step_id().cloned(),
        view_id: payload.view_id().map(str::to_owned),
        ..EventElided::new(payload.kind().wire().to_owned(), reason)
    })
}

/// Whose numbers a frame has.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Origin {
    Session {
        seq: u64,
        ts: u64,
    },
    /// The stream of the whole gateway. Its numbers are no cursor of a session.
    Fleet {
        seq: u64,
        ts: u64,
    },
    /// The stream itself, for example its first frame.
    Stream,
}

/// What a stream sends: an event, or news of the stream itself.
#[derive(Clone, Debug, PartialEq)]
pub struct Frame {
    origin: Origin,
    sid: Option<Arc<str>>,
    payload: Arc<Payload>,
    /// The app of a `view.open` goes without its body.
    is_summary: bool,
}

impl From<&Event> for Frame {
    fn from(event: &Event) -> Self {
        let Event {
            sid,
            seq,
            ts,
            payload,
        } = event.clone();
        Self {
            origin: Origin::Session { seq, ts },
            sid: Some(sid),
            payload,
            is_summary: false,
        }
    }
}

impl Frame {
    pub(crate) fn fleet(sid: Option<&str>, seq: u64, ts: u64, payload: Arc<Payload>) -> Self {
        Self {
            origin: Origin::Fleet { seq, ts },
            sid: sid.map(Into::into),
            payload,
            is_summary: false,
        }
    }

    pub(crate) fn stream(sid: Option<&str>, payload: Payload) -> Self {
        Self {
            origin: Origin::Stream,
            sid: sid.map(Into::into),
            payload: Arc::new(payload),
            is_summary: false,
        }
    }

    pub fn payload(&self) -> &Payload {
        &self.payload
    }

    pub(crate) fn payload_mut(&mut self) -> &mut Payload {
        Arc::make_mut(&mut self.payload)
    }

    pub(crate) fn summarize(&mut self) {
        self.is_summary = true;
    }

    pub(crate) fn sid(&self) -> Option<&Arc<str>> {
        self.sid.as_ref()
    }

    /// The number that a client gives to continue after this frame.
    fn cursor(&self) -> Option<u64> {
        match (self.origin, &*self.payload) {
            (Origin::Session { seq, .. }, _) => Some(seq),
            (Origin::Stream, Payload::SubscriptionReady(ready)) => Some(ready.cursor),
            (Origin::Stream, Payload::SessionAttached(attached)) => Some(attached.seq),
            (Origin::Stream | Origin::Fleet { .. }, _) => None,
        }
    }

    /// The bytes for the client, and whether they are only a marker. A frame above the limit
    /// becomes the marker that names what to read again.
    pub(crate) fn encode(&self) -> Result<(Vec<u8>, bool), sse::Error> {
        let encode = |frame: &Self| sse::encode_json(frame.kind().wire(), frame.cursor(), frame);
        match encode(self) {
            Err(sse::Error::FrameTooLarge) => {
                let marker = Self {
                    origin: self.origin,
                    sid: self.sid.clone(),
                    payload: elision(&self.payload, EventElidedReason::FrameSize).into(),
                    is_summary: false,
                };
                Ok((encode(&marker)?, true))
            }
            bytes => Ok((bytes?, self.kind() == Kind::EventElided)),
        }
    }

    pub fn kind(&self) -> Kind {
        self.payload.kind()
    }
}

/// A frame on the wire: the keys that each event has, and the fields of its payload.
#[derive(Serialize)]
struct Wire<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    schema: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    seq: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    ts: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    session_id: Option<&'a str>,
    #[serde(rename = "type")]
    kind: Kind,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<EventElidedScope>,
    #[serde(flatten)]
    body: Body<'a>,
}

#[derive(Serialize)]
#[serde(untagged)]
enum Body<'a> {
    Whole(&'a Payload),
    /// `view.open` of an app without its body.
    Summary {
        kind: &'static str,
        view_id: &'a str,
        view: LiveViewSummary<'a>,
    },
}

impl Serialize for Frame {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        let (numbers, scope) = match self.origin {
            Origin::Session { seq, ts } => (Some((seq, ts)), None),
            Origin::Fleet { seq, ts } => (Some((seq, ts)), Some(EventElidedScope::Fleet)),
            Origin::Stream => (None, None),
        };
        let body = if self.is_summary
            && let Payload::ViewOpen(opened) = &*self.payload
            && let ViewOpened::Live { view_id, view } = &**opened
        {
            Body::Summary {
                kind: "live",
                view_id,
                view: view.into(),
            }
        } else {
            Body::Whole(&self.payload)
        };
        Wire {
            schema: numbers.map(|_| 1),
            seq: numbers.map(|(seq, _)| seq),
            ts: numbers.map(|(_, ts)| ts),
            session_id: self.sid.as_deref(),
            kind: self.kind(),
            scope,
            body,
        }
        .serialize(out)
    }
}

impl Serialize for Event {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        Frame::from(self).serialize(out)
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
pub(crate) fn ready_frame(sid: &str, ready: SubscriptionReady) -> Frame {
    Frame::stream(Some(sid), Payload::SubscriptionReady(ready))
}
