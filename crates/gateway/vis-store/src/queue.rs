use crate::prelude::*;
use vis_contract::turns::QueueHold;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Deserialize, Serialize)]
pub struct PendingOwner {
    pub owner_pid: Option<i64>,
    /// A time in Unix milliseconds at which this process ran.
    pub owner_started_at: Option<i64>,
}

/// A run of a turn that no gateway holds any more.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AbandonedRun {
    pub session_id: String,
    pub turn_id: String,
    pub state_id: TurnStateId,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PendingKind {
    Parked,
    Queued,
}

impl PendingKind {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Parked => "parked",
            Self::Queued => "queued",
        }
    }

    pub fn from_text(text: &str) -> Option<Self> {
        match text {
            "parked" => Some(Self::Parked),
            "queued" => Some(Self::Queued),
            _ => None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurnInput {
    pub turn_id: String,
    /// The JSON text that the gateway reads after a restart.
    pub payload: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurn {
    pub turn_id: String,
    pub session_id: String,
    pub kind: PendingKind,
    pub position: i64,
    /// The JSON text as it was saved. It can be damaged.
    pub payload: String,
    pub owner: PendingOwner,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct SentAttachments {
    pub queued_turn_id: String,
    pub into_turn_id: String,
    pub attachments: Vec<NewAttachment>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct SentMessage {
    pub into_turn_id: String,
    pub author_person_id: Option<String>,
    pub queued_turn_id: String,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueUpdate {
    pub sent_messages: Vec<SentMessage>,
    pub turns: Vec<PendingTurnInput>,
    pub hold: Option<QueueHold>,
    pub owner: PendingOwner,
    pub sent_receipts: Vec<NewAggregate<'static>>,
    pub removed_shared_receipts: Vec<NewAggregate<'static>>,
    pub sent_attachments: Vec<SentAttachments>,
    pub claimed_turn_id: Option<String>,
    /// Release this shared turn's queue ownership after its publication attempt.
    pub settled_shared: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PendingTurns {
    pub turns: Vec<PendingTurn>,
    pub holds: BTreeMap<String, QueueHold>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct TurnRun {
    pub state_id: TurnStateId,
    pub position: i64,
}

#[cfg(test)]
mod tests {
    use super::PendingKind;

    #[test]
    fn a_pending_kind_keeps_its_stored_text() {
        for (kind, text) in [
            (PendingKind::Parked, "parked"),
            (PendingKind::Queued, "queued"),
        ] {
            assert_eq!(kind.as_str(), text);
            assert_eq!(PendingKind::from_text(text), Some(kind));
        }
        assert_eq!(PendingKind::from_text("held"), None);
    }
}
