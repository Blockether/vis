use crate::prelude::*;
use vis_contract::turns::QueueHold;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct PendingOwner {
    pub owner_pid: Option<i64>,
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
    pub payload: Value,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurn {
    pub turn_id: String,
    pub session_id: String,
    pub kind: PendingKind,
    pub position: i64,
    pub payload: Value,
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
    pub sent_receipts: Vec<NewAggregate>,
    pub sent_attachments: Vec<SentAttachments>,
    pub claimed_turn_id: Option<String>,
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

/// Internal aggregate owner and kind for model steps saved before a turn settles.
pub const PARKED_STEP_OWNER: &str = "com.blockether.vis.internal.gateway.restart";
pub const PARKED_STEP_KIND: &str = "rust-model-step";

/// The model steps saved for one parked run.
pub fn parked_step_filter(sid: &str, state: &TurnStateId) -> AggregateFilter {
    AggregateFilter {
        extension_id: Some(PARKED_STEP_OWNER.into()),
        kind: Some(Value::from(PARKED_STEP_KIND)),
        scope: AggregateScope {
            session_soul_id: Some(sid.into()),
            session_turn_state_id: Some(state.clone()),
            ..Default::default()
        },
        limit: Some(-1),
        ..Default::default()
    }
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
