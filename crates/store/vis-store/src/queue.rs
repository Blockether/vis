use crate::prelude::*;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Deserialize, Serialize)]
pub struct PendingOwner {
    pub owner_pid: Option<i64>,
    pub owner_started_at: Option<i64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PendingKind {
    Parked,
    Queued,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurnInput {
    pub turn_id: String,
    pub payload: StoredValue,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingTurn {
    pub turn_id: String,
    pub session_id: String,
    pub kind: PendingKind,
    pub position: i64,
    pub payload: StoredValue,
    pub owner: PendingOwner,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct QueueUpdate {
    pub turns: Vec<PendingTurnInput>,
    pub hold: Option<StoredValue>,
    pub owner: PendingOwner,
    pub sent_receipts: Vec<NewAggregate>,
    pub claimed_turn_id: Option<String>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct PendingTurns {
    pub turns: Vec<PendingTurn>,
    pub holds: BTreeMap<String, StoredValue>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct TurnRun {
    pub state_id: String,
    pub position: i64,
}
