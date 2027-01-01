use crate::prelude::*;
pub use vis_contract::sessions::{ForkedFrom, ModelPref, SessionRecord, TurnRoute};
use vis_contract::sessions::{SessionGoal, SessionOrigin};

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct CheckpointIdentity {
    pub owner: String,
    pub session: String,
    pub runtime: String,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct CheckpointCodec {
    pub id: String,
    pub version: u64,
}

/// A saved state of a session. A later state of the session has a higher number.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct CheckpointId(pub i64);

/// A stored line of a saved state, or a part of a long one. The states of a session share them.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(transparent)]
pub struct LineId(pub i64);

/// The saved variables of a session. They are not snapshot data.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RuntimeCheckpoint {
    pub id: CheckpointId,
    pub codec: CheckpointCodec,
    pub lines: Vec<LineId>,
}

/// One line of a new state.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum CapturedLine {
    /// The last saved state has the same line.
    Kept(LineId),
    /// The text of the line as one Zstandard frame.
    New(Vec<u8>),
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct NewCheckpoint {
    pub identity: CheckpointIdentity,
    /// Empty for a manual block outside a model turn.
    pub turn: String,
    pub generation: String,
    pub codec: CheckpointCodec,
    pub lines: Vec<CapturedLine>,
}

#[derive(Debug)]
pub struct CheckpointHead {
    pub current: Option<RuntimeCheckpoint>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct NewSession {
    pub id: Option<String>,
    /// The directory of the session. Required.
    pub root: String,
    pub channel: Option<String>,
    pub runtime_id: Option<String>,
    pub external_id: Option<String>,
    pub owner_id: Option<String>,
    pub parent_state_id: Option<SessionStateId>,
    pub parent_session_id: Option<String>,
    pub title: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub claimed: Option<bool>,
    pub origin: Option<SessionOrigin>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionListRow {
    pub id: String,
    pub channel: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<SessionGoal>,
    pub version: i64,
    pub fork_count: i64,
    pub created_at: i64,
    pub runtime_id: String,
    pub claimed_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    pub project_name: Option<String>,
    pub space_ids: Vec<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SessionListFilter {
    /// `None` is the owner of the gateway. No list mixes owners.
    pub owner_id: Option<String>,
    pub channel: Option<String>,
    pub project_id: Option<String>,
    pub space_id: Option<String>,
    pub archived: Option<bool>,
    pub limit: Option<u32>,
    pub offset: u32,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionState {
    pub state_id: SessionStateId,
    pub version: i64,
    pub parent_state_id: Option<SessionStateId>,
    pub title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    pub model: String,
    pub created_at: i64,
    pub turn_count: i64,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkSession {
    /// The directory of the new state. Required.
    pub root: String,
    pub title: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct DeletedSessionTree {
    pub deleted_session_ids: Vec<String>,
    pub extension_session_ids: Vec<String>,
}

/// Where a session works and whose it is. It is one small row for the checks before each work.
#[derive(Clone, Debug, PartialEq)]
pub struct SessionScope {
    pub state_id: Option<SessionStateId>,
    /// The ID of the root row of the latest state.
    pub root_id: Option<String>,
    pub root: Option<String>,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub runtime_id: String,
    pub title: Option<String>,
    /// The provider of the model that the person chose for the session.
    pub provider: Option<String>,
    pub is_archived: bool,
    pub project: SessionProject,
}

/// The project of a session, as far as it opens or closes the session for work.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SessionProject {
    Archived,
    /// It has the owner and the folder of the session.
    Own,
    /// No project, or one with another owner or another folder.
    Other,
}

impl SessionProject {
    pub fn new(is_archived: bool, is_own: bool) -> Self {
        match (is_archived, is_own) {
            (true, _) => Self::Archived,
            (false, true) => Self::Own,
            (false, false) => Self::Other,
        }
    }

    /// Whether the session takes no new work. A member works only in an own project.
    pub fn is_closed(self, is_member: bool) -> bool {
        match self {
            Self::Archived => true,
            Self::Own => false,
            Self::Other => is_member,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct SessionPageFacts {
    pub session: SessionRecord,
    pub state_id: Option<SessionStateId>,
    pub root: Option<String>,
    /// The ID of the root row of the latest state.
    pub root_id: Option<String>,
    pub agent: Option<AgentRow>,
    /// Zero of each for a session that has no agents.
    pub team: vis_contract::agents::TeamCounts,
}
