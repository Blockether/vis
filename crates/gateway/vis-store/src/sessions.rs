use crate::prelude::*;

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

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum CheckpointProvenance {
    LocalCapture,
    LocalConversion,
}

/// The host seals the artifact before publishing this row. It is not snapshot data.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RuntimeCheckpoint {
    pub identity: CheckpointIdentity,
    /// Empty for a manual block outside a model turn.
    pub turn: String,
    pub generation: String,
    pub codec: CheckpointCodec,
    pub bytes: u64,
    pub sha256: String,
    pub artifact: String,
    pub provenance: CheckpointProvenance,
}

#[derive(Debug)]
pub struct CheckpointHead {
    pub current: Option<RuntimeCheckpoint>,
    pub local_origin: bool,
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
    pub parent_state_id: Option<String>,
    pub parent_session_id: Option<String>,
    pub title: Option<String>,
    pub provider: Option<String>,
    pub model: Option<String>,
    pub claimed: Option<bool>,
    pub origin: Option<Value>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct Session {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub channel: String,
    pub runtime_id: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<Value>,
    pub model: Option<String>,
    pub version: i64,
    pub created_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    /// The Spaces of the session, oldest membership first.
    pub group_ids: Vec<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
    pub origin: Option<Value>,
    pub imported_from: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub project_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_pref: Option<ModelPref>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forked_from: Option<ForkedFrom>,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionListRow {
    pub id: String,
    pub channel: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<Value>,
    pub version: i64,
    pub fork_count: i64,
    pub created_at: i64,
    pub runtime_id: String,
    pub claimed_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    pub project_name: Option<String>,
    pub group_ids: Vec<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
pub struct SessionListFilter {
    pub channel: Option<String>,
    pub project_id: Option<String>,
    pub group_id: Option<String>,
    pub archived: Option<bool>,
    pub limit: Option<u32>,
    pub offset: u32,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkedFrom {
    pub session_id: String,
    pub turn_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ModelPref {
    pub provider: Option<String>,
    pub model: String,
    /// The pinned account of `provider`. None: the router picks the account.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub account: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SessionState {
    pub state_id: String,
    pub version: i64,
    pub parent_state_id: Option<String>,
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

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionPageFacts {
    pub session: Session,
    pub state_id: Option<String>,
    pub root: Option<String>,
    /// The ID of the root row of the latest state.
    pub root_id: Option<String>,
    pub agent: Option<AgentRow>,
    /// Zero of each for a session that has no agents.
    pub team: vis_contract::agents::TeamCounts,
}
