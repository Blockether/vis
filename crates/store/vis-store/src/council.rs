use crate::prelude::*;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct NewCouncilEntry {
    pub group_id: Option<String>,
    pub author_session_id: String,
    pub activation_id: String,
    pub source: String,
    pub source_ref: Option<StoredValue>,
    pub thread_id: Option<i64>,
    pub reply_required: bool,
    pub reply_to: Option<i64>,
    pub title: Option<String>,
    pub content: String,
    pub created_at: i64,
    pub idempotency_key: String,
    pub fingerprint: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct CouncilRecipient {
    pub session_id: String,
    pub activation_id: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize)]
pub struct CouncilReply {
    pub session_id: String,
    pub state: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reply_entry_id: Option<i64>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct CouncilEntry {
    pub entry_id: i64,
    pub thread_id: i64,
    pub group_id: Option<String>,
    pub author_session_id: String,
    pub content: String,
    pub created_at: i64,
    pub source: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_ref: Option<Value>,
    pub ping: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub replies: Option<Vec<CouncilReply>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reply_to: Option<i64>,
    #[serde(skip_serializing_if = "is_false")]
    pub reply_required: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct CouncilReplay {
    pub fingerprint: String,
    pub entry: CouncilEntry,
    pub inserted: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CouncilWake {
    pub entry_id: i64,
    pub session_id: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct CouncilRoot {
    pub thread_id: i64,
    pub title: String,
    pub author_session_id: String,
    pub created_at: i64,
}

#[derive(Clone, Debug, PartialEq)]
pub enum CouncilPage {
    Roots(Vec<CouncilRoot>),
    Entries(Vec<CouncilEntry>),
}

#[derive(Clone, Debug, PartialEq)]
pub struct CouncilPending {
    pub entry_id: i64,
    pub thread_id: i64,
    pub group_id: String,
    pub author_session_id: String,
    pub created_at: i64,
    pub source: String,
    pub source_ref: Option<Value>,
    pub reply_required: bool,
    pub reply_to: Option<i64>,
    pub content: String,
    pub content_bytes: i64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CouncilObligation {
    pub entry_id: i64,
    pub thread_id: i64,
    pub group_id: Option<String>,
    pub created_at: i64,
    pub reply_required: bool,
    pub state: Option<String>,
    pub reply_entry_id: Option<i64>,
    pub has_reply: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Deserialize, Serialize)]
pub struct CouncilSourceInput {
    pub operation_id: Option<String>,
    pub tool_call_id: Option<String>,
    pub scope: Option<Value>,
    pub session_turn_soul_id: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct CouncilSource {
    pub operation_id: Option<String>,
    pub tool_call_id: Option<String>,
    pub scope: Option<Value>,
    pub session_id: String,
    pub session_state_id: Option<String>,
    pub session_turn_soul_id: Option<String>,
    pub session_turn_state_id: Option<String>,
}
