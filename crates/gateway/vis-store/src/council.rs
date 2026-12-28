use serde::Serialize;
use vis_contract::council::{CouncilOrigin, CouncilReplyState, CouncilSource};
pub use vis_contract::council::{CouncilReplay, NewCouncilEntry};

/// A ping that no turn of its recipient has shown.
#[derive(Clone, Debug, PartialEq)]
pub struct CouncilPending {
    pub entry_id: u64,
    pub thread_id: u64,
    pub space_id: String,
    pub author_session_id: String,
    pub created_at: u64,
    pub source: CouncilSource,
    pub source_ref: Option<CouncilOrigin>,
    pub reply_required: bool,
    pub reply_to: Option<u64>,
    /// The first 1025 characters.
    pub content: String,
    /// The size of the whole text.
    pub content_bytes: u64,
}

/// A Council request that a session saw and did not answer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct OpenRequest {
    pub entry_id: i64,
    pub thread_id: i64,
    pub author_session_id: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CouncilObligation {
    pub entry_id: i64,
    pub thread_id: i64,
    pub space_id: Option<String>,
    pub created_at: i64,
    pub reply_required: bool,
    pub state: Option<CouncilReplyState>,
    pub reply_entry_id: Option<i64>,
    pub has_reply: bool,
}
