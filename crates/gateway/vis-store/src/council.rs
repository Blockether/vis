use vis_contract::council::{CouncilEntry, CouncilOrigin, CouncilReplyState, CouncilSource};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct NewCouncilEntry {
    pub space_id: Option<String>,
    pub author_session_id: String,
    pub activation_id: String,
    pub source: CouncilSource,
    pub source_ref: Option<CouncilOrigin>,
    pub thread_id: Option<u64>,
    pub reply_required: bool,
    pub reply_to: Option<u64>,
    pub title: Option<String>,
    pub content: String,
    pub created_at: u64,
    pub idempotency_key: String,
    pub fingerprint: String,
}

#[derive(Clone, Debug, PartialEq)]
pub struct CouncilReplay {
    pub fingerprint: String,
    pub entry: CouncilEntry,
    pub inserted: bool,
}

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
