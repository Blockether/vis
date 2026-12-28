//! Council: the log that sessions and subagents share. `vis-gen` writes the structs from
//! `contract/schema`.

include!("council_gen.rs");

use crate::agents::SubagentTask;

/// The host publishes. Only an HTTP client is another source.
impl Default for CouncilSource {
    fn default() -> Self {
        Self::Host
    }
}

impl From<SubagentTask> for CouncilTask {
    fn from(task: SubagentTask) -> Self {
        Self {
            id: task.id,
            session_id: Some(task.session_id),
            token: None,
        }
    }
}

/// An entry to store.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NewCouncilEntry {
    pub space_id: String,
    pub author_session_id: String,
    pub activation_id: String,
    pub source: CouncilSource,
    /// What the caller says it answers. The store writes only an origin that it checked.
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

impl NewCouncilEntry {
    /// An empty entry of `author_session_id` in a Space. The key makes a repeated call find it.
    #[must_use]
    pub fn new(space_id: String, author_session_id: String, idempotency_key: String) -> Self {
        Self {
            space_id,
            author_session_id,
            idempotency_key,
            activation_id: String::new(),
            source: CouncilSource::default(),
            source_ref: None,
            thread_id: None,
            reply_required: false,
            reply_to: None,
            title: None,
            content: String::new(),
            created_at: 0,
            fingerprint: String::new(),
        }
    }
}

/// The entry that an idempotency key has. `inserted`: this call stored it.
#[derive(Clone, Debug, PartialEq)]
pub struct CouncilReplay {
    pub fingerprint: String,
    pub entry: CouncilEntry,
    pub inserted: bool,
}
