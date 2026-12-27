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

/// The entry that an idempotency key has. `inserted`: this call stored it.
#[derive(Clone, Debug, PartialEq)]
pub struct CouncilReplay {
    pub fingerprint: String,
    pub entry: CouncilEntry,
    pub inserted: bool,
}
