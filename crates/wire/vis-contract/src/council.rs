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
