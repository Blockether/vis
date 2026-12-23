//! The subagents of a leader session. `vis-gen` writes the structs from `contract/schema`.

use crate::vocab::{AgentRunStatus, AgentStatus};

include!("agents_gen.rs");

impl AgentStatus {
    /// The child waits for a free slot or works. It counts for the limit of active children.
    #[must_use]
    pub const fn is_active(self) -> bool {
        matches!(self, Self::Queued | Self::Running)
    }
}

impl AgentRunStatus {
    /// How a task with `status` ended. `None` while it has no end, and for a blocked task: that
    /// task never started.
    #[must_use]
    pub const fn of(status: AgentStatus) -> Option<Self> {
        match status {
            AgentStatus::Completed => Some(Self::Completed),
            AgentStatus::Failed => Some(Self::Failed),
            AgentStatus::Cancelled => Some(Self::Cancelled),
            AgentStatus::Waiting
            | AgentStatus::Queued
            | AgentStatus::Running
            | AgentStatus::Blocked => None,
        }
    }
}
