//! The subagents of a leader session. `vis-gen` writes the structs from `contract/schema`.

include!("agents_gen.rs");

impl Agent {
    /// An agent that did no work yet. Each optional field is absent.
    #[must_use]
    pub const fn new(
        session_id: crate::ids::SessionId,
        parent_id: crate::ids::SessionId,
        leader_id: crate::ids::SessionId,
        team_id: crate::ids::TurnId,
        title: String,
        task: String,
        status: AgentStatus,
    ) -> Self {
        Self {
            id: None,
            session_id,
            parent_id,
            leader_id,
            team_id,
            task,
            title,
            role: None,
            status,
            after: None,
            iterations_used: 0,
            provider: None,
            model: None,
            pending_input: None,
            pending_input_count: None,
            question: None,
            question_entry_id: None,
            activity: None,
            note: None,
            result: None,
            outcome: None,
            created_at: None,
            resumed_at: crate::nullable::Nullable::Absent,
            started_at: None,
            finished_at: None,
            inherited_turns: None,
            resumed_turns: None,
            turn_ids: None,
            worked_ms: None,
            busy_started_at: None,
            elapsed_ms: None,
            runs: None,
        }
    }

    /// The leader turns in which the agent worked, oldest first.
    #[must_use]
    pub fn turns(&self) -> &[crate::ids::TurnId] {
        self.turn_ids
            .as_deref()
            .filter(|turns| !turns.is_empty())
            .unwrap_or(std::slice::from_ref(&self.team_id))
    }

    /// The number of turns of its session that are not work of the current task.
    #[must_use]
    pub fn earlier_turns(&self) -> u64 {
        self.resumed_turns.max(self.inherited_turns).unwrap_or(0)
    }
}

/// A child to start. The store writes its session and its row.
#[derive(Clone, Debug)]
pub struct AgentCreate {
    pub id: String,
    pub state_id: String,
    pub parent: String,
    pub turn: String,
    pub task: String,
    /// The label of the child for people. Its session has the same title.
    pub title: String,
    pub role: AgentRole,
    pub status: AgentStatus,
    pub model: String,
    pub provider: String,
    pub inherited_turns: u64,
    pub key: String,
    pub fingerprint: String,
    /// The JSON text of what the child knows of its parent.
    pub checkpoint: String,
    pub created_at: u64,
    pub after: Vec<crate::ids::AgentRef>,
}

/// A child with the fingerprint of the request that started it.
#[derive(Clone, Debug, PartialEq)]
pub struct SpawnedAgent {
    pub agent: Agent,
    pub fingerprint: String,
}

/// The changes of a stored child. An absent field stays as it is.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct AgentPatch {
    /// With another status in the store, nothing changes.
    pub expected_status: Option<AgentStatus>,
    pub status: Option<AgentStatus>,
    pub finished_at: Option<u64>,
    pub result: Option<String>,
    pub outcome: Option<AgentOutcome>,
}

impl From<AgentStatus> for AgentPatch {
    fn from(status: AgentStatus) -> Self {
        Self {
            status: Some(status),
            ..Self::default()
        }
    }
}

impl From<AgentStatus> for AgentRecordStatus {
    fn from(status: AgentStatus) -> Self {
        match status {
            AgentStatus::Waiting => Self::Waiting,
            AgentStatus::Queued => Self::Queued,
            AgentStatus::Running => Self::Running,
            AgentStatus::Completed => Self::Completed,
            AgentStatus::Failed => Self::Failed,
            AgentStatus::Cancelled => Self::Cancelled,
            AgentStatus::Blocked => Self::Blocked,
        }
    }
}

impl AgentStatus {
    /// The child waits for a free slot or works. It counts for the limit of active children.
    #[must_use]
    pub const fn is_active(self) -> bool {
        matches!(self, Self::Queued | Self::Running)
    }

    /// The task ended, or it never starts.
    #[must_use]
    pub const fn is_terminal(self) -> bool {
        matches!(
            self,
            Self::Completed | Self::Failed | Self::Cancelled | Self::Blocked
        )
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
