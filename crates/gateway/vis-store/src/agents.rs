pub use vis_contract::agents::{AgentCreate, AgentPatch};
use vis_contract::{
    agents::{Agent, AgentOutcome, AgentRole, AgentRun, AgentStatus, SpawnedAgent},
    ids::AgentRef,
};

/// One row of `session_agent`.
#[derive(Clone, Debug, PartialEq)]
pub struct AgentRow {
    pub session_id: String,
    pub parent_id: String,
    pub leader_id: String,
    pub team_id: String,
    pub task: String,
    pub role: Option<AgentRole>,
    pub status: AgentStatus,
    pub iterations_used: u64,
    pub inherited_turns: u64,
    pub spawn_fingerprint: String,
    pub created_at: u64,
    pub resumed_turns: u64,
    pub resumed_at: Option<u64>,
    pub title: String,
    pub result: Option<String>,
    pub outcome: Option<AgentOutcome>,
    pub finished_at: Option<u64>,
    pub id: Option<AgentRef>,
    pub after: Vec<AgentRef>,
    pub runs: Vec<AgentRun>,
    pub worked_ms: u64,
    pub turn_ids: Vec<String>,
    pub started_at: Option<u64>,
    pub busy_started_at: Option<u64>,
    /// `worked_ms` plus the time of the work that runs now, read when the row was read.
    pub elapsed_ms: u64,
}

/// A child whose row still runs after its last turn ended.
#[derive(Clone, Debug, PartialEq)]
pub struct EndedChild {
    pub agent: AgentRow,
    /// How the last turn ended.
    pub status: AgentStatus,
    /// The last time that the store knows of the work.
    pub ended_at: u64,
}

/// The row that the gateway uses and sends. An empty list is absent.
impl From<AgentRow> for Agent {
    fn from(row: AgentRow) -> Self {
        let turns: Vec<_> = row.turn_ids.into_iter().map(Into::into).collect();
        Self {
            id: row.id,
            role: row.role,
            after: filled(row.after),
            result: row.result,
            outcome: row.outcome,
            created_at: Some(row.created_at),
            resumed_at: row.resumed_at.into(),
            started_at: row.started_at,
            finished_at: row.finished_at,
            inherited_turns: Some(row.inherited_turns),
            resumed_turns: Some(row.resumed_turns),
            turn_ids: filled(turns),
            worked_ms: Some(row.worked_ms),
            busy_started_at: row.busy_started_at,
            elapsed_ms: Some(row.elapsed_ms),
            runs: filled(row.runs),
            iterations_used: row.iterations_used,
            ..Self::new(
                row.session_id.into(),
                row.parent_id.into(),
                row.leader_id.into(),
                row.team_id.into(),
                row.title,
                row.task,
                row.status,
            )
        }
    }
}

impl From<AgentRow> for SpawnedAgent {
    fn from(mut row: AgentRow) -> Self {
        Self {
            fingerprint: std::mem::take(&mut row.spawn_fingerprint),
            agent: row.into(),
        }
    }
}

fn filled<T>(items: Vec<T>) -> Option<Vec<T>> {
    (!items.is_empty()).then_some(items)
}

/// The work time at `now`: the ended work plus the work that started at `busy_started_at`.
pub fn elapsed_ms(worked_ms: u64, busy_started_at: Option<u64>, now: u64) -> u64 {
    worked_ms.saturating_add(busy_started_at.map_or(0, |from| now.saturating_sub(from)))
}

/// The answer to a child that wants to start its next step.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AgentClaim {
    Granted,
    /// The leader cancelled the child.
    Cancelled,
    /// The store has no such child.
    Missing,
}
