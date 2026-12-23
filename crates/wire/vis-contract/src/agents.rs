//! The subagents of a leader session (`agents.json`).

use crate::ids::TurnId;
use serde::{Deserialize, Serialize};

/// The stored work time of one team: the agents that worked in one leader turn.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct TeamClock {
    pub turn_id: TurnId,
    /// The work that ended. Two agents that work at the same time count once.
    pub worked_ms: u64,
    /// Absent while no agent of the team works.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub busy_started_at: Option<u64>,
    /// `worked_ms` plus the work that runs, at the time when the gateway sent the clock.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub elapsed_ms: Option<u64>,
}

/// `gateway.json` `$defs/session_team`. A subagent session has zero of each.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
pub struct TeamCounts {
    /// Queued and running children.
    pub active: u64,
    pub total: u64,
}
