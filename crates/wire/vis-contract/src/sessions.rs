//! Sessions as the store keeps them.

include!("sessions_gen.rs");

use crate::vocab::vocabulary;
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// A stored session. The gateway adds the live facts before a client gets it.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub struct SessionRecord {
    pub id: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub channel: String,
    pub runtime_id: String,
    pub external_id: Option<String>,
    pub title: Option<String>,
    pub goal: Option<SessionGoal>,
    pub model: Option<String>,
    pub version: i64,
    pub created_at: i64,
    pub owner_id: Option<String>,
    pub project_id: Option<String>,
    pub project_position: i64,
    /// The Spaces of the session, oldest membership first.
    pub space_ids: Vec<String>,
    pub favorite_rank: Option<i64>,
    pub archived_at: Option<i64>,
    pub origin: Option<SessionOrigin>,
    pub imported_from: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub project_name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub model_pref: Option<ModelPref>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub forked_from: Option<ForkedFrom>,
}

/// The session, and the turn in it, that a fork continues.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ForkedFrom {
    pub session_id: String,
    pub turn_id: Option<String>,
}

/// The provider, the account and the model that ran the newest turn of a session. A turn that
/// started before the last model choice does not count.
///
/// This is not a [`ModelPref`]: there no account lets the router pick one.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct TurnRoute {
    pub provider: String,
    /// `None` is the primary account of `provider`.
    pub account: Option<String>,
    pub model: String,
}

vocabulary! {
    /// The states that the model can give to the goal, with `update_goal`.
    GoalEnd {
        Complete => "complete",
        Blocked => "blocked",
    }
}

/// What the model reads after `update_goal`.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
pub struct GoalChanged {
    pub goal_status: Option<GoalStatus>,
}

impl GoalStatus {
    /// Work can go on, now or after the user resumes the goal.
    #[must_use]
    pub const fn is_open(self) -> bool {
        matches!(
            self,
            Self::Active | Self::Paused | Self::Blocked | Self::BudgetLimited
        )
    }
}
