//! The fold selections of a session, as the store keeps them.

use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

/// One fold: the turns and steps that a gist replaces for the model.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct Intent {
    /// Manual folds and older records carry no compaction reason.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub compaction: Option<TransportReason>,
    pub issued_turn: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub issued_iteration: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub gist: Option<String>,
    /// The steps, such as `t2/i1`.
    pub scopes: BTreeSet<String>,
    /// The whole turns.
    #[serde(default, skip_serializing_if = "BTreeSet::is_empty")]
    pub turns: BTreeSet<u64>,
}

/// Why the gateway folded a session by itself.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum TransportReason {
    /// The input reached the compaction threshold.
    OperatingBudget,
    /// The provider refused the input as too long.
    Overflow,
}
