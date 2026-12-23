//! A Task: work that the model started and that the clients show (`task.json`).

use crate::{
    ids::SessionId,
    nullable::Nullable,
    vocab::{TaskCancelReason, TaskKind, TaskState},
};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct Task {
    /// A short ref of any kind: `a2`, `w1` or `p19`.
    pub id: String,
    pub session_id: SessionId,
    pub kind: TaskKind,
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
    pub state: TaskState,
    pub origin: TaskOrigin,
    pub started_at: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ended_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cancel_reason: Option<TaskCancelReason>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    pub view_ids: Vec<String>,
    pub detached: bool,
}

/// The place that started a Task.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct TaskOrigin {
    #[serde(default, skip_serializing_if = "Nullable::is_absent")]
    pub turn: Nullable<i64>,
    #[serde(default, skip_serializing_if = "Nullable::is_absent")]
    pub iteration: Nullable<i64>,
    /// The extension that owns an internal shell.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub extension: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub block: Option<String>,
}
