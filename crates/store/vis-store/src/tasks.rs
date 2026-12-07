use crate::prelude::*;

#[derive(Clone, Debug, PartialEq, Deserialize, Serialize)]
pub struct TaskIntent {
    pub session_id: String,
    pub task_id: String,
    pub owner_pid: i64,
    pub owner_started_at: Option<i64>,
    pub started: bool,
    pub ended: bool,
    pub payload: Value,
}
