//! The task events of a session. Subagents and shells send them the same way.

use crate::{ApiError, Gateway};
use vis_contract::{
    event::{Payload, TaskChanged},
    task::Task,
};

/// `Payload::TaskStarted`, `Payload::TaskUpdated` or `Payload::TaskEnded`.
pub type TaskEvent = fn(TaskChanged) -> Payload;

/// Tell the clients of the session of `task` what changed.
pub async fn announce(gw: &Gateway, event: TaskEvent, task: Task) -> Result<(), ApiError> {
    let session = task.session_id.clone();
    gw.services()
        .events
        .publish_view(
            Some(session.as_str()),
            gw.ports().clock.wall_ms(),
            event(TaskChanged { task }),
            false,
        )
        .await
}
