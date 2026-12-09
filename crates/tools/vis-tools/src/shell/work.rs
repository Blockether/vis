use super::{Canceller, ProcessSnapshot, ProcessState, Task, command_label, sdk_error};
use crate::Tools;
use serde_json::{Value, json};
use vis_core::{ApiError, services::WorkCall};

fn row(task: &Task, snapshot: &ProcessSnapshot) -> Value {
    let (state, ended, failed) = match &snapshot.state {
        ProcessState::Running => ("running", None, false),
        ProcessState::Exited {
            exit: 0,
            finished_at,
        } => ("done", Some(*finished_at), false),
        ProcessState::Exited { finished_at, .. } => ("failed", Some(*finished_at), true),
        ProcessState::Stopped { finished_at, .. } => ("cancelled", Some(*finished_at), false),
        ProcessState::Failed { finished_at, .. } => ("failed", Some(*finished_at), true),
    };
    let mut value = json!({
        "id":task.id, "session_id":task.owner, "kind":"shell", "name":format!("{} shell", task.id),
        "label":command_label(&task.request.command,120), "state":state,
        "origin":{}, "started_at":task.started.started_at, "view_ids":[], "detached":false,
    });
    if let Some(ended) = ended {
        value["ended_at"] = json!(ended);
    }
    if failed {
        value["error"] = json!("Task failed");
    }
    let reason = match task.cancel {
        Some(Canceller::Person) => Some("person"),
        Some(Canceller::Owner) => Some("owner_ended"),
        _ => None,
    };
    if let Some(reason) = reason {
        value["cancel_reason"] = json!(reason);
    }
    value
}

fn lines(snapshot: &ProcessSnapshot) -> Value {
    let log = crate::shell_log::Reader::default().chunk(&snapshot.log, None, 0, None);
    json!(log.text.lines().collect::<Vec<_>>())
}

pub(crate) fn call(tools: &Tools<'_>, session: &str, request: WorkCall) -> Result<Value, ApiError> {
    if matches!(request, WorkCall::SessionShells) {
        return Ok(super::context::collect(tools, session));
    }
    let Some(processes) = tools.processes else {
        return request.offline();
    };
    let mut entries = tools.tasks.0.borrow_mut();
    let mut rows: Vec<_> = entries
        .values_mut()
        .filter(|task| task.owner == session)
        .collect();
    rows.sort_by_key(|task| task.started.started_at);
    let snapshot = |task: &Task| processes.snapshot(&task.started.process).map_err(sdk_error);
    let running = |snap: &ProcessSnapshot| matches!(snap.state, ProcessState::Running);
    match request {
        WorkCall::SessionShells => request.offline(),
        WorkCall::OwnerEnded => {
            let mut failure = None;
            for task in rows {
                match processes.cancel(&task.started.process).map_err(sdk_error) {
                    Ok(true) => {
                        task.cancel.get_or_insert(Canceller::Owner);
                    }
                    Ok(false) => (),
                    Err(error) => {
                        failure.get_or_insert(error);
                    }
                }
            }
            failure.map_or_else(|| Ok(json!({})), Err)
        }
        WorkCall::Tasks => {
            let tasks = rows
                .into_iter()
                .filter(|task| !task.ack)
                .map(|task| snapshot(task).map(|snap| row(task, &snap)))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(json!({"tasks":tasks}))
        }
        WorkCall::Resources => {
            let mut resources = std::collections::BTreeMap::new();
            for task in rows {
                if !task.resource_stopped && running(&snapshot(task)?) {
                    resources.insert(&task.alias, json!({
                        "id":task.alias,"kind":"shell","label":command_label(&task.request.command,48),
                        "detail":task.request.command,"pid":task.started.pid,"owner":"foundation-core",
                        "status":"running","can_stop":true,"can_logs":true,"can_health":true,
                        "created_at":task.started.started_at,
                    }));
                }
            }
            Ok(json!({"resources":resources.into_values().collect::<Vec<_>>()}))
        }
        WorkCall::ResourceLogs(ref id) | WorkCall::ResourceStop(ref id) => {
            for task in rows
                .into_iter()
                .rev()
                .filter(|task| !task.resource_stopped && task.alias == *id)
            {
                let snap = snapshot(task)?;
                if !running(&snap) {
                    continue;
                }
                if matches!(request, WorkCall::ResourceLogs(_)) {
                    return Ok(json!({"lines":lines(&snap)}));
                }
                if processes.cancel(&task.started.process).map_err(sdk_error)? {
                    task.cancel = Some(Canceller::Person);
                }
                task.resource_stopped = true;
                return Ok(json!({"result":"stopped","id":id}));
            }
            request.offline()
        }
        WorkCall::Task { ref id, .. }
        | WorkCall::TaskLog(ref id)
        | WorkCall::TaskAcknowledge(ref id)
        | WorkCall::TaskCancel(ref id) => {
            let Some(task) = rows.into_iter().find(|task| task.id == *id) else {
                return request.offline();
            };
            let snap = snapshot(task)?;
            match request {
                WorkCall::Task { .. } => Ok(json!({"task":row(task,&snap)})),
                WorkCall::TaskLog(_) => Ok(json!({"lines":lines(&snap)})),
                WorkCall::TaskAcknowledge(_) => {
                    let ended = !running(&snap);
                    task.ack |= ended;
                    Ok(json!({"acknowledged":ended}))
                }
                // The outer arm lets only TaskCancel reach here.
                _ => {
                    if !running(&snap) {
                        return Ok(json!({"requested":false,"reason":"already_ended"}));
                    }
                    if task.cancel.is_some() {
                        return Ok(json!({"requested":false,"reason":"already_requested"}));
                    }
                    if processes.cancel(&task.started.process).map_err(sdk_error)? {
                        task.cancel = Some(Canceller::Person);
                        Ok(json!({"requested":true}))
                    } else {
                        let reason = if running(&snapshot(task)?) {
                            "already_requested"
                        } else {
                            "already_ended"
                        };
                        Ok(json!({"requested":false,"reason":reason}))
                    }
                }
            }
        }
    }
}
