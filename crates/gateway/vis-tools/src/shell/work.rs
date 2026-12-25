use super::{
    Canceller, ProcessSnapshot, ProcessState, Task, command_label, context::end_and_exit,
    log_error, sdk_error,
};
use crate::Tools;
use serde_json::{Value, json};
use vis_contract::task::{self as contract, TaskCancelReason, TaskKind, TaskOrigin, TaskState};
use vis_gateway_core::{ApiError, services::WorkCall};

pub(crate) fn task_label(request: &crate::ShellRequest, max: usize) -> String {
    if matches!(request.command.trim(), "exec" | "&")
        && request.env.contains_key("VIS_LANG_RENDEZVOUS")
    {
        // The driver path and arguments are private to the extension.
        return match request
            .args
            .first()
            .and_then(|path| path.rsplit(['/', '\\']).next())
        {
            Some("node" | "node.exe") => "Node.js REPL",
            Some("bun" | "bun.exe") => "Bun REPL",
            _ => "Language REPL",
        }
        .into();
    }
    if request.env.contains_key("VIS_LANG_OUT")
        && request.env.contains_key("VIS_LANG_ERR")
        && let Some(program) = request
            .args
            .first()
            .and_then(|path| path.rsplit(['/', '\\']).next())
    {
        return command_label(program, max);
    }
    command_label(&request.command, max)
}

fn row(task: &Task, state: &ProcessState) -> contract::Task {
    let (ended, exit) = end_and_exit(state);
    let state = match state {
        ProcessState::Running => TaskState::Running,
        ProcessState::Exited { .. } if exit == Some(0) => TaskState::Done,
        ProcessState::Stopped { .. } => TaskState::Cancelled,
        ProcessState::Exited { .. } | ProcessState::Failed { .. } => TaskState::Failed,
    };
    let instant = |at: u64| i64::try_from(at).unwrap_or(i64::MAX);
    contract::Task {
        id: task.id.clone(),
        session_id: task.owner.as_str().into(),
        kind: TaskKind::Shell,
        name: format!("{} shell", task.id),
        label: Some(task_label(&task.request, 120)),
        state,
        origin: TaskOrigin::default(),
        started_at: instant(task.started.started_at),
        ended_at: ended.map(instant),
        cancel_reason: match task.cancel {
            Some(Canceller::Person) => Some(TaskCancelReason::Person),
            Some(Canceller::Turn) => Some(TaskCancelReason::Turn),
            Some(Canceller::Owner) => Some(TaskCancelReason::OwnerEnded),
            Some(Canceller::Model) | None => None,
        },
        error: (state == TaskState::Failed).then(|| "Task failed".to_owned()),
        view_ids: Vec::new(),
        detached: false,
    }
}

fn lines(snapshot: &ProcessSnapshot) -> Result<Value, ApiError> {
    let log = crate::shell_log::Reader::default()
        .chunk(&snapshot.log, None, 0, None)
        .map_err(|error| sdk_error(log_error(&error)))?;
    Ok(json!(log.text.lines().collect::<Vec<_>>()))
}

pub(crate) fn call(tools: &Tools<'_>, session: &str, request: WorkCall) -> Result<Value, ApiError> {
    let Some(processes) = tools.processes else {
        return request.offline();
    };
    let mut entries = tools.tasks.0.lock();
    let mut rows: Vec<_> = entries
        .values_mut()
        .filter(|task| task.owner == session)
        .collect();
    rows.sort_by_key(|task| task.started.started_at);
    let snapshot = |task: &Task| processes.snapshot(&task.started.process).map_err(sdk_error);
    let running = |snap: &ProcessSnapshot| matches!(snap.state, ProcessState::Running);
    // A list needs the state alone. A snapshot reads whole logs.
    let state = |task: &Task| {
        processes
            .process_state(&task.started.process)
            .map_err(sdk_error)
    };
    match request {
        WorkCall::OwnerEnded | WorkCall::WaiterEnded(_) => {
            let canceller = if let WorkCall::WaiterEnded(ids) = &request {
                rows.retain(|task| ids.contains(&task.id));
                Canceller::Turn
            } else {
                Canceller::Owner
            };
            let mut failure = None;
            for task in rows {
                match processes.cancel(&task.started.process).map_err(sdk_error) {
                    Ok(true) => {
                        task.cancel.get_or_insert(canceller);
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
                .map(|task| state(task).map(|state| row(task, &state)))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(json!({"tasks":tasks}))
        }
        WorkCall::Resources => {
            let mut resources = std::collections::BTreeMap::new();
            for task in rows {
                if !task.resource_stopped && matches!(state(task)?, ProcessState::Running) {
                    resources.insert(&task.alias, json!({
                        "id":task.alias,"kind":"shell","label":task_label(&task.request,48),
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
                    return Ok(json!({"lines":lines(&snap)?}));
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
                WorkCall::Task { .. } => Ok(json!({"task":row(task,&snap.state)})),
                WorkCall::TaskLog(_) => Ok(json!({"lines":lines(&snap)?})),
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
