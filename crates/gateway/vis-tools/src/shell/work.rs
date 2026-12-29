use super::{
    Canceller, ProcessSnapshot, ProcessState, Task, command_label, context::end_and_exit,
    log_error, sdk_error, stop,
};
use crate::Tools;
use vis_contract::{
    env::Var,
    task::{
        self as contract, SessionResource, SessionResourceEnd, SessionResourceKind,
        SessionResourceStatus, SessionResourceStop, TaskAcknowledgement, TaskCancel,
        TaskCancelRefusal, TaskKind, TaskOrigin, TaskState, TaskStatus,
    },
};
use vis_gateway_core::{
    ApiError,
    services::{WorkAnswer, WorkCall},
};

pub(crate) fn task_label(request: &crate::ShellRequest, max: usize) -> String {
    if matches!(request.command.trim(), "exec" | "&")
        && request.env.contains_key(Var::LangRendezvous.name())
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
    if request.env.contains_key(Var::LangOut.name())
        && request.env.contains_key(Var::LangErr.name())
        && let Some(program) = request
            .args
            .first()
            .and_then(|path| path.rsplit(['/', '\\']).next())
    {
        return command_label(program, max);
    }
    command_label(&request.command, max)
}

fn instant(at: u64) -> i64 {
    i64::try_from(at).unwrap_or(i64::MAX)
}

fn resource(task: &Task) -> SessionResource {
    SessionResource {
        id: task.alias.clone(),
        kind: SessionResourceKind::Shell,
        label: task_label(&task.request, 48),
        detail: task.request.command.clone(),
        pid: task.started.pid.into(),
        owner: "foundation-core".into(),
        status: SessionResourceStatus::Running,
        can_stop: true,
        can_logs: true,
        can_health: true,
        created_at: instant(task.started.started_at),
    }
}

/// What a person sees of a shell.
pub(super) fn row(tools: &Tools<'_>, task: &Task, state: &ProcessState) -> contract::Task {
    let mut row = contract::Task {
        id: task.id.clone(),
        session_id: task.owner.as_str().into(),
        kind: TaskKind::Shell,
        name: format!("{} shell", task.id),
        label: Some(task_label(&task.request, 120)),
        state: TaskState::Running,
        origin: TaskOrigin {
            extension: tools.extension.map(str::to_owned),
            ..TaskOrigin::default()
        },
        started_at: instant(task.started.started_at),
        ended_at: None,
        cancel_reason: task.cancel.and_then(Canceller::reason),
        error: None,
        view_ids: Vec::new(),
        detached: false,
    };
    settle(&mut row, state);
    row
}

/// Give the row the state of its process.
pub(crate) fn settle(row: &mut contract::Task, state: &ProcessState) {
    let (ended, exit) = end_and_exit(state);
    row.ended_at = ended.map(instant);
    row.state = match state {
        ProcessState::Running => TaskState::Running,
        ProcessState::Exited { .. } if exit == Some(0) => TaskState::Done,
        ProcessState::Stopped { .. } => TaskState::Cancelled,
        ProcessState::Exited { .. } | ProcessState::Failed { .. } => TaskState::Failed,
    };
    row.error = (row.state == TaskState::Failed).then(|| "Task failed".to_owned());
}

fn log(snapshot: &ProcessSnapshot) -> Result<WorkAnswer, ApiError> {
    let text =
        crate::shell_log::tail(&snapshot.log).map_err(|error| sdk_error(log_error(&error)))?;
    let lines = text.lines().map(str::to_owned).collect();
    Ok(WorkAnswer::log(Some(lines)))
}

const fn refused(reason: TaskCancelRefusal) -> TaskCancel {
    TaskCancel {
        requested: false,
        reason: Some(reason),
    }
}

pub(crate) fn call(
    tools: &Tools<'_>,
    session: &str,
    request: WorkCall,
) -> Result<WorkAnswer, ApiError> {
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
    // A resource needs the state alone. A snapshot reads whole logs.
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
                if let Err(error) = stop(processes, task, canceller).map_err(sdk_error) {
                    failure.get_or_insert(error);
                }
            }
            failure.map_or(Ok(WorkAnswer::Ended), Err)
        }
        WorkCall::Resources => {
            let mut resources = std::collections::BTreeMap::new();
            for task in rows {
                if !task.resource_stopped && matches!(state(task)?, ProcessState::Running) {
                    resources.insert(&task.alias, resource(task));
                }
            }
            Ok(WorkAnswer::resources(resources.into_values().collect()))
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
                    return log(&snap);
                }
                stop(processes, task, Canceller::Person).map_err(sdk_error)?;
                task.resource_stopped = true;
                return Ok(WorkAnswer::ResourceStop(SessionResourceStop {
                    id: Some(id.clone()),
                    ..SessionResourceStop::new(SessionResourceEnd::Stopped)
                }));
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
                WorkCall::Task { .. } => {
                    let status = TaskStatus::new(row(tools, task, &snap.state));
                    Ok(WorkAnswer::Task(Box::new(status)))
                }
                WorkCall::TaskLog(_) => log(&snap),
                WorkCall::TaskAcknowledge(_) => {
                    let ended = !running(&snap);
                    if ended {
                        processes.read_end(&task.started.process);
                    }
                    Ok(WorkAnswer::Acknowledged(TaskAcknowledgement {
                        acknowledged: ended,
                    }))
                }
                // The outer arm lets only TaskCancel reach here.
                _ => {
                    let answer = if !running(&snap) {
                        refused(TaskCancelRefusal::AlreadyEnded)
                    } else if task.cancel.is_some() {
                        refused(TaskCancelRefusal::AlreadyRequested)
                    } else if stop(processes, task, Canceller::Person).map_err(sdk_error)? {
                        TaskCancel::new(true)
                    } else if running(&snapshot(task)?) {
                        refused(TaskCancelRefusal::AlreadyRequested)
                    } else {
                        refused(TaskCancelRefusal::AlreadyEnded)
                    };
                    Ok(WorkAnswer::Cancel(answer))
                }
            }
        }
    }
}
