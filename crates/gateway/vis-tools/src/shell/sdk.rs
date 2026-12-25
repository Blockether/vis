//! The Shell routes of the SDK. The trusted HTTP adapter selects the SDK namespace before it
//! calls here.

use super::{
    Ask, Call, Input, Launch, LogRange, PROGRAM_NOT_FOUND, ProcessState, ShellDoor, Task, cancel,
    log_error, log_page, observe_one, report, sdk_error, send, stage, start, wall_and_processes,
    wide,
};
use crate::{Caller, Error, Tools, shell_log};
use serde::Serialize;
use serde_json::{Value, json};
use vis_contract::shell::{ShellResult, ShellStage, ShellStart};
use vis_gateway_core::{
    ApiError,
    services::ShellCall,
    tool_output::{MAX_INLINE_BYTES, inline},
};

/// A result whose id is the Task id.
#[derive(Serialize)]
struct SdkShell {
    #[serde(flatten)]
    result: ShellResult,
    name: String,
    session_id: String,
}

fn is_owned(caller: &Caller, task: &Task) -> bool {
    task.owner == caller.session
        && task.namespace == caller.namespace
        && task.request.door != ShellDoor::Sandbox
}

/// A task by its id, or the newest one with this name.
fn find(tools: &Tools<'_>, caller: &Caller, id: &str, can_be_name: bool) -> Result<Task, ApiError> {
    let by_name = || {
        let rows = tools.tasks.0.lock();
        rows.values()
            .filter(|task| can_be_name && is_owned(caller, task) && task.alias == id)
            .max_by_key(|task| task.started.started_at)
            .cloned()
    };
    tools
        .tasks
        .get(caller, id)
        .filter(|task| is_owned(caller, task))
        .or_else(by_name)
        .ok_or_else(|| {
            let message = "No such Shell process for this caller.";
            ApiError::new(404, "shell-not-found", message).public(message)
        })
}

fn snapshot(
    tools: &Tools<'_>,
    caller: &Caller,
    task: &Task,
    wait_ms: u64,
) -> Result<SdkShell, ApiError> {
    let (clock, _) = wall_and_processes(tools).map_err(sdk_error)?;
    let snapshot = observe_one(tools, task, wait_ms).map_err(sdk_error)?;
    let mut result = stage(task, &snapshot, clock, ShellStage::Run);
    if matches!(snapshot.state, ProcessState::Running) {
        let mut reader = shell_log::Reader::default();
        let log = reader
            .chunk(&snapshot.log, None, 0, Some(MAX_INLINE_BYTES))
            .map_err(|error| sdk_error(log_error(&error)))?;
        result.out = inline(&log.text).0.into_owned();
        result.offset = wide(log.offset);
        result.next_offset = wide(log.next);
        result.duration_ms = Some(result.uptime_ms);
    }
    report(tools, caller, task, &result);
    result.id = task.id.clone();
    Ok(SdkShell {
        result,
        name: task.alias.clone(),
        session_id: caller.session.clone(),
    })
}

/// The failure of a start. `has_cwd` tells whether the request named a directory.
fn start_error(error: Error, command: &str, has_cwd: bool) -> ApiError {
    let public = |code, message: &str| ApiError::new(400, code, message).public(message);
    match error.kind {
        // A missing program is not a missing directory.
        Some("FileNotFoundError") if error.message == PROGRAM_NOT_FOUND => public(
            "shell-program-not-found",
            &format!("Shell program was not found: {command}"),
        ),
        // Without a cwd the launch itself failed: keep its own message.
        Some("FileNotFoundError") if !has_cwd => public(
            "invalid-request",
            &format!("The Shell process could not start: {}", error.message),
        ),
        Some("FileNotFoundError") => public("shell-cwd-not-found", "Shell cwd does not exist."),
        Some("NotADirectoryError") => {
            public("shell-cwd-not-directory", "Shell cwd is not a directory.")
        }
        _ => sdk_error(error),
    }
}

fn launch(tools: &Tools<'_>, caller: &Caller, body: ShellStart) -> Result<Task, ApiError> {
    let (command, has_cwd) = (body.command.clone(), body.cwd.is_some());
    let door = if body.is_jailed {
        ShellDoor::JailedExtension
    } else {
        ShellDoor::TrustedExtension
    };
    Launch::sdk(body)
        .and_then(|launch| {
            let call = Call {
                door,
                ask: Ask::Start(Box::new(launch)),
                wait_ms: 0,
                can_join: true,
            };
            start(tools, caller, call)
        })
        .map(|(task, _)| task)
        .map_err(|error| start_error(error, &command, has_cwd))
}

/// Whether a process still runs. This reads no output.
pub(crate) fn runs(tools: &Tools<'_>, caller: &Caller, id: &str) -> Result<bool, ApiError> {
    let (_, processes) = wall_and_processes(tools).map_err(sdk_error)?;
    tools.policy.tool(caller, "bash").map_err(sdk_error)?;
    let task = find(tools, caller, id, true)?;
    let state = processes
        .process_state(&task.started.process)
        .map_err(sdk_error)?;
    Ok(matches!(state, ProcessState::Running))
}

pub(crate) fn call(
    tools: &Tools<'_>,
    caller: &Caller,
    request: ShellCall,
) -> Result<Value, ApiError> {
    let (clock, processes) = wall_and_processes(tools).map_err(sdk_error)?;
    tools.policy.tool(caller, "bash").map_err(sdk_error)?;
    match request {
        ShellCall::Start(body) => {
            let task = launch(tools, caller, body)?;
            Ok(json!(snapshot(tools, caller, &task, 0)?))
        }
        ShellCall::List => {
            let rows = tools.tasks.0.lock();
            let owned = rows.values().filter(|task| is_owned(caller, task));
            let tasks: Vec<_> = owned.cloned().collect();
            drop(rows);
            let rows = tasks
                .iter()
                .map(|task| snapshot(tools, caller, task, 0))
                .collect::<Result<Vec<_>, _>>()?;
            Ok(json!({"shell":rows}))
        }
        ShellCall::Read { id, wait_ms } => {
            let task = find(tools, caller, &id, true)?;
            Ok(json!(snapshot(tools, caller, &task, wait_ms.min(10_000))?))
        }
        // HTTP reads one cursor window. A future adapter can collect the
        // page stream when max_pages requests more than one window.
        ShellCall::Logs { id, options } => {
            let task = find(tools, caller, &id, false)?;
            let range = LogRange::read(&options).map_err(sdk_error)?;
            let snap = processes
                .snapshot(&task.started.process)
                .map_err(sdk_error)?;
            let mut reader = shell_log::Reader::default();
            let page = log_page(&task, &snap, clock, &range, &mut reader).map_err(sdk_error)?;
            Ok(json!(ShellResult { id, ..page }))
        }
        ShellCall::Input {
            id,
            text,
            is_enter,
            is_last,
        } => {
            let task = find(tools, caller, &id, false)?;
            let input = Input::text(&text, is_enter, is_last, &task);
            let sent = send(tools, &task, input).map_err(sdk_error)?;
            Ok(json!(ShellResult { id, ..sent }))
        }
        ShellCall::Stop { id } => {
            let task = find(tools, caller, &id, false)?;
            cancel(tools, &task).map_err(sdk_error)?;
            Ok(json!(snapshot(tools, caller, &task, 0)?))
        }
    }
}
