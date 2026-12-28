use super::{ProcessState, powershell};
use crate::Tools;
use std::collections::BTreeMap;
use vis_contract::context::Shell;

const STEP_MS: u64 = 30_000;

#[derive(Debug)]
pub(crate) struct Live {
    pub id: String,
    pub shell: Shell,
    /// The task runs long enough to be in the prompt.
    pub prompt: bool,
}

#[derive(Default)]
pub(crate) struct Samples {
    pub running: Vec<Live>,
    /// The exit code of each long task that ended.
    pub finished: BTreeMap<String, Option<i32>>,
}

pub(super) fn end_and_exit(state: &ProcessState) -> (Option<u64>, Option<i32>) {
    match *state {
        ProcessState::Running => (None, None),
        ProcessState::Exited { exit, finished_at } => (Some(finished_at), Some(exit)),
        ProcessState::Stopped {
            exit, finished_at, ..
        } => (Some(finished_at), exit),
        ProcessState::Failed { finished_at, .. } => (Some(finished_at), None),
    }
}

/// Snapshot the Tasks map without advancing the model's read cursor.
/// A row names the task and its state only: the log stays with the host.
pub(crate) fn collect(tools: &Tools<'_>, session: &str) -> Samples {
    let mut samples = Samples::default();
    let (Some(processes), Some(clock)) = (tools.processes, tools.clock) else {
        return samples;
    };
    let now = clock.wall_ms();
    let tasks = tools.tasks.0.lock();
    tools.tasks.2.lock().retain(|key| {
        if key.0 != session {
            return true;
        }
        let Some(task) = tasks.get(key) else {
            return false;
        };
        let start = task.started.started_at;
        let elapsed = |from: u64| now.saturating_sub(from);
        let Ok(snap) = processes.context_snapshot(&task.started.process) else {
            return true;
        };
        let id = &task.id;
        let (end, exit) = end_and_exit(&snap.state);
        if let Some(end) = end {
            if end.saturating_sub(start) >= STEP_MS {
                samples.finished.insert(id.clone(), exit);
            }
            return false;
        }
        let coarse = |from| (elapsed(from) / STEP_MS).saturating_mul(STEP_MS);
        let read = task.read_stdout.saturating_add(task.read_stderr);
        let command: String = task.request.command.chars().take(120).collect();
        samples.running.push(Live {
            id: id.clone(),
            prompt: elapsed(start) >= STEP_MS,
            shell: Shell {
                command,
                shell: powershell::INTERPRETER,
                started_at: start,
                uptime_ms: coarse(start),
                idle_ms: coarse(snap.last_output_at.unwrap_or(start).max(start)),
                new_bytes: snap.bytes.saturating_sub(read),
                is_tty: task.request.tty,
            },
        });
        true
    });
    samples
}
