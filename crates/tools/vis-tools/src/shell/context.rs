use super::{ProcessState, powershell};
use crate::{Tools, shell_log::Reader};
use serde_json::{Value, json};
use std::collections::BTreeMap;

const STEP_MS: u64 = 30_000;
pub(crate) const TAIL_BYTES: u16 = 2048;

pub(crate) fn tail(log: &[u8]) -> String {
    let limit = usize::from(TAIL_BYTES);
    let mut text = Reader::default().chunk(log, None, -20, Some(limit)).text;
    text.drain(..text.ceil_char_boundary(text.len().saturating_sub(limit)));
    text
}

#[derive(Debug)]
pub(crate) struct Live {
    pub id: String,
    pub started_at: u64,
    pub log_path: Option<String>,
    pub row: Value,
}

#[derive(Default)]
pub(crate) struct Samples {
    pub running: Vec<Live>,
    pub finished: BTreeMap<String, Value>,
}

/// Snapshot the Tasks map without advancing the model's read cursor.
pub(crate) fn collect(tools: &Tools<'_>, session: &str) -> Samples {
    let mut samples = Samples::default();
    let (Some(processes), Some(clock)) = (tools.processes, tools.clock) else {
        return samples;
    };
    let now = clock.wall_ms();
    let mut tasks = tools.tasks.0.borrow_mut();
    for task in tasks
        .values_mut()
        .filter(|task| task.owner == session && !task.context_done)
    {
        let start = task.started.started_at;
        let elapsed = |from: u64| now.saturating_sub(from);
        if elapsed(start) < STEP_MS {
            continue;
        }
        let Ok(snap) = processes.context_snapshot(&task.started.process) else {
            continue;
        };
        let id = &task.id;
        let path = &task.started.log_path;
        let (end, exit) = match snap.state {
            ProcessState::Running => (None, None),
            ProcessState::Exited { exit, finished_at } => (Some(finished_at), Some(exit)),
            ProcessState::Stopped {
                exit, finished_at, ..
            } => (Some(finished_at), exit),
            ProcessState::Failed { finished_at, .. } => (Some(finished_at), None),
        };
        if let Some(end) = end {
            task.context_done = true;
            if end.saturating_sub(start) >= STEP_MS {
                samples.finished.insert(
                    id.clone(),
                    json!({"id":id,"exit":exit,"log_path":path,"tail":snap.tail}),
                );
            }
            continue;
        }
        let coarse = |from| (elapsed(from) / STEP_MS).saturating_mul(30);
        let command: String = task.request.command.chars().take(120).collect();
        samples.running.push(Live { id: id.clone(), started_at:start, log_path:path.clone(), row:json!({
            "command":command, "shell":powershell::INTERPRETER, "started_at":start,
            "uptime_s":coarse(start), "idle_s":coarse(snap.last_output_at.unwrap_or(start).max(start)),
            "log_path":path, "next_offset":snap.bytes,
            "new_bytes":snap.bytes.saturating_sub(task.read_offset), "is_tty":task.request.tty,
        }) });
    }
    samples
}
