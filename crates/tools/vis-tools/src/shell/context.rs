use super::{ProcessState, powershell};
use crate::{Tools, shell_log::Reader};
use serde_json::{Value, json};

const STEP_MS: u64 = 30_000;
pub(crate) const TAIL_BYTES: usize = 2048;

pub(crate) fn tail(log: &[u8]) -> String {
    let mut text = Reader::default()
        .chunk(log, None, -20, Some(TAIL_BYTES))
        .text;
    if text.len() > TAIL_BYTES {
        text.drain(..text.ceil_char_boundary(text.len() - TAIL_BYTES));
    }
    text
}

/// Snapshot the Tasks map without advancing the model's read cursor.
pub(crate) fn collect(tools: &Tools<'_>, session: &str) -> Value {
    let mut running = Vec::new();
    let mut finished = Vec::new();
    if let (Some(processes), Some(clock)) = (tools.processes, tools.clock) {
        let now = clock.wall_ms();
        for task in tools.tasks.0.borrow_mut().values_mut() {
            let start = task.started.started_at;
            if task.owner != session || task.context_done || now.saturating_sub(start) < STEP_MS {
                continue;
            }
            let Ok(snap) = processes.context_snapshot(&task.started.process) else {
                continue;
            };
            let (ended, exit) = match snap.state {
                ProcessState::Running => (None, None),
                ProcessState::Exited { exit, finished_at } => (Some(finished_at), Some(exit)),
                ProcessState::Stopped {
                    exit, finished_at, ..
                } => (Some(finished_at), exit),
                ProcessState::Failed { finished_at, .. } => (Some(finished_at), None),
            };
            let id = &task.id;
            let path = &task.started.log_path;
            if let Some(ended) = ended {
                task.context_done = true;
                if ended.saturating_sub(start) >= STEP_MS {
                    finished.push(json!({"id":id,"exit":exit,"log_path":path,"tail":snap.tail}));
                }
                continue;
            }
            let coarse = |from: u64| now.saturating_sub(from) / STEP_MS * 30;
            let command: String = task.request.command.chars().take(120).collect();
            running.push(json!({"id":id,"row":{
                "command":command, "shell":powershell::INTERPRETER, "started_at":start,
                "uptime_s":coarse(start), "idle_s":coarse(snap.last_output_at.unwrap_or(start).max(start)),
                "log_path":path, "next_offset":snap.bytes,
                "new_bytes":snap.bytes.saturating_sub(task.read_offset), "is_tty":task.request.tty,
            }}));
        }
    }
    json!({"running":running,"finished":finished})
}
