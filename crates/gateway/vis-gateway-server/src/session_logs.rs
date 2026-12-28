//! The log files of one session, for `read_session` and the session logs route. This reads files under
//! `<home>/logs`, never the store.

use crate::log_retention::{OUTPUT_DIR, now_ms, output_expired};
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    fs,
    io::{Read, Seek, SeekFrom},
    path::{Path, PathBuf},
};
use vis_contract::{
    history::HistoryRouting,
    open::{Object, or_default},
};
use vis_gateway_core::{
    ApiError,
    services::{HistoryLog, HistoryLogKind, LogQuery, ShellEnd},
};
use vis_store::logs::{ROUTING, is_date, safe_name};

/// The most entries in one list page, and the most bytes in one text page.
const LIST_LIMIT: u64 = 200;
const LIST_DEFAULT: u64 = 50;
const TEXT_LIMIT: u64 = 65_536;
const TEXT_DEFAULT: u64 = 16_384;

/// The source of a log file. A listing shows its text.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "lowercase")]
enum LogKind {
    Shell,
    Runtime,
    Routing,
}

impl LogKind {
    /// The folder of a day that holds these logs, for an execution log.
    fn as_str(self) -> &'static str {
        match self {
            Self::Shell => "shell",
            Self::Runtime => "runtime",
            Self::Routing => "routing",
        }
    }
}

struct Entry {
    name: String,
    kind: LogKind,
    path: PathBuf,
    bytes: u64,
    modified: u64,
}

fn modified(meta: &fs::Metadata) -> u64 {
    meta.modified()
        .ok()
        .and_then(|time| time.duration_since(std::time::UNIX_EPOCH).ok())
        .map_or(0, |d| u64::try_from(d.as_millis()).unwrap_or(u64::MAX))
}

fn entry(root: &Path, name: String, kind: LogKind) -> Option<Entry> {
    let path = root.join(&name);
    let meta = fs::symlink_metadata(&path).ok()?;
    meta.is_file().then(|| Entry {
        name,
        kind,
        path,
        bytes: meta.len(),
        modified: modified(&meta),
    })
}

pub(crate) fn dates(root: &Path) -> Vec<String> {
    fs::read_dir(root)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|row| row.file_name().into_string().ok())
        .filter(|name| is_date(name))
        .collect()
}

fn execution_entries(root: &Path, date: &str, kind: LogKind, sid: &str) -> Vec<Entry> {
    let source = kind.as_str();
    let folder = format!("{date}/{source}/{sid}");
    if [
        root.to_owned(),
        root.join(date),
        root.join(date).join(source),
        root.join(&folder),
    ]
    .iter()
    .any(|path| !fs::symlink_metadata(path).is_ok_and(|info| info.is_dir()))
    {
        return vec![];
    }
    fs::read_dir(root.join(&folder))
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|row| row.file_name().into_string().ok())
        .filter(|name| safe_name(name))
        .filter_map(|name| entry(root, format!("{folder}/{name}"), kind))
        .collect()
}

fn retained_entries(root: &Path, sid: &str) -> Vec<Entry> {
    let now = now_ms();
    let mut entries = vec![];
    for date in dates(root) {
        entries.extend(execution_entries(root, &date, LogKind::Shell, sid));
        entries.extend(execution_entries(root, &date, LogKind::Runtime, sid));
    }
    entries.retain(|entry| {
        let time =
            std::time::UNIX_EPOCH.checked_add(std::time::Duration::from_millis(entry.modified));
        time.is_some_and(|time| !output_expired(time, now))
    });
    for entry in &mut entries {
        entry.name = format!("{OUTPUT_DIR}/{}", entry.name);
    }
    entries
}

/// The execution and routing logs of the session, newest first.
fn entries(root: &Path, sid: &str) -> Vec<Entry> {
    let mut out = vec![];
    for date in dates(root) {
        out.extend(execution_entries(root, &date, LogKind::Shell, sid));
        out.extend(entry(
            root,
            format!("{date}/{ROUTING}/{sid}.jsonl"),
            LogKind::Routing,
        ));
    }
    if root.file_name().is_some_and(|name| name == "logs") {
        out.extend(retained_entries(&root.with_file_name(OUTPUT_DIR), sid));
    }
    let date = |name: &str| {
        name.strip_prefix("tool-output/")
            .unwrap_or(name)
            .split('/')
            .next()
            .unwrap_or_default()
            .to_owned()
    };
    out.sort_by(|a, b| {
        date(&b.name)
            .cmp(&date(&a.name))
            .then_with(|| b.name.cmp(&a.name))
    });
    out
}

/// Delete the shell and routing logs of a deleted session. Returns the files that went.
pub(crate) fn remove(root: &Path, sid: &str) -> usize {
    if !safe_name(sid) {
        return 0;
    }
    let mut removed = 0_usize;
    for entry in entries(root, sid) {
        // Runtime outputs can still be referenced by a fork. The age sweep removes them.
        if entry.kind == LogKind::Runtime {
            continue;
        }
        if fs::remove_file(&entry.path).is_ok() {
            removed = removed.saturating_add(1);
        }
        // Only an empty folder goes: the session folder of a day, then its parents.
        if let Some(dir) = entry.path.parent() {
            let _ = fs::remove_dir(dir);
        }
    }
    removed
}

fn bad(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

fn describe(entry: &Entry) -> Value {
    json!({"log":entry.name,"kind":entry.kind,"bytes":entry.bytes,"modified_at":entry.modified})
}

/// One page of the list, or one page of text of one file.
pub(crate) fn read(root: &Path, sid: &str, query: &LogQuery) -> Result<Value, ApiError> {
    if !safe_name(sid) {
        return Err(bad("This session has no log files."));
    }
    let all = entries(root, sid);
    let Some(name) = query.log.as_deref() else {
        let offset = query.offset.unwrap_or(0);
        let limit = query.limit.unwrap_or(LIST_DEFAULT).clamp(1, LIST_LIMIT);
        let start = usize::try_from(offset).unwrap_or(usize::MAX);
        let take = usize::try_from(limit).unwrap_or(usize::MAX);
        let next = offset.saturating_add(limit);
        let total = u64::try_from(all.len()).unwrap_or(u64::MAX);
        return Ok(json!({
            "logs": all.iter().skip(start).take(take).map(describe).collect::<Vec<_>>(),
            "total": total,
            "next_offset": (next < total).then_some(next),
        }));
    };
    // Only a name from the list of this session can be read.
    let entry = all
        .into_iter()
        .find(|entry| entry.name == name)
        .ok_or_else(|| {
            bad(format!(
                "Log {name} is not a log of this session. See view=\"logs\"."
            ))
        })?;
    let offset = query.offset.unwrap_or(0).min(entry.bytes);
    let limit = query.limit.unwrap_or(TEXT_DEFAULT).clamp(1, TEXT_LIMIT);
    let unreadable = |_| ApiError::new(500, "internal-error", "Cannot read the log file.");
    let mut file = fs::File::open(&entry.path).map_err(unreadable)?;
    file.seek(SeekFrom::Start(offset)).map_err(unreadable)?;
    let mut bytes = Vec::new();
    file.take(limit)
        .read_to_end(&mut bytes)
        .map_err(unreadable)?;
    let end = offset.saturating_add(u64::try_from(bytes.len()).unwrap_or(u64::MAX));
    // Stop before a character that the page cuts. The next page starts with it. A page
    // shorter than one character keeps its bytes, so that the reader moves on.
    let cut = std::str::from_utf8(&bytes)
        .err()
        .filter(|error| error.error_len().is_none() && end < entry.bytes)
        .map_or(bytes.len(), |error| error.valid_up_to());
    if cut > 0 {
        bytes.truncate(cut);
    }
    let end = offset.saturating_add(u64::try_from(bytes.len()).unwrap_or(u64::MAX));
    Ok(json!({"log": {
        "log": entry.name,
        "kind": entry.kind,
        "bytes": entry.bytes,
        "modified_at": entry.modified,
        "offset": offset,
        "next_offset": (end < entry.bytes).then_some(end),
        "text": String::from_utf8_lossy(&bytes),
    }}))
}

/// The first characters of a log, as a handle shows them.
fn preview(text: &str) -> String {
    text.chars()
        .take(vis_gateway_core::history::PREVIEW)
        .collect()
}

fn count_lines(text: &str) -> u64 {
    u64::try_from(text.lines().count()).unwrap_or(u64::MAX)
}

/// Turn, step, block and the rest of a file named after its block:
/// `turn-<turn>-step-<step>-form-<block>-<rest>.log`. Runtime output ends in
/// an id, a shell log in its alias. A silent shell has only `.exit` in place of `.log`.
fn block_place(name: &str) -> Option<(&str, i64, i64, &str)> {
    let file = name.rsplit('/').next()?;
    let file = file
        .strip_suffix(".log")
        .or_else(|| file.strip_suffix(EXIT_FILE))?;
    let (turn, rest) = file.strip_prefix("turn-")?.split_once("-step-")?;
    let (step, rest) = rest.split_once("-form-")?;
    let (form, rest) = rest.split_once('-')?;
    Some((turn, step.parse().ok()?, form.parse().ok()?, rest))
}

/// A routing event as its log keeps it.
#[derive(Deserialize)]
#[serde(rename_all = "kebab-case")]
struct RoutingEvent {
    #[serde(rename = "event/type")]
    kind: String,
    #[serde(default, deserialize_with = "or_default")]
    from_model: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    model: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    to_model: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    reason: Option<String>,
    #[serde(default, deserialize_with = "or_default")]
    error: Option<String>,
}

/// One routing failure of an iteration: what failed, where it went and why.
fn routing_row(event: Object) -> Option<HistoryRouting> {
    let event = RoutingEvent::deserialize(Value::Object(event)).ok()?;
    Some(HistoryRouting {
        kind: event.kind.strip_prefix("llm.routing/")?.to_owned(),
        from_model: event.from_model.or(event.model),
        to_model: event.to_model,
        reason: event.reason,
        error: event.error,
    })
}

/// The routing failures of the turns `turns`, by iteration id.
fn routing_rows(root: &Path, sid: &str, turns: &[String]) -> Vec<(String, String, HistoryRouting)> {
    let mut found = Vec::new();
    for path in vis_store::logs::routing_files(root, sid) {
        let Ok(text) = fs::read_to_string(&path) else {
            continue;
        };
        for line in text.lines() {
            let Ok(row) = serde_json::from_str::<vis_store::logs::RoutingLine>(line) else {
                continue;
            };
            if turns.contains(&row.turn_id)
                && let Some(failure) = routing_row(row.event)
            {
                found.push((row.turn_id, row.iteration_id, failure));
            }
        }
    }
    found
}

/// The end of the name of the file that says how a shell process ended.
const EXIT_FILE: &str = ".exit";

/// How a kept shell process ended, from the `.exit` file beside its log.
fn shell_exit(log: &Path) -> ShellEnd {
    fs::read_to_string(log.with_extension("exit"))
        .ok()
        .and_then(|text| serde_json::from_str(&text).ok())
        .unwrap_or_default()
}

/// What `read_session` shows besides the store for the turns `turns`:
/// routing failures by iteration, and runtime output and shell logs by block.
pub(crate) fn history(root: &Path, sid: &str, turns: &[String]) -> Vec<HistoryLog> {
    if !safe_name(sid) {
        return Vec::new();
    }
    let mut out = Vec::new();
    for (turn, iteration, failure) in routing_rows(root, sid, turns) {
        out.push(HistoryLog {
            kind: HistoryLogKind::Routing(failure),
            turn_id: turn,
            iteration_id: Some(iteration),
            ..HistoryLog::default()
        });
    }
    for entry in entries(root, sid) {
        let shell = match entry.kind {
            LogKind::Routing => continue,
            LogKind::Shell => true,
            LogKind::Runtime => false,
        };
        let Some((turn, step, block, rest)) = block_place(&entry.name) else {
            continue;
        };
        if !turns.iter().any(|id| id == turn) {
            continue;
        }
        let end = if shell {
            shell_exit(&entry.path)
        } else {
            ShellEnd::default()
        };
        let is_exit_file = entry.name.ends_with(EXIT_FILE);
        if is_exit_file && !end.is_silent {
            continue;
        }
        let Some(text) = log_text(&entry) else {
            continue;
        };
        out.push(HistoryLog {
            kind: if shell {
                HistoryLogKind::Shell(end)
            } else {
                HistoryLogKind::Runtime
            },
            label: if shell {
                rest.to_owned()
            } else {
                String::new()
            },
            turn_id: turn.to_owned(),
            step: Some(step),
            block: Some(block),
            bytes: if is_exit_file { 0 } else { entry.bytes },
            chars: u64::try_from(text.chars().count()).unwrap_or(u64::MAX),
            lines: count_lines(&text),
            preview: preview(&text),
            name: entry.name,
            ..HistoryLog::default()
        });
    }
    out
}

/// The text of a log. The `.exit` file stands for the log of a silent shell.
fn log_text(entry: &Entry) -> Option<String> {
    if entry.name.ends_with(EXIT_FILE) {
        return Some(String::new());
    }
    fs::read_to_string(&entry.path).ok()
}

/// The whole text of one log that `history` listed for this session.
pub(crate) fn history_text(root: &Path, sid: &str, name: &str) -> Option<String> {
    if !safe_name(sid) {
        return None;
    }
    // Only a file of this session's own list can be read.
    let entry = entries(root, sid)
        .into_iter()
        .find(|entry| entry.name == name)?;
    log_text(&entry)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_log_kind_keeps_its_text() {
        for kind in [LogKind::Shell, LogKind::Runtime, LogKind::Routing] {
            assert_eq!(json!(kind), json!(kind.as_str()));
        }
        assert_eq!(
            json!([LogKind::Shell, LogKind::Runtime, LogKind::Routing]),
            json!(["shell", "runtime", "routing"])
        );
    }

    fn temp() -> PathBuf {
        use vis_gateway_core::ports::Random;
        let root = std::env::temp_dir().join(format!(
            "vis-session-logs-{}",
            crate::server::NativeRandom.uuid().unwrap()
        ));
        fs::create_dir_all(&root).unwrap();
        root
    }

    fn query(log: Option<&str>, offset: Option<u64>, limit: Option<u64>) -> LogQuery {
        LogQuery {
            log: log.map(str::to_owned),
            offset,
            limit,
        }
    }

    #[test]
    fn remove_deletes_only_the_logs_of_the_session() {
        let root = temp();
        for name in [
            "2026-12-06/shell/s1/1.log",
            "2026-12-07/shell/s1/2.log",
            "2026-12-07/routing/s1.jsonl",
            "2026-12-07/shell/s2/1.log",
            "2026-12-07/routing/s2.jsonl",
            "2026-12-07/gateway-1.log",
        ] {
            let path = root.join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, "x").unwrap();
        }
        let removed = remove(&root, "s1");
        let refused = remove(&root, "..");
        let left = (
            root.join("2026-12-06/shell/s1").exists(),
            root.join("2026-12-07/shell/s1").exists(),
            root.join("2026-12-07/routing/s1.jsonl").exists(),
            root.join("2026-12-07/shell/s2/1.log").exists(),
            root.join("2026-12-07/routing/s2.jsonl").exists(),
            root.join("2026-12-07/gateway-1.log").exists(),
        );
        let _ = fs::remove_dir_all(&root);
        assert_eq!((removed, refused), (3, 0));
        assert_eq!(left, (false, false, false, true, true, true));
    }

    #[test]
    fn execution_logs_share_the_session_log_reader() {
        let home = temp();
        let diagnostics = home.join("logs");
        let output = home.join(crate::log_retention::OUTPUT_DIR);
        for (kind, body) in [("shell", "shell bytes"), ("runtime", "runtime bytes")] {
            let name = format!("2026-12-07/{kind}/s1/run.log");
            let path = output.join(&name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(&path, body).unwrap();
            let listed = read(&diagnostics, "s1", &query(None, None, None)).unwrap();
            let log = format!("tool-output/{name}");
            assert!(
                listed["logs"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .any(|row| row["log"] == log)
            );
            let page = read(&diagnostics, "s1", &query(Some(&log), None, None)).unwrap();
            assert_eq!(page["log"]["text"], body);
            assert!(read(&diagnostics, "other", &query(Some(&log), None, None)).is_err());
        }
        fs::remove_dir_all(home).unwrap();
    }

    // read_session puts shell logs on the block that started them, the
    // runtime output behind block.stdout, and routing failures on the iteration.
    #[test]
    fn history_places_logs_on_blocks_and_routing_on_iterations() {
        let home = temp();
        let logs = home.join("logs");
        let output = home
            .join(crate::log_retention::OUTPUT_DIR)
            .join("2026-12-07");
        let shell = output.join("shell/s1/turn-t1-step-2-form-3-bash-1.log");
        let runtime = output.join("runtime/s1/turn-t1-step-2-form-1-abc.log");
        for (path, body) in [
            (&shell, "cargo test\nok\n"),
            (&runtime, "x".repeat(70_000).as_str()),
        ] {
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, body).unwrap();
        }
        fs::write(
            shell.with_extension("exit"),
            r#"{"state":"exited","exit":101}"#,
        )
        .unwrap();
        // A shell that printed nothing has no log. Without the log of another one, its text is gone.
        for (name, end) in [
            ("rm-1", r#"{"state":"exited","exit":1,"is_silent":true}"#),
            ("ls-1", r#"{"state":"exited","exit":0,"is_silent":false}"#),
        ] {
            let path = format!("shell/s1/turn-t1-step-2-form-3-{name}.exit");
            fs::write(output.join(path), end).unwrap();
        }
        // Another turn stays out.
        fs::write(
            output.join("shell/s1/turn-t9-step-1-form-1-bash-2.log"),
            "other",
        )
        .unwrap();
        let line = |turn: &str, event: Value| vis_store::logs::RoutingLine {
            at_ms: 1_796_601_600_000,
            session_id: "s1".into(),
            turn_id: turn.into(),
            iteration_id: "i2".into(),
            position: 2,
            event: event.as_object().unwrap().clone(),
        };
        let fallback = json!({"event/type":"llm.routing/provider-fallback","from-model":"glm-5.3",
            "to-model":"kimi-k2","reason":"rate-limit","error":"429"});
        vis_store::logs::append_routing(&logs, &[line("t1", fallback), line("t9", json!({}))])
            .unwrap();
        let found = history(&logs, "s1", &["t1".to_owned()]);
        let routing: Vec<_> = found
            .iter()
            .filter_map(|log| match &log.kind {
                HistoryLogKind::Routing(failure) => Some((log, failure)),
                HistoryLogKind::Shell(_) | HistoryLogKind::Runtime => None,
            })
            .collect();
        assert_eq!(routing.len(), 1);
        assert_eq!(routing[0].0.iteration_id.as_deref(), Some("i2"));
        assert_eq!(routing[0].1.to_model.as_deref(), Some("kimi-k2"));
        assert_eq!(routing[0].1.kind, "provider-fallback");
        let ended = HistoryLogKind::Shell(ShellEnd {
            state: Some(vis_contract::history::HistoryShellState::Exited),
            exit: Some(101),
            is_silent: false,
        });
        let shells: Vec<_> = found
            .iter()
            .filter(|log| matches!(log.kind, HistoryLogKind::Shell(_)))
            .map(|log| (log.label.as_str(), log.chars))
            .collect();
        assert_eq!(shells, [("rm-1", 0), ("bash-1", 14)]);
        let silent = found.iter().find(|log| log.label == "rm-1").unwrap();
        assert_eq!(history_text(&logs, "s1", &silent.name).as_deref(), Some(""));
        let bash = found.iter().find(|log| log.kind == ended).unwrap();
        assert_eq!(
            (bash.step, bash.block, bash.label.as_str()),
            (Some(2), Some(3), "bash-1")
        );
        assert_eq!(bash.lines, 2);
        let output = HistoryLogKind::Runtime;
        let out = found.iter().find(|log| log.kind == output).unwrap();
        assert_eq!((out.block, out.chars), (Some(1), 70_000));
        assert_eq!(found.len(), 4);
        assert_eq!(history_text(&logs, "s1", &out.name).unwrap().len(), 70_000);
        assert_eq!(history_text(&logs, "s2", &out.name), None);
        fs::remove_dir_all(home).unwrap();
    }

    #[test]
    fn lists_and_pages_the_session_logs_and_refuses_other_files() {
        let root = temp();
        let put = |name: &str, text: &str| {
            let path = root.join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        };
        put("2026-12-06/shell/s1/1.log", "first\n");
        put("2026-12-07/shell/s1/2.log", "héllo world\n");
        put("2026-12-07/routing/s1.jsonl", "{}\n");
        put("2026-12-07/shell/s2/1.log", "other session\n");
        put("2026-12-07/gateway-1.log", "gateway\n");
        let list = read(&root, "s1", &query(None, None, None)).unwrap();
        let first = read(&root, "s1", &query(None, Some(1), Some(1))).unwrap();
        let page = read(
            &root,
            "s1",
            &query(Some("2026-12-07/shell/s1/2.log"), None, Some(2)),
        )
        .unwrap();
        let next = read(
            &root,
            "s1",
            &query(Some("2026-12-07/shell/s1/2.log"), Some(1), Some(2)),
        )
        .unwrap();
        let rest = read(
            &root,
            "s1",
            &query(Some("2026-12-07/shell/s1/2.log"), Some(3), None),
        )
        .unwrap();
        let other = read(
            &root,
            "s1",
            &query(Some("2026-12-07/shell/s2/1.log"), None, None),
        );
        let escape = read(&root, "s1", &query(Some("../../etc/passwd"), None, None));
        let gateway = read(
            &root,
            "s1",
            &query(Some("2026-12-07/gateway-1.log"), None, None),
        );
        let _ = fs::remove_dir_all(&root);
        let names: Vec<_> = list["logs"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| (row["log"].as_str().unwrap(), row["kind"].as_str().unwrap()))
            .collect();
        assert_eq!(
            names,
            [
                ("2026-12-07/shell/s1/2.log", "shell"),
                ("2026-12-07/routing/s1.jsonl", "routing"),
                ("2026-12-06/shell/s1/1.log", "shell"),
            ]
        );
        assert_eq!(list["total"], 3);
        assert!(list["next_offset"].is_null());
        assert_eq!(first["logs"][0]["log"], "2026-12-07/routing/s1.jsonl");
        assert_eq!(first["next_offset"], 2);
        assert_eq!(page["log"]["text"], "h");
        assert_eq!(page["log"]["next_offset"], 1);
        assert_eq!(next["log"]["text"], "é");
        assert_eq!(next["log"]["next_offset"], 3);
        assert_eq!(rest["log"]["text"], "llo world\n");
        assert!(rest["log"]["next_offset"].is_null());
        assert_eq!(rest["log"]["bytes"], 13);
        for refused in [other, escape, gateway] {
            assert_eq!(refused.unwrap_err().status, 400);
        }
    }
}
