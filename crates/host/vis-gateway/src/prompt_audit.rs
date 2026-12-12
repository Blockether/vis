//! The prompt audit ledger lives in the project: `<root>/.vis/prompt-audit`.
//!
//! ```text
//! baseline.json    the audited parts of each variant
//! decisions.jsonl  one decision per line, append-only
//! auditor.json     the id of the auditor session
//! ```

use serde_json::Value;
use std::{
    io::Write as _,
    path::{Path, PathBuf},
};
use vis_core::{
    ApiError,
    services::{ApiFuture, AuditLedger, AuditWrite, PromptAuditStore},
    store::SessionFacts,
};

pub(crate) struct AuditFiles;

fn failed() -> ApiError {
    ApiError::new(
        500,
        "audit-unavailable",
        "Cannot read or write the prompt audit ledger.",
    )
}

fn dir(facts: &SessionFacts) -> Option<PathBuf> {
    let root = facts.root.as_deref()?;
    Some(Path::new(root).join(".vis").join("prompt-audit"))
}

fn read(path: &Path) -> Option<String> {
    std::fs::read_to_string(path).ok()
}

/// Add one line to the log of decisions.
fn append_line(path: &Path, row: &Value) -> std::io::Result<()> {
    let mut line = serde_json::to_string(row).unwrap_or_default();
    line.push('\n');
    std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)?
        .write_all(line.as_bytes())
}

/// Write a JSON document, readable by a person too.
fn put_json(path: &Path, value: &Value) -> std::io::Result<()> {
    let text = serde_json::to_string_pretty(value).unwrap_or_default();
    std::fs::write(path, format!("{text}\n"))
}

impl PromptAuditStore for AuditFiles {
    fn audit_read(&self, facts: SessionFacts) -> ApiFuture<'_, AuditLedger> {
        Box::pin(async move {
            let Some(dir) = dir(&facts) else {
                return Ok(AuditLedger::default());
            };
            tokio::task::spawn_blocking(move || AuditLedger {
                baseline: read(&dir.join("baseline.json")),
                decisions: read(&dir.join("decisions.jsonl")),
                auditor: read(&dir.join("auditor.json"))
                    .and_then(|text| serde_json::from_str::<Value>(&text).ok())
                    .and_then(|row| {
                        row.get("session_id")
                            .and_then(Value::as_str)
                            .map(str::to_owned)
                    }),
            })
            .await
            .map_err(|_| failed())
        })
    }

    fn audit_write(&self, facts: SessionFacts, write: AuditWrite) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let Some(dir) = dir(&facts) else {
                let message = "This session has no root to hold `.vis/prompt-audit`.";
                return Err(ApiError::new(400, "no-root", message).public(message));
            };
            tokio::task::spawn_blocking(move || -> std::io::Result<()> {
                std::fs::create_dir_all(&dir)?;
                match write {
                    AuditWrite::Decision(row) => append_line(&dir.join("decisions.jsonl"), &row),
                    AuditWrite::Baseline(doc) => put_json(&dir.join("baseline.json"), &doc),
                    AuditWrite::Auditor(id) => put_json(
                        &dir.join("auditor.json"),
                        &serde_json::json!({"session_id":id}),
                    ),
                }
            })
            .await
            .map_err(|_| failed())?
            .map_err(|_| failed())
        })
    }
}
