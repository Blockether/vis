//! Each session keeps its baseline and decisions in `<root>/.vis/prompt-audit/<sid>`.

use std::{
    io::Write as _,
    path::{Path, PathBuf},
};
use vis_gateway_core::{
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

fn dir(root: &str, sid: &str) -> Option<PathBuf> {
    if sid.is_empty()
        || !sid
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'))
    {
        return None;
    }
    Some(Path::new(root).join(".vis").join("prompt-audit").join(sid))
}

fn read(path: &Path) -> Option<String> {
    std::fs::read_to_string(path).ok()
}

/// Add one line to the log of decisions.
fn append_line(path: &Path, mut line: String) -> std::io::Result<()> {
    line.push('\n');
    std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)?
        .write_all(line.as_bytes())
}

impl PromptAuditStore for AuditFiles {
    fn audit_read(&self, facts: SessionFacts) -> ApiFuture<'_, AuditLedger> {
        Box::pin(async move {
            let Some(dir) = facts
                .root
                .as_deref()
                .and_then(|root| dir(root, &facts.session.id))
            else {
                return Ok(AuditLedger::default());
            };
            tokio::task::spawn_blocking(move || AuditLedger {
                baseline: read(&dir.join("baseline.json")),
                decisions: read(&dir.join("decisions.jsonl")),
            })
            .await
            .map_err(|_| failed())
        })
    }

    fn audit_write(&self, facts: SessionFacts, write: AuditWrite) -> ApiFuture<'_, ()> {
        Box::pin(async move {
            let Some(dir) = facts
                .root
                .as_deref()
                .and_then(|root| dir(root, &facts.session.id))
            else {
                let message = "This session has no root to hold `.vis/prompt-audit`.";
                return Err(ApiError::new(400, "no-root", message).public(message));
            };
            tokio::task::spawn_blocking(move || -> std::io::Result<()> {
                std::fs::create_dir_all(&dir)?;
                match write {
                    AuditWrite::Decision(row) => append_line(&dir.join("decisions.jsonl"), row),
                    AuditWrite::Baseline(text) => {
                        std::fs::write(dir.join("baseline.json"), text + "\n")
                    }
                }
            })
            .await
            .map_err(|_| failed())?
            .map_err(|_| failed())
        })
    }
}

#[cfg(test)]
mod tests {
    use super::dir;

    #[test]
    fn sessions_under_one_root_use_separate_ledgers() {
        let first = dir("/project", "first").unwrap();
        let second = dir("/project", "second").unwrap();
        assert_ne!(first, second);
        assert!(first.ends_with(".vis/prompt-audit/first"));
        assert!(dir("/project", "../second").is_none());
    }
}
