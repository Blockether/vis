//! Call-scoped language services. Only the gateway knows the caller and its grants.
use crate::Freshness;
use serde::{Deserialize, Serialize};
use std::time::Duration;
use vis_extension::{CallContext, Result};

/// The session root's changes against HEAD, including untracked files and deleted paths.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize, Deserialize)]
pub struct Affected {
    /// Opaque snapshot token. Do not compare tokens from different checkouts.
    pub revision: String,
    /// Monotonic within this live checkout journal, even after reverting an edit.
    pub sequence: u64,
    /// Slash-separated paths relative to the session root. Renames include both names.
    pub paths: Vec<String>,
    /// If false, do not narrow checks or rely on an old REPL snapshot.
    pub complete: bool,
}

impl Affected {
    /// A complete starting point for verifying a run.
    pub fn token(&self) -> Option<&str> {
        (self.complete && !self.revision.is_empty()).then_some(self.revision.as_str())
    }
}

/// Check the journal even when HEAD has returned to its original value.
/// Losing the journal must not discard the runner's verdict or failure details.
pub async fn freshness(cx: &CallContext, before: Option<&str>) -> Freshness {
    let Some(token) = before.filter(|s| !s.is_empty()) else {
        return Freshness::Unknown;
    };
    let after = affected_since(cx, token).await.ok();
    compare(token, after.as_ref())
}

fn compare(token: &str, after: Option<&Affected>) -> Freshness {
    match after {
        Some(snapshot) if snapshot.token().is_some() => {
            if snapshot.revision == token && snapshot.paths.is_empty() {
                Freshness::Stable
            } else {
                Freshness::Changed
            }
        }
        _ => Freshness::Unknown,
    }
}

/// Read changes without sending source or choosing another session's root.
pub async fn affected(cx: &CallContext) -> Result<Affected> {
    cx.host_call("language-affected", ()).await
}

/// Changes since this worker last loaded a complete revision, including commits
/// and restores. An expired or unknown token requires a full refresh.
pub async fn affected_since(cx: &CallContext, revision: &str) -> Result<Affected> {
    cx.host_call("language-affected", revision).await
}

/// Wait up to `timeout`, at most 30 seconds, for a checkout change, or return the
/// unchanged snapshot. The gateway wakes callers on a peer scan and also checks
/// for external edits.
pub async fn wait_for_changes(
    cx: &CallContext,
    revision: &str,
    timeout: Duration,
) -> Result<Affected> {
    let wait_ms = timeout.as_millis().min(30_000);
    cx.host_call(
        "language-affected",
        serde_json::json!({"since":revision,"wait_ms":wait_ms}),
    )
    .await
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn checkout_history_must_cover_the_whole_run() {
        let mut snapshot = Affected {
            revision: "start".into(),
            sequence: 1,
            paths: vec![],
            complete: true,
        };
        assert_eq!(compare("start", None), Freshness::Unknown);
        assert_eq!(compare("start", Some(&snapshot)), Freshness::Stable);
        assert_eq!(compare("old", Some(&snapshot)), Freshness::Changed);
        snapshot.paths.push("edited-and-restored".into());
        assert_eq!(compare("start", Some(&snapshot)), Freshness::Changed);
        snapshot.complete = false;
        assert_eq!(snapshot.token(), None);
        assert_eq!(compare("start", Some(&snapshot)), Freshness::Unknown);
        snapshot.complete = true;
        snapshot.revision.clear();
        assert_eq!(snapshot.token(), None);
        assert_eq!(compare("start", Some(&snapshot)), Freshness::Unknown);
    }
}
