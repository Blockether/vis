//! Call-scoped language services. Only the gateway knows the caller and its grants.
use serde::{Deserialize, Serialize};
use std::time::Duration;
use vis_extension::{CallContext, Result};

/// The session root's changes against HEAD, including untracked files and deleted paths.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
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

/// Aggregate counts only. No session IDs, arguments or output cross the boundary.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct BuildStatus {
    pub active: bool,
    pub waiting: usize,
    pub workers: usize,
}

/// Wait for a build slot. Repeated acquisition by this call is idempotent.
/// The gateway also releases it on cancellation or when the call ends.
pub async fn acquire_build(cx: &CallContext, interactive: bool) -> Result<()> {
    let op = if interactive {
        "interactive"
    } else {
        "acquire"
    };
    cx.host_call("language-build", op).await
}

/// Try to reserve a detached warmup. The driver creates this completion file
/// when ready or on exit. A busy scheduler returns None without queuing.
pub async fn try_warmup(cx: &CallContext) -> Result<Option<String>> {
    cx.host_call("language-build", "warmup").await
}

/// Release the caller's detached reservation when startup fails or is stopped.
pub async fn finish_warmup(cx: &CallContext, marker: &str) -> Result<()> {
    cx.host_call("language-build", serde_json::json!({"warmed":marker}))
        .await
}

/// Yield the slot early, e.g. before waiting for interactive input.
pub async fn release_build(cx: &CallContext) -> Result<()> {
    cx.host_call("language-build", "release").await
}

/// Inspect the queue for the current checkout and access scope.
pub async fn build_status(cx: &CallContext) -> Result<BuildStatus> {
    cx.host_call("language-build", "status").await
}
