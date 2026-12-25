//! Locate tools and read their reports.

use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
};
use vis_extension::{CallContext, Error};

/// Session scratch for the extension and its own child processes.
pub(crate) async fn session_scratch(cx: &CallContext) -> Result<PathBuf, Error> {
    let env: BTreeMap<String, String> = cx.host_call("hook-env", ()).await?;
    env.get("VIS_SESSION_TMPDIR")
        .map(PathBuf::from)
        .ok_or_else(|| crate::errors::failed("Missing session scratch"))
}

/// The first line of `text` that is not blank.
#[must_use]
pub fn first_line(text: &str) -> Option<&str> {
    text.lines().map(str::trim).find(|line| !line.is_empty())
}

/// The path of `program` on the session `PATH`, or `None`.
///
/// # Errors
/// The host refused the check.
pub async fn which(cx: &CallContext, program: &str) -> Result<Option<String>, Error> {
    #[cfg(windows)]
    let probe = cx.powershell("(Get-Command -CommandType Application -Name $env:VIS_PROGRAM -ErrorAction Ignore | Select-Object -First 1).Source").env("VIS_PROGRAM", program);
    #[cfg(not(windows))]
    let probe = cx.bash("command -v").arg(program);
    let done = probe.wait(None).await?;
    Ok(first_line(&done.stdout().await?).map(str::to_owned))
}

/// Read a granted source file or a report in worker scratch.
///
/// # Errors
/// The file cannot be read.
pub fn read_text(path: &Path) -> Result<String, Error> {
    vis_lang::fs::read_to_string(path).map_err(|error| {
        super::errors::failed(format!("{} cannot be read: {error}", path.display()))
    })
}
