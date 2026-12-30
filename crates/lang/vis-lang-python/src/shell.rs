//! Locate tools and read their reports.

use std::{
    cell::RefCell,
    collections::BTreeMap,
    path::{Path, PathBuf},
};
use vis_extension::{CallContext, Error, services::HostService};
use vis_lang::{Var, fs::PathExt as _};

/// Session scratch for the extension and its own child processes.
pub(crate) async fn session_scratch(cx: &CallContext) -> Result<PathBuf, Error> {
    let env: BTreeMap<String, String> = cx.host_call(HostService::HookEnv, ()).await?;
    env.get(Var::SessionTmpDir.name())
        .map(PathBuf::from)
        .ok_or_else(|| crate::errors::failed("Missing session scratch"))
}

/// The first line of `text` that is not blank.
#[must_use]
pub fn first_line(text: &str) -> Option<&str> {
    text.lines().map(str::trim).find(|line| !line.is_empty())
}

thread_local! {
    // The PATH of a session does not change, and a worker has one thread.
    static FOUND: RefCell<BTreeMap<String, String>> = const { RefCell::new(BTreeMap::new()) };
}

/// The path of `program` on the session `PATH`, or `None`.
///
/// # Errors
/// The host refused the check.
pub async fn which(cx: &CallContext, program: &str) -> Result<Option<String>, Error> {
    let known = FOUND.with_borrow(|found| found.get(program).cloned());
    if let Some(path) = known.filter(|path| Path::new(path).file_exists()) {
        return Ok(Some(path));
    }
    #[cfg(windows)]
    let probe = cx.powershell("(Get-Command -CommandType Application -Name $env:VIS_PROGRAM -ErrorAction Ignore | Select-Object -First 1).Source").env(Var::Program, program);
    #[cfg(not(windows))]
    let probe = cx.bash("command -v").arg(program);
    let done = probe.wait(None).await?;
    let path = first_line(&done.stdout().await?).map(str::to_owned);
    if let Some(path) = &path {
        FOUND.with_borrow_mut(|found| found.insert(program.to_owned(), path.clone()));
    }
    Ok(path)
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
