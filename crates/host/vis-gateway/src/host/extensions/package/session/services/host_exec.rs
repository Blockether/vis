//! Run only the programs pinned by the install review. The worker stays jailed.
//! A program runs in its own jail unless its review approved `jail: false`.

use serde_json::Value;
use std::{collections::BTreeMap, io, path::PathBuf};
use vis_guest::{HostResult, native::CallbackCancel};

use super::super::approval::Program;

pub(super) struct Approved {
    #[cfg(unix)]
    programs: BTreeMap<String, Program>,
    #[cfg(unix)]
    user_home: PathBuf,
    #[cfg(unix)]
    session_root: Option<PathBuf>,
    #[cfg(unix)]
    state: PathBuf,
    #[cfg(unix)]
    vis_home: Option<PathBuf>,
    /// One jail launcher per program. It ends retired background trees on drop.
    #[cfg(unix)]
    launchers: std::sync::Mutex<BTreeMap<String, vis_guest::jail::Launcher>>,
    /// Process groups of unjailed background programs, killed when the session ends.
    #[cfg(unix)]
    groups: std::sync::Mutex<Vec<i32>>,
}

impl Approved {
    pub(super) fn new(
        programs: BTreeMap<String, Program>,
        user_home: PathBuf,
        session_root: Option<PathBuf>,
        state: Option<PathBuf>,
        vis_home: Option<PathBuf>,
    ) -> Option<Self> {
        #[cfg(unix)]
        return (!programs.is_empty()).then_some(Self {
            programs,
            user_home,
            session_root,
            state: state?,
            vis_home,
            launchers: std::sync::Mutex::default(),
            groups: std::sync::Mutex::default(),
        });
        #[cfg(not(unix))]
        {
            let _ = (programs, user_home, session_root, state, vis_home);
            None
        }
    }
}

#[cfg(unix)]
impl Drop for Approved {
    fn drop(&mut self) {
        for group in self
            .groups
            .get_mut()
            .map(std::mem::take)
            .unwrap_or_default()
        {
            // SAFETY: each group was started by this session with its own process group.
            unsafe { libc::killpg(group, libc::SIGKILL) };
        }
        for launcher in self
            .launchers
            .get_mut()
            .map(std::mem::take)
            .unwrap_or_default()
            .into_values()
        {
            launcher.end_retired().map(drop).unwrap_or_default();
        }
    }
}

pub(super) fn call(
    approved: Option<&Approved>,
    payload: Value,
    cancel: &CallbackCancel,
) -> HostResult {
    match approved
        .ok_or_else(|| io::Error::other("Only installed packages can use approved host programs."))
        .and_then(|approved| run(approved, payload, cancel))
    {
        Ok(value) => HostResult::Value { value },
        Err(error) => HostResult::Error {
            error: error.to_string(),
            error_data: None,
            cancelled: cancel.is_cancelled().then_some(true),
        },
    }
}

#[cfg(not(unix))]
fn run(_: &Approved, _: Value, _: &CallbackCancel) -> io::Result<Value> {
    Err(io::Error::other(
        "Approved host programs are not supported on this platform.",
    ))
}

#[cfg(unix)]
mod unix;
#[cfg(unix)]
use unix::run;

#[cfg(all(test, unix))]
mod tests;
