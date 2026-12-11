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
    /// Background programs of this session.
    #[cfg(unix)]
    live: std::sync::Arc<Live>,
}

/// Background programs of one session. They end with the session or the gateway.
#[cfg(unix)]
#[derive(Default)]
struct Live {
    /// One jail launcher per program. It ends retired background trees.
    launchers: std::sync::Mutex<BTreeMap<String, vis_guest::jail::Launcher>>,
    /// Process groups of unjailed background programs.
    groups: std::sync::Mutex<Vec<i32>>,
}

/// Each session's background programs, for the gateway exit. A session can outlive it.
#[cfg(unix)]
static LIVE: std::sync::Mutex<Vec<std::sync::Weak<Live>>> = std::sync::Mutex::new(Vec::new());

#[cfg(unix)]
impl Live {
    fn end(&self) {
        let groups = self.groups.lock().map(|mut g| std::mem::take(&mut *g));
        for group in groups.unwrap_or_default() {
            // SAFETY: each group was started by this session with its own process group.
            unsafe { libc::killpg(group, libc::SIGKILL) };
        }
        let launchers = self.launchers.lock().map(|mut l| std::mem::take(&mut *l));
        for launcher in launchers.unwrap_or_default().into_values() {
            if let Err(error) = launcher.end_retired() {
                glog!("Cannot stop the background programs of a session: {error}");
            }
        }
    }
}

#[cfg(unix)]
impl Drop for Live {
    fn drop(&mut self) {
        self.end();
    }
}

/// Stop the background programs of every session. The gateway calls it before it exits.
pub(in crate::host) fn end_all() {
    #[cfg(unix)]
    for live in LIVE
        .lock()
        .map(|mut all| std::mem::take(&mut *all))
        .unwrap_or_default()
        .iter()
        .filter_map(std::sync::Weak::upgrade)
    {
        live.end();
    }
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
        return state.filter(|_| !programs.is_empty()).map(|state| {
            let live = std::sync::Arc::<Live>::default();
            if let Ok(mut all) = LIVE.lock() {
                all.retain(|weak| weak.strong_count() > 0);
                all.push(std::sync::Arc::downgrade(&live));
            }
            Self {
                programs,
                user_home,
                session_root,
                state,
                vis_home,
                live,
            }
        });
        #[cfg(not(unix))]
        {
            let _ = (programs, user_home, session_root, state, vis_home);
            None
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
