//! Run only the programs pinned by the install review. The worker stays jailed.
//! A program runs in its own jail unless its review approved `jail: false`.

use serde_json::Value;
use std::{collections::BTreeMap, io, path::PathBuf};
use vis_tools::worker::HostResult;
use vis_tools::worker::HostValue;
use vis_tools::worker::host::CallbackCancel;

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
    #[cfg(target_os = "linux")]
    background: unix::background::Pool,
    /// One jail launcher per program. It ends retired background trees.
    launchers: std::sync::Mutex<BTreeMap<String, vis_tools::jail::Launcher>>,
    /// Process groups of unjailed background programs.
    groups: std::sync::Mutex<Vec<i32>>,
}

/// Each session's background programs, for the gateway exit. A session can outlive it.
#[cfg(unix)]
struct Registry(std::sync::Mutex<Option<Vec<std::sync::Weak<Live>>>>);
#[cfg(unix)]
static LIVE: Registry = Registry::new();
#[cfg(unix)]
impl Registry {
    const fn new() -> Self {
        Self(std::sync::Mutex::new(Some(Vec::new())))
    }
    fn register(&self, live: &std::sync::Arc<Live>) -> Option<()> {
        let mut registry = self.0.lock().ok()?;
        let all = registry.as_mut()?;
        all.retain(|weak| weak.strong_count() > 0);
        all.push(std::sync::Arc::downgrade(live));
        Some(())
    }
    fn close(&self) {
        let mut registry = self
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let sessions = registry.take().unwrap_or_default();
        for live in sessions.iter().filter_map(std::sync::Weak::upgrade) {
            live.end();
        }
    }
}

#[cfg(unix)]
impl Live {
    fn end(&self) {
        #[cfg(target_os = "linux")]
        self.background.end();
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
    LIVE.close();
}

impl Approved {
    pub(super) fn new(
        programs: BTreeMap<String, Program>,
        user_home: PathBuf,
        session_root: Option<PathBuf>,
        state: Option<PathBuf>,
        vis_home: Option<PathBuf>,
    ) -> Option<Self> {
        // These programs run outside the jail. A member never gets one.
        #[cfg(feature = "identity-bootstrap")]
        if session_root
            .as_deref()
            .is_some_and(crate::host::runtime::member::owns)
        {
            return None;
        }
        #[cfg(unix)]
        return state.filter(|_| !programs.is_empty()).and_then(|state| {
            let live = std::sync::Arc::<Live>::default();
            LIVE.register(&live)?;
            Some(Self {
                programs,
                user_home,
                session_root,
                state,
                vis_home,
                live,
            })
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
        },
    }
}

#[cfg(not(unix))]
fn run(_: &Approved, _: Value, _: &CallbackCancel) -> io::Result<HostValue> {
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
#[cfg(all(test, windows))]
mod windows;
