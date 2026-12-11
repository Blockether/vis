//! Run only the programs pinned by the install review. The worker stays jailed.

use serde_json::Value;
use std::{collections::BTreeMap, io, path::PathBuf};
use vis_guest::{HostResult, native::CallbackCancel};

use super::super::approval::UnjailedProgram;

pub(super) struct Approved {
    #[cfg(unix)]
    programs: BTreeMap<String, UnjailedProgram>,
    #[cfg(unix)]
    user_home: PathBuf,
    #[cfg(unix)]
    session_root: Option<PathBuf>,
    #[cfg(unix)]
    state: PathBuf,
}

impl Approved {
    pub(super) fn new(
        programs: BTreeMap<String, UnjailedProgram>,
        user_home: PathBuf,
        session_root: Option<PathBuf>,
        state: Option<PathBuf>,
    ) -> Option<Self> {
        #[cfg(unix)]
        return (!programs.is_empty()).then_some(Self {
            programs,
            user_home,
            session_root,
            state: state?,
        });
        #[cfg(not(unix))]
        {
            let _ = (programs, user_home, session_root, state);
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
        "Unjailed extension programs are not supported on this platform.",
    ))
}

#[cfg(unix)]
mod unix;
#[cfg(unix)]
use unix::run;

#[cfg(all(test, unix))]
mod tests;
