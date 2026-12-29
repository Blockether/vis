//! The variables of a worker: from its door inside the host, from the process outside it.
use std::{ffi::OsString, path::PathBuf};
use vis_contract::env::filled;
pub use vis_contract::env::{Var, home_in};

/// The value, when it is more than spaces.
#[must_use]
pub fn os(var: Var) -> Option<OsString> {
    filled(match crate::fs::door() {
        Ok(Some(door)) => door.var(var),
        Ok(None) => std::env::var_os(var),
        Err(_) => None,
    })
}

/// [`os`] as text. A value that is not Unicode counts as no value.
#[must_use]
pub fn text(var: Var) -> Option<String> {
    os(var)?.into_string().ok()
}

/// [`os`] as a path.
#[must_use]
pub fn path(var: Var) -> Option<PathBuf> {
    os(var).map(PathBuf::from)
}

/// The home folder of the worker.
#[must_use]
pub fn home() -> Option<PathBuf> {
    home_in(os)
}
