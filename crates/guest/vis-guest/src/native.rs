//! Run installed native runtime packages. The worker transport requires Unix.

mod environment;
mod installed;
#[cfg(any(unix, windows))]
mod net;
mod package;
#[cfg(any(unix, windows))]
mod package_calls;
#[cfg(any(unix, windows))]
mod peer;
#[cfg(any(unix, windows))]
mod process;
#[cfg(any(unix, windows))]
mod pump;
mod review;
#[cfg(any(target_os = "macos", target_os = "linux"))]
#[expect(
    clippy::arithmetic_side_effects,
    reason = "Wire caps and reservation counts bound offsets, queue bytes and clock increments"
)]
#[expect(
    clippy::expect_used,
    reason = "Schema checks and the generation lock establish field and slot invariants"
)]
#[expect(
    clippy::indexing_slicing,
    reason = "Schema fields and checked buffer or UTF-8 boundaries govern wire indexing"
)]
pub mod session_peer;
mod target;
pub mod transfer;

pub use environment::{PackageEnvironment, blocked_env, requestable_cli_env};
pub use installed::{discover_installed, discover_installed_where};
pub use package::{
    CommandKind, CommandPaths, Package, PackageOperation, PythonInterpreter, SystemInterpreter,
    windows_python_jail_error,
};
#[cfg(any(unix, windows))]
pub use package_calls::{
    SESSION_ASK_FORM, arguments as session_arguments, file_bindings, result as session_result,
};
#[cfg(any(unix, windows))]
pub use peer::{CallbackCancel, HostCalls, HostFailure, HostRequest};
#[cfg(any(unix, windows))]
pub use process::{LaunchPurpose, LaunchStdio, Launcher, StopScope, WorkerProcess};
#[cfg(any(unix, windows))]
pub use pump::{PackageRuntime, SharedExtension, SharedPackage};
pub use review::{PackageDigestInput, PackageSha256};
pub use target::Target;

#[cfg(any(unix, windows))]
use std::{fmt, io};

#[cfg(any(unix, windows))]
#[derive(Debug)]
pub(crate) enum Error {
    Io(io::Error),
    PeerLost,
    Deadline(&'static str),
    Exited,
    InvalidConfig(&'static str),
}

#[cfg(any(unix, windows))]
impl From<io::Error> for Error {
    fn from(error: io::Error) -> Self {
        Self::Io(error)
    }
}

#[cfg(any(unix, windows))]
impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(e) => write!(out, "runtime worker I/O: {e}"),
            Self::PeerLost => out.write_str("The runtime worker exited."),
            Self::Deadline(phase) => write!(
                out,
                "The runtime worker did not finish {phase} before its deadline."
            ),
            Self::Exited => out.write_str("The runtime worker exited during startup."),
            Self::InvalidConfig(reason) => {
                write!(out, "Invalid runtime worker configuration: {reason}")
            }
        }
    }
}

#[cfg(any(unix, windows))]
impl std::error::Error for Error {}

#[cfg(any(unix, windows))]
pub(crate) type Result<T> = std::result::Result<T, Error>;
