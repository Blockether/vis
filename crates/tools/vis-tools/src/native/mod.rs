//! Native adapters. The gateway supplies live policy and the jailed launcher.

pub mod bridge;
mod files;
pub mod ignores;
mod process_log;
mod process_usage;
mod processes;
mod search;
#[cfg(windows)]
mod windows;

pub use files::NativeFiles;
pub use ignores::Ignores;
pub use process_log::open_process_log;
pub use processes::{Launcher, NativeProcesses, OwnedShell, ProcessLog, ShellChild};
pub use search::NativeSearch;
