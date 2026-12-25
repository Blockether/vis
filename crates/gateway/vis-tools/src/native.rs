//! Join a neutral session worker to native host tools.
#![cfg(any(
    unix,
    all(windows, any(target_arch = "x86_64", target_arch = "aarch64"))
))]

mod authority;
pub mod bridge;
mod file_port;
#[cfg(windows)]
mod file_windows;
mod files;
pub mod index;
mod library;
mod process_log;
mod process_usage;
mod processes;
mod resources;
mod sdk;
mod search;
mod session;

pub use authority::{FileAuthority, Scope};
pub use file_port::NativeFiles;
#[cfg(unix)]
pub use files::{DirectoryCandidate, directory_candidates};
pub use files::{FileGrant, NativeFilesHost};
pub use library::{
    NativeLibrary, SkillGate, SkillView, discover as discover_skills, keep_nested_projects_in,
    manual_dir, nested_changed, on_nested_projects,
};
pub use process_log::{is_log_in_use, open_process_log};
pub use processes::{
    Launcher, NativeProcesses, Output, OwnedShell, ProcessLog, ShellChild, spawn_copied,
    track_workers,
};
pub use sdk::{ManagedShell, SdkSession, SdkShell};
pub use search::NativeSearch;
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
pub use session::ShellActor;
pub use session::{ActivityRecord, RuntimeFactory, Session, ShellContext, ToolPorts};

#[cfg(any(target_os = "macos", target_os = "linux"))]
mod fd_channel;
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub use fd_channel::FdChannel;
#[cfg(any(target_os = "macos", target_os = "linux"))]
mod jailed;
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
mod shell;
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub use jailed::{JailedShell, worker_launcher};
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
mod host_shell;
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
pub use host_shell::{HostShell, PolicyShell};
#[cfg(any(target_os = "macos", target_os = "linux", windows))]
pub use shell::Environment;
#[cfg(windows)]
mod windows;
#[cfg(windows)]
pub use windows::{
    Jail, JailedPipe, JailedShell, PackageTool, WorkerLauncher, grant_runtime_read_paths,
    policy_launcher, profile_launcher, run_package_tool, spawn_pipe, spawn_terminal,
    worker_launcher,
};

/// Name the image media type from its leading bytes.
pub fn file_image(data: &[u8]) -> Option<&'static str> {
    if data.starts_with(b"\x89PNG\r\n\x1a\n") {
        Some("image/png")
    } else if data.starts_with(b"\xff\xd8\xff") {
        Some("image/jpeg")
    } else if data.starts_with(b"GIF87a") || data.starts_with(b"GIF89a") {
        Some("image/gif")
    } else if data.starts_with(b"RIFF") && data.get(8..12) == Some(b"WEBP") {
        Some("image/webp")
    } else {
        None
    }
}
