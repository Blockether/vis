//! Native adapters for the sandbox policy. No unconfined fallback.

#[cfg(any(unix, windows))]
pub mod files;

#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod abi;
#[cfg(all(
    target_os = "linux",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod linux;
#[cfg(all(
    target_os = "macos",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod macos;
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod process;
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
pub use abi::{Jail, RELEASE_COMMIT, RELEASE_TAG};
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
pub use process::{Launcher, PackageTool, PolicyProvider, ProcessPipe, spawn_terminal};
#[cfg(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
pub use vis_guest_native::blocked_env;

#[cfg(windows)]
pub const PATH_POLICY_UNSUPPORTED: &str =
    "path-based JailPolicy is not available on Windows; use WindowsJail's private workspace";
#[cfg(windows)]
pub const PATH_LAUNCH_UNSUPPORTED: &str =
    "Process denied: use WindowsJail on Windows; JailPolicy is not supported";

#[cfg(windows)]
mod windows;
#[cfg(windows)]
pub use windows::pid_alive;
#[cfg(all(windows, target_arch = "x86_64"))]
pub use windows::{Preparing, Sealed, WindowsJail, WindowsProcess, WindowsStdio, WindowsStream};

#[cfg(not(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
)))]
#[derive(Clone, Debug)]
pub struct Jail;

#[cfg(not(all(
    any(target_os = "macos", target_os = "linux"),
    any(target_arch = "x86_64", target_arch = "aarch64")
)))]
impl Jail {
    pub fn load(_: &std::path::Path, _: &std::path::Path) -> std::io::Result<Self> {
        #[cfg(windows)]
        let reason = PATH_LAUNCH_UNSUPPORTED;
        #[cfg(not(windows))]
        let reason = "the OS process jail is not available on this operating system";
        Err(std::io::Error::new(std::io::ErrorKind::Unsupported, reason))
    }
}
