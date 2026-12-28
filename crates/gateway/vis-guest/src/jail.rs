//! Native adapters for the sandbox policy. No unconfined fallback.

#[cfg(any(unix, windows))]
pub mod files;
pub mod userns;

/// Items for the OS process jail: macOS or Linux on x86-64 or arm64.
macro_rules! jail {
    (not $($item:item)*) => {$(
        #[cfg(not(all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "x86_64", target_arch = "aarch64")
        )))]
        $item
    )*};
    ($($item:item)*) => {$(
        #[cfg(all(
            any(target_os = "macos", target_os = "linux"),
            any(target_arch = "x86_64", target_arch = "aarch64")
        ))]
        $item
    )*};
}

jail! {
    mod abi;
    mod process;
    pub use abi::{Jail, RELEASE_COMMIT, RELEASE_TAG};
    pub use process::{Launcher, SESSION_CHANNEL_ENV, SESSION_CHANNEL_FD, PolicyProvider, ProcessPipe, spawn_piped, spawn_terminal};
    pub use crate::native::blocked_env;
}
#[cfg(all(
    any(target_os = "macos", target_os = "linux", windows),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod launch;
#[cfg(all(
    any(target_os = "macos", target_os = "linux", windows),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
pub use launch::LaunchStep;
#[cfg(all(
    any(target_os = "macos", target_os = "linux", windows),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod package_tool;
#[cfg(all(
    any(target_os = "macos", target_os = "linux", windows),
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
pub use package_tool::{PackageTool, package_reply};
#[cfg(all(
    target_os = "linux",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod linux;
#[cfg(all(
    target_os = "linux",
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
pub use linux::landlock::LinuxPolicyRefusal;
#[cfg(all(
    target_os = "macos",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
mod macos;

/// The system folders that every jailed session process can read.
#[must_use]
pub fn system_read() -> &'static [&'static str] {
    #[cfg(all(
        target_os = "macos",
        any(target_arch = "x86_64", target_arch = "aarch64")
    ))]
    {
        macos::seatbelt::SYSTEM
    }
    #[cfg(all(
        target_os = "linux",
        any(target_arch = "x86_64", target_arch = "aarch64")
    ))]
    {
        linux::SYSTEM
    }
    // A platform without a jail list reads nothing extra.
    #[cfg(not(all(
        any(target_os = "macos", target_os = "linux"),
        any(target_arch = "x86_64", target_arch = "aarch64")
    )))]
    {
        &[]
    }
}

#[cfg(windows)]
pub const PATH_LAUNCH_UNSUPPORTED: &str =
    "Process denied: use WindowsJail on Windows; JailPolicy is not supported";

#[cfg(windows)]
mod windows;
#[cfg(windows)]
pub use windows::pid_alive;
#[cfg(all(windows, any(target_arch = "x86_64", target_arch = "aarch64")))]
pub use windows::{Preparing, Sealed, WindowsJail, WindowsProcess, WindowsStdio, WindowsStream};

jail! { not
    #[derive(Clone, Debug)]
    pub struct Jail;

    impl Jail {
        pub fn load(_: &std::path::Path, _: &std::path::Path) -> std::io::Result<Self> {
            #[cfg(windows)]
            let reason = PATH_LAUNCH_UNSUPPORTED;
            #[cfg(not(windows))]
            let reason = "the OS process jail is not available on this operating system";
            Err(std::io::Error::new(std::io::ErrorKind::Unsupported, reason))
        }
    }
}
