//! Windows process observation and the pinned copy-in jail.

#[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
mod copy_in;
#[cfg(any(target_arch = "x86_64", target_arch = "aarch64"))]
pub use copy_in::{Preparing, Sealed, WindowsJail, WindowsProcess, WindowsStdio, WindowsStream};

#[cfg(test)]
mod job_test;

use std::{ffi::c_void, io};

#[link(name = "kernel32")]
unsafe extern "system" {
    fn OpenProcess(access: u32, inherit: i32, pid: u32) -> *mut c_void;
    fn WaitForSingleObject(handle: *mut c_void, milliseconds: u32) -> u32;
    fn CloseHandle(handle: *mut c_void) -> i32;
}

/// Test for a live process without sending it a signal. A refused or unknown
/// observation is live for registry ownership; do not overwrite that owner.
pub fn pid_alive(pid: i64) -> bool {
    const SYNCHRONIZE: u32 = 0x0010_0000;
    const WAIT_OBJECT_0: u32 = 0;
    const ERROR_INVALID_PARAMETER: i32 = 87;
    let Ok(pid) = u32::try_from(pid) else {
        return false;
    };
    if pid == 0 {
        return false;
    }
    // SAFETY: OpenProcess uses scalar arguments and returns a fresh handle or null.
    let process = unsafe { OpenProcess(SYNCHRONIZE, 0, pid) };
    if process.is_null() {
        return io::Error::last_os_error().raw_os_error() != Some(ERROR_INVALID_PARAMETER);
    }
    // SAFETY: process is owned here and remains open until the wait completes.
    let state = unsafe { WaitForSingleObject(process, 0) };
    // SAFETY: close the one handle returned by OpenProcess.
    unsafe { CloseHandle(process) };
    state != WAIT_OBJECT_0
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn refuses_live_path_policy_and_observes_process_exit() {
        let error = crate::jail::Jail::load(std::path::Path::new("."), std::path::Path::new("."))
            .unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::Unsupported);
        assert_eq!(error.to_string(), crate::jail::PATH_LAUNCH_UNSUPPORTED);
        assert!(!pid_alive(0));
        assert!(pid_alive(i64::from(std::process::id())));
        let mut child = std::process::Command::new("cmd.exe")
            .args(["/d", "/c", "exit 0"])
            .spawn()
            .unwrap();
        assert!(child.wait().unwrap().success());
        assert!(!pid_alive(i64::from(child.id())));
    }
}
