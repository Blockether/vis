//! Local stream sockets. Windows 10 and later have AF_UNIX through Winsock.

#[cfg(unix)]
pub(crate) use std::os::unix::net::{UnixListener, UnixStream};
#[cfg(windows)]
pub(crate) use uds_windows::{UnixListener, UnixStream};

/// The private listener alone does not distinguish same-UID local processes.
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) fn require_pid(stream: &UnixStream, expected: u32) -> std::io::Result<()> {
    use std::{io, os::fd::AsRawFd};
    #[cfg(target_os = "macos")]
    let (level, option, mut value) = (libc::SOL_LOCAL, libc::LOCAL_PEERPID, libc::pid_t::default());
    #[cfg(target_os = "linux")]
    let (level, option, mut value) = (
        libc::SOL_SOCKET,
        libc::SO_PEERCRED,
        libc::ucred {
            pid: 0,
            uid: 0,
            gid: 0,
        },
    );
    let mut len = libc::socklen_t::try_from(size_of_val(&value)).map_err(io::Error::other)?;
    // SAFETY: socket is owned, and the kernel writes at most `len` bytes to `value`.
    let rc = unsafe {
        libc::getsockopt(
            stream.as_raw_fd(),
            level,
            option,
            (&raw mut value).cast(),
            &raw mut len,
        )
    };
    if rc != 0 {
        return Err(io::Error::last_os_error());
    }
    #[cfg(target_os = "linux")]
    let value = value.pid;
    if u32::try_from(value) == Ok(expected) {
        Ok(())
    } else {
        Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "Wrong runtime peer process",
        ))
    }
}
