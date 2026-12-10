//! Local stream sockets. Windows 10 and later have AF_UNIX through Winsock.

#[cfg(unix)]
pub(crate) use std::os::unix::net::{UnixListener, UnixStream};
#[cfg(windows)]
pub(crate) use uds_windows::{UnixListener, UnixStream};

/// The private listener alone does not distinguish same-UID local processes.
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) fn require_peer(
    stream: &UnixStream,
    matches: impl FnOnce(u32) -> bool,
) -> std::io::Result<()> {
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
    check_pid(u32::try_from(value).unwrap_or_default(), matches)
}

#[cfg(any(target_os = "macos", target_os = "linux", windows))]
fn check_pid(actual: u32, matches: impl FnOnce(u32) -> bool) -> std::io::Result<()> {
    use std::io;
    if actual != 0 && matches(actual) {
        Ok(())
    } else {
        Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "Wrong runtime peer process",
        ))
    }
}

#[cfg(windows)]
pub(crate) fn require_peer(
    stream: &UnixStream,
    matches: impl FnOnce(u32) -> bool,
) -> std::io::Result<()> {
    use std::{io, os::windows::io::AsRawSocket, ptr};
    use windows_sys::Win32::Networking::WinSock::{
        SIO_AF_UNIX_GETPEERPID, SOCKET_ERROR, WSAGetLastError, WSAIoctl,
    };

    let mut actual = 0u32;
    let mut written = 0;
    let size = u32::try_from(size_of_val(&actual)).map_err(io::Error::other)?;
    // SAFETY: this synchronous call writes one PID and a byte count to live buffers.
    let result = unsafe {
        WSAIoctl(
            stream.as_raw_socket() as usize,
            SIO_AF_UNIX_GETPEERPID,
            ptr::null(),
            0,
            (&raw mut actual).cast(),
            size,
            &raw mut written,
            ptr::null_mut(),
            None,
        )
    };
    if result == SOCKET_ERROR {
        // SAFETY: Winsock exposes the calling thread’s error code.
        return Err(io::Error::from_raw_os_error(unsafe { WSAGetLastError() }));
    }
    // Windows Server 2022 writes the PID but reports zero bytes. The PID
    // starts at zero; a missing or wrong value still fails the check below.
    if ![0, size].contains(&written) {
        return Err(io::Error::other(
            "Winsock did not return a runtime peer PID",
        ));
    }
    check_pid(actual, matches)
}

#[cfg(all(test, any(target_os = "macos", target_os = "linux", windows)))]
mod tests {
    use super::*;

    #[test]
    fn authenticates_the_connected_process() {
        let (host, _peer) = UnixStream::pair().unwrap();
        require_peer(&host, |pid| pid == std::process::id()).unwrap();
        assert_eq!(
            require_peer(&host, |pid| pid == (std::process::id() ^ 1))
                .unwrap_err()
                .kind(),
            std::io::ErrorKind::PermissionDenied
        );
    }
}
