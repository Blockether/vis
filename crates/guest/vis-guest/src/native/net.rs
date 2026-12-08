//! Local stream sockets. Windows 10 and later have AF_UNIX through Winsock.

#[cfg(unix)]
pub(crate) use std::os::unix::net::{UnixListener, UnixStream};
#[cfg(windows)]
pub(crate) use uds_windows::{UnixListener, UnixStream};
