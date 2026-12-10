//! One-shot streams on the generation's private endpoint, separate from control.

use super::wire::{invalid, sha256};
use crate::native::net::{UnixListener, UnixStream};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::{
    io::{self, Read, Write},
    net::Shutdown,
    thread,
    time::{Duration, Instant},
};

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Seal {
    pub bytes: u64,
    pub sha256: String,
}

pub(super) fn token() -> io::Result<String> {
    let mut random = [0; 32];
    #[cfg(unix)]
    std::fs::File::open("/dev/urandom")?.read_exact(&mut random)?;
    #[cfg(windows)]
    fill_random(&mut random)?;
    Ok(hex(&random))
}

#[cfg(windows)]
fn fill_random(bytes: &mut [u8]) -> io::Result<()> {
    use windows_sys::Win32::Security::Cryptography::{
        BCRYPT_USE_SYSTEM_PREFERRED_RNG, BCryptGenRandom,
    };
    let size = u32::try_from(bytes.len()).map_err(io::Error::other)?;
    // SAFETY: the preferred provider takes no handle, and `bytes` is writable.
    let status = unsafe {
        BCryptGenRandom(
            std::ptr::null_mut(),
            bytes.as_mut_ptr(),
            size,
            BCRYPT_USE_SYSTEM_PREFERRED_RNG,
        )
    };
    if status < 0 {
        return Err(io::Error::other(
            "Windows secure random provider is unavailable",
        ));
    }
    Ok(())
}

fn hex(bytes: &[u8]) -> String {
    const HEX: &[u8] = b"0123456789abcdef";
    let mut out = String::with_capacity(bytes.len() * 2);
    for &byte in bytes {
        out.push(char::from(HEX[usize::from(byte >> 4)]));
        out.push(char::from(HEX[usize::from(byte & 15)]));
    }
    out
}

pub(super) fn time_left(deadline: Instant) -> io::Result<Duration> {
    let remaining = deadline.saturating_duration_since(Instant::now());
    if remaining.is_zero() {
        Err(io::Error::from(io::ErrorKind::TimedOut))
    } else {
        Ok(remaining)
    }
}

pub(super) fn write_to(
    mut socket: &UnixStream,
    mut bytes: &[u8],
    deadline: Instant,
) -> io::Result<()> {
    while !bytes.is_empty() {
        socket.set_write_timeout(Some(time_left(deadline)?))?;
        match socket.write(bytes) {
            Ok(0) => return Err(io::Error::from(io::ErrorKind::WriteZero)),
            Ok(n) => bytes = &bytes[n..],
            Err(e) if e.kind() == io::ErrorKind::Interrupted => {}
            Err(e) => return Err(e),
        }
    }
    Ok(())
}

fn read_from(socket: &mut UnixStream, buf: &mut [u8], deadline: Instant) -> io::Result<usize> {
    loop {
        let millis = i32::try_from(time_left(deadline)?.as_millis().max(1)).unwrap_or(i32::MAX);
        if !readable(socket, millis)? {
            continue;
        }
        // Bulk has one reader. Readiness includes EOF and buffered bytes after close.
        match socket.read(buf) {
            Err(e)
                if matches!(
                    e.kind(),
                    io::ErrorKind::Interrupted | io::ErrorKind::WouldBlock
                ) => {}
            result => return result,
        }
    }
}

#[cfg(unix)]
fn readable(socket: &UnixStream, millis: i32) -> io::Result<bool> {
    use std::os::fd::AsRawFd;
    let mut fd = libc::pollfd {
        fd: socket.as_raw_fd(),
        events: libc::POLLIN,
        revents: 0,
    };
    // SAFETY: socket is owned and `fd` is one initialized poll entry.
    let result = unsafe { libc::poll(&raw mut fd, 1, millis) };
    poll_result(result, io::Error::last_os_error)
}

#[cfg(windows)]
fn readable(socket: &UnixStream, millis: i32) -> io::Result<bool> {
    use std::os::windows::io::AsRawSocket;
    use windows_sys::Win32::Networking::WinSock::{POLLIN, WSAGetLastError, WSAPOLLFD, WSAPoll};
    let mut fd = WSAPOLLFD {
        fd: socket.as_raw_socket() as usize,
        events: POLLIN,
        revents: 0,
    };
    // SAFETY: socket is owned and `fd` is one initialized poll entry.
    let result = unsafe { WSAPoll(&raw mut fd, 1, millis) };
    poll_result(result, || {
        // SAFETY: Winsock exposes the calling thread's error code.
        let error = unsafe { WSAGetLastError() };
        io::Error::from_raw_os_error(error)
    })
}

fn poll_result(result: i32, error: impl FnOnce() -> io::Error) -> io::Result<bool> {
    if result >= 0 {
        return Ok(result != 0);
    }
    let error = error();
    if error.kind() == io::ErrorKind::Interrupted {
        Ok(false)
    } else {
        Err(error)
    }
}

pub(super) fn bind<E: From<io::Error>>(
    listener: &UnixListener,
    token: &str,
    deadline: Instant,
    ready: impl Fn() -> Result<(), E>,
) -> Result<UnixStream, E> {
    let mut peer = loop {
        let time = time_left(deadline)?;
        // Observe control first. If a stream was opened before the reply,
        // accept and drain it even when the reply is a capture refusal.
        let status = ready();
        match listener.accept() {
            Ok((socket, _)) => break socket,
            Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                status?;
                thread::sleep(time.min(Duration::from_millis(5)));
            }
            Err(e) if e.kind() == io::ErrorKind::Interrupted => {}
            Err(e) => return Err(e.into()),
        }
    };
    peer.set_nonblocking(false)?;
    // The control connection is PID-authenticated. A bulk sender can
    // close after sending its bytes; Darwin then no longer reports a PID.
    // The fresh, operation-specific token authenticates this connection.
    let mut header = [0; 65];
    let mut offset = 0;
    while offset < header.len() {
        let n = read_from(&mut peer, &mut header[offset..], deadline)?;
        if n == 0 {
            return Err(invalid("incomplete bulk binding").into());
        }
        offset += n;
    }
    if &header[..64] != token.as_bytes() || header[64] != b'\n' {
        return Err(invalid("invalid or used bulk token").into());
    }
    Ok(peer)
}

pub(super) fn receive(
    mut peer: UnixStream,
    mut sink: impl Write,
    max_bytes: u64,
    deadline: Instant,
) -> io::Result<(Seal, Option<io::Error>)> {
    let mut sink_error = None;
    let mut bytes = 0;
    let mut digest = Sha256::new();
    let mut buffer = [0; 16 * 1024];
    loop {
        let read = read_from(&mut peer, &mut buffer, deadline)?;
        if read == 0 {
            break;
        }
        bytes += u64::try_from(read).map_err(io::Error::other)?;
        if bytes > max_bytes {
            return Err(invalid("bulk sink bound exceeded"));
        }
        let contents = &buffer[..read];
        // A host write error must not strand the peer mid-transfer.
        if sink_error.is_none() {
            sink_error = sink.write_all(contents).err();
        }
        digest.update(contents);
    }
    let sink_error = sink_error.or_else(|| sink.flush().err());
    time_left(deadline)?;
    Ok((
        Seal {
            bytes,
            sha256: hex(&digest.finalize()),
        },
        sink_error,
    ))
}

pub(super) fn send(
    peer: UnixStream,
    mut source: impl Read,
    seal: &Seal,
    deadline: Instant,
) -> io::Result<()> {
    if !sha256(&seal.sha256) {
        return Err(invalid("invalid bulk seal"));
    }
    let mut remaining = seal.bytes;
    let mut hash = Sha256::new();
    let mut buffer = [0; 16 * 1024];
    while remaining > 0 {
        let chunk = usize::try_from(remaining.min(16 * 1024)).map_err(io::Error::other)?;
        source.read_exact(&mut buffer[..chunk])?;
        hash.update(&buffer[..chunk]);
        write_to(&peer, &buffer[..chunk], deadline)?;
        remaining -= u64::try_from(chunk).map_err(io::Error::other)?;
    }
    if source.read(&mut buffer[..1])? != 0 || hex(&hash.finalize()) != seal.sha256 {
        return Err(invalid("bulk input does not match its seal"));
    }
    time_left(deadline)?;
    let result = peer.shutdown(Shutdown::Write);
    drop(peer);
    result
}

pub(super) fn seal(bytes: &[u8]) -> Seal {
    Seal {
        bytes: u64::try_from(bytes.len()).expect("source length fits u64"),
        sha256: hex(&Sha256::digest(bytes)),
    }
}
