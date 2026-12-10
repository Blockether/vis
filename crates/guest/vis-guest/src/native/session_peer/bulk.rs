//! One-shot streams on the generation's private endpoint, separate from control.

use super::wire::{invalid, sha256};
use crate::native::net::{UnixListener, UnixStream};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::{
    fs::File,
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
    File::open("/dev/urandom")?.read_exact(&mut random)?;
    Ok(hex(&random))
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
    socket: &mut UnixStream,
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
    use std::os::fd::AsRawFd;
    loop {
        let millis = i32::try_from(time_left(deadline)?.as_millis().max(1)).unwrap_or(i32::MAX);
        let mut fd = libc::pollfd {
            fd: socket.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: socket is owned and `fd` is one initialized poll entry.
        match unsafe { libc::poll(&raw mut fd, 1, millis) } {
            0 => continue,
            n if n < 0 => {
                let error = io::Error::last_os_error();
                if error.kind() == io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
            _ => {}
        }
        // Bulk has exactly one reader, and readiness includes EOF. Unlike
        // SO_RCVTIMEO, poll works when Darwin has buffered bytes after close.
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
    mut peer: UnixStream,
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
        write_to(&mut peer, &buffer[..chunk], deadline)?;
        remaining -= u64::try_from(chunk).map_err(io::Error::other)?;
    }
    if source.read(&mut buffer[..1])? != 0 || hex(&hash.finalize()) != seal.sha256 {
        return Err(invalid("bulk input does not match its seal"));
    }
    time_left(deadline)?;
    peer.shutdown(Shutdown::Write)
}

pub(super) fn seal(bytes: &[u8]) -> Seal {
    Seal {
        bytes: u64::try_from(bytes.len()).expect("source length fits u64"),
        sha256: hex(&Sha256::digest(bytes)),
    }
}
