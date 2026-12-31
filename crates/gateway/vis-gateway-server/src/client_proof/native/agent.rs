//! One private, one-shot CLI channel. No pathname, inherited listener or ambient access.
//! Only the trusted launcher can hand out the client endpoint. Do not publish it to workers.
use super::{NativeClient, Pinned, status_request};
use std::{
    io::{self, Read, Write},
    net::Shutdown,
    os::unix::net::UnixStream,
    time::Duration,
};
use vis_cli::{Arguments, GatewayClient, GatewayCommand, Globals, Output};

const STATUS: u8 = 1;

pub struct Agent<'a, 'key, T> {
    client: &'a mut NativeClient<'key, T>,
    socket: UnixStream,
}

pub struct Endpoint(Option<UnixStream>);

impl<T> std::fmt::Debug for Agent<'_, '_, T> {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Agent(..)")
    }
}

impl std::fmt::Debug for Endpoint {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Endpoint(..)")
    }
}

impl<'key, T: Pinned> NativeClient<'key, T> {
    /// Only a dedicated trusted launcher may request a child channel. On macOS
    /// call before starting threads and without signal handlers that spawn children.
    pub fn agent(&mut self) -> io::Result<(Agent<'_, 'key, T>, Endpoint)> {
        #[cfg(target_os = "macos")]
        require_single_thread()?;
        self.channel_pair()
    }

    // The test harness itself is multithreaded. Exercise the protocol separately
    // from the launcher precondition, using only the isolated test device.
    #[cfg(test)]
    pub(crate) fn fixture_agent(&mut self) -> io::Result<(Agent<'_, 'key, T>, Endpoint)> {
        self.channel_pair()
    }

    fn channel_pair(&mut self) -> io::Result<(Agent<'_, 'key, T>, Endpoint)> {
        let (socket, peer) = private_pair()?;
        Ok((
            Agent {
                client: self,
                socket,
            },
            Endpoint(Some(peer)),
        ))
    }
}

// Darwin sets CLOEXEC after socketpair. Do not enter that window if another
// thread could fork. Linux creates both descriptors with SOCK_CLOEXEC.
#[cfg(target_os = "macos")]
fn require_single_thread() -> io::Result<()> {
    let mut info = std::mem::MaybeUninit::<libc::proc_taskinfo>::uninit();
    let size = i32::try_from(size_of_val(&info)).map_err(|_| io::ErrorKind::InvalidInput)?;
    // SAFETY: proc_pidinfo receives the exact writable size of a task info record.
    let written = unsafe {
        libc::proc_pidinfo(
            libc::getpid(),
            libc::PROC_PIDTASKINFO,
            0,
            info.as_mut_ptr().cast(),
            size,
        )
    };
    // SAFETY: only read the record after a complete response.
    if written != size || unsafe { info.assume_init() }.pti_threadnum != 1 {
        return Err(io::ErrorKind::PermissionDenied.into());
    }
    Ok(())
}

// Reject an inheritable descriptor instead of repairing it after creation:
// a concurrent exec could already have observed it. Never use a stdio slot.
fn private_pair() -> io::Result<(UnixStream, UnixStream)> {
    use std::os::fd::AsRawFd;
    let pair = UnixStream::pair()?;
    for stream in [&pair.0, &pair.1] {
        let fd = stream.as_raw_fd();
        // SAFETY: stream owns fd for this call. F_GETFD has no third argument.
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
        if flags < 0 {
            return Err(io::Error::last_os_error());
        }
        if fd <= libc::STDERR_FILENO || flags & libc::FD_CLOEXEC == 0 {
            return Err(io::Error::from(io::ErrorKind::PermissionDenied));
        }
        let bound = Some(Duration::from_secs(5));
        stream.set_read_timeout(bound)?;
        stream.set_write_timeout(bound)?;
    }
    Ok(pair)
}

// Model a worker fork before close-on-exec takes effect. Only ever duplicate
// these empty, unconnected-to-authority test endpoints, never a live agent.
#[cfg(test)]
pub(in crate::client_proof) fn pending_pair() -> [UnixStream; 2] {
    use std::os::fd::{AsRawFd, FromRawFd};
    let (a, b) = private_pair().unwrap();
    [a, b].map(|stream| {
        // SAFETY: stream owns the source. F_DUPFD returns a fresh descriptor
        // without CLOEXEC. Transfer its ownership exactly once on success.
        let fd = unsafe { libc::fcntl(stream.as_raw_fd(), libc::F_DUPFD, 3) };
        assert!(fd >= 3);
        // SAFETY: fd is a new duplicate of this UnixStream.
        let copy = unsafe { UnixStream::from_raw_fd(fd) };
        // SAFETY: copy owns fd. F_GETFD has no third argument.
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
        assert!(flags >= 0);
        assert_eq!(flags & libc::FD_CLOEXEC, 0);
        copy
    })
}

fn request(socket: &mut UnixStream) -> io::Result<()> {
    let mut bytes = Vec::new();
    socket.take(2).read_to_end(&mut bytes)?;
    if bytes != [STATUS] {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    Ok(())
}

impl<T: Pinned> Agent<'_, '_, T> {
    /// Accept exactly one operation. No arguments, destination, credentials or signing input.
    pub fn serve(mut self) -> io::Result<()> {
        request(&mut self.socket)?;
        let out = self
            .client
            .status()
            .map_err(|_| io::ErrorKind::PermissionDenied)?;
        self.socket.write_all(&out.gateway)?;
        self.socket.write_all(&out.device)
    }
}

/// The launcher supplies a private endpoint, never a pathname or token.
pub(crate) fn inherited_status() -> io::Result<Output> {
    use std::os::fd::{AsFd, AsRawFd};
    let fd = io::stdin().as_fd().try_clone_to_owned()?;
    let mut kind: libc::c_int = 0;
    let mut len = size_of_val(&kind) as libc::socklen_t;
    // SAFETY: fd is live and kind is writable for exactly len bytes.
    if unsafe {
        libc::getsockopt(
            fd.as_raw_fd(),
            libc::SOL_SOCKET,
            libc::SO_TYPE,
            (&raw mut kind).cast(),
            &raw mut len,
        )
    } != 0
        || kind != libc::SOCK_STREAM
    {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let socket = UnixStream::from(fd);
    if !socket.local_addr()?.is_unnamed() || !socket.peer_addr()?.is_unnamed() {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    socket.set_write_timeout(Some(Duration::from_secs(5)))?;
    status(socket)
}

fn status(mut socket: UnixStream) -> io::Result<Output> {
    socket.write_all(&[STATUS])?;
    socket.shutdown(Shutdown::Write)?;
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    let mut bytes = [0; 65];
    let mut rest = bytes.as_mut_slice();
    socket.set_nonblocking(true)?;
    while !rest.is_empty() {
        use std::os::fd::AsRawFd;
        let remaining = deadline
            .checked_duration_since(std::time::Instant::now())
            .ok_or(io::ErrorKind::TimedOut)?;
        let mut poll = libc::pollfd {
            fd: socket.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        let timeout =
            i32::try_from(remaining.as_millis()).map_err(|_| io::ErrorKind::InvalidInput)?;
        // SAFETY: poll references a single live descriptor for this call.
        match unsafe { libc::poll(&raw mut poll, 1, timeout) } {
            1 => (),
            0 => return Err(io::ErrorKind::TimedOut.into()),
            _ => return Err(io::Error::last_os_error()),
        }
        let n = socket.read(rest)?;
        if n == 0 {
            break;
        }
        rest = rest.split_at_mut(n).1;
    }
    if rest.len() != 1 {
        return Err(io::ErrorKind::InvalidData.into());
    }
    let (gateway, tail) = bytes
        .split_first_chunk::<32>()
        .ok_or(io::ErrorKind::InvalidData)?;
    let device = tail.first_chunk::<32>().ok_or(io::ErrorKind::InvalidData)?;
    Ok(super::Status {
        gateway: *gateway,
        device: *device,
    }
    .output())
}

impl Endpoint {
    /// Pass only to a trusted CLI child as stdin for `gateway status --native`.
    pub fn into_stdio(self) -> io::Result<std::process::Stdio> {
        let peer = self.0.ok_or(io::ErrorKind::NotConnected)?;
        Ok(std::os::fd::OwnedFd::from(peer).into())
    }

    pub fn command(&mut self, args: impl IntoIterator<Item = String>) -> Output {
        let result = super::execute_command(self, args);
        // A parser refusal also consumes the one-shot channel.
        self.0 = None;
        result
    }
}

impl GatewayClient for Endpoint {
    fn execute(&mut self, globals: &Globals, command: GatewayCommand, args: Arguments) -> Output {
        if let Some(socket) = self.0.take()
            && status_request(globals, command, &args)
            && let Ok(output) = status(socket)
        {
            return output;
        }
        Output::user_error("Native gateway request refused.")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exec_does_not_keep_either_agent_endpoint_alive() {
        use std::process::{Command, Stdio};
        for reverse in [false, true] {
            let (a, b) = private_pair().unwrap();
            let (mut reader, writer) = if reverse { (b, a) } else { (a, b) };
            assert!(reader.local_addr().unwrap().is_unnamed());
            let mut child = Command::new("/bin/cat")
                .env_clear()
                .stdin(Stdio::piped())
                .stdout(Stdio::null())
                .spawn()
                .unwrap();
            drop(writer);
            let eof = reader.read(&mut [0]);
            let running = child.try_wait().unwrap().is_none();
            // wait closes the input pipe, allowing the child to exit even on failure.
            assert!(child.wait().unwrap().success());
            assert!(running);
            assert_eq!(eof.unwrap(), 0);
        }
    }

    #[test]
    fn reject_empty_unknown_and_multiple_requests() {
        for data in [&[][..], &[0], &[STATUS, STATUS], &[STATUS, 0]] {
            let (mut socket, mut peer) = UnixStream::pair().unwrap();
            peer.write_all(data).unwrap();
            peer.shutdown(Shutdown::Write).unwrap();
            assert_eq!(
                request(&mut socket).unwrap_err().kind(),
                io::ErrorKind::InvalidInput
            );
        }
    }
}
