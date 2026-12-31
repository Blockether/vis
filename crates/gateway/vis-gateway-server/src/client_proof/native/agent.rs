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
const MAX_REPLY: u16 = 256;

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
    /// Keep the agent with the unlocked client. Give only the peer to a trusted CLI.
    /// Run the two blocking ends on separate threads, outside the async listener.
    pub fn agent(&mut self) -> io::Result<(Agent<'_, 'key, T>, Endpoint)> {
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
        let size = u16::try_from(out.stdout.len()).map_err(|_| io::ErrorKind::InvalidData)?;
        if size == 0 || size > MAX_REPLY {
            return Err(io::ErrorKind::InvalidData.into());
        }
        self.socket.write_all(&size.to_be_bytes())?;
        self.socket.write_all(out.stdout.as_bytes())
    }
}

fn status(mut socket: UnixStream) -> io::Result<Output> {
    socket.write_all(&[STATUS])?;
    socket.shutdown(Shutdown::Write)?;
    let mut size = [0; 2];
    socket.read_exact(&mut size)?;
    let size = u16::from_be_bytes(size);
    if size == 0 || size > MAX_REPLY {
        return Err(io::ErrorKind::InvalidData.into());
    }
    let mut text = vec![0; usize::from(size)];
    socket.read_exact(&mut text)?;
    Ok(Output::stdout(
        String::from_utf8(text).map_err(|_| io::ErrorKind::InvalidData)?,
    ))
}

impl Endpoint {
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
