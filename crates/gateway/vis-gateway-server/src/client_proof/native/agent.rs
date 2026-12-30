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
        let (socket, peer) = UnixStream::pair()?;
        for stream in [&socket, &peer] {
            let bound = Some(Duration::from_secs(5));
            stream.set_read_timeout(bound)?;
            stream.set_write_timeout(bound)?;
        }
        Ok((
            Agent {
                client: self,
                socket,
            },
            Endpoint(Some(peer)),
        ))
    }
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
