//! The SDK worker has no async socket reactor. A blocking reader wakes only its own session.
use crate::wire::{Reply, Request};
use std::{
    io::{self, Read, Write},
    net::{Ipv4Addr, Shutdown, TcpListener, TcpStream},
    thread,
    time::Duration,
};
use tokio::sync::mpsc;

pub struct Channel {
    stream: TcpStream,
    replies: mpsc::Receiver<(u64, Reply)>,
    sequence: u64,
}

impl Drop for Channel {
    fn drop(&mut self) {
        let _ = self.stream.shutdown(Shutdown::Both);
    }
}

pub fn listen() -> io::Result<(TcpListener, String)> {
    let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, 0))?;
    listener.set_nonblocking(true)?;
    let mut random = [0; 16];
    getrandom::fill(&mut random).map_err(|e| io::Error::other(e.to_string()))?;
    let secret = u128::from_le_bytes(random);
    Ok((listener, format!("{secret:032x}")))
}

/// The one-use capability arrives on inherited stdin, not in command lines or child environments.
pub fn connect() -> anyhow::Result<TcpStream> {
    let port = std::env::var("VIS_RS_PORT")?.parse::<u16>()?;
    let mut secret = [0; 32];
    io::stdin().read_exact(&mut secret)?;
    let mut stream = TcpStream::connect((Ipv4Addr::LOCALHOST, port))?;
    stream.set_nodelay(true)?;
    stream.write_all(&secret)?;
    Ok(stream)
}

impl Channel {
    pub async fn accept(listener: TcpListener, secret: String) -> io::Result<Self> {
        let (tx, replies) = mpsc::channel(8);
        let (ready, rx) = tokio::sync::oneshot::channel();
        thread::Builder::new()
            .name("rust-ipc".into())
            .spawn(move || {
                let deadline = std::time::Instant::now() + Duration::from_secs(10);
                while !ready.is_closed() && std::time::Instant::now() < deadline {
                    let mut stream = match listener.accept() {
                        Ok((socket, _)) => socket,
                        Err(e) if e.kind() == io::ErrorKind::WouldBlock => {
                            thread::sleep(Duration::from_millis(2));
                            continue;
                        }
                        Err(_) => break,
                    };
                    // On macOS an accepted socket inherits nonblocking mode from its listener.
                    if stream.set_nonblocking(false).is_err() {
                        continue;
                    }
                    let mut token = [0; 32];
                    if stream
                        .set_read_timeout(Some(Duration::from_secs(1)))
                        .is_err()
                        || stream.read_exact(&mut token).is_err()
                        || token != secret.as_bytes()
                    {
                        continue;
                    }
                    drop(listener);
                    if stream.set_read_timeout(None).is_err()
                        || ready.send(stream.try_clone()).is_err()
                    {
                        return;
                    }
                    while let Ok(reply) = Reply::read(&stream) {
                        if tx.blocking_send(reply).is_err() {
                            break;
                        }
                    }
                    return;
                }
            })?;
        let stream = rx.await.map_err(|_| {
            io::Error::new(io::ErrorKind::TimedOut, "Rust driver did not connect")
        })??;
        stream.set_nodelay(true)?;
        stream.set_write_timeout(Some(Duration::from_secs(2)))?;
        Ok(Self {
            stream,
            replies,
            sequence: 0,
        })
    }

    pub async fn call(&mut self, request: Request, limit: Duration) -> io::Result<Option<Reply>> {
        self.sequence += 1;
        request.send(&self.stream, self.sequence)?;
        let wait = async {
            while let Some((id, reply)) = self.replies.recv().await {
                if id == self.sequence {
                    return Ok(Some(reply));
                }
            }
            Err(io::Error::new(
                io::ErrorKind::BrokenPipe,
                "Rust driver disconnected",
            ))
        };
        tokio::time::timeout(limit, wait).await.unwrap_or(Ok(None))
    }
    pub fn closed(&self) -> bool {
        self.replies.is_closed()
    }

    pub fn interrupt(&self) -> bool {
        Request::Interrupt.send(&self.stream, self.sequence).is_ok()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[tokio::test]
    async fn a_delayed_reply_after_a_timeout_cannot_answer_the_next_call() {
        let (listener, token) = listen().unwrap();
        let mut peer = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        peer.write_all(token.as_bytes()).unwrap();
        let mut rpc = Channel::accept(listener, token).await.unwrap();
        let driver = thread::spawn(move || {
            let (id, _) = Request::read(&peer).unwrap();
            thread::sleep(Duration::from_millis(120));
            Reply::failed("stale".into()).send(&peer, id).unwrap();
            let (id, _) = Request::read(&peer).unwrap();
            Reply::default().send(&peer, id).unwrap();
        });
        assert_eq!(
            rpc.call(Request::Ping, Duration::from_millis(20))
                .await
                .unwrap(),
            None
        );
        assert_eq!(
            rpc.call(Request::Ping, Duration::from_secs(2))
                .await
                .unwrap(),
            Some(Reply::default())
        );
        driver.join().unwrap();
    }
}
