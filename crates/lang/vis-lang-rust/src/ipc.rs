//! The SDK worker has no async socket reactor. A blocking reader wakes only its own session.
use crate::wire::{Reply, Request};
use std::{
    io::{self, Read},
    net::{Ipv4Addr, Shutdown, SocketAddr, TcpListener, TcpStream},
    thread,
    time::Duration,
};
use tokio::sync::mpsc;

/// How long a new driver has to connect.
const CONNECT: Duration = Duration::from_secs(10);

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
    let mut random = [0; 16];
    getrandom::fill(&mut random).map_err(|e| io::Error::other(e.to_string()))?;
    let secret = u128::from_le_bytes(random);
    Ok((listener, format!("{secret:032x}")))
}

/// Ends the accept of a driver that never came: a last connection wakes the thread.
struct Knock(Option<SocketAddr>);

impl Drop for Knock {
    fn drop(&mut self) {
        if let Some(address) = self.0 {
            drop(TcpStream::connect(address));
        }
    }
}

impl Channel {
    pub async fn accept(listener: TcpListener, secret: String) -> io::Result<Self> {
        let mut knock = Knock(Some(listener.local_addr()?));
        let (tx, replies) = mpsc::channel(8);
        let (ready, rx) = tokio::sync::oneshot::channel();
        thread::Builder::new()
            .name("rust-ipc".into())
            .spawn(move || {
                while let Ok((mut stream, _)) = listener.accept() {
                    if ready.is_closed() {
                        break;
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
        let stream = tokio::time::timeout(CONNECT, rx)
            .await
            .ok()
            .and_then(Result::ok)
            .ok_or_else(|| {
                io::Error::new(io::ErrorKind::TimedOut, "Rust driver did not connect")
            })??;
        knock.0 = None;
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
    use std::io::Write;

    #[tokio::test]
    async fn an_accept_that_nobody_waits_for_releases_its_port() {
        let (listener, token) = listen().unwrap();
        let address = listener.local_addr().unwrap();
        let accept = Channel::accept(listener, token);
        assert!(
            tokio::time::timeout(Duration::from_millis(20), accept)
                .await
                .is_err()
        );
        // The thread ends with the listener. A connection made before that ends too.
        while let Ok(mut peer) = TcpStream::connect(address) {
            peer.read_to_end(&mut vec![]).ok();
        }
    }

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
