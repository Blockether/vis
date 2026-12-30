//! Check runtime frames on Windows loopback. This fixture has no jail authority.
#![cfg(windows)]

use serde::{Serialize, de::DeserializeOwned};
use std::{
    io::{ErrorKind, Read, Write},
    net::{Ipv4Addr, SocketAddrV4, TcpListener, TcpStream},
    num::NonZeroU64,
    process::{Child, Command, Stdio},
    thread,
    time::{Duration, Instant},
};
use vis_contract::worker::{
    Capabilities, Hello, HelloRole, Operation, PROTOCOL_VERSION, Reply, Request,
};
use vis_tools::worker::codec::{Decoder, Framing, encode};

const WAIT: Duration = Duration::from_secs(10);
const PORT: &str = "VIS_TEST_WINDOWS_RUNTIME_PORT";

struct Worker(Child);

impl Drop for Worker {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

fn await_worker<T>(mut poll: impl FnMut() -> Option<T>) -> T {
    let deadline = Instant::now() + WAIT;
    loop {
        if let Some(value) = poll() {
            return value;
        }
        assert!(
            Instant::now() < deadline,
            "Timed out waiting for the test worker"
        );
        thread::sleep(Duration::from_millis(10));
    }
}

fn receive<T: DeserializeOwned>(socket: &mut TcpStream) -> T {
    let mut decoder = Decoder::new(Framing::Lines, Some(1024));
    let mut frame = None;
    while frame.is_none() {
        let mut bytes = [0; 7];
        let size = socket.read(&mut bytes).unwrap();
        assert_ne!(size, 0, "Peer closed before the frame ended");
        decoder
            .push(&bytes[..size], |value| frame = Some(value))
            .unwrap();
    }
    frame.unwrap()
}

fn send(socket: &mut TcpStream, frame: &impl Serialize) {
    let bytes = encode(frame, Framing::Lines).unwrap();
    socket.write_all(&bytes).unwrap();
}

fn timeouts(socket: &TcpStream) {
    socket.set_read_timeout(Some(WAIT)).unwrap();
    socket.set_write_timeout(Some(WAIT)).unwrap();
}

#[test]
#[ignore = "Runs in a separate worker process"]
fn runtime_probe() {
    let port = std::env::var(PORT).unwrap().parse().unwrap();
    let address = SocketAddrV4::new(Ipv4Addr::LOCALHOST, port);
    let mut worker = TcpStream::connect_timeout(&address.into(), WAIT).unwrap();
    timeouts(&worker);
    let Request { id, op } = receive(&mut worker);
    let Operation::Hello(hello) = op else {
        panic!("Expected a hello operation");
    };
    assert_eq!(hello.protocol_version, u64::from(PROTOCOL_VERSION));
    assert_eq!(hello.role, HelloRole::Extension);
    let value = serde_json::to_value(Capabilities {
        protocol_version: hello.protocol_version,
        capabilities: Vec::new(),
    })
    .unwrap();
    send(&mut worker, &Reply::Value { id, value });
}

#[test]
fn loopback_exchanges_bounded_runtime_hello_and_capabilities() {
    let listener = TcpListener::bind(SocketAddrV4::new(Ipv4Addr::LOCALHOST, 0)).unwrap();
    let address = listener.local_addr().unwrap();
    listener.set_nonblocking(true).unwrap();
    let mut worker = Worker(
        Command::new(std::env::current_exe().unwrap())
            .args(["--ignored", "--exact", "runtime_probe"])
            .env(PORT, address.port().to_string())
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .spawn()
            .unwrap(),
    );
    let (mut host, peer) = await_worker(|| match listener.accept() {
        Ok(connection) => Some(connection),
        Err(err) if err.kind() == ErrorKind::WouldBlock => {
            assert!(
                worker.0.try_wait().unwrap().is_none(),
                "Worker exited before connect"
            );
            None
        }
        Err(err) => panic!("Loopback accept failed: {err}"),
    });
    assert!(address.ip().is_loopback() && peer.ip().is_loopback());
    drop(listener);
    host.set_nonblocking(false).unwrap();
    timeouts(&host);
    let id = NonZeroU64::MIN;
    send(
        &mut host,
        &Request {
            id,
            op: Operation::Hello(Hello {
                protocol_version: PROTOCOL_VERSION.into(),
                role: HelloRole::Extension,
                limits: Default::default(),
            }),
        },
    );
    let Reply::Value {
        id: returned,
        value,
    } = receive(&mut host)
    else {
        panic!("Expected runtime capabilities");
    };
    assert_eq!(id, returned);
    let caps: Capabilities = serde_json::from_value(value).unwrap();
    assert_eq!(caps.protocol_version, u64::from(PROTOCOL_VERSION));
    assert!(await_worker(|| worker.0.try_wait().unwrap()).success());
}
