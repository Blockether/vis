use super::super::bulk::{receive, seal, send};
use crate::native::net::UnixStream;
use std::{
    io::Write,
    thread,
    time::{Duration, Instant},
};

#[test]
fn transfer_requires_exact_eof_and_seal() {
    for input in [&b"short"[..], &b"checkpoinx"[..], &b"checkpoint!"[..]] {
        let (host, _peer) = UnixStream::pair().unwrap();
        let expected = seal(b"checkpoint");
        assert!(
            send(
                host,
                input,
                &expected,
                Instant::now() + Duration::from_secs(1)
            )
            .is_err()
        );
    }
}

#[test]
fn capture_bound_is_enforced_before_writing_an_overflow_chunk() {
    let (host, mut peer) = UnixStream::pair().unwrap();
    let write = thread::spawn(move || peer.write_all(b"too large"));
    let mut sink = Vec::new();
    let result = receive(host, &mut sink, 2, Instant::now() + Duration::from_secs(1));
    assert!(result.is_err());
    assert!(sink.len() <= 2);
    write.join().unwrap().unwrap();
}
