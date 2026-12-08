use serde_json::{Value, json};
use std::{
    cell::RefCell,
    future::{Future, ready},
    task::{Context, Poll, Waker},
};
use vis_codec::{
    etag::sha256_hex,
    storage::{base64_decode, base64_encode},
};
use vis_guest::native::transfer;
use vis_guest::runtime::{self, Capabilities, Operation, RuntimeFuture, RuntimeWorker, StateChunk};

fn now<T>(future: impl Future<Output = T>) -> T {
    match std::pin::pin!(future).poll(&mut Context::from_waker(Waker::noop())) {
        Poll::Ready(value) => value,
        Poll::Pending => panic!("Fixture worker must reply without waiting"),
    }
}

#[derive(Default)]
struct Peer {
    written: RefCell<Vec<u8>>,
    read: Vec<u8>,
    bad_offset: bool,
    bad_digest: bool,
    calls: RefCell<Vec<Operation>>,
}

impl Peer {
    fn seal(&self) -> Value {
        let digest = if self.bad_digest {
            "a".repeat(64)
        } else {
            sha256_hex(&self.read)
        };
        json!({"size": self.read.len(), "digest": digest})
    }
}

impl RuntimeWorker for Peer {
    fn abort(&self) {
        panic!("Fixture worker stopped")
    }

    fn request(&self, op: Operation) -> RuntimeFuture<'_, Value> {
        let result = match &op {
            Operation::StateChunk(StateChunk::Write { offset, data }) => {
                let mut written = self.written.borrow_mut();
                assert_eq!(offset.get() as usize, written.len());
                written.extend(base64_decode(data.as_str()).unwrap());
                Value::Null
            }
            Operation::StateChunk(StateChunk::Read { offset, size }) => {
                let start = offset.get() as usize;
                json!({"offset": start + usize::from(self.bad_offset),
                    "data": base64_encode(&self.read[start..start + size.get() as usize])})
            }
            Operation::CaptureState {} => self.seal(),
            Operation::MigrateState { seal, .. } | Operation::RestoreState { seal } => {
                let input = self.written.borrow();
                assert_eq!(seal.size.get() as usize, input.len());
                assert_eq!(seal.digest.as_str(), sha256_hex(&input));
                if matches!(op, Operation::MigrateState { .. }) {
                    self.seal()
                } else {
                    Value::Null
                }
            }
            _ => panic!("Unexpected worker operation"),
        };
        self.calls.borrow_mut().push(op);
        Box::pin(ready(Ok(result)))
    }
}

fn capabilities(names: &[&str]) -> Capabilities {
    Capabilities {
        protocol_version: runtime::PROTOCOL_VERSION,
        capabilities: names.iter().map(|s| s.to_string()).collect(),
    }
}

#[test]
fn migrates_in_bounded_ordered_chunks_and_checks_the_seals() {
    let input = vec![3; runtime::CHUNK_BYTES as usize + 1];
    let peer = Peer {
        read: vec![9; runtime::CHUNK_BYTES as usize + 2],
        ..Peer::default()
    };
    let mut output = Vec::new();
    let from = serde_json::from_value(
        json!({"runtime_id":"example", "format_id":"example/old", "format_version":1}),
    )
    .unwrap();
    now(transfer::migrate(
        &peer,
        &capabilities(&[runtime::MIGRATE_STATE]),
        from,
        input.as_slice(),
        &mut output,
    ))
    .unwrap();
    assert_eq!(*peer.written.borrow(), input);
    assert_eq!(output, peer.read);
    let calls = peer.calls.borrow();
    assert_eq!(calls.len(), 5);
    assert!(matches!(calls[2], Operation::MigrateState { .. }));
}

#[test]
fn rejects_unnegotiated_requests_bad_offsets_and_bad_digests() {
    let peer = Peer {
        read: vec![1, 2],
        bad_offset: true,
        ..Peer::default()
    };
    assert_eq!(
        now(transfer::capture(&peer, &capabilities(&[]), Vec::new()))
            .unwrap_err()
            .code,
        "unsupported"
    );
    assert!(peer.calls.borrow().is_empty());
    let hello = capabilities(&[runtime::CHUNKED_SESSION]);
    for (case, bad_offset, bad_digest) in [("offset", true, false), ("digest", false, true)] {
        let peer = Peer {
            read: vec![1, 2],
            bad_offset,
            bad_digest,
            ..Peer::default()
        };
        assert_eq!(
            now(transfer::capture(&peer, &hello, Vec::new()))
                .unwrap_err()
                .code,
            "invalid-transfer",
            "{case}"
        );
    }
}
