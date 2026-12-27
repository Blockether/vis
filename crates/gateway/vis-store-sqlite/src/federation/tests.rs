use super::*;
mod effects;

fn apply(store: &mut Spool, peer: [u8; 32], item: &Record) {
    assert_eq!(
        store
            .apply_once(peer, item, |_| Ok(Decision::Applied))
            .unwrap(),
        Outcome::Recorded(Decision::Applied)
    );
}
use crate::private::tests::Directory;
use std::{
    env,
    io::{self, Write},
    process::{self, Command},
};

const LOCAL: [u8; 32] = [1; 32];
const PEER: [u8; 32] = [2; 32];
const OTHER: [u8; 32] = [3; 32];
const IN: Queue = Queue::Inbox(PEER);
const OUT: Queue = Queue::Outbox(PEER);
fn stored<T>(value: Admission<T>) -> T {
    let Admission::Stored(result) = value else {
        panic!("unexpected backpressure")
    };
    result
}
fn record(number: u8) -> Record {
    Record {
        operation: [number; 16],
        space: [4; 16],
        intent: Intent {
            host: LOCAL,
            actor: [5; 32],
            message: [number; 16],
            conversation: [7; 16],
            content: Content::Chat,
            parts: vec!["@agent remains text".into()],
        },
        evidence: Some(vec![8; 64]),
    }
}
fn open(dir: &Directory) -> Spool {
    Spool::open(&dir.0, LOCAL).unwrap()
}

#[test]
fn sync_journal_removal_on_every_open() {
    let dir = Directory::new();
    for _ in 0..2 {
        let store = open(&dir);
        let mode: String = store
            .db
            .pragma_query_value(None, "journal_mode", |r| r.get(0))
            .unwrap();
        let sync: i64 = store
            .db
            .pragma_query_value(None, "synchronous", |r| r.get(0))
            .unwrap();
        assert_eq!(mode, "delete");
        assert_eq!(sync, 3);
    }
}

#[test]
fn queues_are_scoped_and_reads_do_not_consume() {
    let dir = Directory::new();
    let mut store = open(&dir);
    let item = record(1);
    stored(store.persist(IN, &item).unwrap());
    stored(store.persist(IN, &record(2)).unwrap());
    for q in [OUT, Queue::Inbox(OTHER)] {
        assert!(store.next_pending(q).unwrap().is_none());
        assert!(!store.finish(q, item.space, item.operation).unwrap());
        let mut distinct = record(1);
        distinct.intent.parts = vec!["separate".into()];
        stored(store.persist(q, &distinct).unwrap());
    }
    let mut isolated = Spool::open(&dir.0, OTHER).unwrap();
    assert!(isolated.next_pending(IN).unwrap().is_none());
    assert!(isolated.apply_once(PEER, &item, |_| panic!()).is_err());
    let mut wrong = record(1);
    wrong.space = [0; 16];
    assert!(store.apply_once(PEER, &wrong, |_| panic!()).is_err());
    for _ in 0..2 {
        let row = open(&dir).next_pending(IN).unwrap().unwrap();
        assert_eq!(row.operation, item.operation);
        assert_eq!(row.intent, item.intent);
        assert_eq!(row.evidence, item.evidence);
    }
    apply(&mut store, PEER, &item);
    assert_eq!(
        store.apply_once(PEER, &item, |_| panic!()).unwrap(),
        Outcome::Recorded(Decision::Applied)
    );
    assert_eq!(
        open(&dir).next_pending(IN).unwrap().unwrap().operation,
        [2; 16]
    );
    for q in [OUT, Queue::Inbox(OTHER)] {
        assert_eq!(
            open(&dir).next_pending(q).unwrap().unwrap().intent.parts,
            ["separate"]
        );
    }
}

#[test]
fn retries_cannot_replace_or_reopen_work() {
    let dir = Directory::new();
    let mut store = open(&dir);
    let mut item = record(1);
    assert_eq!(
        store.persist(IN, &item).unwrap(),
        Admission::Stored(Committed::Pending)
    );
    item.evidence = Some(vec![7; 32]);
    assert_eq!(
        open(&dir).persist(IN, &item).unwrap(),
        Admission::Stored(Committed::Pending)
    );
    assert_eq!(
        store.next_pending(IN).unwrap().unwrap().evidence,
        record(1).evidence
    );
    let mut changed = record(1);
    changed.space = [8; 16];
    assert!(store.persist(IN, &changed).is_err());
    changed = record(1);
    changed.intent.parts.push("different".into());
    assert!(store.persist(IN, &changed).is_err());
    apply(&mut store, PEER, &item);
    assert!(store.persist(IN, &changed).is_err());
    assert_eq!(
        open(&dir).persist(IN, &item).unwrap(),
        Admission::Stored(Committed::Finished)
    );
    assert!(store.next_pending(IN).unwrap().is_none());
}

#[test]
fn reject_wrong_route_and_invalid_intents() {
    let dir = Directory::new();
    let mut store = open(&dir);
    let mut item = record(1);
    assert!(store.persist(Queue::Inbox(LOCAL), &item).is_err());
    item.intent.host = OTHER;
    assert!(store.persist(IN, &item).is_err());
    item = record(1);
    item.evidence = None;
    assert!(store.persist(IN, &item).is_err());
    item.intent.content = Content::Result { task: [8; 16] };
    assert!(store.persist(OUT, &item).is_err());
    item.intent.host = PEER;
    for parts in [
        vec![],
        vec![String::new()],
        vec!["a".into(); 17],
        vec!["a".repeat(32769)],
        vec!["\0".repeat(32768)],
    ] {
        item.intent.parts = parts;
        assert!(store.persist(OUT, &item).is_err());
    }
    item.intent.parts = vec!["answer".into()];
    assert_eq!(
        store.persist(OUT, &item).unwrap(),
        Admission::Stored(Committed::Pending)
    );
    assert_eq!(
        open(&dir).next_pending(OUT).unwrap().unwrap().intent,
        item.intent
    );
}

#[test]
fn failed_commit_or_full_disk_never_confirms_receipt() {
    for full in [false, true] {
        let dir = Directory::new();
        let mut store = open(&dir);
        stored(store.persist(OUT, &record(9)).unwrap());
        if full {
            let pages: u32 = store
                .db
                .pragma_query_value(None, "page_count", |r| r.get(0))
                .unwrap();
            store
                .db
                .pragma_update(None, "max_page_count", pages)
                .unwrap();
        } else {
            store.db.execute_batch("CREATE TEMP TABLE parent(id INTEGER PRIMARY KEY);
                CREATE TEMP TABLE child(id INTEGER REFERENCES parent(id) DEFERRABLE INITIALLY DEFERRED);
                CREATE TEMP TRIGGER fault AFTER INSERT ON delivery BEGIN INSERT INTO child VALUES(1); END;").unwrap();
        }
        let mut item = record(1);
        item.evidence = Some(vec![1; 96000]);
        let Error::Sqlite(error) = store.receive(PEER, &item).unwrap_err() else {
            panic!("expected a SQLite fault")
        };
        assert_eq!(
            error.sqlite_error_code(),
            Some(if full {
                rusqlite::ErrorCode::DiskFull
            } else {
                rusqlite::ErrorCode::ConstraintViolation
            })
        );
        drop(store);
        let mut store = open(&dir);
        assert!(store.next_pending(IN).unwrap().is_none());
        assert_eq!(store.next_pending(OUT).unwrap().unwrap().operation, [9; 16]);
        stored(store.persist(IN, &item).unwrap());
    }
}

#[test]
fn lost_and_reordered_receipts_do_not_complete_execution() {
    let source = Directory::new();
    let destination = Directory::new();
    let mut sender = open(&source);
    let mut receiver = Spool::open(&destination.0, PEER).unwrap();
    let first = record(1);
    let second = record(2);
    for item in [&first, &second] {
        stored(sender.enqueue(PEER, item).unwrap());
    }
    let lost = stored(receiver.receive(LOCAL, &first).unwrap());
    let later = stored(receiver.receive(LOCAL, &second).unwrap());
    assert!(sender.acknowledge(PEER, later).unwrap());
    assert!(!sender.acknowledge(PEER, later).unwrap());
    drop(sender);
    let mut sender = open(&source);
    let retry = sender.next_pending(OUT).unwrap().unwrap();
    assert_eq!(retry.operation, first.operation);
    apply(&mut receiver, LOCAL, &first);
    drop(receiver);
    let mut receiver = Spool::open(&destination.0, PEER).unwrap();
    let replacement = stored(receiver.receive(LOCAL, &retry).unwrap());
    assert_eq!(lost, replacement);
    assert!(sender.acknowledge(PEER, replacement).unwrap());
    assert!(sender.next_pending(OUT).unwrap().is_none());
    assert!(!sender.acknowledge(PEER, lost).unwrap());
    assert_eq!(
        receiver
            .next_pending(Queue::Inbox(LOCAL))
            .unwrap()
            .unwrap()
            .operation,
        second.operation
    );
}

#[test]
fn receipt_cannot_cross_peers_spaces_operations_or_directions() {
    let dir = Directory::new();
    let mut store = open(&dir);
    let item = record(1);
    for peer in [PEER, OTHER] {
        stored(store.enqueue(peer, &item).unwrap());
    }
    stored(store.receive(PEER, &item).unwrap());
    let ack = Receipt {
        sender: PEER,
        audience: LOCAL,
        space: item.space,
        received: item.operation,
    };
    assert!(store.acknowledge(OTHER, ack).is_err());
    assert!(
        store
            .acknowledge(
                PEER,
                Receipt {
                    audience: OTHER,
                    ..ack
                }
            )
            .is_err()
    );
    assert!(
        !store
            .acknowledge(
                PEER,
                Receipt {
                    space: [0; 16],
                    ..ack
                }
            )
            .unwrap()
    );
    assert!(
        !store
            .acknowledge(
                PEER,
                Receipt {
                    received: [0; 16],
                    ..ack
                }
            )
            .unwrap()
    );
    assert!(store.acknowledge(PEER, ack).unwrap());
    assert!(store.next_pending(IN).unwrap().is_some());
    assert!(store.next_pending(Queue::Outbox(OTHER)).unwrap().is_some());
    assert_eq!(
        stored(store.enqueue(PEER, &item).unwrap()),
        Committed::Finished
    );
}

#[test]
fn pressure_survives_restart_but_does_not_block_retries_or_other_queues() {
    let dir = Directory::new();
    let mut store = open(&dir);
    let first = record(0);
    let ack = stored(store.receive(PEER, &first).unwrap());
    for n in 1..WINDOW {
        stored(
            store
                .receive(PEER, &record(u8::try_from(n).unwrap()))
                .unwrap(),
        );
    }
    let overflow = record(200);
    assert_eq!(
        open(&dir).receive(PEER, &overflow).unwrap(),
        Admission::Backpressure
    );
    assert_eq!(stored(store.receive(PEER, &first).unwrap()), ack);
    let mut conflict = record(0);
    conflict.intent.parts.push("changed".into());
    assert!(store.receive(PEER, &conflict).is_err());
    stored(store.receive(OTHER, &overflow).unwrap());
    for n in 0..WINDOW {
        stored(
            store
                .enqueue(PEER, &record(u8::try_from(n).unwrap()))
                .unwrap(),
        );
    }
    assert_eq!(
        store.enqueue(PEER, &overflow).unwrap(),
        Admission::Backpressure
    );
    assert_eq!(
        stored(store.enqueue(PEER, &first).unwrap()),
        Committed::Pending
    );
    apply(&mut store, PEER, &first);
    stored(store.receive(PEER, &overflow).unwrap());
    assert_eq!(
        store.enqueue(PEER, &overflow).unwrap(),
        Admission::Backpressure
    );
    assert!(
        store
            .acknowledge(
                PEER,
                Receipt {
                    sender: PEER,
                    audience: LOCAL,
                    received: first.operation,
                    space: first.space
                }
            )
            .unwrap()
    );
    stored(store.enqueue(PEER, &overflow).unwrap());
    assert_eq!(store.next_pending(OUT).unwrap().unwrap().operation, [1; 16]);
}

#[test]
fn failed_ack_write_keeps_the_outbox_pending() {
    let dir = Directory::new();
    let mut store = open(&dir);
    let item = record(1);
    stored(store.enqueue(PEER, &item).unwrap());
    store.db.execute_batch("CREATE TEMP TRIGGER fail_ack AFTER UPDATE ON delivery BEGIN SELECT RAISE(FAIL,'failed ACK'); END;").unwrap();
    let ack = Receipt {
        sender: PEER,
        audience: LOCAL,
        received: item.operation,
        space: item.space,
    };
    assert!(store.acknowledge(PEER, ack).is_err());
    drop(store);
    let mut store = open(&dir);
    assert_eq!(
        store.next_pending(OUT).unwrap().unwrap().operation,
        item.operation
    );
    assert!(store.acknowledge(PEER, ack).unwrap());
}

// Exit with a live SQLite connection. The marker is a synthetic receipt, not a network ACK.
#[test]
fn process_loss_at_receipt_boundary() {
    const CUT: &str = "VIS_TEST_FEDERATION_RECEIPT_CUT";
    if let Ok(cut) = env::var(CUT) {
        let mut store = Spool::open(&env::current_dir().unwrap(), LOCAL).unwrap();
        stored(store.enqueue(PEER, &record(3)).unwrap());
        let receipt = stored(store.receive(PEER, &record(4)).unwrap());
        assert_eq!(receipt.received, [4; 16]);
        if cut == "after" {
            io::stdout().write_all(b"DURABLE-RECEIPT\n").unwrap();
            io::stdout().flush().unwrap();
        }
        process::exit(73);
    }
    for cut in ["before", "after"] {
        let dir = Directory::new();
        let child = Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "federation::tests::process_loss_at_receipt_boundary",
                "--nocapture",
            ])
            .current_dir(&dir.0)
            .env(CUT, cut)
            .output()
            .unwrap();
        assert_eq!(child.status.code(), Some(73), "{child:?}");
        assert_eq!(
            String::from_utf8(child.stdout)
                .unwrap()
                .contains("DURABLE-RECEIPT"),
            cut == "after"
        );
        let store = open(&dir);
        assert_eq!(store.next_pending(IN).unwrap().unwrap().operation, [4; 16]);
        assert_eq!(store.next_pending(OUT).unwrap().unwrap().operation, [3; 16]);
    }
}
