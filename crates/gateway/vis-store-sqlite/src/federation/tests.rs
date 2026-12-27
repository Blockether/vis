use super::*;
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
    store.persist(IN, &item).unwrap();
    store.persist(IN, &record(2)).unwrap();
    for q in [OUT, Queue::Inbox(OTHER)] {
        assert!(store.next_pending(q).unwrap().is_none());
        assert!(!store.finish(q, item.space, item.operation).unwrap());
        let mut distinct = record(1);
        distinct.intent.parts = vec!["separate".into()];
        store.persist(q, &distinct).unwrap();
    }
    let mut isolated = Spool::open(&dir.0, OTHER).unwrap();
    assert!(isolated.next_pending(IN).unwrap().is_none());
    assert!(!isolated.finish(IN, item.space, item.operation).unwrap());
    assert!(!store.finish(IN, [0; 16], item.operation).unwrap());
    for _ in 0..2 {
        let row = open(&dir).next_pending(IN).unwrap().unwrap();
        assert_eq!(row.operation, item.operation);
        assert!(row.intent == item.intent);
        assert_eq!(row.evidence, item.evidence);
    }
    assert!(store.finish(IN, item.space, item.operation).unwrap());
    assert!(!store.finish(IN, item.space, item.operation).unwrap());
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
    assert_eq!(store.persist(IN, &item).unwrap(), Committed::Pending);
    item.evidence = Some(vec![7; 32]);
    assert_eq!(open(&dir).persist(IN, &item).unwrap(), Committed::Pending);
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
    store.finish(IN, item.space, item.operation).unwrap();
    assert!(store.persist(IN, &changed).is_err());
    assert_eq!(open(&dir).persist(IN, &item).unwrap(), Committed::Finished);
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
    assert_eq!(store.persist(OUT, &item).unwrap(), Committed::Pending);
    assert!(open(&dir).next_pending(OUT).unwrap().unwrap().intent == item.intent);
}

#[test]
fn failed_commit_or_full_disk_never_confirms_receipt() {
    for full in [false, true] {
        let dir = Directory::new();
        let mut store = open(&dir);
        store.persist(OUT, &record(9)).unwrap();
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
        let Error::Sqlite(error) = store.persist(IN, &item).unwrap_err() else {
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
        store.persist(IN, &item).unwrap();
    }
}

// Exit with a live SQLite connection. The marker is a synthetic receipt, not a network ACK.
#[test]
fn process_loss_at_receipt_boundary() {
    const CUT: &str = "VIS_TEST_FEDERATION_RECEIPT_CUT";
    if let Ok(cut) = env::var(CUT) {
        let mut store = Spool::open(&env::current_dir().unwrap(), LOCAL).unwrap();
        store.persist(OUT, &record(3)).unwrap();
        store.persist(IN, &record(4)).unwrap();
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
