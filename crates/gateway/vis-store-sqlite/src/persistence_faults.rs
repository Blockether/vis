//! Process loss, not power loss. Only the ACK is synthetic: the parent receives
//! it over a pipe, never by inspecting the database or the child's exit code.
use super::{SqliteStore, Temp};
use std::{
    env,
    io::{self, Write},
    process::{self, Command},
};
use vis_store::{
    CheckpointCodec, CheckpointIdentity, CheckpointProvenance, RuntimeCheckpoint, SessionStore,
};

fn setup() -> (Temp, CheckpointIdentity) {
    let dir = Temp::new();
    let store = SqliteStore::open(&dir.0).unwrap();
    let key = CheckpointIdentity {
        owner: "local".into(),
        runtime: "toy".into(),
        session: store
            .session_create(&vis_store::NewSession {
                root: "/work".into(),
                runtime_id: Some("toy".into()),
                ..Default::default()
            })
            .unwrap(),
    };
    store
        .session_claim_checkpoint(&key, "old")
        .unwrap()
        .unwrap();
    (dir, key)
}

// Probe the rejected generation first so a changed head cannot explain refusal.
fn restart(dir: &Temp, key: CheckpointIdentity, accepted: &str, rejected: &str) {
    let store = SqliteStore::open(&dir.0).unwrap();
    let mut row = RuntimeCheckpoint {
        identity: key,
        turn: String::new(),
        generation: rejected.into(),
        codec: CheckpointCodec {
            id: "toy-data".into(),
            version: 1,
        },
        bytes: 42,
        sha256: "a".repeat(64),
        artifact: "capture".into(),
        provenance: CheckpointProvenance::LocalCapture,
    };
    assert!(
        store
            .session_commit_checkpoint(None, &row)
            .unwrap()
            .is_none()
    );
    row.generation = accepted.into();
    assert!(
        store
            .session_commit_checkpoint(None, &row)
            .unwrap()
            .is_some()
    );
}

const CUT: &str = "VIS_TEST_SQLITE_CRASH_CUT";
const CRASH: i32 = 73;

// Exit with live connections, bypassing rollback and close destructors.
fn crash(cut: &str) -> ! {
    assert!(matches!(cut, "before-commit" | "before-ack" | "after-ack"));
    let key = CheckpointIdentity {
        owner: "local".into(),
        runtime: "toy".into(),
        session: env::var("VIS_TEST_SQLITE_SESSION").unwrap(),
    };
    assert_eq!(
        std::fs::read_to_string("claim.fixture").unwrap(),
        key.session
    );
    let store = SqliteStore::open(".").unwrap();
    if cut == "before-commit" {
        store
            .write::<()>(|db| {
                crate::checkpoints::claim(db, &key, "new")?.unwrap();
                assert!(!db.is_autocommit());
                process::exit(CRASH);
            })
            .unwrap();
        unreachable!();
    }
    store
        .session_claim_checkpoint(&key, "new")
        .unwrap()
        .unwrap();
    if cut == "after-ack" {
        io::stdout().write_all(b"CLAIM-ACK\n").unwrap();
        io::stdout().flush().unwrap();
    }
    process::exit(CRASH);
}

#[test]
fn crash_at_claim_boundary() {
    if let Ok(cut) = env::var(CUT) {
        crash(&cut);
    }
    for cut in ["before-commit", "before-ack", "after-ack"] {
        let (dir, key) = setup();
        std::fs::write(dir.0.join("claim.fixture"), &key.session).unwrap();
        let child = Command::new(env::current_exe().unwrap())
            .args([
                "--exact",
                "connection::tests::persistence_faults::crash_at_claim_boundary",
                "--nocapture",
            ])
            .current_dir(&dir.0)
            .env(CUT, cut)
            .env("VIS_TEST_SQLITE_SESSION", &key.session)
            .output()
            .unwrap();
        assert_eq!(child.status.code(), Some(CRASH), "{cut}: {child:?}");
        let output = String::from_utf8(child.stdout).unwrap();
        assert_eq!(
            output.matches("CLAIM-ACK").count(),
            usize::from(cut == "after-ack")
        );
        if cut == "before-commit" {
            restart(&dir, key, "old", "new");
        } else {
            restart(&dir, key, "new", "old");
        }
    }
}

#[test]
fn failed_writes_preserve_the_previous_writer() {
    for full in [false, true] {
        let (dir, key) = setup();
        let store = SqliteStore::open(&dir.0).unwrap();
        // Both faults fire after SQLite has updated the writer. FAIL alone does
        // not undo prior changes; the store must roll back the transaction.
        store
            .write(|db| {
                if full {
                    db.execute_batch("CREATE TABLE pressure(data BLOB);")?;
                    let pages: u32 = db.pragma_query_value(None, "page_count", |r| r.get(0))?;
                    db.pragma_update(None, "max_page_count", pages)?;
                    db.execute_batch(
                        "CREATE TEMP TRIGGER fault AFTER UPDATE ON runtime_checkpoint_writer
                    BEGIN INSERT INTO pressure VALUES(zeroblob(1048576)); END;",
                    )?;
                } else {
                    db.execute_batch(
                        "CREATE TEMP TRIGGER fault AFTER UPDATE ON runtime_checkpoint_writer
                    BEGIN SELECT RAISE(FAIL, 'injected failure'); END;",
                    )?;
                }
                Ok(())
            })
            .unwrap();
        let error = store.session_claim_checkpoint(&key, "new").unwrap_err();
        if full {
            assert!(
                matches!(error, vis_store::Error::Io(ref e) if e.kind() == io::ErrorKind::StorageFull),
                "{error:?}"
            );
        } else {
            assert!(
                matches!(
                    error,
                    vis_store::Error::Conflict(vis_store::Conflict::Constraint)
                ),
                "{error:?}"
            );
        }
        drop(store);
        restart(&dir, key, "old", "new");
    }
}
