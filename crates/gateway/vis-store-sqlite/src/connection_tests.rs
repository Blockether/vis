use super::*;
use crate::columns::Cells;
use vis_contract::{
    calls::StoredCall,
    folds::Intent,
    turns::{TranscriptionStatus, VisualizationEdit, VisualizationState},
};
use vis_store::{
    AttachmentStore as _, CapturedLine, SessionStore as _, Store as _, TurnStore as _,
};

#[path = "persistence_faults.rs"]
mod persistence_faults;

#[cfg(all(unix, feature = "authority"))]
mod bound {
    use super::*;
    use crate::ownership::session::{Binding, provision};
    use std::os::unix::fs::{MetadataExt, symlink};

    fn fixture() -> (Temp, PathBuf, SqliteStore, Binding, u64, u64) {
        let temp = Temp::new();
        let dir = temp.0.canonicalize().unwrap();
        let store = SqliteStore::open(&dir).unwrap();
        let subject = "owner";
        let binding = Binding {
            row: provision(&store, subject).unwrap(),
            subject: subject.into(),
        };
        let stat = fs::metadata(dir.join("store.db")).unwrap();
        (temp, dir, store, binding, stat.dev(), stat.ino())
    }

    #[test]
    fn bound_open_tolerates_brief_startup_contention() {
        let (_temp, dir, original, binding, device, inode) = fixture();
        let pool = original.pool().unwrap();
        for handle in [&pool.writer, &pool.readers[0]] {
            let ready = std::sync::Barrier::new(2);
            std::thread::scope(|scope| {
                let guard = handle.lock().unwrap();
                let open = || {
                    ready.wait();
                    SqliteStore::open_bound(&dir, &binding, device, inode).map(|_| ())
                };
                let result = scope.spawn(open);
                ready.wait();
                std::thread::sleep(std::time::Duration::from_millis(15));
                drop(guard);
                result.join().unwrap().unwrap();
            });
        }
    }

    #[test]
    fn bound_open_reuses_verified_pool_and_opens_snapshot_readers() {
        let (_temp, dir, original, binding, device, inode) = fixture();
        let bound = SqliteStore::open_bound(&dir, &binding, device, inode).unwrap();
        assert_eq!(
            bound.store_version().unwrap(),
            original.store_version().unwrap()
        );
        drop(bound);
        drop(original);

        let bound = SqliteStore::open_bound(&dir, &binding, device, inode).unwrap();
        let reader = bound.reader().unwrap().unwrap();
        let input = vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        };
        let session = binding.create(&bound, &input).unwrap();
        reader
            .snapshot(&mut |db| assert!(db.session_get(&session).unwrap().is_some()))
            .unwrap();
    }

    #[test]
    fn bound_open_rejects_missing_uninitialized_and_mismatched_paths() {
        let (temp, dir, original, binding, device, inode) = fixture();
        let file = dir.join("store.db");
        let missing = dir.join("missing");
        assert!(SqliteStore::open_bound(&missing, &binding, device, inode).is_err());
        assert!(!missing.exists());
        fs::create_dir(&missing).unwrap();
        assert!(SqliteStore::open_bound(&missing, &binding, device, inode).is_err());
        assert!(!missing.join("store.db").exists());
        let alias = missing.join("alias");
        symlink(&dir, &alias).unwrap();
        assert!(SqliteStore::open_bound(&alias, &binding, device, inode).is_err());
        assert!(SqliteStore::open_bound(&dir, &binding, device ^ 1, inode).is_err());
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode ^ 1).is_err());
        let hard = dir.join("hard");
        fs::hard_link(&file, &hard).unwrap();
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode).is_err());
        fs::remove_file(hard).unwrap();
        drop(original);
        let saved = dir.join("saved");
        fs::rename(&file, &saved).unwrap();
        symlink(&saved, &file).unwrap();
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode).is_err());
        fs::remove_file(&file).unwrap();
        fs::write(&file, []).unwrap();
        let stat = fs::metadata(&file).unwrap();
        assert!(SqliteStore::open_bound(&dir, &binding, stat.dev(), stat.ino()).is_err());
        assert_eq!(fs::metadata(&file).unwrap().len(), 0);
        drop(temp);
    }

    #[test]
    fn bound_reader_checks_current_owner_on_its_own_handle() {
        let (_temp, dir, original, binding, device, inode) = fixture();
        let bound = SqliteStore::open_bound(&dir, &binding, device, inode).unwrap();
        original
            .write(|db| {
                db.execute(
                    "UPDATE owner SET name = ?1 WHERE id = ?2",
                    ("other", &binding.row),
                )?;
                Ok(())
            })
            .unwrap();
        assert!(bound.share().reader().is_err());
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode).is_err());
    }

    #[test]
    fn bound_open_checks_owner_and_generation_without_creating_a_key() {
        let (_temp, dir, original, mut binding, device, inode) = fixture();
        drop(original);
        let key = dir.join("secret.key");
        fs::remove_file(&key).unwrap();
        let subject = std::mem::replace(&mut binding.subject, "another owner".into());
        assert!(matches!(
            SqliteStore::open_bound(&dir, &binding, device, inode),
            Err(Error::Invalid("unbound session owner"))
        ));
        assert!(!key.exists());
        binding.subject = subject;
        assert!(matches!(
            SqliteStore::open_bound(&dir, &binding, device, inode),
            Err(Error::Invalid("Missing bound store keyring."))
        ));
        assert!(!key.exists());
        let file = dir.join("store.db");
        let conn = Connection::open(&file).unwrap();
        conn.execute("UPDATE vis_schema SET generation = ?1", [GENERATION - 1])
            .unwrap();
        assert!(matches!(
            SqliteStore::open_bound(&dir, &binding, device, inode),
            Err(Error::Schema(_))
        ));
        assert_eq!(
            conn.query_row(GENERATION_READ, [], |row| row.get::<_, i64>(0))
                .unwrap(),
            GENERATION - 1
        );
        assert!(!key.exists());
    }

    #[test]
    fn bound_open_checks_each_cached_handle_and_detects_a_moved_handle() {
        let (_temp, dir, original, binding, device, inode) = fixture();
        let pool = original.pool().unwrap();
        let file = dir.join("store.db");
        let saved = dir.join("saved");
        fs::rename(&file, &saved).unwrap();
        let stale = Connection::open(&file).unwrap();
        fs::rename(&saved, &file).unwrap();
        let previous = std::mem::replace(&mut *pool.writer.lock().unwrap(), stale);
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode).is_err());
        let read_only =
            Connection::open_with_flags(&file, rusqlite::OpenFlags::SQLITE_OPEN_READ_ONLY).unwrap();
        *pool.writer.lock().unwrap() = read_only;
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode).is_err());
        *pool.writer.lock().unwrap() = previous;
        let (_other_temp, _, other, _, _, _) = fixture();
        let wrong_reader = read_connection(other.path().unwrap()).unwrap();
        *pool.readers[1].lock().unwrap() = wrong_reader;
        assert!(SqliteStore::open_bound(&dir, &binding, device, inode).is_err());
    }
}

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        let path =
            std::env::temp_dir().join(format!("vis-store-{}-{}", std::process::id(), pool_id()));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

#[test]
fn exhausted_revisions_never_reuse_a_cache_token() {
    let store = SqliteStore::memory().unwrap();
    store.pool().unwrap().revisions.lock().unwrap().next = u64::MAX - 1;
    let last = store.session_revision("last").unwrap();
    assert_eq!(last.0, u64::MAX);
    assert!(store.session_revision("other").is_err());
    assert_eq!(store.session_revision("last").unwrap(), last);
}

#[test]
fn only_changed_session_metadata_invalidates_its_token() {
    let store = SqliteStore::memory().unwrap();
    let a = store.session_revision("a").unwrap();
    let b = store.session_revision("b").unwrap();
    store.write_session_metadata("a", |_| Ok(())).unwrap();
    assert_eq!(store.session_revision("a").unwrap(), a);
    store
        .write_session_metadata("a", |db| {
            db.execute_batch(
                "CREATE TEMP TABLE changes(n INTEGER); INSERT INTO changes VALUES(1);",
            )?;
            Ok(())
        })
        .unwrap();
    assert_ne!(store.session_revision("a").unwrap(), a);
    assert_eq!(store.session_revision("b").unwrap(), b);
}

/// These reads keep a cache in TEMP tables of the writer. They run beside the store thread, so a
/// token that they changed made a read of the session context fail.
#[test]
fn a_read_with_a_cache_on_the_writer_keeps_the_session_tokens() {
    let store = SqliteStore::memory().unwrap();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: session.clone(),
            ..Default::default()
        })
        .unwrap();
    let before = store.session_revision(&session).unwrap();
    let changes = || store.writer_snapshot(|db| Ok(db.total_changes())).unwrap();
    let count = changes();
    store.replay_image_meta(&session, &turn).unwrap();
    store.model_history_slice(&session, &turn, None).unwrap();
    assert_ne!(changes(), count);
    assert_eq!(store.session_revision(&session).unwrap(), before);
}

#[test]
fn checkpoint_rows_stay_bounded_across_captures() {
    let store = SqliteStore::memory().unwrap();
    let key = vis_store::CheckpointIdentity {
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
    let mut new = vis_store::NewCheckpoint {
        identity: key.clone(),
        turn: String::new(),
        generation: String::new(),
        codec: vis_store::CheckpointCodec {
            id: "toy-data".into(),
            version: 1,
        },
        lines: Vec::new(),
    };
    let counts = || {
        let count = |table| {
            let sql = format!("SELECT count(*) FROM {table}");
            let rows = store.read(|db| Ok(db.query_row(&sql, [], |r| r.get::<_, u64>(0))?));
            rows.unwrap()
        };
        [
            count("runtime_checkpoint"),
            count("runtime_checkpoint_line"),
        ]
    };
    let other = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let revision = store.session_revision(&other).unwrap();
    let mut head: Option<vis_store::RuntimeCheckpoint> = None;
    for generation in 0..2 {
        new.generation = generation.to_string();
        let claimed = store.session_claim_checkpoint(&key, &new.generation);
        assert_eq!(claimed.unwrap().unwrap().current, head);
        for capture in 0..10 {
            let kept = head.as_ref().map(|head| head.lines[0]);
            new.lines = vec![
                kept.map_or_else(|| CapturedLine::New(vec![0]), CapturedLine::Kept),
                CapturedLine::New(vec![generation, capture]),
            ];
            head = store
                .session_commit_checkpoint(head.map(|head| head.id), &new)
                .unwrap();
            assert_eq!(counts(), [1, 2]);
        }
    }
    let head = head.unwrap();
    new.lines = head.lines.iter().copied().map(CapturedLine::Kept).collect();
    let again = store
        .session_commit_checkpoint(Some(head.id), &new)
        .unwrap();
    assert_eq!(again, Some(head.clone()));
    store.session_claim_checkpoint(&key, "replacement").unwrap();
    let late = store.session_commit_checkpoint(Some(head.id), &new);
    assert_eq!(late.unwrap(), None);
    assert_eq!(counts(), [1, 2]);
    // The gateway keeps the context that it has of the other sessions.
    assert_eq!(store.session_revision(&other).unwrap(), revision);
    // A lost line stops a read and a fork. No other line takes its place.
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: key.session.clone(),
            ..Default::default()
        })
        .unwrap();
    let fork = || store.session_fork_with_state(&key.session, &turn, "/fork");
    let fork_id = fork().unwrap().unwrap();
    store.session_delete_tree(&fork_id).unwrap();
    let lost = "DELETE FROM runtime_checkpoint_line WHERE id=?1";
    let lost = store.write(|db| Ok(db.execute(lost, [head.lines[1].0])?));
    assert_eq!(lost.unwrap(), 1);
    assert!(fork().is_err());
    assert!(
        store
            .session_checkpoint_lines(&key.session, head.id)
            .is_err()
    );
    store.session_delete_tree(&key.session).unwrap();
    assert_eq!(counts(), [0, 0]);
}

#[test]
fn creates_store_without_changing_old_file() {
    let temp = Temp::new();
    let old = temp.0.join("vis.db");
    fs::write(&old, "Old store").unwrap();
    let mut store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(
        store.path().unwrap(),
        temp.0.canonicalize().unwrap().join("store.db")
    );
    assert_eq!(fs::read(&old).unwrap(), b"Old store");
    #[cfg(unix)]
    for name in ["store.db", "store.db-wal"] {
        let mode = fs::metadata(temp.0.join(name)).unwrap().permissions();
        let mode = std::os::unix::fs::PermissionsExt::mode(&mode);
        assert_eq!(mode & 0o777, 0o600, "{name}");
    }
    store
        .read(|db| {
            for (name, value) in [
                ("auto_vacuum", 2),
                ("foreign_keys", 1),
                ("busy_timeout", 30000),
                ("synchronous", 1),
                ("journal_size_limit", 16777216),
                ("user_version", 0),
            ] {
                assert_eq!(
                    db.pragma_query_value(None, name, |r| r.get::<_, i64>(0))?,
                    value
                );
            }
            assert_eq!(
                db.pragma_query_value(None, "journal_mode", |r| r.get::<_, String>(0))?,
                "wal"
            );
            assert_eq!(
                db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| r
                    .get::<_, i64>(0))?,
                GENERATION
            );
            assert_eq!(
                db.query_row("SELECT NULL", [], |r| r.get::<_, Option<String>>(0))?,
                None
            );
            Ok(())
        })
        .unwrap();
    // The savepoint of a write stays in memory, not in a temporary file.
    let temporary =
        store.write(|db| Ok(db.pragma_query_value(None, "temp_store", |r| r.get::<_, i64>(0))?));
    assert_eq!(temporary.unwrap(), 2);
    let second = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(
        store.store_version().unwrap(),
        second.store_version().unwrap()
    );
    store.close();
    store.close();
    assert!(matches!(store.store_version(), Err(Error::Closed)));
    assert!(second.store_version().unwrap().is_some());
}

#[cfg(unix)]
#[test]
fn refuses_alias_of_old_store() {
    let temp = Temp::new();
    let old = temp.0.join("vis.db");
    fs::write(&old, "Old store").unwrap();
    fs::hard_link(&old, temp.0.join("store.db")).unwrap();
    let Error::Schema(error) = SqliteStore::open(&temp.0).unwrap_err() else {
        panic!("expected a schema error")
    };
    assert_eq!(error.kind, "persistance/older-schema");
    assert_eq!(fs::read(&old).unwrap(), b"Old store");
}

#[test]
fn refuses_schema_without_modifying_file() {
    for (generation, kind) in [
        (26, "persistance/older-schema"),
        (GENERATION - 1, "persistance/older-schema"),
        (GENERATION + 1, "persistance/newer-schema"),
    ] {
        let temp = Temp::new();
        let path = temp.0.join("store.db");
        let conn = Connection::open(&path).unwrap();
        conn.execute(
            "CREATE TABLE vis_schema (id INTEGER, generation INTEGER)",
            [],
        )
        .unwrap();
        conn.execute("INSERT INTO vis_schema VALUES (1,?1)", [generation])
            .unwrap();
        drop(conn);
        let before = fs::read(&path).unwrap();
        let Error::Schema(error) = SqliteStore::open(&temp.0).unwrap_err() else {
            panic!("expected a schema error")
        };
        assert_eq!(
            serde_json::to_value(error).unwrap(),
            serde_json::json!({"type":kind,"vis/user-error":true,"generation":GENERATION,"stored-generation":generation})
        );
        assert_eq!(fs::read(&path).unwrap(), before);
    }
}

#[test]
fn private_space_history_stays_with_its_original_space_after_restart() {
    use vis_store::{CouncilStore as _, NavigationStore as _, NewCouncilEntry};

    let temp = Temp::new();
    let db = branched_store(&temp);
    db.execute_batch(
        "INSERT INTO project(id,owner_id,name,created_at) VALUES('p','local','Project',1);
         INSERT INTO space(id,owner_id,name,color,created_at,archived_at) VALUES
             ('a','local','Original','blue',1,NULL),('b','local','Empty','amber',2,NULL),
             ('c','local','Archive','blue',3,4);
         UPDATE session_soul SET project_id='p' WHERE id='session';
          INSERT INTO space_member(space_id,session_id,added_at) VALUES('a','session',1);
         INSERT INTO council_entry(id,space_id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
             VALUES(7,'a','session','active','Topic','Question',1,'root','root');",
    )
    .unwrap();
    drop(db);
    let open = || {
        let store = SqliteStore::open(&temp.0).unwrap();
        let root = store.council_get(7).unwrap().unwrap();
        assert_eq!(root.content, "Question");
        assert_eq!(root.thread_id, 7);
        assert_eq!(root.space_id.as_deref(), Some("a"));
        (store, root)
    };
    let (store, root) = std::thread::scope(|s| {
        let other = s.spawn(open);
        let opened = open();
        assert_eq!(other.join().unwrap().1, opened.1);
        opened
    });
    let entry = NewCouncilEntry {
        activation_id: "active".into(),
        thread_id: Some(root.entry_id),
        content: "Answer".into(),
        fingerprint: "reply".into(),
        ..NewCouncilEntry::new("a".into(), "session".into(), "reply".into())
    };
    let reply = store.council_insert(&entry, &[], false).unwrap().entry;
    assert!(store.space_remove_session("a", "session").unwrap());
    assert!(store.space_add_session("b", "session").unwrap());
    drop(store);
    let verify = || {
        use vis_store::ArchiveFilter;
        let store = SqliteStore::open(&temp.0).unwrap();
        let groups = |filter| store.space_list(Some("local"), filter).unwrap();
        let live = groups(ArchiveFilter::Exclude);
        assert_eq!(live.len(), 2);
        assert!(live.iter().any(|g| g.id == "a" && g.session_count == 0));
        assert!(live.iter().any(|g| g.id == "b" && g.session_count == 1));
        let archived = groups(ArchiveFilter::Only);
        assert_eq!(archived.len(), 1);
        assert_eq!(archived[0].id, "c");
        let page = |gid| store.council_page(gid, None, 0, 10).unwrap();
        assert_eq!(page("a"), [root.clone(), reply.clone()]);
        assert_eq!(page("b"), []);
    };
    verify();
    verify();
}

#[test]
fn newest_row_lookups_keep_their_compiled_plan() {
    use rusqlite::StatementStatus;

    let db = configure(Connection::open_in_memory().unwrap()).unwrap();
    db.execute_batch(
        "CREATE TABLE step(owner TEXT NOT NULL, position INTEGER NOT NULL);
         CREATE INDEX step_owner ON step(owner, position);
         INSERT INTO step VALUES('a',1),('a',2),('b',1);",
    )
    .unwrap();
    for sql in [
        "SELECT coalesce(max(position),0) FROM step WHERE owner=?1",
        "SELECT coalesce((SELECT position FROM step WHERE owner=?1 ORDER BY position DESC LIMIT 1),0)",
    ] {
        for owner in ["a", "b", "a", "c"] {
            let mut stmt = db.prepare_cached(sql).unwrap();
            stmt.query_row([owner], |r| r.get::<_, i64>(0)).unwrap();
        }
        let stmt = db.prepare_cached(sql).unwrap();
        assert_eq!(stmt.get_status(StatementStatus::RePrepare), 0, "{sql}");
    }
}

#[test]
fn memory_stores_are_isolated_and_not_wal() {
    let store = SqliteStore::memory().unwrap();
    assert_eq!(store.store_version().unwrap(), None);
    let sid = store
        .session_create(&crate::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    assert!(
        SqliteStore::memory()
            .unwrap()
            .session_get(&sid)
            .unwrap()
            .is_none()
    );
    store
        .read(|db| {
            assert_eq!(
                db.pragma_query_value(None, "journal_mode", |r| r.get::<_, String>(0))?,
                "memory"
            );
            Ok(())
        })
        .unwrap();
}

#[test]
fn missing_generation_does_not_replace_a_nonempty_database() {
    let temp = Temp::new();
    let path = temp.0.join("store.db");
    let conn = Connection::open(&path).unwrap();
    conn.execute("CREATE TABLE original (value TEXT)", [])
        .unwrap();
    drop(conn);
    let before = fs::read(&path).unwrap();
    let Error::Schema(error) = SqliteStore::open(&temp.0).unwrap_err() else {
        panic!("expected a schema error")
    };
    assert_eq!(error.kind, "persistance/older-schema");
    assert_eq!(error.stored_generation, Some(0));
    assert_eq!(fs::read(&path).unwrap(), before);
}

#[cfg(unix)]
#[test]
fn moved_database_invalidates_stale_handles() {
    let temp = Temp::new();
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let id = store.store_version().unwrap().unwrap().generation;
    fs::rename(store.path().unwrap(), temp.0.join("previous.db")).unwrap();
    assert!(matches!(store.store_version(), Err(Error::Closed)));
    store.close();
    let replacement = SqliteStore::open(&temp.0).unwrap();
    assert_ne!(replacement.store_version().unwrap().unwrap().generation, id);
}

#[test]
fn a_turn_list_reads_only_the_turns_of_its_session() {
    // A plan that scans every turn and filters by session made each session
    // in the list cost a pass over all turns: minutes for 10k sessions.
    use crate::{NewSession, NewTurn};
    use rusqlite::StatementStatus;

    let store = SqliteStore::memory().unwrap();
    let session = |root: &str| {
        store
            .session_create(&NewSession {
                root: root.into(),
                channel: Some("api".into()),
                ..Default::default()
            })
            .unwrap()
    };
    let (busy, quiet) = (session("/busy"), session("/quiet"));
    // A full scan over 51 rows takes 50 steps.
    for index in 0..51 {
        store
            .turn_create(&NewTurn {
                session_id: busy.clone(),
                user_request: Some(format!("request {index}")),
                ..Default::default()
            })
            .unwrap();
    }
    let steps = store
        .read(|db| {
            let mut stmt = db.prepare(crate::turns::METAS.sql)?;
            let mut rows = stmt.query([&quiet])?;
            while rows.next()?.is_some() {}
            drop(rows);
            Ok(stmt.get_status(StatementStatus::FullscanStep))
        })
        .unwrap();
    assert!(steps < 50, "{steps} scan steps for a session without turns");
}

#[test]
fn fold_diagnostics_survive_newer_requests() {
    use vis_contract::usage::{FoldEvent, StoredHealth};
    use vis_store::{IterationStore as _, NewIteration, Tokens};
    let db = SqliteStore::memory().unwrap();
    let sid = db
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = db
        .turn_create(&vis_store::NewTurn {
            session_id: sid,
            ..Default::default()
        })
        .unwrap();
    let events: Vec<FoldEvent> = serde_json::from_value(serde_json::json!([{
        "fold_kind":"manual", "outcome":"applied", "fold_revision":1, "before_input_tokens":null,
        "budget_tokens":0, "hint_before":null, "hint_emitted_before":false,
        "after_input_tokens":null, "hint_after":null, "hint_emitted":false,
        "reusable_prefix_tokens":null, "cache_read_tokens":null,
    }]))
    .unwrap();
    let folded = StoredHealth {
        fold_events: events,
        ..StoredHealth::default()
    };
    for input in [Some(12), None, Some(15)] {
        db.iteration_append(&NewIteration {
            turn_id: turn.clone(),
            tokens: Some(Tokens {
                input,
                ..Default::default()
            }),
            request_health: Some(StoredHealth {
                model_input_limit: Some(100),
                ..folded.clone()
            }),
            ..Default::default()
        })
        .unwrap();
    }
    let steps = db.turn_iterations(&turn, Default::default()).unwrap();
    for step in &steps[..2] {
        assert_eq!(step.request_health.as_ref(), Some(&folded));
    }
}

#[test]
fn idle_maintenance_defers_while_another_writer_is_active() {
    let temp = Temp::new();
    let db = SqliteStore::open(&temp.0).unwrap();
    let mut other = Connection::open(db.path().unwrap()).unwrap();
    let lock = other
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .unwrap();
    assert!(db.maintain_prompt_cache().unwrap());
    drop(lock);
    assert!(!db.maintain_prompt_cache().unwrap());
}

#[test]
fn large_iteration_forms_are_packed_but_export_as_plain_json() {
    use vis_store::{IterationReadOptions, IterationStore, NewIteration, NewSession, NewTurn};
    let store = SqliteStore::memory().unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            ..Default::default()
        })
        .unwrap();
    let body = StoredCall {
        src: Some("read()".into()),
        stdout: Some("line of output\n".repeat(256)),
        ..StoredCall::default()
    };
    let id = store
        .iteration_append(&NewIteration {
            turn_id: turn.clone(),
            code: "read()".into(),
            forms: vec![body.clone()],
            ..Default::default()
        })
        .unwrap();
    let check = |store: &SqliteStore, turn: &str| {
        let forms = store
            .turn_iterations(turn, IterationReadOptions::default())
            .unwrap()
            .remove(0)
            .forms;
        assert_eq!(forms, std::slice::from_ref(&body));
    };
    check(&store, &turn);
    store
        .read(|db| {
            assert_eq!(
                db.query_row(
                    "SELECT typeof(tool_calls) FROM session_turn_iteration WHERE id=?1",
                    [&id],
                    |r| r.get::<_, String>(0)
                )?,
                "blob"
            );
            Ok(())
        })
        .unwrap();
    let tree = store.snapshot_tree(&sid, 1024).unwrap().unwrap();
    let exported = tree.sessions[0].turns[0].iterations[0]["tool_calls"]
        .as_str()
        .unwrap();
    let stored: serde_json::Value = serde_json::from_str(exported).unwrap();
    assert_eq!(stored[0]["stdout"].as_str(), body.stdout.as_deref());
    let (restored, _) = store
        .restore_snapshot(
            tree,
            &vis_store::RestoreSnapshot {
                root: "/restored".into(),
                space_id: None,
                key: None,
                sha256: "fixture".into(),
                is_atif: false,
            },
        )
        .unwrap();
    let restored_turn = store.session_turns_meta(&restored).unwrap().remove(0).id;
    check(&store, &restored_turn);
    let fork = store
        .session_fork_with_state(&sid, &turn, "/fork")
        .unwrap()
        .unwrap();
    let both = [restored.clone(), fork.clone()];
    let many = store.sessions_turns_meta(&both).unwrap();
    for id in &both {
        assert_eq!(many[id], store.session_turns_meta(id).unwrap());
    }
    let fork_turn = store.session_turns_meta(&fork).unwrap().remove(0).id;
    check(&store, &fork_turn);
}

#[test]
fn iteration_accounting_does_not_read_tool_calls() {
    use vis_store::{IterationStore, NewIteration, NewSession, NewTurn, Tokens};
    let store = SqliteStore::memory().unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&NewTurn {
            session_id: sid,
            ..Default::default()
        })
        .unwrap();
    let id = store
        .iteration_append(&NewIteration {
            turn_id: turn.clone(),
            tokens: Some(Tokens {
                input: Some(10),
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
    store
        .write(|db| {
            db.execute(
                "UPDATE session_turn_iteration SET tool_calls='not-json' WHERE id=?1",
                [&id],
            )?;
            Ok(())
        })
        .unwrap();
    let usage = store
        .turns_iteration_usage(std::slice::from_ref(&turn))
        .unwrap();
    assert_eq!(usage[&turn][0].input_tokens, 10);
}

#[test]
fn only_saved_model_steps_are_packed() {
    use vis_store::{AggregateFilter, AggregateKey, AggregateKind, AggregateStore, NewAggregate};
    let store = SqliteStore::memory().unwrap();
    let content = serde_json::json!({"input":"model input ".repeat(256)}).to_string();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: session.clone(),
            ..Default::default()
        })
        .unwrap();
    let state = store.turn_states(&turn).unwrap().remove(0).state_id;
    store
        .write(|db| {
            let step = vis_store::ReplayStep {
                session: session.clone(),
                state: state.clone(),
                position: 1,
                content: vis_store::PackedJson::from_text(content.clone()),
            };
            crate::aggregates::put_replay(db, &step)
        })
        .unwrap();
    store
        .extension_aggregate_put(&NewAggregate {
            kind: AggregateKind::State("some-extension"),
            key: AggregateKey::Text("1".into()),
            index: None,
            content: Some(content.clone()),
            session: None,
            turn_state: None,
        })
        .unwrap();
    for (kind, expected) in [
        (AggregateKind::ParkedStep, "blob"),
        (AggregateKind::State("some-extension"), "text"),
    ] {
        let filter = AggregateFilter {
            key: Some("1"),
            ..AggregateFilter::of(kind)
        };
        let saved = store.extension_aggregate_get(&filter).unwrap().unwrap();
        assert_eq!(saved.content.as_ref(), Some(&content));
        let saved = store.extension_aggregate_list(&AggregateFilter {
            without_content: true,
            ..filter
        });
        assert_eq!(saved.unwrap()[0].content, None);
        store
            .read(|db| {
                assert_eq!(
                    db.query_row(
                        "SELECT typeof(content) FROM extension_aggregate WHERE extension_id=?1",
                        [kind.owner()],
                        |r| r.get::<_, String>(0)
                    )?,
                    expected
                );
                Ok(())
            })
            .unwrap();
    }
}

#[test]
fn attachment_maintenance_preserves_bytes_and_drains_one_row() {
    use vis_store::AttachmentStore as _;
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: session,
            ..Default::default()
        })
        .unwrap();
    let original = vec![b'x'; 4096];
    let mut bits = 1u32;
    let noise = (0..4096)
        .map(|_| {
            bits ^= bits << 13;
            bits ^= bits >> 17;
            bits ^= bits << 5;
            bits as u8
        })
        .collect::<Vec<_>>();
    store
        .write(|db| {
            for (id, original) in [("a", original.as_slice()), ("b", noise.as_slice())] {
                db.execute(
                    "INSERT INTO session_attachment(id,session_turn_soul_id,position,kind,
                media_type,compaction_pending,created_at,bytes,size_bytes)
                VALUES (?1,?2,0,'doc','text/plain',1,0,?3,length(?3))",
                    rusqlite::params![id, turn, original],
                )?;
            }
            Ok(())
        })
        .unwrap();
    drain_attachment(&store, 1);
    assert_eq!(store.attachment_bytes("a").unwrap(), Some(original));
    store
        .read(|db| {
            let packed: (String, i64, i64) = db.query_row(
            "SELECT storage_codec,length(bytes),size_bytes FROM session_attachment WHERE id='a'",
            [], |r| Ok((r.get(0)?,r.get(1)?,r.get(2)?)))?;
            assert_eq!(packed.0, "zstd");
            assert!(packed.1 * 100 <= packed.2 * 90);
            assert_eq!(packed.2, 4096);
            assert_eq!(
                db.query_row(
                    "SELECT sum(compaction_pending) FROM session_attachment",
                    [],
                    |r| r.get::<_, i64>(0)
                )?,
                1
            );
            Ok(())
        })
        .unwrap();
    drain_attachment(&store, 0);
    assert_eq!(store.attachment_bytes("b").unwrap(), Some(noise));
    store
        .read(|db| {
            assert_eq!(
                db.query_row(
                    "SELECT sum(compaction_pending) FROM session_attachment",
                    [],
                    |r| r.get::<_, i64>(0)
                )?,
                0
            );
            Ok(())
        })
        .unwrap();
}

fn drain_attachment(store: &SqliteStore, remaining: i64) {
    let start = std::time::Instant::now();
    loop {
        let pending = store
            .read(|db| {
                Ok(db.query_row(
                    "SELECT sum(compaction_pending) FROM session_attachment",
                    [],
                    |r| r.get::<_, i64>(0),
                )?)
            })
            .unwrap();
        if pending == remaining {
            return;
        }
        assert!(start.elapsed() < Duration::from_secs(5));
        assert!(store.maintain_storage(false).unwrap());
        std::thread::sleep(Duration::from_millis(1));
    }
}

#[test]
fn file_maintenance_vacuums_a_bounded_batch_and_truncates_wal() {
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .write(|db| {
            db.execute_batch(
                "CREATE TABLE spare (bytes BLOB); INSERT INTO spare VALUES (zeroblob(2097152));
                          DELETE FROM spare;",
            )?;
            Ok(())
        })
        .unwrap();
    let free = || {
        store
            .read(|db| Ok(db.pragma_query_value(None, "freelist_count", |r| r.get::<_, i64>(0))?))
            .unwrap()
    };
    let before = free();
    assert!(store.maintain_storage(true).unwrap());
    let reclaimed = before - free();
    assert!(reclaimed > 0 && reclaimed < before);
    assert_eq!(fs::metadata(temp.0.join("store.db-wal")).unwrap().len(), 0);
}

/// A session with two branches: turn `a` is in both, `b` in the left one and `c` in the right one,
/// which is the newest.
fn branched_store(temp: &Temp) -> Connection {
    drop(SqliteStore::open(&temp.0).unwrap());
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(
        r#"INSERT INTO session_soul(id,created_at) VALUES('session',0);
         INSERT INTO session_root(id,root,created_at) VALUES('work','/',0),('l','/',1),('r','/',2);
         INSERT INTO session_state(id,session_soul_id,root_id,version,parent_state_id,created_at)
         VALUES('base','session','work',0,NULL,0),('left','session','l',1,'base',1),
               ('right','session','r',2,'base',2);
         INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
         VALUES('a','base',1,0),('b','left',1,1),('c','right',1,2);
         INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,
                                        fold_revision,pressure_stale)
         VALUES('parent','a',0,'done',0,NULL,NULL),('sibling','b',0,'done',1,9,NULL),
               ('child','c',0,'done',2,NULL,0);
         INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at)
         VALUES('parent-step','parent',1,'done','',0);"#,
    )
    .unwrap();
    db
}

#[test]
fn fold_events_reject_updates_and_cascade_on_state_delete() -> Result<()> {
    let temp = Temp::new();
    for store in [SqliteStore::memory()?, SqliteStore::open(&temp.0)?] {
        let session_id = store.session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })?;
        let turn = store.turn_create(&vis_store::NewTurn {
            session_id,
            ..Default::default()
        })?;
        let state = &store.turn_states(&turn)?[0].state_id;
        let intent = Intent::default();
        assert!(
            store
                .append_fold(&turn, state, (0, 0), &[], &intent)?
                .is_some()
        );
        store.write(|db| {
            let err = db
                .execute(
                    "UPDATE session_fold_event SET added='[2]' WHERE state_id=?1",
                    [state.as_str()],
                )
                .unwrap_err();
            assert!(err.to_string().contains("fold events are immutable"));
            assert_eq!(
                db.execute(
                    "DELETE FROM session_turn_state WHERE id=?1",
                    [state.as_str()]
                )?,
                1
            );
            assert_eq!(
                db.execute(
                    "DELETE FROM session_fold_event WHERE state_id=?1",
                    [state.as_str()]
                )?,
                0
            );
            Ok(())
        })?;
    }
    Ok(())
}

fn intent(gist: &str) -> Intent {
    Intent {
        issued_turn: 1,
        gist: Some(gist.into()),
        ..Intent::default()
    }
}

#[test]
fn measurements_follow_branches_retries_and_exclusions() {
    use vis_store::UsageStore as _;

    let temp = Temp::new();
    let db = branched_store(&temp);
    db.execute_batch(
        "UPDATE session_turn_state SET status='running' WHERE id='parent';
         UPDATE session_turn_iteration SET input_tokens=11 WHERE id='parent-step';
         INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,input_tokens)
         VALUES('other','sibling',1,'done','',7,99),('old','child',1,'done','',2,22),
               ('zero','child',2,'done','',3,0);
         INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at)
         VALUES('retry','c',1,'running',4);",
    )
    .unwrap();
    drop(db);
    let store = SqliteStore::open(&temp.0).unwrap();
    let latest = |exclude| {
        store
            .previous_session_request_usage("session", exclude)
            .unwrap()
            .map(|usage| usage.last_request_tokens)
    };
    let health = || {
        store
            .session_usage("session", false)
            .unwrap()
            .unwrap()
            .health
            .unwrap()
    };
    assert_eq!(health().last_request_tokens, 11);
    assert!(health().stale);
    assert_eq!(latest(None), Some(11));
    assert_eq!(latest(Some("a")), None);
    store
        .write(|db| {
            db.execute_batch(
                "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,input_tokens)
                 VALUES('new','retry',1,'done','',5,33);",
            )?;
            Ok(())
        })
        .unwrap();
    assert_eq!(latest(None), Some(33));
    assert_eq!(health().last_request_tokens, 33);
    assert_eq!(health().call, 2);
    assert!(!health().stale);
    assert_eq!(latest(Some("c")), Some(11));
    store
        .write(|db| {
            db.execute(
                "UPDATE session_turn_iteration SET input_tokens=0 WHERE id='new'",
                [],
            )?;
            Ok(())
        })
        .unwrap();
    assert_eq!(latest(None), Some(11));
    store
        .write(|db| {
            db.execute("DELETE FROM session_turn_state WHERE id='retry'", [])?;
            Ok(())
        })
        .unwrap();
    assert_eq!(latest(None), Some(22));
}

#[test]
fn sparse_facts_follow_turn_position_and_skip_empty_runs() {
    let temp = Temp::new();
    let db = branched_store(&temp);
    db.execute_batch(
        r#"INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
           VALUES('d','right',2,3),('e','right',3,4);
           INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,fold_revision)
           VALUES('second','d',0,'done',3,2),('empty','e',0,'running',4,NULL),
                 ('retry','c',1,'done',2,1);"#,
    )
    .unwrap();
    drop(db);

    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(store.session_folds("session").unwrap().revision, 2);
    let state = vis_store::TurnStateId::new("empty");
    let head = store.fold_head("session").unwrap();
    let saved = store.append_fold("e", &state, head, &[], &intent("new"));
    assert!(saved.unwrap().is_some());
    let folds = store.session_folds("session").unwrap();
    assert_eq!(folds.revision, 3);
    assert_eq!(folds.intents, [intent("new")]);
    assert!(store.session_pressure("session").unwrap().stale);

    store
        .write(|db| {
            db.execute_batch(
                "UPDATE session_turn_state SET status='done' WHERE id='empty';
                 INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
                 VALUES('f','right',4,5);
                 INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,
                                                fold_revision,fact_branch,fact_position)
                 VALUES('copy','f',0,'done',5,4,'left',1);",
            )?;
            Ok(())
        })
        .unwrap();
    assert_eq!(store.session_folds("session").unwrap().revision, 4);
}

#[test]
fn the_private_state_of_a_file_follows_its_deletion() {
    use vis_store::{
        AttachmentStore, IterationStore, NewAttachment, NewIteration, NewSession, NewTurn,
    };
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let tid = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            ..Default::default()
        })
        .unwrap();
    let iid = store
        .iteration_append(&NewIteration {
            turn_id: tid,
            attachments: vec![
                NewAttachment {
                    media_type: "text/html".into(),
                    filename: Some("demo.visualize.html".into()),
                    base64: Some("YWJj".into()),
                    ..Default::default()
                },
                NewAttachment {
                    media_type: "application/pdf".into(),
                    filename: Some("review.pdf".into()),
                    base64: Some("YWJj".into()),
                    ..Default::default()
                },
            ],
            ..Default::default()
        })
        .unwrap();
    let files = store.iteration_attachments_meta(&iid).unwrap();
    let aid = files[0].info.id.clone();
    let other = files[1].info.id.clone();
    let state = |variant| VisualizationState {
        edits: Some(vec![VisualizationEdit {
            variant: Some(variant),
            ..Default::default()
        }]),
    };
    for variant in [1, 2] {
        store
            .save_visualization(&sid, &aid, &state(variant))
            .unwrap();
        assert_eq!(
            store.visualization(&sid, &aid).unwrap(),
            Some(state(variant))
        );
    }
    assert_eq!(store.visualization(&sid, &other).unwrap(), None);
    store.session_delete_tree(&sid).unwrap();
    let count = store
        .read(|db| {
            Ok(
                db.query_row("SELECT count(*) FROM session_attachment_meta", [], |r| {
                    r.get::<_, i64>(0)
                })?,
            )
        })
        .unwrap();
    assert_eq!(count, 0);
}

#[test]
fn audio_metadata_survives_transcription_and_forks() {
    use rusqlite::params;
    use serde_json::{Value, json};
    use vis_store::{AttachmentStore, NewAttachment, NewSession, NewTurn};
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/audio".into(),
            ..Default::default()
        })
        .unwrap();
    let audio = NewAttachment {
        media_type: "audio/wav".into(),
        base64: Some("YWJj".into()),
        ..Default::default()
    };
    let tid = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            attachments: vec![audio.clone(), audio],
            ..Default::default()
        })
        .unwrap();
    let run = store.turn_states(&tid).unwrap()[0].state_id.clone();
    let aid = store.turn_attachments(&tid).unwrap()[0].info.id.clone();
    let audio = json!({"duration_ms":2250,"peaks":[0,100,16]});
    let silent = json!({"status":"silent"});
    let save = |key, value: &Value| {
        let put = "INSERT INTO session_attachment_meta(attachment_id,key,value) VALUES (?1,?2,?3)";
        store
            .write(|db| Ok(db.execute(put, params![aid, key, value.to_string()])?))
            .unwrap();
    };
    let saved = |id: &str, key: &str| {
        let get = "SELECT value FROM session_attachment_meta WHERE attachment_id=?1 AND key=?2";
        store
            .read(|db| one(db, get, params![id, key], |r| Cells::new(r).json::<Value>()))
            .unwrap()
            .flatten()
    };
    save("audio", &audio);
    save("transcription", &silent);
    let row = &store.turn_attachments(&tid).unwrap()[0].info;
    assert_eq!(row.duration_ms, Some(2250));
    assert_eq!(row.peaks, Some(vec![0.0, 100.0, 16.0]));
    assert_eq!(row.transcription_status, Some(TranscriptionStatus::Silent));
    assert_eq!(saved(&aid, "transcription"), Some(silent));
    store
        .save_transcription(&run, &aid, Some("words"), None)
        .unwrap();
    assert_eq!(saved(&aid, "transcription_status"), None);
    store
        .save_transcription(&run, &aid, Some(""), None)
        .unwrap();
    store.turn_finish(&tid, &Default::default()).unwrap();
    let rows = store.turn_attachments(&tid).unwrap();
    assert_eq!(
        rows[0].info.transcription_status,
        Some(TranscriptionStatus::Silent)
    );
    assert_eq!(
        rows[1].info.transcription_status,
        Some(TranscriptionStatus::Unavailable)
    );
    let state = VisualizationState::default();
    store.save_visualization(&sid, &aid, &state).unwrap();
    let fork = store
        .session_fork_with_state(&sid, &tid, "/fork")
        .unwrap()
        .unwrap();
    let copied = &store.session_attachments_meta(&fork).unwrap()[0]
        .attachment
        .info;
    assert_eq!(
        copied.transcription_status,
        Some(TranscriptionStatus::Silent)
    );
    assert_eq!(saved(&copied.id, "audio"), Some(audio));
    assert_eq!(store.visualization(&fork, &copied.id).unwrap(), None);
}

#[test]
fn a_durable_write_reaches_the_disk_and_later_writes_stay_fast() {
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    let mode = |db: &Connection| {
        let read = |name| db.pragma_query_value(None, name, |row| row.get::<_, i64>(0));
        Ok((read("synchronous")?, read("fullfsync")?))
    };
    assert_eq!(store.write_durable(mode).unwrap(), (2, 1));
    assert_eq!(store.write(mode).unwrap(), (1, 0));
    let failed = store.write_durable(|_| Err::<(), _>(Error::Invalid("stop")));
    assert!(failed.is_err());
    assert_eq!(store.write(mode).unwrap(), (1, 0));
}
