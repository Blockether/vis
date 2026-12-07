use super::*;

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
                29
            );
            assert_eq!(
                db.query_row("SELECT vis_text(NULL)", [], |r| r
                    .get::<_, Option<String>>(0))?,
                None
            );
            Ok(())
        })
        .unwrap();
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
        (30, "persistance/newer-schema"),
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
            serde_json::json!({"type":kind,"vis/user-error":true,"generation":29,"stored-generation":generation})
        );
        assert_eq!(fs::read(&path).unwrap(), before);
    }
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
    let ws = store
        .workspace_insert(&crate::NewWorkspace {
            repo_id: "example".into(),
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    assert!(
        SqliteStore::memory()
            .unwrap()
            .workspace_get(&ws.id)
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
    use crate::{NewSession, NewTurn, NewWorkspace};
    use rusqlite::StatementStatus;

    let store = SqliteStore::memory().unwrap();
    let session = |root: &str| {
        let workspace_id = store
            .workspace_insert(&NewWorkspace {
                repo_id: "repo".into(),
                root: root.into(),
                ..Default::default()
            })
            .unwrap()
            .id;
        store
            .session_create(&NewSession {
                workspace_id,
                channel: Some("api".into()),
                ..Default::default()
            })
            .unwrap()
    };
    let (busy, quiet) = (session("/busy"), session("/quiet"));
    for index in 0..300 {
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
            let mut stmt = db.prepare(&crate::sql::turn_meta())?;
            let mut rows = stmt.query([&quiet])?;
            while rows.next()?.is_some() {}
            drop(rows);
            Ok(stmt.get_status(StatementStatus::FullscanStep))
        })
        .unwrap();
    assert!(steps < 50, "{steps} scan steps for a session without turns");
}
