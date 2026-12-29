use super::*;
use vis_contract::{
    calls::StoredCall,
    folds::Intent,
    steps::{Step, StepRead, StepStatus},
};
use vis_store::{
    AttachmentStore as _, PackedJson, Reinspection, SessionStore as _, Store as _, TurnStore as _,
};

#[path = "persistence_faults.rs"]
mod persistence_faults;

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
    let mut row = vis_store::RuntimeCheckpoint {
        identity: key.clone(),
        turn: String::new(),
        generation: String::new(),
        codec: vis_store::CheckpointCodec {
            id: "toy-data".into(),
            version: 1,
        },
        bytes: 42,
        sha256: "a".repeat(64),
        artifact: String::new(),
        provenance: vis_store::CheckpointProvenance::LocalCapture,
    };
    let mut head = None;
    for generation in 0..2 {
        row.generation = generation.to_string();
        assert!(
            store
                .session_claim_checkpoint(&key, &row.generation)
                .unwrap()
                .is_some()
        );
        for capture in 0..10 {
            row.artifact = format!("{generation}-{capture}");
            assert!(
                store
                    .session_commit_checkpoint(head.as_deref(), &row)
                    .unwrap()
                    .is_some()
            );
            head = Some(row.artifact.clone());
        }
    }
    let confirm = |row: &vis_store::RuntimeCheckpoint| {
        store
            .session_commit_checkpoint(head.as_deref(), row)
            .unwrap()
    };
    assert_eq!(confirm(&row), Some(vec![]));
    let mut changed = row.clone();
    changed.bytes += 1;
    assert!(confirm(&changed).is_none());
    store.session_claim_checkpoint(&key, "replacement").unwrap();
    assert!(confirm(&row).is_none());
    let count = store
        .read(|db| {
            Ok(
                db.query_row("SELECT count(*) FROM runtime_checkpoint", [], |r| {
                    r.get::<_, u64>(0)
                })?,
            )
        })
        .unwrap();
    assert_eq!(count, 1);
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
        (30, "persistance/older-schema"),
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
fn upgrades_old_iteration_layout_without_rewriting_rows() {
    use vis_store::{IterationReadOptions, IterationStore as _, NewIteration};

    let temp = Temp::new();
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: session.clone(),
            user_request: Some("Question".into()),
            status: Some(vis_store::TurnStatus::Done),
            ..Default::default()
        })
        .unwrap();
    let id = store
        .iteration_append(&NewIteration {
            turn_id: turn.clone(),
            assistant_prose: Some("Saved prose".into()),
            forms: vec![StoredCall {
                src: Some("x".into()),
                ..StoredCall::default()
            }],
            ..Default::default()
        })
        .unwrap();
    store
        .write(|db| {
            for field in crate::sql::RETIRED_ITERATION_FIELDS {
                db.execute_batch(&format!(
                    "ALTER TABLE session_turn_iteration ADD COLUMN {field} TEXT;"
                ))?;
            }
            db.execute_batch(
                "DROP TABLE secret; -- the table of generation 38
                          UPDATE vis_schema SET generation=34 WHERE id=1;
                          UPDATE session_turn_iteration SET llm_assistant_raw='Old record';",
            )?;
            Ok(())
        })
        .unwrap();
    store.close();

    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(
        store
            .read(|db| Ok(db.query_row(GENERATION_READ, [], |r| r.get::<_, i64>(0))?))
            .unwrap(),
        GENERATION,
    );
    let steps = store
        .turn_iterations(&turn, IterationReadOptions::default())
        .unwrap();
    assert_eq!(steps[0].assistant_prose.as_deref(), Some("Saved prose"));
    store
        .session_fork_with_state(&session, &turn, "/fork", &mut |_, _| Ok(()))
        .unwrap();
    store.read(|db| {
        let original: String = db.query_row(
            "SELECT llm_assistant_raw FROM session_turn_iteration WHERE id=?1", [&id], |r| r.get(0),
        )?;
        assert_eq!(original, "Old record");
        let copied: (String, Option<String>) = db.query_row(
            "SELECT llm_assistant_prose,llm_assistant_raw FROM session_turn_iteration WHERE id<>?1", [&id],
            |r| Ok((r.get(0)?, r.get(1)?)),
        )?;
        assert_eq!(copied, ("Saved prose".into(), None));
        Ok(())
    }).unwrap();
}

#[test]
fn upgrade_preserves_local_and_explicit_ownership_and_history() {
    use vis_store::NavigationStore as _;
    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
    let root = temp.0.join("project");
    fs::create_dir(&root).unwrap();
    let root = root.canonicalize().unwrap();
    let path = root.to_str().unwrap();
    db.execute_batch(
        "INSERT INTO owner(id,name,created_at) VALUES('explicit','Existing',1);
         INSERT INTO project(id,owner_id,name,created_at) VALUES
             ('original','local','Original',1),('separate','explicit','Separate',2);
         INSERT INTO space(id,owner_id,name,color,created_at)
             VALUES('group','local','Original','blue',1);
         INSERT INTO space_member(space_id,session_id,added_at) VALUES('group','session',1);
         UPDATE session_soul SET owner_id='local',project_id='original'
             WHERE id='session';
         INSERT INTO session_soul(id,owner_id,project_id,created_at)
             VALUES('other','explicit','separate',2),('loose','explicit',NULL,3);",
    )
    .unwrap();
    db.execute("UPDATE project SET root=?1", [path]).unwrap();
    db.execute("UPDATE session_root SET root=?1", [path])
        .unwrap();
    let snapshot = |db: &Connection| -> Result<Vec<String>> {
        rows(
            db,
            "SELECT json_array(o.id,p.id,p.root,s.id,s.owner_id,g.id,g.owner_id,
                    r.root,st.id,st.parent_state_id,t.id)
             FROM owner o LEFT JOIN project p ON p.owner_id=o.id
             LEFT JOIN session_soul s ON s.project_id=p.id
             LEFT JOIN space_member m ON m.session_id=s.id
              LEFT JOIN space g ON g.id=m.space_id
             LEFT JOIN session_state st ON st.session_soul_id=s.id
             LEFT JOIN session_root r ON r.id=st.root_id
             LEFT JOIN session_turn_soul t ON t.session_state_id=st.id
             ORDER BY o.id,p.id,s.id,st.id,t.id",
            [],
            |r| r.get(0),
        )
    };
    let before = snapshot(&db).unwrap();
    assert_eq!(before.len(), 4);
    drop(db);
    for _ in 0..2 {
        let store = SqliteStore::open(&temp.0).unwrap();
        assert_eq!(store.read(snapshot).unwrap(), before);
        assert!(store.space_add_session("group", "other").is_err());
        assert!(
            store
                .session_set_project("session", Some("separate"))
                .is_err()
        );
        assert!(
            store
                .project_reorder_sessions("missing", &["loose".into()], true)
                .is_err()
        );
        store
            .project_reorder_sessions("original", &["other".into(), "loose".into()], true)
            .unwrap();
        assert_eq!(store.project_session_ids("original").unwrap(), ["session"]);
        assert_eq!(store.read(snapshot).unwrap(), before);
        assert_eq!(
            store.session_reinspections("session").unwrap()["photo"],
            Reinspection::new("a", 1)
        );
    }
}

#[test]
fn private_space_history_stays_with_its_original_space_after_restart() {
    use vis_store::{CouncilStore as _, NavigationStore as _, NewCouncilEntry};

    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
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

/// Undo generation 52 in a new store: a Space of a project, and one Space for each session.
const OLD_SPACES: &str = "PRAGMA foreign_keys=OFF;
         DROP TABLE space_member;
         DROP TABLE space;
         ALTER TABLE council_entry RENAME COLUMN space_id TO group_id;
         ALTER TABLE council_ping RENAME COLUMN space_id TO group_id;
         DROP INDEX idx_council_space;
         CREATE INDEX idx_council_group ON council_entry(group_id, id);
         CREATE TABLE session_group (
           id TEXT PRIMARY KEY NOT NULL,
           project_id TEXT NOT NULL REFERENCES project(id) ON DELETE CASCADE,
           name TEXT NOT NULL CHECK (trim(name) <> ''),
           color TEXT NOT NULL CHECK (trim(color) <> ''),
           position INTEGER NOT NULL DEFAULT 0,
           created_at INTEGER NOT NULL,
           archived_at INTEGER);
         CREATE INDEX idx_session_group_project ON session_group(project_id, position, created_at);
         CREATE UNIQUE INDEX idx_session_group_project_name ON session_group(project_id, name);
         ALTER TABLE session_soul ADD COLUMN group_id TEXT REFERENCES session_group(id) ON DELETE SET NULL;
         CREATE INDEX idx_session_soul_group ON session_soul(group_id, created_at DESC)
           WHERE group_id IS NOT NULL;
         CREATE TABLE group_setting (
           owner_id TEXT NOT NULL REFERENCES session_group(id) ON DELETE CASCADE,
           setting_id TEXT NOT NULL, value TEXT NOT NULL,
           PRIMARY KEY (owner_id, setting_id));";

/// Generation 55: `/goal clear` is the only way to end a goal early.
#[test]
fn upgrades_generation_54_cancelled_goals_to_cleared() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    let objective = r#"Send {"status":"cancelled"}"#;
    let goal = serde_json::json!({"id":"goal","objective":objective,"revision":4,"status":"cancelled",
        "iteration_budget":null,"iterations_used":1,"tokens_used":2,"time_used_ms":3,"version":1,
        "created_at":1,"updated_at":2,"history":[
            {"status":"paused","reason":"turn_cancelled","changed_at":1,"actor":"gateway"},
            {"status":"cancelled","reason":"cancel_command","changed_at":2,"actor":"user"}]});
    db.execute(
        "INSERT INTO session_soul(id,owner_id,created_at,claimed_at,goal) VALUES('one','local',1,1,?1)",
        [goal.to_string()],
    )
    .unwrap();
    db.execute_batch(
        "DROP TABLE session_past_goal; UPDATE vis_schema SET generation=54 WHERE id=1;",
    )
    .unwrap();
    drop(db);
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let mut goal = store.session_goal("one").unwrap().unwrap();
    let shown = serde_json::json!(goal);
    assert_eq!(shown["objective"], objective);
    assert_eq!(shown["status"], "cleared");
    assert_eq!(shown["history"][0]["reason"], "turn_cancelled");
    assert_eq!(shown["history"][1]["status"], "cleared");
    assert_eq!(shown["history"][1]["reason"], "clear_command");
    // The next goal moves this one to the history, once.
    let old = goal.clone();
    goal.objective = "Next".into();
    goal.revision = 5;
    for saved in [true, false] {
        let next = store.session_compare_goal("one", 4, &goal, Some(&old));
        assert_eq!(next.unwrap(), saved);
    }
    assert_eq!(
        serde_json::json!(store.session_goals("one").unwrap()),
        serde_json::json!([old, goal])
    );
    assert!(store.session_goals("none").unwrap().is_empty());
    store.close();
}

/// Generation 54: only the names change, from group to Space.
#[test]
fn upgrades_generation_53_groups_to_space_names() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    let ddl =
        "SELECT count(*) FROM sqlite_schema WHERE sql LIKE '%group_id%' OR name LIKE '%_group%'";
    let old_names = |db: &Connection| db.query_row(ddl, [], |r| r.get::<_, i64>(0)).unwrap();
    assert_eq!(old_names(&db), 0);
    db.execute_batch(
        "ALTER TABLE space RENAME TO session_group;
         ALTER TABLE space_member RENAME TO session_group_member;
         ALTER TABLE session_group_member RENAME COLUMN space_id TO group_id;
         ALTER TABLE council_entry RENAME COLUMN space_id TO group_id;
         ALTER TABLE council_ping RENAME COLUMN space_id TO group_id;
         DROP INDEX idx_space_owner;
         DROP INDEX idx_space_member_session;
         DROP INDEX idx_council_space;
         CREATE INDEX idx_session_group_owner ON session_group(owner_id, position, created_at);
         CREATE INDEX idx_session_group_member_session
           ON session_group_member(session_id, added_at, group_id);
         CREATE INDEX idx_council_group ON council_entry(group_id, id);
         INSERT INTO session_soul(id,owner_id,created_at,claimed_at) VALUES('one','local',1,1);
         INSERT INTO session_group(id,owner_id,name,color,position,created_at,archived_at) VALUES
           ('a','local','A','blue',0,1,NULL),('b','local','B','amber',1,2,3);
         INSERT INTO session_group_member VALUES('a','one',5),('b','one',6);
         INSERT INTO council_entry(id,group_id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
           VALUES(7,'a','one','x','Topic','Question',1,'k','f'),
           (8,'space:00000000000000000000000000000001','one','x','Shared','Question',1,'k2','f');
         INSERT INTO council_ping(recipient_sid,group_id,entry_id) VALUES('one','a',7);
         UPDATE vis_schema SET generation=53 WHERE id=1;",
    )
    .unwrap();
    drop(db);
    for _ in 0..2 {
        let mut store = SqliteStore::open(&temp.0).unwrap();
        let read = |sql: &'static str| {
            store
                .read(|db| crate::rows(db, sql, [], |r| r.get::<_, String>(0)))
                .unwrap()
        };
        assert_eq!(
            read("SELECT id||':'||color||':'||coalesce(archived_at,'') FROM space ORDER BY id"),
            ["a:blue:", "b:amber:3"]
        );
        assert_eq!(
            read("SELECT space_id||':'||session_id||':'||added_at FROM space_member ORDER BY 1"),
            ["a:one:5", "b:one:6"]
        );
        // A shared address keeps its value too.
        assert_eq!(
            read("SELECT space_id FROM council_entry ORDER BY id"),
            ["a", "space:00000000000000000000000000000001"]
        );
        assert_eq!(
            read("SELECT space_id||':'||entry_id FROM council_ping"),
            ["a:7"]
        );
        assert!(read("SELECT \"table\" FROM pragma_foreign_key_check").is_empty());
        store.close();
        let db = Connection::open(temp.0.join("store.db")).unwrap();
        assert_eq!(old_names(&db), 0);
        let generation: i64 = db.query_row(GENERATION_READ, [], |r| r.get(0)).unwrap();
        assert_eq!(generation, GENERATION);
    }
}

/// Generation 52: a Space belongs to its owner and a session can be in many Spaces.
#[test]
fn upgrades_generation_51_spaces_to_memberships() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(OLD_SPACES).unwrap();
    db.execute_batch(
        "INSERT INTO owner(id,name,created_at) VALUES('other','Other',1);
         INSERT INTO project(id,owner_id,name,created_at) VALUES
           ('p','local','P',1),('q','local','Q',2),('r','other','R',3);
         INSERT INTO session_group(id,project_id,name,color,position,created_at,archived_at) VALUES
           ('a','p','Same','blue',4,10,NULL),('b','q','Same','amber',0,11,12),('c','r','Same','blue',0,13,NULL);
         INSERT INTO session_soul(id,owner_id,project_id,project_position,group_id,created_at,claimed_at) VALUES
           ('one','local','p',0,'a',1,1),('two','local','p',1,'a',2,2),
           ('three','other','r',0,'c',3,3),('loose','local','p',2,NULL,4,4);
         INSERT INTO group_setting VALUES('a','theme','\"space\"'),('a','sound','true');
         INSERT INTO session_setting VALUES('one','theme','\"own\"');
         INSERT INTO council_entry(id,group_id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
           VALUES(7,'a','one','x','Topic','Question',1,'k','f');
         UPDATE vis_schema SET generation=51 WHERE id=1;",
    )
    .unwrap();
    drop(db);
    for _ in 0..2 {
        let store = SqliteStore::open(&temp.0).unwrap();
        let read = |sql: &'static str| {
            store
                .read(|db| crate::rows(db, sql, [], |r| r.get::<_, String>(0)))
                .unwrap()
        };
        assert_eq!(
            read(
                "SELECT json_array(id,owner_id,name,color,position,created_at,archived_at) FROM space ORDER BY id"
            ),
            [
                r#"["a","local","Same","blue",4,10,null]"#,
                r#"["b","local","Same","amber",0,11,12]"#,
                r#"["c","other","Same","blue",0,13,null]"#,
            ]
        );
        assert_eq!(
            read("SELECT space_id||':'||session_id FROM space_member ORDER BY 1"),
            ["a:one", "a:two", "c:three"]
        );
        // The own value of a session wins. The rest of the Space settings move to it.
        assert_eq!(
            read("SELECT owner_id||' '||setting_id||' '||value FROM session_setting ORDER BY 1"),
            [
                "one sound true",
                "one theme \"own\"",
                "two sound true",
                "two theme \"space\"",
            ]
        );
        assert_eq!(
            read("SELECT id||':'||project_id FROM session_soul ORDER BY 1"),
            ["loose:p", "one:p", "three:r", "two:p"]
        );
        assert_eq!(read("SELECT space_id FROM council_entry WHERE id=7"), ["a"]);
        assert!(
            read(
                "SELECT name FROM sqlite_schema WHERE name IN ('group_setting','session_group','old_space')"
            )
            .is_empty()
        );
        assert!(read("SELECT \"table\" FROM pragma_foreign_key_check").is_empty());
    }
}

/// Upgrades that only add, drop or rename columns. A column is `table.name`.
#[test]
fn upgrades_that_only_change_columns() {
    for (generation, undo, present, absent) in [
        (
            38,
            "ALTER TABLE session_agent ADD COLUMN allowed_models TEXT
               CHECK (allowed_models IS NULL OR json_valid(allowed_models));
             ALTER TABLE session_agent ADD COLUMN fallback_model TEXT
               CHECK (fallback_model IS NULL OR json_valid(fallback_model));",
            &[][..],
            &[
                "session_agent.allowed_models",
                "session_agent.fallback_model",
            ][..],
        ),
        (
            43,
            "ALTER TABLE session_soul DROP COLUMN llm_pref_at;
             ALTER TABLE session_turn_state DROP COLUMN llm_root_account;",
            &[
                "session_soul.llm_pref_at",
                "session_turn_state.llm_root_account",
            ],
            &[],
        ),
        (
            46,
            "ALTER TABLE session_team RENAME COLUMN busy_started_at TO busy_since;",
            &["session_team.busy_started_at"],
            &["session_team.busy_since"],
        ),
    ] {
        let temp = Temp::new();
        SqliteStore::open(&temp.0).unwrap().close();
        let conn = Connection::open(temp.0.join("store.db")).unwrap();
        conn.execute_batch(&format!(
            "{undo} UPDATE vis_schema SET generation={generation} WHERE id=1;"
        ))
        .unwrap();
        drop(conn);
        let store = SqliteStore::open(&temp.0).unwrap();
        store
            .read(|db| {
                let now: i64 =
                    db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
                        r.get(0)
                    })?;
                assert_eq!(now, GENERATION, "from {generation}");
                let names = crate::rows(
                    db,
                    "SELECT s.name || '.' || c.name
                     FROM sqlite_schema AS s, pragma_table_info(s.name) AS c
                     WHERE s.type='table'",
                    [],
                    |r| r.get::<_, String>(0),
                )?;
                for (list, expected) in [(present, true), (absent, false)] {
                    for column in list {
                        assert_eq!(
                            names.iter().any(|name| name == column),
                            expected,
                            "{column} after generation {generation}"
                        );
                    }
                }
                Ok(())
            })
            .unwrap();
    }
}

/// The homes of the messages in generation 56. The upgrade builds the turn table again, so
/// its old CHECK is not here.
const MESSAGES_56: &str = r#"
ALTER TABLE session_turn_soul ADD COLUMN user_request TEXT;
ALTER TABLE session_turn_soul ADD COLUMN display_request TEXT;
ALTER TABLE session_turn_soul ADD COLUMN council_entry_id INTEGER REFERENCES council_entry(id);
ALTER TABLE session_turn_iteration ADD COLUMN user_input TEXT;
DROP TRIGGER trg_transcript_request_fts_ai;
DROP TRIGGER trg_transcript_request_fts_bd;
DROP TRIGGER trg_transcript_request_fts_bu;
DROP TRIGGER trg_transcript_request_fts_au;
DROP TABLE transcript_request_fts;
DROP VIEW transcript_request_text;
DROP TABLE session_message;
CREATE TABLE session_turn_council_entry (
  session_turn_soul_id   TEXT NOT NULL
                         REFERENCES session_turn_soul(id) ON DELETE CASCADE
                         DEFERRABLE INITIALLY DEFERRED,
  position               INTEGER NOT NULL CHECK (position >= 2),
  council_entry_id       INTEGER NOT NULL REFERENCES council_entry(id),
  PRIMARY KEY (session_turn_soul_id, position)
);
CREATE VIEW transcript_request_text AS
SELECT ts.rowid AS rowid,
       CASE ts.request_kind
         WHEN 'council' THEN
           ce.content || COALESCE(char(10) || char(10) ||
             (SELECT group_concat(content, char(10) || char(10))
              FROM (SELECT later.content AS content
                    FROM session_turn_council_entry tce
                    JOIN council_entry later ON later.id = tce.council_entry_id
                    WHERE tce.session_turn_soul_id = ts.id
                    ORDER BY tce.position)), '')
         ELSE ts.user_request
       END AS user_request
FROM session_turn_soul ts
LEFT JOIN council_entry ce ON ce.id = ts.council_entry_id;

CREATE VIRTUAL TABLE transcript_request_fts USING fts5(
  user_request,
  content='transcript_request_text',
  content_rowid='rowid',
  tokenize='unicode61'
);

CREATE TRIGGER trg_transcript_request_fts_ai
AFTER INSERT ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(rowid, user_request)
  SELECT rowid, user_request FROM transcript_request_text WHERE rowid = new.rowid;
END;

-- The old text is read before the row goes, while its Council entry rows exist.
CREATE TRIGGER trg_transcript_request_fts_bd
BEFORE DELETE ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(transcript_request_fts, rowid, user_request)
  SELECT 'delete', rowid, user_request FROM transcript_request_text WHERE rowid = old.rowid;
END;

CREATE TRIGGER trg_transcript_request_fts_bu
BEFORE UPDATE ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(transcript_request_fts, rowid, user_request)
  SELECT 'delete', rowid, user_request FROM transcript_request_text WHERE rowid = old.rowid;
END;

CREATE TRIGGER trg_transcript_request_fts_au
AFTER UPDATE ON session_turn_soul
BEGIN
  INSERT INTO transcript_request_fts(rowid, user_request)
  SELECT rowid, user_request FROM transcript_request_text WHERE rowid = new.rowid;
END;
INSERT INTO transcript_request_fts(transcript_request_fts) VALUES('rebuild');
UPDATE vis_schema SET generation=56 WHERE id=1;
"#;

#[test]
fn upgrades_generation_56_messages_to_rows_with_authors() {
    let temp = Temp::new();
    drop(SqliteStore::open(&temp.0).unwrap());
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(MESSAGES_56).unwrap();
    db.execute_batch(
        r#"INSERT INTO session_soul(id,created_at) VALUES('s',0);
        INSERT INTO session_root(id,root,created_at) VALUES('r','/',0);
        INSERT INTO session_state(id,session_soul_id,root_id,version,created_at) VALUES('b','s','r',0,0);
        INSERT INTO council_entry(id,space_id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
          VALUES(7,'space','peer','run','Ask','askpeach',5,'k7','f'),(8,'space','gone','run','More','morefig',6,'k8','f');
        INSERT INTO session_turn_soul(id,session_state_id,position,user_request,display_request,created_at)
          VALUES('t1','b',1,'fullapple text','[paste]',3);
        BEGIN;
        INSERT INTO session_turn_council_entry(session_turn_soul_id,position,council_entry_id) VALUES('t2',2,8);
        INSERT INTO session_turn_soul(id,session_state_id,position,user_request,request_kind,council_entry_id,created_at)
          VALUES('t2','b',2,'askpeach','council',7,9);
        COMMIT;
        INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES('a1','t1',0,'done',3);
        INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,user_input)
          VALUES('i1','a1',1,'done','',4,'[{"queued_turn_id":"q1","request":"sentplum"},
            {"queued_turn_id":"q2","request":"b","display_request":"B","attachment_previews":[{"filename":"f"}]}]');"#,
    )
    .unwrap();
    drop(db);
    let mut saved = Vec::new();
    // The second open changes nothing.
    for _ in 0..2 {
        let mut store = SqliteStore::open(&temp.0).unwrap();
        for word in ["fullapple", "askpeach", "morefig", "sentplum"] {
            assert!(
                matches_fts(&store, "transcript_request_fts", word),
                "{word}"
            );
        }
        store
            .read(|db| {
                assert_eq!(generation(db), GENERATION);
                assert!(!db.column_exists(None, "session_turn_soul", "user_request")?);
                assert!(!db.table_exists(None, "session_turn_council_entry")?);
                assert!(db.query_row("PRAGMA foreign_keys", [], |r| r.get::<_, bool>(0))?);
                saved.push(crate::rows(
                    db,
                    "SELECT json_array(turn_id,position,iteration_id,author_kind,author_session_id,content,
                       display_content,council_entry_id,json(attachments),queued_turn_id,created_at)
                     FROM session_message ORDER BY turn_id,position",
                    [],
                    |r| r.get::<_, String>(0),
                )?);
                Ok(())
            })
            .unwrap();
        store.close();
    }
    assert_eq!(
        saved[0],
        [
            r#"["t1",1,null,"unknown",null,"fullapple text","[paste]",null,null,null,3]"#,
            r#"["t1",2,"i1","unknown",null,"sentplum",null,null,null,"q1",null]"#,
            r#"["t1",3,"i1","unknown",null,"b","B",null,[{"filename":"f"}],"q2",null]"#,
            r#"["t2",1,null,"agent","peer",null,null,7,null,null,5]"#,
            r#"["t2",2,null,"agent","gone",null,null,8,null,null,6]"#,
        ]
    );
    assert_eq!(saved[0], saved[1]);
}

/// The last release has these columns before `bytes`, so each dropped column copied all bytes.
const ATTACHMENTS_47: [&str; 5] = [
    "view_id",
    "live_invocation_id",
    "live_activity_id",
    "transcription",
    "transcription_segments",
];

/// A store of several GB must not wait, or need its size again on the disk, to lose a few old values.
#[test]
fn upgrades_large_steps_and_attachments_without_a_rewrite() {
    use vis_store::{IterationStore as _, NewIteration};
    const ROW: usize = 2 << 20;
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
            session_id: session.clone(),
            user_request: Some("Question".into()),
            status: Some(vis_store::TurnStatus::Done),
            ..Default::default()
        })
        .unwrap();
    let steps: Vec<_> = (0..4)
        .map(|_| {
            store
                .iteration_append(&NewIteration {
                    turn_id: turn.clone(),
                    ..Default::default()
                })
                .unwrap()
        })
        .collect();
    drop(store);
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(MESSAGES_56).unwrap();
    for column in ATTACHMENTS_47 {
        db.execute_batch(&format!(
            "ALTER TABLE session_attachment ADD COLUMN {column} TEXT"
        ))
        .unwrap();
    }
    db.execute(
        "UPDATE session_turn_iteration SET code=hex(zeroblob(?1))",
        [ROW / 2],
    )
    .unwrap();
    db.execute(
        "UPDATE session_turn_iteration SET code='',user_input='[{\"queued_turn_id\":\"q1\",\"request\":\"sentplum\"}]' WHERE id=?1",
        [&steps[0]],
    )
    .unwrap();
    for (position, bytes, words) in [(0, ROW, None), (1, ROW, None), (2, 1, Some("spoken"))] {
        db.execute(
            "INSERT INTO session_attachment(id,session_turn_soul_id,position,media_type,size_bytes,created_at,bytes,transcription)
             VALUES(?1,?2,?1,'audio/wav',?3,1,zeroblob(?3),?4)",
            rusqlite::params![position, turn, bytes, words],
        )
        .unwrap();
    }
    db.execute_batch(
        "UPDATE vis_schema SET generation=47 WHERE id=1; PRAGMA wal_checkpoint(TRUNCATE);",
    )
    .unwrap();
    drop(db);

    let store = SqliteStore::open(&temp.0).unwrap();
    let written = std::fs::metadata(temp.0.join("store.db-wal"))
        .unwrap()
        .len();
    assert!(written < ROW as u64, "the upgrade wrote {written} bytes");
    store
        .read(|db| {
            assert_eq!(generation(db), GENERATION);
            let left: i64 = db.query_row(
                "SELECT (SELECT count(user_input) FROM session_turn_iteration)
                      + (SELECT count(transcription) FROM session_attachment)",
                [],
                |r| r.get(0),
            )?;
            assert_eq!(left, 0, "a moved value has one home");
            Ok(())
        })
        .unwrap();
    assert!(matches_fts(&store, "transcript_request_fts", "sentplum"));
    let sent = |session: &str| {
        let turn = &store.session_turns(session).unwrap()[0].meta.id;
        let steps = store.turn_iterations(turn, Default::default()).unwrap();
        (
            steps[0].user_input.as_ref().unwrap()[0].request.clone(),
            store.turn_attachments(turn).unwrap()[2]
                .info
                .transcription
                .clone(),
        )
    };
    let expected = ("sentplum".to_owned(), Some("spoken".to_owned()));
    assert_eq!(sent(&session), expected);
    let fork = store
        .session_fork_with_state(&session, &turn, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    assert_eq!(sent(&fork), expected);
    let tree = store.snapshot_tree(&session, 8 * ROW).unwrap().unwrap();
    let (restored, _) = store
        .restore_snapshot(
            tree,
            &vis_store::RestoreSnapshot {
                root: "/restored".into(),
                space_id: None,
                key: None,
                sha256: "test".into(),
                is_atif: false,
            },
        )
        .unwrap();
    assert_eq!(sent(&restored), expected);
}

#[test]
fn upgrades_generation_31_with_display_request() {
    let temp = Temp::new();
    let conn = legacy_turn_store(&temp);
    conn.execute_batch(MESSAGES_56).unwrap();
    conn.execute_batch(
        "UPDATE session_turn_soul SET user_request='Old question' WHERE id='a';
         DROP TABLE secret; -- the table of generation 38
         DROP TABLE runtime_checkpoint;
         DROP TABLE runtime_checkpoint_writer;
         DROP TRIGGER trg_checkpoint_pruned_insert;
         DROP TRIGGER trg_checkpoint_pruned_update;
         ALTER TABLE session_turn_soul DROP COLUMN checkpoint_pruned;
         ALTER TABLE session_turn_soul DROP COLUMN display_request;
         UPDATE vis_schema SET generation=31 WHERE id=1;",
    )
    .unwrap();
    drop(conn);
    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(
        store.session_reinspections("session").unwrap()["photo"],
        Reinspection::new("a", 1)
    );
    store
        .read(|db| {
            assert_eq!(
                db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| r
                    .get::<_, i64>(0))?,
                GENERATION
            );
            let request = db.query_row(
                "SELECT content FROM session_message WHERE turn_id='a'",
                [],
                |r| r.get::<_, String>(0),
            )?;
            assert_eq!(request, "Old question");
            Ok(())
        })
        .unwrap();
}

#[test]
fn checkpoint_pruning_upgrade_does_not_read_existing_turns() {
    use rusqlite::functions::FunctionFlags;
    use std::sync::atomic::{AtomicUsize, Ordering};

    let db = configure(Connection::open_in_memory().unwrap()).unwrap();
    let reads = std::sync::Arc::new(AtomicUsize::new(0));
    let counter = reads.clone();
    db.create_scalar_function(
        "read_turn",
        1,
        FunctionFlags::SQLITE_DETERMINISTIC | FunctionFlags::SQLITE_INNOCUOUS,
        move |ctx| {
            counter.fetch_add(1, Ordering::Relaxed);
            ctx.get::<i64>(0).map(|id| id > 0)
        },
    )
    .unwrap();
    db.execute_batch(
        "CREATE TABLE session_turn_soul (id INTEGER CHECK (read_turn(id)));
         INSERT INTO session_turn_soul VALUES (1), (2);",
    )
    .unwrap();
    reads.store(0, Ordering::Relaxed);
    let ddl = schema().unwrap();
    let (_, migration) = ddl
        .split_once("-- Runtime checkpoint pruning (generation 34).")
        .unwrap();
    let (migration, _) = migration
        .split_once("-- JSON payload compaction (generation 36).")
        .unwrap();
    db.execute_batch(migration).unwrap();
    assert_eq!(reads.load(Ordering::Relaxed), 0);
    assert!(
        db.execute("INSERT INTO session_turn_soul VALUES (3, 2)", [])
            .is_err()
    );
    assert!(
        db.execute("UPDATE session_turn_soul SET checkpoint_pruned=2", [])
            .is_err()
    );
}

#[test]
fn upgrades_generation_33_without_inventing_pruned_history() {
    let temp = Temp::new();
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let id = store
        .turn_create(&vis_store::NewTurn {
            session_id: session,
            ..Default::default()
        })
        .unwrap();
    store.close();
    let conn = Connection::open(temp.0.join("store.db")).unwrap();
    conn.execute_batch(
        "DROP TABLE secret; -- the table of generation 38
         DROP TRIGGER trg_checkpoint_pruned_insert;
         DROP TRIGGER trg_checkpoint_pruned_update;
         ALTER TABLE session_turn_soul DROP COLUMN checkpoint_pruned;
         UPDATE vis_schema SET generation=33 WHERE id=1;",
    )
    .unwrap();
    drop(conn);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            assert!(!db.query_row(
                "SELECT checkpoint_pruned FROM session_turn_soul WHERE id=?1",
                [&id],
                |r| r.get::<_, bool>(0),
            )?);
            Ok(())
        })
        .unwrap();
}

#[test]
fn upgrades_generation_39_to_secrets_with_a_key_and_an_expiry() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let conn = Connection::open(temp.0.join("store.db")).unwrap();
    // Generations 38 and 39 kept secrets without a key id and without an expiry.
    conn.execute_batch(
        "DROP TABLE secret;
         CREATE TABLE secret(id INTEGER PRIMARY KEY, session_id TEXT, name TEXT NOT NULL,
           kind TEXT NOT NULL, source TEXT NOT NULL, sealed BLOB NOT NULL, hosts TEXT,
           created_at INTEGER NOT NULL, updated_at INTEGER NOT NULL);
         INSERT INTO secret(session_id,name,kind,source,sealed,created_at,updated_at)
           VALUES(NULL,'OLD','password','user',x'00',1,1);
         UPDATE vis_schema SET generation=39 WHERE id=1;",
    )
    .unwrap();
    drop(conn);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            let generation: i64 =
                db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
                    r.get(0)
                })?;
            assert_eq!(generation, GENERATION);
            let columns: i64 = db.query_row(
                "SELECT count(*) FROM pragma_table_info('secret') WHERE name IN ('key_id','expires_at')",
                [],
                |r| r.get(0),
            )?;
            assert_eq!(columns, 2);
            let rows: i64 = db.query_row("SELECT count(*) FROM secret", [], |r| r.get(0))?;
            assert_eq!(rows, 0, "rows without an expiry go");
            Ok(())
        })
        .unwrap();
}

#[test]
fn upgrades_generation_40_without_the_routing_policy_and_keeps_secrets() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let conn = Connection::open(temp.0.join("store.db")).unwrap();
    conn.execute_batch(
        "CREATE TABLE session_routing_policy (
           session_id TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
           locked INTEGER NOT NULL CHECK (locked IN (0, 1)));
         INSERT INTO secret(name,kind,source,key_id,sealed,created_at,updated_at,expires_at)
           VALUES('kept','token','user',1,x'00',1,1,9999999999999);
         UPDATE vis_schema SET generation=40 WHERE id=1;",
    )
    .unwrap();
    drop(conn);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            let generation: i64 =
                db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
                    r.get(0)
                })?;
            assert_eq!(generation, GENERATION);
            let left: i64 = db.query_row(
                "SELECT count(*) FROM sqlite_schema WHERE name='session_routing_policy'",
                [],
                |r| r.get(0),
            )?;
            assert_eq!(left, 0);
            let secrets: i64 =
                db.query_row("SELECT count(*) FROM secret WHERE name='kept'", [], |r| {
                    r.get(0)
                })?;
            assert_eq!(secrets, 1);
            Ok(())
        })
        .unwrap();
}

#[test]
fn upgrades_generation_49_with_the_turn_steps_and_no_rewrite() {
    use vis_store::{IterationStore as _, StepStore as _};
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    let sid = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: sid,
            ..Default::default()
        })
        .unwrap();
    store
        .iteration_append(&vis_store::NewIteration {
            turn_id: turn.clone(),
            forms: vec![StoredCall {
                src: Some("read()".into()),
                tool_call_id: Some("call".into()),
                ..StoredCall::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let calls = |store: &SqliteStore| store.turn_iterations(&turn, Default::default()).unwrap();
    let old = calls(&store);
    let ddl = |store: &SqliteStore| {
        store
            .read(|db| {
                rows(
                    db,
                    "SELECT sql FROM sqlite_schema WHERE tbl_name='session_turn_step' AND sql IS NOT NULL ORDER BY name",
                    [],
                    |r| r.get::<_, String>(0),
                )
            })
            .unwrap()
    };
    let fresh = ddl(&store);
    assert_eq!(fresh.len(), 2);
    store
        .write(|db| {
            Ok(db.execute_batch(
                "DROP TABLE session_turn_step; UPDATE vis_schema SET generation=49 WHERE id=1;",
            )?)
        })
        .unwrap();
    drop(store);

    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(ddl(&store), fresh);
    assert_eq!(calls(&store), old);
    // The old turn keeps its calls: a reader makes its steps from them.
    let ids = [turn.clone()];
    assert!(store.turns_steps(&ids, &StepRead::All).unwrap()[&turn].is_empty());
    // A resumed old turn stores its next step.
    let id = vis_contract::ids::StepId::at(&turn, 2);
    let step = Step::new(id, 2, 1, StepStatus::Running, Vec::new());
    assert!(
        store
            .step_put(
                &turn,
                None,
                &vis_store::PackedStep::new(&step.clone().into()).unwrap()
            )
            .unwrap()
    );
    let stored = &store.turns_steps(&ids, &StepRead::All).unwrap()[&turn][0];
    assert_eq!(stored.step.as_ref(), Some(&step));
}

/// The agent table of generations 47 to 50, with the step limit and the file grant.
const LIMITED_AGENTS: &str = "DROP TABLE session_agent;
CREATE TABLE session_agent (
  session_id       TEXT PRIMARY KEY NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  parent_id        TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  leader_id        TEXT NOT NULL REFERENCES session_soul(id) ON DELETE CASCADE,
  team_id          TEXT NOT NULL,
  task             TEXT NOT NULL CHECK (trim(task) <> ''),
  role             TEXT,
  title            TEXT CHECK (title IS NULL OR trim(title) <> ''),
  status           TEXT NOT NULL DEFAULT 'queued'
                   CHECK (status IN ('waiting', 'queued', 'running', 'completed', 'failed', 'cancelled',
                                     'budget_limited', 'blocked')),
  depth            INTEGER NOT NULL CHECK (depth BETWEEN 1 AND 2),
  iteration_budget INTEGER NOT NULL DEFAULT 64 CHECK (iteration_budget >= 1),
  iterations_used  INTEGER NOT NULL DEFAULT 0 CHECK (iterations_used >= 0),
  inherited_turns  INTEGER NOT NULL,
  files            TEXT CHECK (files IS NULL OR json_valid(files)),
  spawn_key        TEXT NOT NULL,
  spawn_fingerprint TEXT NOT NULL,
  checkpoint       TEXT NOT NULL,
  created_at       INTEGER NOT NULL,
  resumed_turns    INTEGER NOT NULL DEFAULT 0 CHECK (resumed_turns >= 0),
  resumed_at       INTEGER,
  result           TEXT,
  outcome          TEXT CHECK (outcome IS NULL OR outcome IN ('passed', 'failed')),
  finished_at      INTEGER,
  ordinal          INTEGER CHECK (ordinal IS NULL OR ordinal >= 1),
  after            TEXT CHECK (after IS NULL OR json_valid(after)),
  runs             TEXT CHECK (runs IS NULL OR json_valid(runs)),
  worked_ms        INTEGER NOT NULL DEFAULT 0 CHECK (worked_ms >= 0),
  turn_ids         TEXT CHECK (turn_ids IS NULL OR json_valid(turn_ids)),
  claimed_at       INTEGER,
  started_at       INTEGER,
  UNIQUE (parent_id, spawn_key),
  CHECK (session_id <> parent_id AND session_id <> leader_id)
);
CREATE INDEX idx_session_agent_team ON session_agent(team_id, created_at);
CREATE INDEX idx_session_agent_parent ON session_agent(parent_id, created_at);
CREATE INDEX idx_session_agent_leader_status ON session_agent(leader_id, status);
CREATE UNIQUE INDEX idx_session_agent_ordinal ON session_agent(parent_id, ordinal)
  WHERE ordinal IS NOT NULL;";

const LIMITED_ROWS: &str = r#"
INSERT INTO session_soul(id,created_at)
  VALUES('leader',0),('stopped',1),('bare',2),('busy',3),('ended',4),('nulls',5);
INSERT INTO session_agent VALUES
 ('stopped','leader','leader','team','check','research','Look','budget_limited',1,4,4,2,
  '{"write":["src/**"]}','k1','f1',x'0102',10,1,11,'Half done.','failed',30,1,NULL,NULL,20,
  '["team","later"]',29,12),
 ('bare','leader','leader','team','check',NULL,NULL,'budget_limited',1,4,4,0,
  NULL,'k2','f2','[]',10,0,NULL,NULL,NULL,30,2,NULL,NULL,20,NULL,29,12),
 ('busy','leader','leader','team','check','verify',NULL,'running',1,4,4,0,
  NULL,'k3','f3','[]',10,0,NULL,NULL,NULL,NULL,3,NULL,NULL,0,NULL,29,12),
 ('ended','leader','leader','team','check',NULL,NULL,'completed',2,64,9,0,
  '{"deny":["secret"]}','k4','f4','[]',10,2,15,'Done.','passed',40,4,'[1,2]',
  '[{"start":1,"end":2,"status":"failed"},{"start":3,"end":4,"status":"budget_limited","outcome":"failed"},{"start":5,"end":6,"status":"completed"}]',
  20,NULL,29,12),
 ('nulls','leader','leader','team','check',NULL,NULL,'waiting',1,64,0,0,
  NULL,'k5','f5','',10,0,NULL,NULL,NULL,NULL,NULL,NULL,NULL,0,NULL,NULL,NULL);
INSERT INTO council_entry(id,space_id,author_sid,activation_id,reply_required,title,content,created_at,idempotency_key,fingerprint) VALUES
 (1,'g','stopped','t',1,'a','Request for 20 more iterations: tests remain',1,'a','a'),
 (2,'g','stopped','t',1,'b','Request for file access: src/b.rs',2,'b','b'),
 (3,'g','ended','t',1,'c','Request for 5 more iterations: one more file',3,'c','c'),
 (4,'g','busy','t',1,'d','Which name do you want?',4,'d','d');
INSERT INTO council_entry(id,space_id,author_sid,activation_id,thread_id,reply_to,content,created_at,idempotency_key,fingerprint)
 VALUES(5,'g','leader','t',3,3,'Yes.',5,'e','e');
INSERT INTO council_ping VALUES
 ('leader','g',1,'pending',NULL,NULL,NULL),
 ('leader','g',2,'delivered',NULL,'turn',7),
 ('leader','g',3,'replied',5,'turn',7),
 ('leader','g',4,'pending',NULL,NULL,NULL);
"#;

/// A closed store of `generation` whose agents have limits.
fn limited_store(temp: &Temp, generation: i64) -> Connection {
    SqliteStore::open(&temp.0).unwrap().close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(LIMITED_AGENTS).unwrap();
    db.execute_batch(LIMITED_ROWS).unwrap();
    if generation < 50 {
        db.execute_batch("DROP TABLE session_turn_step;").unwrap();
    }
    db.execute("UPDATE vis_schema SET generation=?1", [generation])
        .unwrap();
    db
}

/// Every value of `table` with its column name, in the order of the rows.
fn dump(db: &Connection, table: &str) -> Vec<Vec<(String, rusqlite::types::Value)>> {
    let mut query = db
        .prepare(&format!("SELECT * FROM {table} ORDER BY rowid"))
        .unwrap();
    let names: Vec<String> = query.column_names().map(Into::into).collect();
    query
        .query_map([], |row| {
            names
                .iter()
                .enumerate()
                .map(|(index, name)| Ok((name.clone(), row.get(index)?)))
                .collect()
        })
        .unwrap()
        .collect::<rusqlite::Result<_>>()
        .unwrap()
}

fn generation(db: &Connection) -> i64 {
    db.query_row(GENERATION_READ, [], |r| r.get(0)).unwrap()
}

/// Generation 56: each agent has a title. An older one gets the first line of its task.
#[test]
fn upgrades_generation_55_with_a_title_for_each_agent() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    let nullable = schema()
        .unwrap()
        .split_once("-- BEGIN SESSION AGENT")
        .and_then(|(_, tail)| tail.split_once("-- END SESSION AGENT"))
        .unwrap()
        .0
        .replace(
            "TEXT NOT NULL CHECK (trim(title) <> '')",
            "TEXT CHECK (title IS NULL OR trim(title) <> '')",
        );
    db.execute_batch(&format!("DROP TABLE session_agent; {nullable}"))
        .unwrap();
    db.execute(
        "INSERT INTO session_soul(id,created_at) VALUES('leader',0)",
        [],
    )
    .unwrap();
    let long = "Ł".repeat(70);
    let cases = [
        ("Task", Some("Kept"), "Kept"),
        ("\r\n \tFirst line \r\nSecond", None, "First line"),
        (long.as_str(), None, &long[..120]),
    ];
    for (index, (task, title, _)) in cases.iter().enumerate() {
        let id = format!("child{index}");
        db.execute(
            "INSERT INTO session_soul(id,created_at) VALUES(?1,1)",
            [&id],
        )
        .unwrap();
        db.execute(
            "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,title,depth,
               inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at)
             VALUES(?1,'leader','leader','team',?2,?3,1,0,?1,'f','',1)",
            (&id, task, title),
        )
        .unwrap();
    }
    db.execute("UPDATE vis_schema SET generation=55", [])
        .unwrap();
    drop(db);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            let titles = crate::rows(
                db,
                "SELECT title FROM session_agent ORDER BY rowid",
                [],
                |r| r.get::<_, String>(0),
            )?;
            assert_eq!(titles, cases.map(|(_, _, title)| title));
            assert_eq!(generation(db), GENERATION);
            assert!(
                db.execute("UPDATE session_agent SET title=NULL", [])
                    .is_err()
            );
            Ok(())
        })
        .unwrap();
}

#[test]
fn upgrades_generations_49_and_50_without_agent_limits() {
    use rusqlite::types::Value::Text;
    use vis_store::{AgentClaim, AgentStore as _};
    for from in [49, 50] {
        let temp = Temp::new();
        let db = limited_store(&temp, from);
        let mut expected = dump(&db, "session_agent");
        let mut pings = dump(&db, "council_ping");
        let entries = dump(&db, "council_entry");
        drop(db);
        for row in &mut expected {
            row.retain(|(name, _)| name != "iteration_budget" && name != "files");
        }
        let mut set = |row: usize, column: &str, text: &str| {
            let cell = expected[row].iter_mut().find(|(name, _)| name == column);
            cell.unwrap().1 = Text(text.into());
        };
        for row in 1..5 {
            set(row, "title", "check");
        }
        set(0, "status", "failed");
        set(
            0,
            "result",
            "Half done. (Stopped at the former step limit.)",
        );
        set(1, "status", "failed");
        set(1, "result", "(Stopped at the former step limit.)");
        set(
            3,
            "runs",
            r#"[{"start":1,"end":2,"status":"failed"},{"start":3,"end":4,"status":"failed","outcome":"failed"},{"start":5,"end":6,"status":"completed"}]"#,
        );
        for row in &mut pings[..2] {
            let state = row.iter_mut().find(|(name, _)| name == "state");
            state.unwrap().1 = Text("interrupted".into());
        }

        let store = SqliteStore::open(&temp.0).unwrap();
        store
            .read(|db| {
                assert_eq!(generation(db), GENERATION, "from {from}");
                assert_eq!(dump(db, "session_agent"), expected);
                assert_eq!(dump(db, "council_ping"), pings);
                assert_eq!(dump(db, "council_entry"), entries);
                Ok(())
            })
            .unwrap();
        // An agent at its former limit continues, and a stopped one can start again.
        for (id, used) in [("busy", 5), ("stopped", 5)] {
            assert_eq!(
                store.agent_claim_iteration(id).unwrap(),
                AgentClaim::Granted
            );
            let agent = store.agent_info(id).unwrap().unwrap();
            assert_eq!(
                (agent.status, agent.iterations_used),
                (vis_contract::agents::AgentStatus::Running, used)
            );
        }
    }
}

#[test]
fn reopening_an_upgraded_store_changes_nothing() {
    let temp = Temp::new();
    drop(limited_store(&temp, 50));
    let read = || {
        let store = SqliteStore::open(&temp.0).unwrap();
        let facts = store
            .read(|db| {
                Ok((
                    generation(db),
                    dump(db, "session_agent"),
                    dump(db, "vis_schema"),
                ))
            })
            .unwrap();
        drop(store);
        facts
    };
    let first = read();
    assert_eq!(first.0, GENERATION);
    assert_eq!(read(), first);
    assert_eq!(read(), first);
}

#[test]
fn an_upgraded_store_has_the_schema_of_a_fresh_one() {
    let objects = |store: &SqliteStore| {
        store
            .read(|db| {
                rows(
                    db,
                    "SELECT type,name,tbl_name,sql FROM sqlite_schema ORDER BY 1,2",
                    [],
                    |r| {
                        Ok((
                            r.get::<_, String>(0)?,
                            r.get::<_, String>(1)?,
                            r.get::<_, String>(2)?,
                            r.get::<_, Option<String>>(3)?,
                        ))
                    },
                )
            })
            .unwrap()
    };
    let fresh = Temp::new();
    let fresh = objects(&SqliteStore::open(&fresh.0).unwrap());
    for from in [49, 50] {
        let temp = Temp::new();
        drop(limited_store(&temp, from));
        assert_eq!(
            objects(&SqliteStore::open(&temp.0).unwrap()),
            fresh,
            "from {from}"
        );
    }
}

/// Everything that the upgrade to generation 51 changes, before it ran.
fn limited_facts(db: &Connection) -> impl PartialEq + std::fmt::Debug + use<> {
    let leftover = db.table_exists(None, "old_session_agent").unwrap();
    let tables = ["session_agent", "council_ping", "council_entry"].map(|name| dump(db, name));
    let check: String = db
        .query_row("PRAGMA integrity_check", [], |r| r.get(0))
        .unwrap();
    let ddl = rows(
        db,
        "SELECT sql FROM sqlite_schema WHERE tbl_name='session_agent' ORDER BY name",
        [],
        |r| r.get::<_, Option<String>>(0),
    )
    .unwrap();
    (generation(db), leftover, tables, check, ddl)
}

#[test]
fn a_failed_agent_upgrade_keeps_the_old_store() {
    for from in [49, 50] {
        let temp = Temp::new();
        let db = limited_store(&temp, from);
        // The new table refuses the last row, after the copy of the rows before it.
        db.execute_batch(
            "PRAGMA ignore_check_constraints=1;
             UPDATE session_agent SET depth=9 WHERE session_id='nulls';
             PRAGMA ignore_check_constraints=0;",
        )
        .unwrap();
        let steps = |db: &Connection| db.table_exists(None, "session_turn_step").unwrap();
        let before = (limited_facts(&db), steps(&db));
        drop(db);
        assert!(SqliteStore::open(&temp.0).is_err());
        let db = Connection::open(temp.0.join("store.db")).unwrap();
        assert_eq!((limited_facts(&db), steps(&db)), before);
        // The cause is gone, so the same store upgrades.
        db.execute_batch("UPDATE session_agent SET depth=1 WHERE session_id='nulls';")
            .unwrap();
        drop(db);
        SqliteStore::open(&temp.0).unwrap();
    }
}

#[test]
fn a_crash_during_the_agent_upgrade_keeps_the_old_store() {
    let (temp, copy) = (Temp::new(), Temp::new());
    let db = limited_store(&temp, 50);
    let before = limited_facts(&db);
    // A small cache writes pages of the open transaction to the file before the end.
    db.execute_batch("PRAGMA cache_size=1; BEGIN IMMEDIATE;")
        .unwrap();
    upgrade(&db, 50).unwrap();
    assert_eq!(generation(&db), crate::sql::MESSAGES_FROM);
    // These files are what a killed process leaves. The other process makes its own `-shm`.
    let written = fs::copy(temp.0.join("store.db-wal"), copy.0.join("store.db-wal")).unwrap();
    assert!(written > 0);
    fs::copy(temp.0.join("store.db"), copy.0.join("store.db")).unwrap();
    db.execute_batch("ROLLBACK").unwrap();
    assert_eq!(limited_facts(&db), before);

    let left = Connection::open(copy.0.join("store.db")).unwrap();
    assert_eq!(limited_facts(&left), before);
    drop(left);
    let store = SqliteStore::open(&copy.0).unwrap();
    store
        .read(|db| {
            assert_eq!(generation(db), GENERATION);
            assert_eq!(dump(db, "session_agent").len(), 5);
            Ok(())
        })
        .unwrap();
}

#[test]
fn upgrades_generation_44_with_the_pinned_account() {
    let temp = Temp::new();
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let sid = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    store
        .session_set_model_pref(&sid, Some("openai-codex"), Some("gpt-5"), None)
        .unwrap();
    store.close();
    let conn = Connection::open(temp.0.join("store.db")).unwrap();
    conn.execute_batch(
        "ALTER TABLE session_soul DROP COLUMN llm_pref_account;
         UPDATE vis_schema SET generation=44 WHERE id=1;",
    )
    .unwrap();
    drop(conn);
    let store = SqliteStore::open(&temp.0).unwrap();
    let generation: i64 = store
        .read(|db| {
            Ok(
                db.query_row("SELECT generation FROM vis_schema WHERE id=1", [], |r| {
                    r.get(0)
                })?,
            )
        })
        .unwrap();
    assert_eq!(generation, GENERATION);
    let pref = store
        .session_get(&sid)
        .unwrap()
        .unwrap()
        .model_pref
        .unwrap();
    assert_eq!((pref.model.as_str(), pref.account), ("gpt-5", None));
    let account = "9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d";
    store
        .session_set_model_pref(&sid, Some("openai-codex"), Some("gpt-5"), Some(account))
        .unwrap();
    let pref = store
        .session_get(&sid)
        .unwrap()
        .unwrap()
        .model_pref
        .unwrap();
    assert_eq!(pref.account.as_deref(), Some(account));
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
fn fold_diagnostics_survive_newer_requests_and_legacy_sweeps() {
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
    db.maintain_request_data().unwrap();
    let steps = db.turn_iterations(&turn, Default::default()).unwrap();
    for step in &steps[..2] {
        assert_eq!(step.request_health.as_ref(), Some(&folded));
    }
}

#[test]
fn legacy_health_sweep_is_bounded_and_resumes_after_reopen() {
    use vis_store::{IterationStore as _, NewIteration, Tokens};

    let temp = Temp::new();
    let db = SqliteStore::open(&temp.0).unwrap();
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
    for _ in 0..40 {
        db.iteration_append(&NewIteration {
            turn_id: turn.clone(),
            tokens: Some(Tokens {
                input: Some(12),
                ..Default::default()
            }),
            ..Default::default()
        })
        .unwrap();
    }
    let old = r#"{"model_input_limit":100,"cache-warms":[{"cost-usd":0.01}]}"#;
    db.write(|sql| {
        sql.execute("UPDATE session_turn_iteration SET request_health=?1", [old])?;
        Ok(())
    })
    .unwrap();
    let full = |db: &SqliteStore| {
        db.read(|sql| {
            Ok(sql.query_row(
                "SELECT count(*) FROM session_turn_iteration WHERE request_health=?1",
                [old],
                |r| r.get::<_, i64>(0),
            )?)
        })
        .unwrap()
    };
    assert_eq!(full(&db), 40);
    assert!(db.maintain_request_data().unwrap());
    assert_eq!(full(&db), 8);
    drop(db);
    let db = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(full(&db), 8, "opening the store must not sweep it");
    assert!(db.maintain_request_data().unwrap());
    assert_eq!(full(&db), 1, "resume at the saved rowid");
    assert!(!db.maintain_request_data().unwrap());
    let steps = db.turn_iterations(&turn, Default::default()).unwrap();
    assert_eq!(
        steps[0].request_health,
        serde_json::from_str(r#"{"cache-warms":[{"cost-usd":0.01}]}"#).unwrap()
    );
    assert_eq!(
        steps.last().unwrap().request_health,
        Some(serde_json::from_str(old).unwrap())
    );
}

#[test]
fn idle_maintenance_defers_while_another_writer_is_active() {
    let temp = Temp::new();
    let db = SqliteStore::open(&temp.0).unwrap();
    let mut other = Connection::open(db.path().unwrap()).unwrap();
    let lock = other
        .transaction_with_behavior(TransactionBehavior::Immediate)
        .unwrap();
    assert!(db.maintain_request_data().unwrap());
    drop(lock);
    assert!(!db.maintain_request_data().unwrap());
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
        .session_fork_with_state(&sid, &turn, "/fork", &mut |_, _| Ok(()))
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
fn legacy_json_compaction_is_bounded_and_resumes_after_reopen() {
    use vis_store::{
        AggregateFilter, AggregateKey, AggregateKind, AggregateStore, IterationStore, NewAggregate,
        NewIteration, NewSession, NewTurn, TurnStatus,
    };
    let temp = Temp::new();
    let store = SqliteStore::open(&temp.0).unwrap();
    let sid = store
        .session_create(&NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("Old question".into()),
            status: Some(TurnStatus::Done),
            ..Default::default()
        })
        .unwrap();
    let current = store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            ..Default::default()
        })
        .unwrap();
    let form = serde_json::json!({"stdout":"a repeated tool message ".repeat(256)});
    for _ in 0..70 {
        store
            .iteration_append(&NewIteration {
                turn_id: turn.clone(),
                code: "read()".into(),
                ..Default::default()
            })
            .unwrap();
    }
    store
        .extension_aggregate_put(&NewAggregate {
            kind: AggregateKind::ParkedStep,
            key: AggregateKey::Text("1".into()),
            index: None,
            content: None,
            session: None,
            turn_state: None,
        })
        .unwrap();
    let old_text = format!("[ {{ \"stdout\": {} }} ]", form["stdout"]);
    store.write(|db| {
        db.execute("UPDATE session_turn_iteration SET tool_calls=?1",[&old_text])?;
        db.execute("UPDATE extension_aggregate SET content=?1",[&form.to_string()])?;
        db.execute_batch("DROP TABLE secret; -- the table of generation 38
        DROP TRIGGER trg_session_turn_replay_revision_update; DROP TABLE vis_json_payload_progress; UPDATE vis_schema SET generation=35 WHERE id=1;")?;
        Ok(())
    }).unwrap();
    drop(store);
    let read = |store: &SqliteStore| {
        store
            .read(|db| {
                let steps =
                    crate::iterations::replay_iterations_on(db, std::slice::from_ref(&turn))?;
                Ok(serde_json::to_vec(
                    &steps[&turn]
                        .iter()
                        .map(|s| (&s.forms, s.position, &s.assistant_prose))
                        .collect::<Vec<_>>(),
                )?)
            })
            .unwrap()
    };
    let blobs = |store: &SqliteStore| {
        store
            .read(|db| {
                Ok(db.query_row(
                    "SELECT count(*) FROM session_turn_iteration WHERE typeof(tool_calls)='blob'",
                    [],
                    |r| r.get::<_, usize>(0),
                )?)
            })
            .unwrap()
    };
    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(blobs(&store), 0, "opening a store doesn't pack any forms");
    let before = read(&store);
    let tip = store
        .model_history_slice(&sid, &current, None)
        .unwrap()
        .cursor
        .unwrap();
    let metadata = store.iterations_meta(std::slice::from_ref(&turn)).unwrap();
    assert!(store.maintain_json_payloads().unwrap());
    let more = store
        .model_history_slice(&sid, &current, Some(&tip))
        .unwrap();
    assert!(
        more.appended,
        "packing bytes must not invalidate provider history"
    );
    assert_eq!(
        store.iterations_meta(std::slice::from_ref(&turn)).unwrap(),
        metadata
    );
    let first = blobs(&store);
    assert!((1..=32).contains(&first));
    drop(store);
    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(blobs(&store), first);
    let mut done = false;
    for _ in 0..72 {
        if !store.maintain_json_payloads().unwrap() {
            done = true;
            break;
        }
    }
    assert!(done);
    assert_eq!(blobs(&store), 70);
    assert_eq!(read(&store), before);
    let after = store
        .extension_aggregate_get(&AggregateFilter::of(AggregateKind::ParkedStep))
        .unwrap()
        .unwrap();
    assert_eq!(after.content, Some(form.to_string()));
    store
        .read(|db| {
            let frame: Vec<u8> = db.query_row(
                "SELECT tool_calls FROM session_turn_iteration LIMIT 1",
                [],
                |r| r.get(0),
            )?;
            assert_eq!(
                crate::packed_json::unpack(&frame).unwrap(),
                old_text.as_bytes()
            );
            assert_eq!(
                db.query_row("SELECT typeof(content) FROM extension_aggregate", [], |r| r
                    .get::<_, String>(0))?,
                "blob"
            );
            Ok(())
        })
        .unwrap();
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

#[test]
fn legacy_fts_stays_searchable_during_resumable_backfill() {
    let temp = Temp::new();
    let file = temp.0.join("store.db");
    let old = schema()
        .unwrap()
        .replace("tokenize='unicode61'", "tokenize='unicode61', prefix='2 3'");
    let db = configure(Connection::open(&file).unwrap()).unwrap();
    db.execute_batch(&old).unwrap();
    db.execute_batch(
        "CREATE INDEX idx_session_turn_iteration_session_turn_state
                      ON session_turn_iteration(session_turn_state_id, position);",
    )
    .unwrap();
    db.execute(GENERATION_WRITE, (GENERATION, now_ms()))
        .unwrap();
    drop(db);
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&vis_store::NewTurn {
            session_id: session,
            user_request: Some("migrationapple".into()),
            ..Default::default()
        })
        .unwrap();
    let reply = |s: &str| vis_store::NewIteration {
        turn_id: turn.clone(),
        assistant_prose: Some(s.into()),
        ..Default::default()
    };
    use vis_store::IterationStore as _;
    let id = store.iteration_append(&reply("migrationpear")).unwrap();
    assert!(matches_fts(
        &store,
        "transcript_request_fts",
        "migrationapple"
    ));
    assert!(matches_fts(&store, "transcript_reply_fts", "migrationpear"));
    store
        .read(|db| {
            assert_eq!(
                db.query_row(
                    "SELECT count(*) FROM sqlite_schema WHERE name LIKE '%_rebuild'",
                    [],
                    |r| r.get::<_, i64>(0)
                )?,
                0,
                "opening must not rebuild"
            );
            Ok(())
        })
        .unwrap();
    for _ in 0..2 {
        assert!(store.maintain_storage(false).unwrap());
    }
    store
        .write(|db| {
            db.execute(
                "UPDATE session_message SET content='migrationkiwi' WHERE turn_id=?1",
                [&turn],
            )?;
            Ok(())
        })
        .unwrap();
    for _ in 0..3 {
        assert!(store.maintain_storage(false).unwrap());
    }
    assert!(matches_fts(
        &store,
        "transcript_request_fts",
        "migrationkiwi"
    ));
    store.close();
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .write(|db| {
            db.execute(
                "UPDATE session_turn_iteration SET llm_assistant_prose='migrationplum' WHERE id=?1",
                [&id],
            )?;
            Ok(())
        })
        .unwrap();
    store.iteration_append(&reply("migrationorange")).unwrap();
    for _ in 0..30 {
        if !store.maintain_storage(false).unwrap() {
            break;
        }
    }
    assert!(!matches_fts(
        &store,
        "transcript_request_fts",
        "migrationapple"
    ));
    assert!(matches_fts(
        &store,
        "transcript_request_fts",
        "migrationkiwi"
    ));
    assert!(!matches_fts(
        &store,
        "transcript_reply_fts",
        "migrationpear"
    ));
    assert!(matches_fts(&store, "transcript_reply_fts", "migrationplum"));
    assert!(matches_fts(
        &store,
        "transcript_reply_fts",
        "migrationorange"
    ));
    store
        .read(|db| {
            assert_eq!(
                db.query_row(
                    "SELECT count(*) FROM sqlite_schema WHERE name IN
                    ('transcript_request_fts', 'transcript_reply_fts') AND sql LIKE '%prefix%'",
                    [],
                    |r| r.get::<_, i64>(0)
                )?,
                0
            );
            Ok(())
        })
        .unwrap();
}

fn matches_fts(store: &SqliteStore, table: &str, term: &str) -> bool {
    store
        .read(|db| {
            Ok(db.query_row(
                &format!("SELECT count(*) FROM {table} WHERE {table} MATCH ?1"),
                [term],
                |r| r.get::<_, i64>(0),
            )? != 0)
        })
        .unwrap()
}

fn assert_no_release_columns(store: &SqliteStore) {
    let pins = store
        .read(|db| {
            Ok(db.query_row(
                "SELECT count(*) FROM sqlite_schema AS s, pragma_table_info(s.name) AS c
         WHERE s.name IN ('session_soul','runtime_checkpoint')
           AND c.name IN ('runtime_artifact_digest','pin','source_pin')",
                [],
                |row| row.get::<_, i64>(0),
            )?)
        })
        .unwrap();
    assert_eq!(pins, 0);
}

#[test]
fn upgrade_keeps_checkpoint_data_when_the_saved_release_is_gone() {
    let temp = Temp::new();
    let mut store = SqliteStore::open(&temp.0).unwrap();
    let session = store
        .session_create(&vis_store::NewSession {
            root: "/work".into(),
            runtime_id: Some("toy".into()),
            ..Default::default()
        })
        .unwrap();
    store.close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(
        "ALTER TABLE session_soul ADD COLUMN runtime_artifact_digest TEXT;
        UPDATE session_soul SET runtime_artifact_digest='missing/digest';
        ALTER TABLE runtime_checkpoint ADD COLUMN pin TEXT NOT NULL DEFAULT 'missing/digest';
        ALTER TABLE runtime_checkpoint ADD COLUMN source_pin TEXT CHECK(source_pin <> pin);
        INSERT INTO runtime_checkpoint(owner_id,session_id,turn_id,generation,runtime_id,codec_id,
          codec_version,bytes,sha256,artifact,provenance)
          SELECT owner_id,id,'','previous',runtime_id,'toy-data',1,42,lower(hex(zeroblob(32))),
                 'saved','local-capture' FROM session_soul;
        UPDATE vis_schema SET generation=36 WHERE id=1;",
    )
    .unwrap();
    drop(db);
    let store = SqliteStore::open(&temp.0).unwrap();
    let key = vis_store::CheckpointIdentity {
        owner: "local".into(),
        runtime: "toy".into(),
        session,
    };
    let head = store
        .session_claim_checkpoint(&key, "new")
        .unwrap()
        .unwrap()
        .current
        .unwrap();
    assert_eq!(head.artifact, "saved");
    assert_eq!(head.identity, key);
    assert_eq!(head.codec.id, "toy-data");
    assert_no_release_columns(&store);
}

fn empty_legacy_store(temp: &Temp) -> Connection {
    SqliteStore::open(&temp.0).unwrap().close();
    let db = Connection::open(temp.0.join("store.db")).unwrap();
    db.execute_batch(
        "DROP TRIGGER trg_turn_fact_ai;
         DROP TRIGGER trg_turn_fact_au;
         DROP TABLE session_fold_event;
         DROP INDEX idx_turn_fact_fold_revision;
         DROP INDEX idx_turn_fact_pressure_measurement;
         DROP INDEX idx_turn_fact_pressure_stale;
         DROP INDEX idx_turn_fact_image_reinspections;
         ALTER TABLE session_turn_state DROP COLUMN fact_branch;
         ALTER TABLE session_turn_state DROP COLUMN fact_position;
         ALTER TABLE session_turn_state DROP COLUMN fold_revision;
         ALTER TABLE session_turn_state DROP COLUMN pressure_measurement;
         ALTER TABLE session_turn_state DROP COLUMN pressure_stale;
         ALTER TABLE session_turn_state DROP COLUMN image_reinspections;
         ALTER TABLE session_turn_state DROP COLUMN llm_root_account;
         ALTER TABLE session_soul DROP COLUMN llm_pref_at;
         ALTER TABLE session_turn_state ADD COLUMN ctx TEXT;
         UPDATE vis_schema SET generation=41 WHERE id=1;",
    )
    .unwrap();
    db
}

#[test]
fn empty_turn_table_upgrades_to_the_fresh_schema() {
    let temp = Temp::new();
    let columns = |store: &SqliteStore| {
        store
            .read(|db| {
                rows(
                    db,
                    "SELECT name FROM pragma_table_info('session_turn_state') ORDER BY cid",
                    [],
                    |r| r.get::<_, String>(0),
                )
            })
            .unwrap()
    };
    let fresh = columns(&SqliteStore::memory().unwrap());
    assert!(
        !fresh
            .iter()
            .any(|name| matches!(name.as_str(), "ctx" | "fold_intents"))
    );
    drop(empty_legacy_store(&temp));
    assert_eq!(columns(&SqliteStore::open(&temp.0).unwrap()), fresh);
}

fn legacy_turn_store(temp: &Temp) -> Connection {
    let db = empty_legacy_store(temp);
    db.execute_batch(
        "INSERT INTO session_soul(id,created_at) VALUES('session',0);
         INSERT INTO session_root(id,root,created_at) VALUES('work','/',0),('l','/',1),('r','/',2);
         INSERT INTO session_state(id,session_soul_id,root_id,version,parent_state_id,created_at)
         VALUES('base','session','work',0,NULL,0),('left','session','l',1,'base',1),
               ('right','session','r',2,'base',2);
         INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
         VALUES('a','base',1,0),('b','left',1,1),('c','right',1,2);
         INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,ctx)
         VALUES('parent','a',0,'done',0,NULL),
               ('sibling','b',0,'done',1,'{\"session_summaries\":[],\"session_summaries_revision\":9}'),
               ('child','c',0,'done',2,'{\"pressure_stale\":false,\"session_env\":{}}');
         INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at)
         VALUES('parent-step','parent',1,'done','',0);
         UPDATE session_turn_state SET ctx='{\"image_reinspections\":{\"photo\":{\"turn_id\":\"a\",\"iteration\":1}}}'
         WHERE id='parent';
         UPDATE session_turn_state SET duration_ms=123,content_json='[1]' WHERE id='parent';",
    )
    .unwrap();
    db
}

fn fold_snapshot_store(temp: &Temp) -> Connection {
    let db = legacy_turn_store(temp);
    migrate_turn_facts(&db).unwrap();
    db.execute_batch(
        r#"UPDATE vis_schema SET generation=42;
           CREATE INDEX idx_turn_fact_fold_intents
             ON session_turn_state(fact_branch,fact_position,version)
             WHERE fact_branch IS NOT NULL AND fold_intents IS NOT NULL;
           UPDATE session_turn_state SET fold_intents='[{"issued_turn":1,"gist":"a","scopes":[]}]',fold_revision=1
           WHERE id='parent';
           UPDATE session_turn_state SET fold_intents='[{"issued_turn":1,"gist":"a","scopes":[]}]',fold_revision=2
           WHERE id='child';
           INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,
                                          fact_branch,fact_position,fold_revision,fold_intents)
           VALUES('retry','c',1,'done',3,'right',1,3,'[{"issued_turn":1,"gist":"a","scopes":[]},{"issued_turn":1,"gist":"b","scopes":[]}]');"#,
    )
    .unwrap();
    db
}

#[test]
fn fold_events_reject_updates_and_cascade_on_state_delete() -> Result<()> {
    let temp = Temp::new();
    drop(fold_snapshot_store(&temp));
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
fn a_fold_diff_keeps_the_longest_prefix_in_order() {
    let (removed, added) = fold_diff(&[1, 2, 1, 3], &[2, 3, 1]);
    assert_eq!(removed, [0, 2]);
    assert_eq!(added, [&1]);
}

#[test]
fn fold_upgrade_diffs_each_retry_against_its_own_chain() {
    let temp = Temp::new();
    let db = fold_snapshot_store(&temp);
    let extra = intent(&"long ".repeat(100_000));
    let intents = [intent("a"), extra.clone()];
    let packed = PackedJson::frame(serde_json::json!(intents).to_string().as_bytes());
    assert!(packed.is_some());
    db.execute(
        "UPDATE session_turn_state SET fold_intents=?1 WHERE id='retry'",
        [packed],
    )
    .unwrap();
    drop(db);
    let store = SqliteStore::open(&temp.0).unwrap();
    let folds = store.session_folds("session").unwrap();
    assert_eq!(folds.intents, intents.map(Some));
    assert_eq!(folds.revision, 3);
    store
        .read(|db| {
            assert!(db.prepare("SELECT fold_intents FROM session_turn_state").is_err());
            let events = rows(
                db,
                "SELECT state_id,removed,added,result_count FROM session_fold_event ORDER BY state_id",
                [],
                |r| Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?, r.get::<_, String>(2)?, r.get::<_, usize>(3)?)),
            )?;
            assert_eq!(events.len(), 3);
            assert_eq!(events[0].3, 1);
            assert_eq!(events[0].0, "parent");
            assert_eq!(events[1], ("retry".into(), "[]".into(), serde_json::json!([extra]).to_string(), 2));
            assert_eq!(events[2], ("sibling".into(), "[0]".into(), "[]".into(), 0));
            Ok(())
        })
        .unwrap();
}

#[test]
fn legacy_snapshot_without_revision_keeps_the_inherited_revision() {
    let temp = Temp::new();
    let db = fold_snapshot_store(&temp);
    db.execute_batch("UPDATE session_turn_state SET fold_revision=NULL WHERE id='retry';")
        .unwrap();
    drop(db);
    let folds = SqliteStore::open(&temp.0)
        .unwrap()
        .session_folds("session")
        .unwrap();
    assert_eq!(folds.revision, 2);
    assert_eq!(folds.intents, [Some(intent("a")), Some(intent("b"))]);
}

#[test]
fn invalid_fold_snapshot_rolls_back_events_and_schema() {
    for invalid in ["'{}'", "'['", "x'00'"] {
        let temp = Temp::new();
        let db = fold_snapshot_store(&temp);
        db.execute_batch(&format!(
            "UPDATE session_turn_state SET fold_intents={invalid} WHERE id='retry';"
        ))
        .unwrap();
        drop(db);
        assert!(SqliteStore::open(&temp.0).is_err());
        let db = Connection::open(temp.0.join("store.db")).unwrap();
        assert_eq!(
            db.query_row(GENERATION_READ, [], |r| r.get::<_, i64>(0))
                .unwrap(),
            42
        );
        assert!(db.prepare("SELECT id FROM session_fold_event").is_err());
        assert!(
            db.prepare(
                "SELECT fold_intents FROM session_turn_state INDEXED BY
            idx_turn_fact_fold_intents WHERE fact_branch IS NOT NULL AND fold_intents IS NOT NULL"
            )
            .unwrap()
            .exists([])
            .unwrap()
        );
    }
}

#[test]
fn upgraded_measurements_follow_branches_retries_and_exclusions() {
    use vis_store::UsageStore as _;

    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
    db.execute_batch(
        "UPDATE session_turn_state SET status='running' WHERE id='parent';
         UPDATE session_turn_iteration SET input_tokens=11 WHERE id='parent-step';
         INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at,input_tokens)
         VALUES('other','sibling',1,'done','',7,99),('old','child',1,'done','',2,22),
               ('zero','child',2,'done','',3,0);
         INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at)
         VALUES('retry','c',1,'running',4);
         DROP VIEW session_turn_contribution_source;
         CREATE VIEW session_turn_contribution_source AS SELECT turn_id FROM session_turn_contribution;
         CREATE TRIGGER trg_session_turn_contribution_refresh
         INSTEAD OF INSERT ON session_turn_contribution_source BEGIN SELECT 1; END;
         DROP INDEX idx_iteration_measured;
         DROP INDEX idx_turn_measured;
         ALTER TABLE session_turn_contribution DROP COLUMN measured_branch;",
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
fn upgraded_sparse_facts_follow_turn_position_and_skip_empty_runs() {
    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
    db.execute_batch(
        r#"INSERT INTO session_turn_soul(id,session_state_id,position,created_at)
           VALUES('d','right',2,3),('e','right',3,4);
           INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,ctx)
           VALUES('second','d',0,'done',3,'{"session_summaries":[],"session_summaries_revision":2}'),
                 ('empty','e',0,'running',4,NULL),
                 ('retry','c',1,'done',2,'{"session_summaries":[],"session_summaries_revision":1}');"#,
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
    assert_eq!(folds.intents, [Some(intent("new"))]);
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
fn a_legacy_projection_alone_leaves_no_fact_keys() {
    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
    db.execute_batch(
        r#"UPDATE session_turn_state SET ctx='{"projected_input_tokens":500,
           "session_utilization":{"projected_input_tokens":500}}' WHERE id='child';"#,
    )
    .unwrap();
    drop(db);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            assert!(db.prepare(
                "SELECT 1 FROM session_turn_state WHERE id='child' AND fact_branch IS NULL
                 AND fact_position IS NULL AND pressure_measurement IS NULL AND pressure_stale IS NULL"
            )?.exists([])?);
            Ok(())
        })
        .unwrap();
}

#[test]
fn upgrade_keeps_turn_facts_on_their_branches_across_reopen() {
    use serde_json::json;

    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
    let intents = [intent(&"long summary ".repeat(100_000))];
    let measurement = json!({
        "latest_measured_input_tokens":42000, "model_input_limit":50000, "auto_compress_above":45000
    });
    let mut utilization = measurement.clone();
    utilization["projected_input_tokens"] = json!(777);
    utilization["hint"] = json!("Fold t1 now");
    utilization["policy"] = json!({"fold":"t1"});
    let packed = json!({
        "session_summaries":intents, "session_summaries_revision":3,
        "session_utilization":utilization, "pressure_stale":true, "projected_input_tokens":777,
        "image_reinspections":{"photo":{"turn_id":"a","iteration":1}}, "session_public":{"discard":true}
    });
    let packed = PackedJson::frame(packed.to_string().as_bytes());
    assert!(packed.is_some());
    db.execute(
        "UPDATE session_turn_state SET ctx=?1 WHERE id='parent'",
        [packed],
    )
    .unwrap();
    // A later projection without a measurement must not mask the parent's reading.
    db.execute(
        "UPDATE session_turn_state SET ctx=?1 WHERE id='child'",
        [json!({
            "pressure_stale":false,"session_utilization":{"hint":"Fold t2"},
            "image_reinspections":{"photo":{"turn_id":"a","iteration":1}}
        })
        .to_string()],
    )
    .unwrap();
    drop(db);

    for _ in 0..2 {
        let store = SqliteStore::open(&temp.0).unwrap();
        let folds = store.session_folds("session").unwrap();
        assert_eq!(folds.revision, 3);
        assert_eq!(folds.intents, intents.clone().map(Some));
        let pressure = store.session_pressure("session").unwrap();
        assert_eq!(
            serde_json::to_value(pressure.measurement).unwrap(),
            measurement
        );
        assert!(!pressure.stale);
        assert_eq!(
            store.session_reinspections("session").unwrap()["photo"],
            Reinspection::new("a", 1)
        );
        store
            .read(|db| {
                assert!(
                    !db.prepare(
                        "SELECT name FROM pragma_table_info('session_turn_state')
                                WHERE name='ctx'"
                    )?
                    .exists([])?
                );
                assert!(
                    db.prepare(
                        "SELECT 1 FROM session_turn_state WHERE id='parent'
                AND duration_ms=123 AND content_json='[1]' AND pressure_stale=1"
                    )?
                    .exists([])?
                );
                assert!(
                    db.prepare(
                        "SELECT 1 FROM session_turn_state WHERE id='sibling'
                AND fold_revision=9 AND pressure_stale IS NULL"
                    )?
                    .exists([])?
                );
                assert!(
                    db.prepare(
                        "SELECT 1 FROM session_turn_state WHERE id='child'
                AND pressure_stale=0 AND pressure_measurement IS NULL AND fold_revision IS NULL
                AND image_reinspections IS NULL"
                    )?
                    .exists([])?
                );
                Ok(())
            })
            .unwrap();
    }
}

#[test]
fn upgrade_binds_only_committed_local_reinspections_to_their_run() {
    use serde_json::json;

    let temp = Temp::new();
    let db = legacy_turn_store(&temp);
    db.execute_batch(
        r#"UPDATE session_turn_state SET ctx='{"image_reinspections":{
             "local":{"turn_id":"c","iteration":1},
             "failed":{"turn_id":"c","iteration":2},
             "missing":{"turn_id":"c","iteration":3},
             "wrong":{"turn_id":"c","iteration":1,"state_id":"parent"},
             "photo":{"turn_id":"a","iteration":1}
           }}' WHERE id='child';
           INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at,ctx)
           VALUES('retry','c',1,'done',3,'{"pressure_stale":true,"image_reinspections":{
             "local":{"turn_id":"c","iteration":1},
             "stale":{"turn_id":"c","iteration":1,"state_id":"child"},
             "verified":{"turn_id":"c","iteration":1,"state_id":"retry"}
           }}');
           INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,code,created_at)
           VALUES('first','child',1,'done','',2),('failed','child',2,'error','',2),
                 ('again','retry',1,'done','',3);"#,
    )
    .unwrap();
    drop(db);

    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            for (state, key) in [
                ("parent", "photo"),
                ("child", "local"),
                ("retry", "verified"),
            ] {
                let delta = db.query_row(
                    "SELECT image_reinspections FROM session_turn_state WHERE id=?1",
                    [state],
                    |r| crate::columns::Cells::new(r).json::<serde_json::Value>(),
                )?;
                let turn = if state == "parent" { "a" } else { "c" };
                let scope = json!({"turn_id":turn,"state_id":state,"iteration":1});
                assert_eq!(delta, Some(json!({(key):scope})));
            }
            Ok(())
        })
        .unwrap();
    assert!(store.session_pressure("session").unwrap().stale);
    let shown = store.session_reinspections("session").unwrap();
    assert_eq!(shown.len(), 2);
    assert_eq!(shown["photo"], Reinspection::new("a", 1));
    assert_eq!(shown["verified"], Reinspection::new("c", 1));
}

#[test]
fn invalid_turn_payload_rolls_back_schema_and_preceding_rows() {
    for invalid in [
        "x'00'",
        "'{'",
        "'{\"session_summaries\":42}'",
        r#"'{"image_reinspections":[]}'"#,
        r#"'{"session_utilization":[]}'"#,
        r#"'{"session_utilization":{"latest_measured_input_tokens":-1}}'"#,
        r#"'{"session_utilization":{"latest_measured_input_tokens":42,"model_input_limit":"bad"}}'"#,
        r#"'{"session_utilization":{"auto_compress_above":1.5}}'"#,
    ] {
        let temp = Temp::new();
        let db = legacy_turn_store(&temp);
        db.execute_batch(&format!(
            "UPDATE session_turn_state SET ctx={invalid} WHERE id='child';"
        ))
        .unwrap();
        drop(db);
        assert!(SqliteStore::open(&temp.0).is_err());
        let db = Connection::open(temp.0.join("store.db")).unwrap();
        assert_eq!(
            db.query_row(GENERATION_READ, [], |r| r.get::<_, i64>(0))
                .unwrap(),
            41
        );
        assert!(
            db.prepare("SELECT fold_intents FROM session_turn_state")
                .is_err()
        );
        let raw: String = db
            .query_row(
                "SELECT ctx FROM session_turn_state WHERE id='sibling'",
                [],
                |r| r.get(0),
            )
            .unwrap();
        assert_eq!(
            raw,
            r#"{"session_summaries":[],"session_summaries_revision":9}"#
        );
    }
}

#[test]
fn upgrades_generation_45_council_pings_to_the_recipient() {
    let temp = Temp::new();
    SqliteStore::open(&temp.0).unwrap().close();
    let conn = Connection::open(temp.0.join("store.db")).unwrap();
    conn.execute_batch(
        "DROP INDEX idx_council_ping_pending;
         DROP TABLE council_ping;
         CREATE TABLE council_ping (
           recipient_sid TEXT NOT NULL, activation_id TEXT NOT NULL, space_id TEXT NOT NULL,
           entry_id INTEGER NOT NULL REFERENCES council_entry(id) ON DELETE CASCADE,
           state TEXT NOT NULL DEFAULT 'pending', reply_entry_id INTEGER REFERENCES council_entry(id),
           PRIMARY KEY (recipient_sid, activation_id, space_id, entry_id));
         CREATE INDEX idx_council_ping_entry ON council_ping(entry_id, recipient_sid);
         INSERT INTO council_entry(id,space_id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
           VALUES (1,'g','lead','run','t','root',1,'a','a');
         INSERT INTO council_entry(id,space_id,author_sid,activation_id,thread_id,reply_to,content,created_at,idempotency_key,fingerprint)
           VALUES (2,'g','kid','run',1,1,'reply',2,'b','b');
         INSERT INTO council_entry(id,space_id,author_sid,activation_id,title,content,created_at,idempotency_key,fingerprint)
           VALUES (3,'g','lead','run','u','lost',3,'c','c');
         INSERT INTO council_ping VALUES ('kid','council-dispatch','g',1,'pending',NULL),
           ('kid','turn-a','g',1,'delivered',NULL), ('lead','turn-x','g',2,'pending',NULL),
           ('kid','council-wake','g',3,'pending',NULL);
         UPDATE vis_schema SET generation=45 WHERE id=1;",
    )
    .unwrap();
    drop(conn);
    let store = SqliteStore::open(&temp.0).unwrap();
    let rows = store
        .read(|db| {
            crate::rows(
                db,
                "SELECT recipient_sid,entry_id,state FROM council_ping ORDER BY entry_id,recipient_sid",
                [],
                |r| Ok((r.get::<_, String>(0)?, r.get::<_, i64>(1)?, r.get::<_, String>(2)?)),
            )
        })
        .unwrap();
    // The delivered copy wins over its sentinel twin; an unseen plain ping is
    // not replayed; a pending reply still waits for its recipient.
    assert_eq!(
        rows,
        [
            ("kid".into(), 1, "delivered".into()),
            ("lead".into(), 2, "pending".into()),
            ("kid".into(), 3, "unavailable".into()),
        ]
    );
}

#[test]
fn existing_attachments_gain_private_state_that_follows_deletion() {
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
    let pdf = files[1].info.id.clone();
    let state = serde_json::json!({"edits":[{"variant":1},{"variant":1,"path":"button","label":"Play","comment":"Green"}]});
    store
        .write(|db| {
            db.execute_batch(
                "UPDATE vis_schema SET generation=47; DROP TABLE IF EXISTS session_attachment_meta;
                CREATE TABLE IF NOT EXISTS session_attachment_visualization (
                attachment_id TEXT PRIMARY KEY, state TEXT NOT NULL)",
            )?;
            db.execute(
                "INSERT INTO session_attachment_visualization VALUES (?1,?2)",
                [&aid, &state.to_string()],
            )?;
            Ok(())
        })
        .unwrap();
    drop(store);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            assert!(db.table_exists(None, "session_attachment_meta")?);
            assert!(!db.table_exists(None, "session_attachment_visualization")?);
            Ok(())
        })
        .unwrap();
    assert_eq!(
        store.attachment_meta(&sid, &aid, "visualization").unwrap(),
        Some(state)
    );
    let page = serde_json::json!({"page": 7});
    let zoom = serde_json::json!(125);
    store
        .save_attachment_meta(&sid, &pdf, "position", &page)
        .unwrap();
    store
        .save_attachment_meta(&sid, &pdf, "zoom", &zoom)
        .unwrap();
    store
        .save_attachment_meta(&sid, &pdf, "position", &serde_json::json!({"page": 8}))
        .unwrap();
    assert_eq!(
        store.attachment_meta(&sid, &pdf, "position").unwrap(),
        Some(serde_json::json!({"page":8}))
    );
    assert_eq!(
        store.attachment_meta(&sid, &pdf, "zoom").unwrap(),
        Some(zoom)
    );
    assert_eq!(store.attachment_meta(&sid, &aid, "zoom").unwrap(), None);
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
fn audio_metadata_migrates_and_survives_transcription_and_forks() {
    use serde_json::json;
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
    store.write(|db| {
        db.execute_batch("UPDATE vis_schema SET generation=47; CREATE TABLE IF NOT EXISTS session_attachment_audio(attachment_id TEXT PRIMARY KEY,duration REAL,peaks TEXT);
            CREATE TABLE IF NOT EXISTS session_attachment_transcription_status(attachment_id TEXT PRIMARY KEY,status TEXT);")?;
        db.execute("INSERT INTO session_attachment_audio VALUES (?1,2.25,'[0,100,16]')",[&aid])?;
        db.execute("INSERT INTO session_attachment_transcription_status VALUES (?1,'silent')",[&aid])?;
        Ok(())
    }).unwrap();
    drop(store);
    let store = SqliteStore::open(&temp.0).unwrap();
    store
        .read(|db| {
            assert!(!db.table_exists(None, "session_attachment_audio")?);
            assert!(!db.table_exists(None, "session_attachment_transcription_status")?);
            Ok(())
        })
        .unwrap();
    let audio = json!({"duration_ms":2250,"peaks":[0,100,16]});
    assert_eq!(
        store.attachment_meta(&sid, &aid, "audio").unwrap(),
        Some(audio.clone())
    );
    // Generations 48 to 52 kept the length in seconds. A development build of generation 52
    // had milliseconds and the old Spaces.
    drop(store);
    let seconds = r#"{"duration":2.25,"peaks":[0,100,16]}"#;
    let milliseconds = audio.to_string();
    for (generation, value, has_old_spaces) in [
        (51, seconds, false),
        (52, seconds, false),
        (52, milliseconds.as_str(), true),
    ] {
        let db = Connection::open(temp.0.join("store.db")).unwrap();
        if has_old_spaces {
            db.execute_batch(OLD_SPACES).unwrap();
            db.execute_batch(
                "INSERT INTO project(id,owner_id,name,created_at) VALUES('p','local','P',1);
                 INSERT INTO session_group(id,project_id,name,color,created_at)
                   VALUES('a','p','Space','blue',1);",
            )
            .unwrap();
            db.execute("UPDATE session_soul SET group_id='a' WHERE id=?1", [&sid])
                .unwrap();
        }
        db.execute(
            "UPDATE session_attachment_meta SET value=?1 WHERE key='audio'",
            [value],
        )
        .unwrap();
        db.execute("UPDATE vis_schema SET generation=?1", [generation])
            .unwrap();
        drop(db);
        let store = SqliteStore::open(&temp.0).unwrap();
        assert_eq!(
            store.attachment_meta(&sid, &aid, "audio").unwrap(),
            Some(audio.clone())
        );
        let members = store
            .read(|db| {
                assert!(!db.column_exists(None, "session_soul", "group_id")?);
                crate::rows(
                    db,
                    "SELECT space_id||':'||session_id FROM space_member",
                    [],
                    |r| r.get::<_, String>(0),
                )
            })
            .unwrap();
        let expected = has_old_spaces.then(|| format!("a:{sid}"));
        assert_eq!(members, Vec::from_iter(expected));
        drop(store);
    }
    let store = SqliteStore::open(&temp.0).unwrap();
    let row = &store.turn_attachments(&tid).unwrap()[0].info;
    assert_eq!(row.duration_ms, Some(2250));
    assert_eq!(row.peaks, Some(vec![0.0, 100.0, 16.0]));
    assert_eq!(row.transcription_status.as_deref(), Some("silent"));
    assert_eq!(
        store.attachment_meta(&sid, &aid, "transcription").unwrap(),
        Some(json!({"status":"silent"}))
    );
    store
        .save_transcription(&run, &aid, Some("words"), None)
        .unwrap();
    assert_eq!(
        store
            .attachment_meta(&sid, &aid, "transcription_status")
            .unwrap(),
        None
    );
    store
        .save_transcription(&run, &aid, Some(""), None)
        .unwrap();
    store.turn_finish(&tid, &Default::default()).unwrap();
    let rows = store.turn_attachments(&tid).unwrap();
    assert_eq!(rows[0].info.transcription_status.as_deref(), Some("silent"));
    assert_eq!(
        rows[1].info.transcription_status.as_deref(),
        Some("unavailable")
    );
    store
        .save_attachment_meta(&sid, &aid, "position", &json!(1))
        .unwrap();
    let fork = store
        .session_fork_with_state(&sid, &tid, "/fork", &mut |_, _| Ok(()))
        .unwrap()
        .unwrap();
    let copied = &store.session_attachments_meta(&fork).unwrap()[0]
        .attachment
        .info;
    assert_eq!(copied.transcription_status.as_deref(), Some("silent"));
    assert_eq!(
        store.attachment_meta(&fork, &copied.id, "audio").unwrap(),
        Some(audio)
    );
    assert_eq!(
        store
            .attachment_meta(&fork, &copied.id, "position")
            .unwrap(),
        None
    );
}

#[test]
fn generation_48_preserves_attachment_fields_in_metadata() {
    use serde_json::json;
    use vis_store::IterationStore;
    use vis_store::{AttachmentStore, NewAttachment, NewSession, NewTurn};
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
            attachments: vec![NewAttachment {
                kind: Some("doc".into()),
                media_type: "application/json".into(),
                reference: Some("[FILE #3]".into()),
                base64: Some("YWJj".into()),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let id = store.turn_attachments(&tid).unwrap()[0].info.id.clone();
    store.write(|db|{
        db.execute_batch("UPDATE vis_schema SET generation=48;")?;
        for name in ATTACHMENTS_47 {
            if !db.query_row("SELECT EXISTS(SELECT 1 FROM pragma_table_info('session_attachment') WHERE name=?1)",[name],|r|r.get::<_,bool>(0))? {
                db.execute_batch(&format!("ALTER TABLE session_attachment ADD COLUMN {name} TEXT;"))?;
            }
        }
        db.execute("UPDATE session_attachment SET view_id='v',live_invocation_id='i',live_activity_id='a',transcription='hello',transcription_segments=?1",[json!([{"text":"hello","start":0,"end":1}]).to_string()])?;
        Ok(())
    }).unwrap();

    drop(store);
    let store = SqliteStore::open(&temp.0).unwrap();
    assert_eq!(
        store.attachment_meta(&sid, &id, "live").unwrap(),
        Some(json!({"view_id":"v","invocation_id":"i","activity_id":"a"}))
    );
    assert_eq!(
        store.attachment_meta(&sid, &id, "transcription").unwrap(),
        Some(json!({"text":"hello","segments":[{"text":"hello","start":0,"end":1}]}))
    );
    let row = &store.turn_attachments(&tid).unwrap()[0].info;
    assert_eq!(row.view_id.as_deref(), Some("v"));
    assert_eq!(
        row.owner.as_ref().unwrap().activity_id.as_deref(),
        Some("a")
    );
    assert_eq!(row.transcription.as_deref(), Some("hello"));
    assert_eq!(
        row.transcription_segments.as_ref().unwrap()[0].text,
        "hello"
    );
    assert_eq!(row.kind, "doc");
    assert_eq!(row.reference.as_deref(), Some("[FILE #3]"));
    for name in ATTACHMENTS_47 {
        let left = store
            .read(|db| {
                Ok(db.query_row(
                    &format!("SELECT count({name}) FROM session_attachment"),
                    [],
                    |r| r.get::<_, i64>(0),
                )?)
            })
            .unwrap();
        assert_eq!(left, 0, "{name} has one home");
    }
    let iid = store
        .iteration_append(&vis_store::NewIteration {
            turn_id: tid,
            attachments: vec![NewAttachment {
                media_type: "text/html".into(),
                view_id: row.view_id.clone(),
                owner: row.owner.clone(),
                transcription: row.transcription.clone(),
                transcription_segments: row.transcription_segments.clone(),
                base64: Some("YWJj".into()),
                ..Default::default()
            }],
            ..Default::default()
        })
        .unwrap();
    let inserted = &store.iteration_attachments_meta(&iid).unwrap()[0].info;
    assert_eq!(inserted.view_id, row.view_id);
    assert_eq!(inserted.owner, row.owner);
    assert_eq!(inserted.transcription, row.transcription);
    assert_eq!(inserted.transcription_segments, row.transcription_segments);
    store
        .save_attachment_meta(
            &sid,
            &id,
            "visualization",
            &json!({"comment":"private-note"}),
        )
        .unwrap();
    let tree = store.snapshot_tree(&sid, 1024).unwrap().unwrap();
    assert!(!format!("{tree:?}").contains("private-note"));
    let (restored, _) = store
        .restore_snapshot(
            tree,
            &vis_store::RestoreSnapshot {
                root: "/restored".into(),
                space_id: None,
                key: None,
                sha256: "test".into(),
                is_atif: false,
            },
        )
        .unwrap();
    let restored_rows = store.session_attachments_meta(&restored).unwrap();
    assert_eq!(restored_rows.len(), 2);
    for restored in restored_rows {
        let info = restored.attachment.info;
        assert_eq!(info.view_id, row.view_id);
        assert_eq!(info.owner, row.owner);
        assert_eq!(info.transcription, row.transcription);
        assert_eq!(info.transcription_segments, row.transcription_segments);
    }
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
