use serde_json::json;
use std::collections::BTreeMap;
use vis_store::*;
use vis_store_sqlite::SqliteStore;

fn session(store: &SqliteStore, channel: &str, claimed: bool) -> String {
    store
        .session_create(&NewSession {
            root: "/work".into(),
            channel: Some(channel.into()),
            title: Some("Original".into()),
            claimed: Some(claimed),
            ..Default::default()
        })
        .unwrap()
}

#[test]
fn recent_roots_include_unclaimed_sessions_and_cover_distinct_roots_first() {
    let store = SqliteStore::memory().unwrap();
    let first = session(&store, "api", true);
    let same = session(&store, "api", false);
    let other = store
        .session_create(&NewSession {
            root: "/new".into(),
            claimed: Some(false),
            ..Default::default()
        })
        .unwrap();
    let found = store.recent_root_sessions(8).unwrap();
    assert_eq!(found.len(), 3);
    let distinct = store.recent_root_sessions(2).unwrap();
    assert_eq!(distinct, found[..2]);
    assert!(distinct.contains(&other));
    assert_ne!(distinct.contains(&first), distinct.contains(&same));
    assert_eq!(store.recent_root_sessions(1).unwrap(), found[..1]);
}

#[test]
fn checkpoint_commit_is_fenced_and_rolls_back_on_insert_failure() {
    let store = SqliteStore::memory().unwrap();
    let id = store
        .session_create(&NewSession {
            root: "/work".into(),
            runtime_id: Some("toy".into()),
            ..Default::default()
        })
        .unwrap();
    let turn = store
        .turn_create(&NewTurn {
            session_id: id.clone(),
            ..Default::default()
        })
        .unwrap();
    let identity = CheckpointIdentity {
        owner: "local".into(),
        session: id.clone(),
        runtime: "toy".into(),
    };
    let begin = |generation: &str| store.session_claim_checkpoint(&identity, generation);
    let mut row = RuntimeCheckpoint {
        identity: identity.clone(),
        turn,
        generation: "first".into(),
        codec: CheckpointCodec {
            id: "toy-data".into(),
            version: 1,
        },
        bytes: 42,
        sha256: "a".repeat(64),
        artifact: "artifact-1".into(),
        provenance: CheckpointProvenance::LocalConversion,
    };
    let wrong = CheckpointIdentity {
        owner: "other".into(),
        ..identity.clone()
    };
    assert!(
        store
            .session_claim_checkpoint(&wrong, "wrong")
            .unwrap()
            .is_none()
    );
    assert!(begin("first").unwrap().is_some());
    assert!(begin("second").unwrap().is_some());
    assert!(
        !store
            .session_commit_checkpoint(None, &row)
            .unwrap()
            .is_some()
    );
    row.generation = "second".into();
    row.sha256 = "bad".into();
    assert!(store.session_commit_checkpoint(None, &row).is_err());
    assert!(begin("second").unwrap().unwrap().current.is_none());
    row.sha256 = "a".repeat(64);
    assert!(
        store
            .session_commit_checkpoint(None, &row)
            .unwrap()
            .is_some()
    );
    assert_eq!(begin("third").unwrap().unwrap().current, Some(row.clone()));
    row.provenance = CheckpointProvenance::LocalCapture;
    assert!(
        !store
            .session_commit_checkpoint(Some("artifact-1"), &row)
            .unwrap()
            .is_some()
    );
    row.generation = "third".into();
    row.artifact = "artifact-2".into();
    assert!(
        !store
            .session_commit_checkpoint(None, &row)
            .unwrap()
            .is_some()
    );
    assert!(
        store
            .session_commit_checkpoint(Some("artifact-1"), &row)
            .unwrap()
            .is_some()
    );
    assert_eq!(begin("fourth").unwrap().unwrap().current, Some(row));
}

#[test]
fn session_identity_listing_and_state_forks() {
    let store = SqliteStore::memory().unwrap();
    let sid = session(&store, "api", true);
    let other = session(&store, "tui", false);
    assert_eq!(store.session_list(Some("api")).unwrap()[0].id, sid);
    assert!(store.session_list(Some("tui")).unwrap().is_empty());
    assert!(store.session_claim(&other).unwrap());
    assert!(!store.session_claim(&other).unwrap());
    assert_eq!(store.session_list(Some("all")).unwrap().len(), 2);
    assert_eq!(
        store.session_list(None).unwrap(),
        store.session_list(Some("all")).unwrap()
    );
    let trunk = store.session_latest_state_id(&sid).unwrap().unwrap();
    let fork = store
        .session_fork(
            &sid,
            &ForkSession {
                root: "/work".into(),
                model: Some("gpt-4o".into()),
                ..Default::default()
            },
        )
        .unwrap()
        .unwrap();
    let states = store.session_states(&sid).unwrap();
    assert_eq!(states[0].state_id, trunk);
    assert_eq!(states[0].title.as_deref(), Some("Original [forked]"));
    assert_eq!(states[1].state_id, fork);
    assert_eq!(states[1].parent_state_id.as_ref(), Some(&trunk));
    assert_eq!(states[1].version, 1);
    assert_eq!(states[1].model, "gpt-4o");
    assert_eq!(store.session_list(Some("api")).unwrap()[0].fork_count, 1);
    assert_eq!(store.session_roots().unwrap()[&sid], "/work");
}

#[test]
fn project_membership_order_and_unfile() {
    let store = SqliteStore::memory().unwrap();
    let p = store
        .project_create(&NewProject {
            name: "One".into(),
            root: Some("/work".into()),
            ..Default::default()
        })
        .unwrap();
    let q = store
        .project_create(&NewProject {
            name: "Two".into(),
            ..Default::default()
        })
        .unwrap();
    assert_eq!(
        store.project_get_by_root(None, "/work").unwrap().unwrap(),
        p
    );
    let a = session(&store, "tui", true);
    let b = session(&store, "tui", true);
    store.session_set_project(&a, Some(&p.id)).unwrap();
    store.session_set_project(&b, Some(&p.id)).unwrap();
    store.session_set_project(&a, Some(&p.id)).unwrap();
    assert_eq!(
        store.project_session_ids(&p.id).unwrap(),
        [a.clone(), b.clone()]
    );
    assert_eq!(
        store
            .project_reorder_sessions(&p.id, &[b.clone(), a.clone()], false)
            .unwrap(),
        2
    );
    assert_eq!(
        store.project_session_ids(&p.id).unwrap(),
        [b.clone(), a.clone()]
    );
    store.session_set_project(&a, None).unwrap();
    let a = store.session_get(&a).unwrap().unwrap();
    assert_eq!(a.project_position, 0);
    assert_eq!(a.project_id, None);
    store.session_set_project(&a.id, Some(&q.id)).unwrap();
    assert_eq!(store.project_session_ids(&q.id).unwrap(), [a.id]);
}

#[test]
fn a_session_is_in_many_spaces_and_keeps_its_project() {
    let store = SqliteStore::memory().unwrap();
    let project = |name: &str| {
        store
            .project_create(&NewProject {
                name: name.into(),
                ..Default::default()
            })
            .unwrap()
            .id
    };
    let (p, q) = (project("One"), project("Two"));
    let a = session(&store, "tui", true);
    let b = session(&store, "tui", true);
    store.session_set_project(&a, Some(&p)).unwrap();
    store.session_set_project(&b, Some(&q)).unwrap();
    assert!(store.space_create(None, "  ", None).is_err());
    let first = store.space_create(None, "Same", None).unwrap();
    let second = store.space_create(None, "Same", None).unwrap();
    assert_ne!(first.id, second.id);

    assert!(store.space_add_session(&first.id, &a).unwrap());
    assert!(!store.space_add_session(&first.id, &a).unwrap());
    assert!(store.space_add_session(&second.id, &a).unwrap());
    assert!(store.space_add_session(&first.id, &b).unwrap());
    assert!(store.space_add_session("missing", &a).is_err());
    let spaces = |sid: &str| {
        let mut ids = store.session_get(sid).unwrap().unwrap().space_ids;
        ids.sort();
        ids
    };
    let mut both = [first.id.clone(), second.id.clone()];
    both.sort();
    assert_eq!(spaces(&a), both);
    assert_eq!(store.space_session_ids(&first.id).unwrap().len(), 2);
    let listed = store
        .session_pages(&SessionListFilter {
            space_id: Some(second.id.clone()),
            ..Default::default()
        })
        .unwrap();
    assert_eq!(listed.len(), 1);
    assert_eq!(listed[0].session.id, a);
    assert_eq!(listed[0].session.project_id.as_deref(), Some(p.as_str()));

    // Neither side changes the other.
    store.session_set_project(&a, Some(&q)).unwrap();
    assert_eq!(spaces(&a), both);
    assert!(store.project_delete(&q).unwrap());
    assert_eq!(spaces(&a), both);
    assert!(store.space_delete(&second.id).unwrap());
    assert_eq!(spaces(&a), std::slice::from_ref(&first.id));
    assert!(store.space_remove_session(&first.id, &a).unwrap());
    assert!(!store.space_remove_session(&first.id, &a).unwrap());
    assert!(spaces(&a).is_empty());
    assert_eq!(spaces(&b), [first.id]);
}

#[test]
fn read_marks_settings_and_archive_are_durable() {
    let store = SqliteStore::memory().unwrap();
    let sid = session(&store, "api", true);
    let marks = BTreeMap::from([(sid.clone(), 3)]);
    assert_eq!(
        store.session_seed_read_marks("reader", &marks).unwrap(),
        std::slice::from_ref(&sid)
    );
    assert!(
        store
            .session_seed_read_marks("reader", &marks)
            .unwrap()
            .is_empty()
    );
    assert_eq!(store.session_mark_read("reader", &sid, 1).unwrap(), Some(3));
    assert_eq!(store.session_mark_read("reader", &sid, 5).unwrap(), Some(5));
    assert_eq!(store.session_read_marks("reader").unwrap()[&sid], 5);
    assert!(store.session_read_marks("other").unwrap().is_empty());
    let rank = store.session_set_favorite(&sid, true).unwrap().unwrap();
    assert_eq!(store.session_set_favorite(&sid, true).unwrap(), Some(rank));
    assert_eq!(store.session_set_favorite(&sid, false).unwrap(), None);
    let stamp = store.session_set_archived(&sid, true).unwrap().unwrap();
    assert_eq!(store.session_set_archived(&sid, true).unwrap(), Some(stamp));
    assert_eq!(store.session_set_archived(&sid, false).unwrap(), None);
    store
        .set_session_setting(&sid, "sounds", Some(&json!(false)))
        .unwrap();
    assert_eq!(store.session_settings(&sid).unwrap()["sounds"], false);
    store
        .edit_session_settings(&sid, &mut |_| Ok(Settings::new()))
        .unwrap();
    assert!(store.session_settings(&sid).unwrap().is_empty());
    assert_eq!(
        store.session_delete_tree(&sid).unwrap().deleted_session_ids,
        [sid]
    );
    assert!(store.session_read_marks("reader").unwrap().is_empty());
}

/// A session that cannot be read still has an owner, so it looks like a missing one.
#[test]
fn the_owner_check_reads_nothing_else_of_a_session() {
    let dir = std::env::temp_dir().join(format!("vis-owner-check-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let store = SqliteStore::open(&dir).unwrap();
    let id = session(&store, "api", true);
    let raw = rusqlite::Connection::open(store.path().unwrap()).unwrap();
    raw.execute("UPDATE session_soul SET created_at='broken'", [])
        .unwrap();
    assert!(store.session_get(&id).is_err());
    assert!(!store.session_is_owned(&id, "another").unwrap());
    raw.execute("UPDATE session_soul SET owner_id='local'", [])
        .unwrap();
    assert!(store.session_is_owned(&id, "local").unwrap());
    drop((raw, store));
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn the_count_of_an_owner_leaves_out_the_agents() {
    let dir = std::env::temp_dir().join(format!("vis-owner-count-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let store = SqliteStore::open(&dir).unwrap();
    let leader = session(&store, "api", true);
    let child = session(&store, "api", true);
    session(&store, "api", false);
    assert_eq!(store.session_count("local").unwrap(), 3);
    let raw = rusqlite::Connection::open(store.path().unwrap()).unwrap();
    raw.execute(
        "INSERT INTO session_agent(session_id,parent_id,leader_id,team_id,task,title,depth,
         inherited_turns,spawn_key,spawn_fingerprint,checkpoint,created_at)
         VALUES(?1,?2,?2,'team','check','Check',1,0,'k','f',X'',1)",
        [&child, &leader],
    )
    .unwrap();
    assert_eq!(store.session_count("local").unwrap(), 2);
    assert_eq!(store.session_count("another").unwrap(), 0);
    drop((raw, store));
    std::fs::remove_dir_all(dir).unwrap();
}
