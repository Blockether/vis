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
fn runtime_pin_changes_only_from_the_reviewed_source() {
    let store = SqliteStore::memory().unwrap();
    let id = store
        .session_create(&NewSession {
            root: "/work".into(),
            runtime_artifact_digest: Some("old".into()),
            ..Default::default()
        })
        .unwrap();
    for (old, new, applied) in [
        ("wrong", "other", false),
        ("old", "new", true),
        ("old", "new", true),
        ("old", "other", false),
    ] {
        assert_eq!(
            store.session_compare_runtime_pin(&id, old, new).unwrap(),
            applied
        );
    }
    assert_eq!(
        store
            .session_get(&id)
            .unwrap()
            .unwrap()
            .runtime_artifact_digest
            .as_deref(),
        Some("new")
    );
}

#[test]
fn checkpoint_pin_commit_is_fenced_and_rolls_back_on_insert_failure() {
    let store = SqliteStore::memory().unwrap();
    let id = store
        .session_create(&NewSession {
            root: "/work".into(),
            runtime_artifact_digest: Some("old".into()),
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
    let begin = |generation: &str, pin| store.session_claim_checkpoint(&identity, generation, pin);
    let mut row = RuntimeCheckpoint {
        identity: identity.clone(),
        turn,
        generation: "first".into(),
        pin: "v2".into(),
        codec: CheckpointCodec {
            id: "toy-data".into(),
            version: 1,
        },
        bytes: 42,
        sha256: "a".repeat(64),
        artifact: "artifact-1".into(),
        provenance: CheckpointProvenance::LocalConversion {
            source_pin: "old".into(),
        },
    };
    let wrong = CheckpointIdentity {
        owner: "other".into(),
        ..identity.clone()
    };
    assert!(
        store
            .session_claim_checkpoint(&wrong, "wrong", Some("old"))
            .unwrap()
            .is_none()
    );
    assert!(begin("first", Some("old")).unwrap().is_some());
    assert!(begin("second", Some("old")).unwrap().is_some());
    assert!(
        !store
            .session_commit_checkpoint(Some("old"), None, &row)
            .unwrap()
            .is_some()
    );
    row.generation = "second".into();
    row.sha256 = "bad".into();
    assert!(
        store
            .session_commit_checkpoint(Some("old"), None, &row)
            .is_err()
    );
    assert_eq!(
        store
            .session_get(&id)
            .unwrap()
            .unwrap()
            .runtime_artifact_digest
            .as_deref(),
        Some("old")
    );
    row.sha256 = "a".repeat(64);
    assert!(
        store
            .session_commit_checkpoint(Some("old"), None, &row)
            .unwrap()
            .is_some()
    );
    assert!(
        !store
            .session_compare_runtime_pin(&id, "v2", "another")
            .unwrap()
    );
    assert_eq!(
        begin("third", Some("v2")).unwrap().unwrap().current,
        Some(row.clone())
    );
    row.provenance = CheckpointProvenance::LocalCapture;
    assert!(
        !store
            .session_commit_checkpoint(Some("v2"), Some("artifact-1"), &row)
            .unwrap()
            .is_some()
    );
    row.generation = "third".into();
    row.artifact = "artifact-2".into();
    assert!(
        !store
            .session_commit_checkpoint(Some("v2"), None, &row)
            .unwrap()
            .is_some()
    );
    assert!(
        store
            .session_commit_checkpoint(Some("v2"), Some("artifact-1"), &row)
            .unwrap()
            .is_some()
    );
    assert_eq!(
        begin("fourth", Some("v2")).unwrap().unwrap().current,
        Some(row)
    );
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
    assert_eq!(states[1].parent_state_id.as_deref(), Some(trunk.as_str()));
    assert_eq!(states[1].version, 1);
    assert_eq!(states[1].model, "gpt-4o");
    assert_eq!(store.session_list(Some("api")).unwrap()[0].fork_count, 1);
    assert_eq!(store.session_roots().unwrap()[&sid], "/work");
}

#[test]
fn membership_reversal_group_adoption_and_unfile() {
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
    assert!(store.group_create(&q.id, "  ", None).is_err());
    let g = store.group_create(&q.id, "Group", None).unwrap();
    assert!(store.group_create(&q.id, "Group", None).is_err());
    store.session_set_group(&a, Some(&g.id)).unwrap();
    assert_eq!(
        store.project_session_ids(&q.id).unwrap(),
        std::slice::from_ref(&a)
    );
    assert_eq!(
        store.group_session_ids(&g.id).unwrap(),
        std::slice::from_ref(&a)
    );
    store.session_set_project(&a, Some(&p.id)).unwrap();
    assert!(store.group_session_ids(&g.id).unwrap().is_empty());
    store.session_set_project(&a, None).unwrap();
    let a = store.session_get(&a).unwrap().unwrap();
    assert_eq!(a.project_position, 0);
    assert_eq!(a.project_id, None);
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
        .set_scoped_setting(SettingScope::Session, &sid, "sounds", Some(&json!(false)))
        .unwrap();
    assert_eq!(
        store.scoped_settings(SettingScope::Session, &sid).unwrap()["sounds"],
        false
    );
    store
        .edit_scoped_settings(SettingScope::Session, &sid, &mut |_| Ok(Settings::new()))
        .unwrap();
    assert!(
        store
            .scoped_settings(SettingScope::Session, &sid)
            .unwrap()
            .is_empty()
    );
    assert_eq!(
        store.session_delete_tree(&sid).unwrap().deleted_session_ids,
        [sid]
    );
    assert!(store.session_read_marks("reader").unwrap().is_empty());
}
