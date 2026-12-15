use super::*;

fn store() -> NativeStore {
    NativeStore::handle(mpsc::channel(1).0, PathBuf::new())
}

#[test]
fn shell_reads_refresh_recency_and_idle_samples_expire() {
    let store = store();
    let live = Shells::from_iter([("terminal".into(), json!({"running":true}))]);
    for i in 0..db::CONTEXT_CACHE_SESSIONS {
        store.set_session_shells(&i.to_string(), &live);
    }
    assert_eq!(store.shells.current("0"), live);
    store.set_session_shells("new", &live);
    assert!(store.shells.current("1").is_empty());
    assert_eq!(store.shells.current("0"), live);
    store
        .shells
        .lock()
        .expire(Instant::now() + Duration::from_secs(600));
    assert!(store.shells.current("0").is_empty());
    assert!(store.shells.current("new").is_empty());
    store.set_session_shells("0", &live);
    assert_eq!(store.shells.current("0"), live);
}

#[test]
fn oversized_shell_update_drops_the_old_sample_only() {
    let store = store();
    let live = Shells::from_iter([("terminal".into(), json!({}))]);
    store.set_session_shells("a", &live);
    store.set_session_shells("b", &live);
    let large = Shells::from_iter([(
        "terminal".into(),
        Value::String("x".repeat(4 * 1024 * 1024)),
    )]);
    store.set_session_shells("a", &large);
    assert!(store.shells.current("a").is_empty());
    assert_eq!(store.shells.current("b"), live);
}

#[test]
fn unchanged_shell_publication_refreshes_without_encoding_again() {
    let store = store();
    let live = Shells::from_iter([("terminal".into(), json!({"running":true}))]);
    store.set_session_shells("a", &live);
    for i in 1..db::CONTEXT_CACHE_SESSIONS {
        store.set_session_shells(&i.to_string(), &live);
    }
    store.set_session_shells("a", &live);
    assert_eq!(store.shells.lock().encodes, db::CONTEXT_CACHE_SESSIONS);
    store.set_session_shells("new", &live);
    assert_eq!(store.shells.current("a"), live);
    assert!(store.shells.current("1").is_empty());
}

#[tokio::test]
async fn replacement_with_the_same_id_cannot_reuse_live_samples() {
    use db::SessionStore;

    let home = crate::store::tests::Shadow::new();
    let path = home.0.join("db");
    let (store, opened, worker) =
        NativeStore::start(path.to_string_lossy().into_owned(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let other = vis_store_sqlite::SqliteStore::open(&path).unwrap();
    let create = || {
        other
            .session_create(&db::NewSession {
                id: Some("same".into()),
                root: "/work".into(),
                ..Default::default()
            })
            .unwrap()
    };
    let sid = create();
    let unrelated = other
        .session_create(&db::NewSession {
            root: "/elsewhere".into(),
            ..Default::default()
        })
        .unwrap();
    let view = || store.session_context(sid.clone());
    let clean = view().await.unwrap().unwrap();
    for evict in [false, true] {
        let sample = Shells::from_iter([("live".into(), json!({}))]);
        store.set_session_shells(&sid, &sample);
        store.set_session_public(
            &sid,
            Shells::from_iter([("session_env".into(), json!({"old":true}))]),
        );
        store
            .call(move |w| {
                w.set_omitted_images("same", json!({"items":["old"]}));
                if evict {
                    w.contexts = Default::default();
                }
                Ok(())
            })
            .await
            .unwrap();
        if !evict {
            let builds = store.call(|w| Ok(w.contexts.builds)).await.unwrap();
            other.session_change_root(&unrelated, "/moved").unwrap();
            let warm = view().await.unwrap().unwrap();
            assert_eq!(warm.get("session_shells"), Some(&json!({"live":{}})));
            assert_eq!(store.call(|w| Ok(w.contexts.builds)).await.unwrap(), builds);
        } else {
            other.session_change_root(&unrelated, "/again").unwrap();
            let warm = view().await.unwrap().unwrap();
            assert_eq!(warm.get("session_shells"), Some(&json!({"live":{}})));
            assert_eq!(warm.get("session_env"), Some(&json!({"old":true})));
            assert_eq!(
                warm.get("session_omitted_images"),
                Some(&json!({"items":["old"]}))
            );
            store
                .call(|w| {
                    w.contexts = Default::default();
                    Ok(())
                })
                .await
                .unwrap();
        }
        other.session_delete_tree(&sid).unwrap();
        assert_eq!(create(), sid);
        assert_eq!(view().await.unwrap().unwrap(), clean);
        assert!(store.shells.current(&sid).is_empty());
    }
    drop(store);
    worker.join().unwrap();
}

#[tokio::test]
async fn replacement_before_first_context_read_drops_unbound_samples() {
    let home = crate::store::tests::Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let sid = store
        .call(|w| {
            w.db.session_create(&db::NewSession {
                root: "/work".into(),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    store.set_session_shells(&sid, &Shells::from_iter([("old".into(), json!({}))]));
    store.set_session_public(
        &sid,
        Shells::from_iter([("session_env".into(), json!({"old":true}))]),
    );
    let id = sid.clone();
    store
        .call(move |w| {
            w.db.session_delete_tree(&id)?;
            w.db.session_create(&db::NewSession {
                id: Some(id),
                root: "/work".into(),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let view = store.session_context(sid).await.unwrap().unwrap();
    assert_eq!(view.get("session_shells"), Some(&json!({})));
    assert!(view.get("session_env").is_none());
    drop(store);
    worker.join().unwrap();
}
