use super::*;

pub(in crate::store) fn sample(id: &str, command: &str) -> Shells {
    let shell = vis_contract::context::Shell {
        command: command.into(),
        shell: vis_contract::shell::Interpreter::Bash,
        started_at: 0,
        uptime_ms: 30_000,
        idle_ms: 0,
        new_bytes: 0,
        is_tty: false,
    };
    Shells {
        rows: [(id.to_owned(), shell)].into(),
        more: None,
    }
}

fn store() -> NativeStore {
    NativeStore::handle(mpsc::channel(1).0, PathBuf::new())
}

#[test]
fn shell_reads_refresh_recency_and_idle_samples_expire() {
    let store = store();
    let live = sample("terminal", "make");
    for i in 0..db::CONTEXT_CACHE_SESSIONS {
        store.set_session_shells(&i.to_string(), &live);
    }
    assert_eq!(store.shells.current("0"), live);
    store.set_session_shells("new", &live);
    assert_eq!(store.shells.current("1"), Shells::default());
    assert_eq!(store.shells.current("0"), live);
    store
        .shells
        .lock()
        .expire(Instant::now() + Duration::from_secs(600));
    assert_eq!(store.shells.current("0"), Shells::default());
    assert_eq!(store.shells.current("new"), Shells::default());
    store.set_session_shells("0", &live);
    assert_eq!(store.shells.current("0"), live);
}

#[test]
fn oversized_shell_update_drops_the_old_sample_only() {
    let store = store();
    let live = sample("terminal", "make");
    store.set_session_shells("a", &live);
    store.set_session_shells("b", &live);
    let large = sample("terminal", &"x".repeat(4 * 1024 * 1024));
    store.set_session_shells("a", &large);
    assert_eq!(store.shells.current("a"), Shells::default());
    assert_eq!(store.shells.current("b"), live);
}

#[test]
fn unchanged_shell_publication_refreshes_without_encoding_again() {
    let store = store();
    let live = sample("terminal", "make");
    store.set_session_shells("a", &live);
    for i in 1..db::CONTEXT_CACHE_SESSIONS {
        store.set_session_shells(&i.to_string(), &live);
    }
    store.set_session_shells("a", &live);
    assert_eq!(store.shells.lock().encodes, db::CONTEXT_CACHE_SESSIONS);
    store.set_session_shells("new", &live);
    assert_eq!(store.shells.current("a"), live);
    assert_eq!(store.shells.current("1"), Shells::default());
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
        let live = sample("live", "make");
        store.set_session_shells(&sid, &live);
        store.set_session_public(&sid, linux_facts());
        store
            .call(move |w| {
                w.set_omitted_images("same", no_images());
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
            assert_eq!(warm.session_shells, live.rows);
            assert_eq!(store.call(|w| Ok(w.contexts.builds)).await.unwrap(), builds);
        } else {
            other.session_change_root(&unrelated, "/again").unwrap();
            let warm = view().await.unwrap().unwrap();
            assert_eq!(warm.session_shells, live.rows);
            assert_eq!(warm.session_env, linux_facts().env);
            assert_eq!(warm.session_omitted_images, Some(no_images()));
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
        assert_eq!(store.shells.current(&sid), Shells::default());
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
    store.set_session_shells(&sid, &sample("old", "make"));
    store.set_session_public(&sid, linux_facts());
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
    assert!(view.session_shells.is_empty());
    assert_eq!(view.session_env, None);
    drop(store);
    worker.join().unwrap();
}
