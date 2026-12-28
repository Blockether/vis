use super::{tests::Shadow, *};
use vis_contract::context::SessionContext;

#[tokio::test]
async fn context_matches_rebuild_after_session_writes() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let sid = session(&store, 3).await;
    let other = session(&store, 0).await;
    let fillers = eviction_sessions(&store).await;
    let initial = read(&store, &sid).await;
    assert_eq!(
        json!(initial.session_scope),
        json!({"turn":3,"iter":2,"next_form":1})
    );
    change_root(&store, &other, "/other").await;
    assert_eq!(read(&store, &sid).await, initial);
    change_root(&store, &sid, "/changed").await;
    let updated = read(&store, &sid).await;
    assert_eq!(updated.session_root.as_deref(), Some("/changed"));
    assert_eq!(updated.session_scope, initial.session_scope);
    assert_eq!(read(&store, &sid).await, updated);
    evict(&store, &fillers).await;
    let before = store.call(|w| Ok(w.contexts.builds)).await.unwrap();
    assert_eq!(read(&store, &sid).await, updated);
    let after = store.call(|w| Ok(w.contexts.builds)).await.unwrap();
    assert_eq!(after, before + 1);
    drop(store);
    worker.join().unwrap();
}

async fn session(store: &NativeStore, turns: usize) -> String {
    store
        .call(move |w| {
            let sid = w.db.session_create(&db::NewSession {
                root: "/context".into(),
                ..Default::default()
            })?;
            for position in 1..=turns {
                let turn = w.db.turn_create(&db::NewTurn {
                    session_id: sid.clone(),
                    user_request: Some(format!("Inspect item {position}")),
                    ..Default::default()
                })?;
                let steps = if position == turns { 2 } else { 1 };
                for _ in 0..steps {
                    w.db.iteration_append(&db::NewIteration {
                        turn_id: turn.clone(),
                        code: "inspect(item)".into(),
                        ..Default::default()
                    })?;
                }
                w.db.turn_finish(
                    &turn,
                    &db::FinishTurn {
                        status: Some(db::TurnStatus::Done),
                        iteration_count: Some(steps),
                        ..Default::default()
                    },
                )?;
            }
            Ok(sid)
        })
        .await
        .unwrap()
}

async fn read(store: &NativeStore, sid: &str) -> SessionContext {
    store.session_context(sid.into()).await.unwrap().unwrap()
}

async fn change_root(store: &NativeStore, sid: &str, root: &'static str) {
    let sid = sid.to_owned();
    store
        .call(move |w| w.db.session_change_root(&sid, root))
        .await
        .unwrap();
}

async fn eviction_sessions(store: &NativeStore) -> Vec<String> {
    let mut ids = Vec::new();
    for _ in 0..db::CONTEXT_CACHE_SESSIONS {
        ids.push(session(store, 0).await);
    }
    ids
}

async fn evict(store: &NativeStore, ids: &[String]) {
    for id in ids {
        read(store, id).await;
    }
}
