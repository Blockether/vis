use super::{tests::Shadow, *};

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
        initial["session_scope"],
        json!({"turn":3,"iter":2,"next_form":1})
    );
    change_root(&store, &other, "/other").await;
    assert_eq!(read(&store, &sid).await, initial);
    change_root(&store, &sid, "/changed").await;
    let updated = read(&store, &sid).await;
    assert_eq!(updated["session_root"], "/changed");
    assert_eq!(updated["session_scope"], initial["session_scope"]);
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

async fn read(store: &NativeStore, sid: &str) -> Value {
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

#[tokio::test]
#[ignore = "measures session_context over 10,000 turns and repeated cache evictions"]
async fn session_context_latency() {
    let home = Shadow::new();
    let (store, opened, worker) = NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let fillers = eviction_sessions(&store).await;
    let other = session(&store, 0).await;
    for turns in [0, 5, 10_000] {
        let sid = session(&store, turns).await;
        let mut expected = read(&store, &sid).await;
        assert_eq!(expected["session_turn"], turns.max(1));
        for mode in ["cold", "warm", "other-write", "own-write"] {
            let mut samples = Vec::with_capacity(1000);
            let mut builds = 0;
            for i in 0..1000 {
                let root = if i % 2 == 0 { "/changed" } else { "/context" };
                match mode {
                    "cold" => evict(&store, &fillers).await,
                    "warm" => {}
                    "other-write" => change_root(&store, &other, root).await,
                    "own-write" => {
                        change_root(&store, &sid, root).await;
                        expected["session_root"] = json!(root);
                    }
                    _ => unreachable!(),
                }
                // Time the worker read without queue latency or live host probes.
                let id = sid.clone();
                let (elapsed, count, core) = store
                    .call(move |w| {
                        let before = w.contexts.builds;
                        let start = Instant::now();
                        let core = w.session_context(&id)?;
                        Ok((start.elapsed(), w.contexts.builds - before, core))
                    })
                    .await
                    .unwrap();
                assert_eq!(NativeStore::overlay_context(&sid, core.unwrap()), expected);
                samples.push(elapsed);
                builds += count;
            }
            samples.sort_unstable();
            eprintln!(
                "session_context turns={turns} {mode} n=1000 builds={builds} p50={:?} p95={:?}",
                samples[499], samples[949]
            );
        }
    }
    drop(store);
    worker.join().unwrap();
}
