use super::*;
use vis_engine::driver::Run;

async fn measured_run(store: &NativeStore, root: &'static str, tokens: u64) -> Run {
    store
        .call(move |w| {
            let session_id = w.db.session_create(&db::NewSession {
                root: root.into(),
                ..Default::default()
            })?;
            let turn_id = w.db.turn_create(&db::NewTurn {
                session_id: session_id.clone(),
                ..Default::default()
            })?;
            let run_id = w.db.turn_states(&turn_id)?[0].state_id.clone();
            w.db.iteration_append(&db::NewIteration {
                turn_id: turn_id.clone(),
                code: "first step".into(),
                ..Default::default()
            })?;
            let measurement = json!({
                "latest_measured_input_tokens": tokens,
                "model_input_limit": 100,
                "auto_compress_above": 90
            });
            assert!(w.db.save_pressure(&turn_id, &run_id, &measurement)?);
            Ok(Run {
                session_id,
                turn_id,
                run_id: run_id.into_string(),
            })
        })
        .await
        .unwrap()
}

async fn read_pair(store: &NativeStore, folded: &str, fresh: &str) -> (Value, Value) {
    let reader = store.clone();
    let (a, b, again) = tokio::join!(
        store.session_context(folded.into()),
        reader.session_context(fresh.into()),
        reader.session_context(folded.into()),
    );
    let a = a.unwrap().unwrap();
    let b = b.unwrap().unwrap();
    assert_eq!(a, again.unwrap().unwrap());
    assert_eq!(a["session_id"], folded);
    assert_eq!(b["session_id"], fresh);
    let stale = json!({
        "latest_measured_input_tokens": 95,
        "model_input_limit": 100,
        "auto_compress_above": 90,
        "stale": true
    });
    assert_eq!(a["session_utilization"], stale);
    assert_eq!(b["session_utilization"]["latest_measured_input_tokens"], 32);
    assert_ne!(b["session_utilization"]["stale"], true);
    assert_eq!(
        store.session_utilization(folded.into()).await.unwrap(),
        Some(stale)
    );
    assert_eq!(
        store.session_utilization(fresh.into()).await.unwrap(),
        Some(b["session_utilization"].clone())
    );
    let intents = store.saved_folds(fresh.into()).await.unwrap().unwrap();
    assert!(intents.is_empty());
    (a, b)
}

#[tokio::test]
async fn reopening_rebuilds_session_facts_and_discards_runtime_access() {
    let home = Shadow::new();
    let path = home.0.join("context.db").to_string_lossy().into_owned();
    let (store, opened, worker) = NativeStore::start(path.clone(), home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let run = measured_run(&store, "/folded", 95).await;
    let folded = run.session_id.clone();
    let fresh = measured_run(&store, "/fresh", 32).await.session_id;
    let initial = store
        .session_context(folded.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(initial["session_scope"]["iter"], 1);
    let pressure = store.session_utilization(folded.clone()).await.unwrap();
    assert_eq!(pressure, Some(initial["session_utilization"].clone()));
    let turn_id = run.turn_id.clone();
    let (_, intents) = store
        .fold_session(run.clone(), 2, json!("t1/i1"), Some(json!("First step")))
        .await
        .unwrap()
        .unwrap();
    let warm = store.saved_folds(folded.clone()).await.unwrap().unwrap();
    assert!(std::ptr::eq(warm.intents(), intents.intents()));
    let sid = folded.clone();
    store
        .call(move |w| {
            let (revision, event) = w.db.fold_head(&sid)?;
            // Simulate a cached sibling with the same revision and a different event.
            let sibling = vis_engine::fold::FoldSnapshot::new(revision, Vec::new());
            w.fold_views.put_sized(
                &sid,
                (revision, event + 1),
                sibling.clone(),
                sibling.encoded_len(),
                Instant::now(),
            );
            Ok(())
        })
        .await
        .unwrap();
    let loaded = store.saved_folds(folded.clone()).await.unwrap().unwrap();
    assert_eq!(loaded.intents(), intents.intents());
    assert!(!std::ptr::eq(loaded.intents(), warm.intents()));
    let again = store.saved_folds(folded.clone()).await.unwrap().unwrap();
    assert!(std::ptr::eq(loaded.intents(), again.intents()));
    let intents = intents.intents();
    assert_eq!(intents.len(), 1);
    assert!(intents[0].scopes.contains("t1/i1"));
    store
        .call(move |w| {
            w.db.iteration_append(&db::NewIteration {
                turn_id,
                code: "second step".into(),
                ..Default::default()
            })
        })
        .await
        .unwrap();
    let before = read_pair(&store, &folded, &fresh).await;
    assert_eq!(before.0["session_root"], "/folded");
    assert_eq!(
        before.0["session_scope"],
        json!({"turn":1,"iter":2,"next_form":1})
    );
    let access = json!({"is_jailed":true});
    store.set_session_public(
        &folded,
        serde_json::Map::from_iter([("session_access".into(), access.clone())]),
    );
    let live = read_pair(&store, &folded, &fresh).await;
    assert_eq!(live.0["session_access"], access);
    assert_eq!(live.1, before.1);
    store.project_input(run.clone(), 41).await.unwrap();
    let projected = store
        .session_context(folded.clone())
        .await
        .unwrap()
        .unwrap();
    let pending = &projected["session_utilization"];
    assert_eq!(pending["projected_input_tokens"], 41);
    assert_eq!(pending["stale"], true);
    assert!(pending.get("hint").is_none());
    drop(store);
    worker.join().unwrap();

    let (store, opened, worker) = NativeStore::start(path, home.0.clone()).unwrap();
    opened.await.unwrap().unwrap();
    let after = read_pair(&store, &folded, &fresh).await;
    assert!(after.0.get("session_access").is_none());
    let restored = &after.0["session_utilization"];
    assert!(restored.get("projected_input_tokens").is_none());
    assert!(restored.get("hint").is_none());
    assert_eq!(after, before);
    let sid = folded.clone();
    let facts = store
        .call(move |w| w.db.session_pressure(&sid))
        .await
        .unwrap();
    assert!(facts.stale);
    let measurement = initial["session_utilization"].clone();
    assert_eq!(facts.measurement.as_ref(), Some(&measurement));
    assert_eq!(
        store
            .saved_folds(folded.clone())
            .await
            .unwrap()
            .unwrap()
            .intents(),
        intents
    );

    // A fresh count can match the pre-fold count and still clear staleness.
    assert!(store.save_pressure(run, measurement.clone()).await.unwrap());
    let refreshed = store.session_context(folded).await.unwrap().unwrap();
    assert_eq!(refreshed["session_utilization"], measurement);
    drop(store);
    worker.join().unwrap();
}
