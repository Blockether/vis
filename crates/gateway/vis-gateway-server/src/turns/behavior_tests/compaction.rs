use super::*;
use vis_store::{IterationStore, TurnStore, UsageStore};

const REQUEST: &str = "Which test failed in the last run?";
const SUMMARY: &str = "Only the parser test failed.";
const FAILURE: &str = "test parser ... FAILED";
const RECENT: &str = "Branch is clean";
const CAP: u64 = 2_880;

async fn measured_session(home: &Home, input: u64) -> (Harness, Rc<Script>, String) {
    let script = Rc::new(Script {
        input_limit: Some(3_200),
        ..Default::default()
    });
    script.measured.set(Some(input));
    let h = Harness::start(
        home,
        "compact.db",
        Scripted {
            script: script.clone(),
            titles: false,
        },
        "",
    )
    .await;
    let sid = h.session(Some("Test results")).await;
    let db = vis_store_sqlite::SqliteStore::open(home.0.join("compact.db")).unwrap();
    let turn = db
        .turn_create(&vis_store::NewTurn {
            session_id: sid.clone(),
            user_request: Some("Run the suite and check the branch".into()),
            ..Default::default()
        })
        .unwrap();
    // Folding the log alone should make enough room to keep the branch status.
    let log = format!("{FAILURE}\n{}", "test lexer ... ok\n".repeat(420));
    for (id, output) in [("suite", log.as_str()), ("status", RECENT)] {
        db.iteration_append(&vis_store::NewIteration {
            turn_id: turn.clone(),
            forms: vec![json!({
                "src":format!("{id}()"), "stdout":output,
                "tool_name":Runtime::default().tool_name, "tool_call_id":id
            })],
            ..Default::default()
        })
        .unwrap();
    }
    db.turn_finish(
        &turn,
        &vis_store::FinishTurn {
            status: Some(vis_store::TurnStatus::Done),
            iteration_count: Some(2),
            ..Default::default()
        },
    )
    .unwrap();

    // Measure the full replay through the provider before testing the next send.
    script.reply("Clean.");
    complete(&h, &sid, "Is the branch clean?").await;
    let pressure = db.session_pressure(&sid).unwrap();
    assert!(!pressure.stale);
    let sample = pressure.measurement.unwrap();
    assert_eq!(sample["latest_measured_input_tokens"], input);
    assert_eq!(sample["auto_compress_above"], CAP);
    assert_eq!(script.calls.borrow().len(), 1);
    script.measured.set(Some(500));
    script.rates.replace(Some(json!({"input":3,"output":15})));
    (h, script, sid)
}

async fn complete(h: &Harness, sid: &str, request: &str) {
    let receipt = h.submit(sid, json!({"request":request})).await;
    let tid = receipt["turn_id"].as_str().unwrap();
    h.until(async || status(h, sid, tid).await == "completed")
        .await;
}

#[test]
fn at_the_cap_settled_tools_are_summarized_before_the_first_send() {
    run(check_compaction(CAP));
}

#[test]
fn below_the_cap_settled_tools_stay_in_the_prompt() {
    run(check_compaction(CAP - 1));
}

async fn check_compaction(input: u64) {
    let home = Home::new();
    let (h, script, sid) = measured_session(&home, input).await;
    let compact = input >= CAP;
    if compact {
        script.reply(SUMMARY);
    }
    for request in [REQUEST, "What should I check next?"] {
        script.reply("Done.");
        complete(&h, &sid, request).await;
    }
    let saved = h.store.saved_folds(sid.clone()).await.unwrap().unwrap();
    let db = vis_store_sqlite::SqliteStore::open(home.0.join("compact.db")).unwrap();
    let usage = db.session_usage(&sid, false).unwrap().unwrap();
    h.stop().await;

    let calls = script.calls.borrow();
    let summaries = usize::from(compact);
    assert!(!calls[0].request.background);
    assert_eq!(calls[1].request.background, compact);
    assert_eq!(calls.len(), 3 + summaries);
    assert_eq!(saved.intents().len(), summaries);
    if compact {
        let evidence = serde_json::to_string(&calls[1].request.messages).unwrap();
        assert!(evidence.contains(FAILURE));
        assert!(!evidence.contains(RECENT));
        assert!(!evidence.contains(REQUEST));
        let intent = &saved.intents()[0];
        assert!(intent.turns.is_empty());
        assert!(intent.scopes.iter().map(String::as_str).eq(["t1/i1"]));
    }
    for call in &calls[1 + summaries..] {
        assert!(!call.request.background);
        let prompt = serde_json::to_string(&call.request.messages).unwrap();
        assert!(prompt.contains(REQUEST));
        assert!(prompt.contains(RECENT));
        assert_eq!(prompt.matches(FAILURE).count(), 1 - summaries);
        assert_eq!(prompt.matches(SUMMARY).count(), summaries);
    }
    assert_eq!(usage.iteration_count, 5);
    assert_eq!(usage.input_tokens, i64::try_from(input).unwrap() + 1_000);
    let cost = if compact { 0.0045 } else { 0.003 };
    assert!((usage.cost_usd - cost).abs() < 1e-9, "{}", usage.cost_usd);
}

#[test]
fn competing_fold_during_summary_prevents_stale_dispatch() {
    run(async {
        let home = Home::new();
        let (h, script, sid) = measured_session(&home, CAP).await;
        script.hold(SUMMARY);
        script.reply("Done.");
        let receipt = h.submit(&sid, json!({"request":REQUEST})).await;
        let tid = receipt["turn_id"].as_str().unwrap();
        h.until(async || script.calls.borrow().len() >= 2).await;
        let call = script.calls.borrow()[1].clone();
        assert!(call.request.background);
        let (_, winner) = h
            .store
            .fold_session(
                call.run,
                call.iteration,
                json!("t1/i1"),
                Some(json!("Manual review")),
            )
            .await
            .unwrap()
            .unwrap();
        script.release.notify_one();
        h.until(async || matches!(status(&h, &sid, tid).await.as_str(), "failed" | "completed"))
            .await;
        assert_eq!(status(&h, &sid, tid).await, "failed");
        let saved = h.store.saved_folds(sid).await.unwrap().unwrap();
        h.stop().await;

        assert_eq!(saved.intents(), winner.intents());
        assert_eq!(
            script.calls.borrow().len(),
            2,
            "stale input reached the model"
        );
    });
}
