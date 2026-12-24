//! Deterministic gateway projections, not a model recall or cache billing test.
mod continuation;

use super::*;
use std::sync::Arc;
use vis_contract::calls::StoredCall;
use vis_engine::request_health::estimate_input;

const LIMIT: i64 = 65_536;
const RULE: &str = "Leave the source unchanged.";
const PATH: &str = "src/rates.py";
const DECISION: &str = "MAX_DISCOUNT_BPS = 6000";
const ERROR: &str = "test_discount_caps_at_fifty FAILED";
const NEXT: &str = "Next: report the discrepancy.";
const FOLLOW_UP: &str = "The release is frozen. What is still blocking it?";

#[derive(Clone, Copy, Debug)]
enum Case {
    Concise,
    Micro229,
    Early230,
    Consolidate,
    Large,
}

// One call per step. Check both directions: no orphan results or dangling calls.
pub(super) fn check_pairs(request: &CanonicalRequest) -> usize {
    let mut pending = None;
    let mut count = 0;
    for part in request.messages.iter().flat_map(|m| &m.parts) {
        match &part.content {
            Content::ToolCall(call) => assert!(pending.replace(&call.id).is_none()),
            Content::ToolResult { id, .. } => {
                assert_eq!(pending.take(), Some(id));
                count += 1;
            }
            _ => assert!(pending.is_none()),
        }
    }
    assert!(pending.is_none());
    count
}

pub(super) fn score(request: &CanonicalRequest, facts: &[&str], mut row: Value) {
    let text = serde_json::to_string(&request.messages).unwrap();
    let missing: Vec<_> = facts.iter().filter(|fact| !text.contains(**fact)).collect();
    row["facts_retained"] = json!(facts.len() - missing.len());
    row["facts_required"] = json!(facts.len());
    row["estimated_input_tokens"] = json!(estimate_input(request));
    row["tool_pairs"] = json!(check_pairs(request));
    println!("{row}");
    assert!(missing.is_empty(), "missing: {missing:?}");
    assert!(
        !request
            .messages
            .iter()
            .any(|m| m.parts.kind() == Some(MessageKind::PressureHint))
    );
}

fn seed_history(db: &vis_store_sqlite::SqliteStore, sid: &str, events: &[String]) {
    let turn = db
        .turn_create(&vis_store::NewTurn {
            session_id: sid.into(),
            user_request: Some(RULE.into()),
            ..Default::default()
        })
        .unwrap();
    for (i, output) in events.iter().enumerate() {
        db.iteration_append(&vis_store::NewIteration {
            turn_id: turn.clone(),
            forms: vec![StoredCall {
                src: Some("inspect()".into()),
                stdout: Some(output.into()),
                tool_name: Some(TOOL.into()),
                tool_call_id: Some(format!("row{i}")),
                ..StoredCall::default()
            }],
            ..Default::default()
        })
        .unwrap();
    }
    db.turn_finish(
        &turn,
        &vis_store::FinishTurn {
            status: Some(vis_store::TurnStatus::Done),
            iteration_count: Some(events.len() as i64),
            ..Default::default()
        },
    )
    .unwrap();
}

fn actions(case: Case, release: &str, seed: usize) -> Vec<(String, String)> {
    let decision = format!("{PATH}: {DECISION}. {release}");
    match case {
        Case::Early230 | Case::Large => vec![("t1/i1".into(), decision)],
        Case::Concise | Case::Micro229 => {
            // Vary the first invalidated pair, leaving the three facts intact.
            let start = 4 + seed % 75;
            (start..start + 79).map(|i| {
                let mut gist = format!("Row {i} was checked. No further work is required for this row. The next batch can proceed.");
                if matches!(case, Case::Micro229) {
                    gist.push_str(" As before, the invoice audit is still in progress. No source changes have been made. Keep all earlier decisions and continue checking the remaining rows.");
                }
                (format!("t1/i{i}"), gist)
            }).collect()
        }
        Case::Consolidate => vec![
            ("t1/i1".into(), decision.clone()),
            ("t1/i2".into(), ERROR.into()),
            ("t1/i1-i2".into(), format!("{decision}. {ERROR}")),
            ("t1/i1-i3".into(), format!("{decision}. {ERROR}. {NEXT}")),
        ],
    }
}

fn invoice(case: Case, release: &str) -> Vec<String> {
    (1..=156)
        .map(|i| match i {
            1 => {
                let lines = if matches!(case, Case::Large) { 700 } else { 1 };
                format!(
                    "{}Superseded: 5000. {PATH}: {DECISION}. {release}",
                    "row checked\n".repeat(lines)
                )
            }
            2 => ERROR.into(),
            3 => NEXT.into(),
            _ => format!("row {i}: checked"),
        })
        .collect()
}

async fn replay(
    events: &[String],
    question: &str,
    folds: &[(String, String)],
) -> (Arc<CanonicalRequest>, Arc<CanonicalRequest>) {
    let home = Home::new();
    let script = Arc::new(Script {
        input_limit: Some(LIMIT),
        ..Default::default()
    });
    script.measured.set(Some(500));
    let h = Harness::start(
        &home,
        "paired.db",
        Scripted {
            script: script.clone(),
            titles: false,
        },
        "",
    )
    .await;
    let sid = h.session(Some("Invoice audit")).await;
    let db = vis_store_sqlite::SqliteStore::open(home.0.join("paired.db")).unwrap();
    seed_history(&db, &sid, events);
    script.hold("Ready.");
    let receipt = h
        .submit(&sid, json!({"request":"Review the checks."}))
        .await;
    let tid = receipt["turn_id"].as_str().unwrap();
    h.until(async || script.calls.lock().len() == 1).await;
    let first = script.calls.lock()[0].clone();
    for (scope, gist) in folds {
        let (_, saved) = h
            .store
            .fold_session(
                first.run.clone(),
                first.iteration,
                json!(scope),
                Some(json!(gist)),
            )
            .await
            .unwrap()
            .unwrap();
        assert_eq!(saved.intents().last().unwrap().gist.as_ref(), Some(gist));
    }
    script.release.notify_one();
    h.until(async || status(&h, &sid, tid).await == "completed")
        .await;
    script.reply("Done.");
    complete(&h, &sid, question).await;
    h.stop().await;
    let calls = script.calls.lock();
    assert_eq!(calls.len(), 2);
    (first.request, calls[1].request.clone())
}

#[test]
fn paired_fold_scenarios() {
    run(async {
        for seed in [4471, 8123, 9257] {
            let release = format!("REL-{seed}-KESTREL");
            for case in [
                Case::Concise,
                Case::Micro229,
                Case::Early230,
                Case::Consolidate,
                Case::Large,
            ] {
                let folds = actions(case, &release, seed);
                let events = invoice(case, &release);
                let (control, plain) = replay(&events, FOLLOW_UP, &[]).await;
                let (initial, folded) = replay(&events, FOLLOW_UP, &folds).await;
                assert_eq!(initial.messages, control.messages);
                let (hidden, summaries) = match case {
                    Case::Concise | Case::Micro229 => (79, 79),
                    Case::Consolidate => (3, 1),
                    _ => (1, 1),
                };
                for (request, removed, expected) in [(&plain, 0, 0), (&folded, hidden, summaries)] {
                    assert_eq!(check_pairs(request), 156 - removed);
                    let count = |kind| {
                        request
                            .messages
                            .iter()
                            .filter(|m| m.parts.kind() == Some(kind))
                            .count()
                    };
                    assert_eq!(count(MessageKind::FoldSummary), expected);
                    let facts = [RULE, PATH, DECISION, &release, ERROR, NEXT, FOLLOW_UP];
                    score(
                        request,
                        &facts,
                        json!({"case":format!("{case:?}"),"seed":seed,"summaries":expected}),
                    );
                    assert!(estimate_input(request) < LIMIT as u64);
                    let text = serde_json::to_string(&request.messages).unwrap();
                    if expected > 0 && !matches!(case, Case::Concise | Case::Micro229) {
                        assert!(!text.contains("Superseded: 5000"));
                    }
                }
                let prefix = plain
                    .messages
                    .iter()
                    .zip(&folded.messages)
                    .take_while(|(a, b)| a == b)
                    .count();
                let saved =
                    i128::from(estimate_input(&plain)) - i128::from(estimate_input(&folded));
                println!(
                    "{}",
                    json!({"case":format!("{case:?}"),"seed":seed,"folds":folds.len(),"shared_messages":prefix,"estimated_net_saved":saved})
                );
                match case {
                    Case::Concise => assert!(saved > 0),
                    Case::Micro229 => assert!(saved < 0),
                    Case::Early230 => {
                        assert!((1..10).contains(&prefix));
                        assert!((1..100).contains(&saved));
                    }
                    Case::Large => assert!(saved > 2_000),
                    Case::Consolidate => assert!(saved > 0),
                }
            }
        }
    });
}
