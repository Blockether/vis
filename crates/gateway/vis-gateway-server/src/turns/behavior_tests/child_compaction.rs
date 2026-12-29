//! Child requests use their own pressure and fold state, not the parent's.
use super::{DelegationCheckpoint, MessageKind, Role, pressure_message, text_message};
use crate::turns::behavior_tests::{Harness, Home, Script, Scripted, TOOL, child_of, run, status};
use serde_json::json;
use std::sync::Arc;
use vis_contract::{agents::AgentStatus, calls::StoredCall, folds::Intent};
use vis_engine::context::{Budget, pressure_hint};
use vis_gateway_core::store::Store;
use vis_llm_providers::canonical::Content;
use vis_store::{FinishTurn, IterationStore, NewIteration, NewTurn, TurnStatus, TurnStore};

async fn completed(h: &Harness, sid: &str, request: &str) {
    let receipt = h.submit(sid, json!({"request": request})).await;
    let tid = receipt["turn_id"].as_str().unwrap();
    h.until(async || status(h, sid, tid).await == "completed")
        .await;
}

async fn resume(h: &Harness, sid: &str, at: u64) {
    h.until(async || {
        h.store.agent_get(sid.into()).await.unwrap().unwrap().status == AgentStatus::Completed
    })
    .await;
    assert!(
        h.store
            .agent_resume(sid.into(), 1, at)
            .await
            .unwrap()
            .is_some()
    );
}

fn sent(script: &Script, index: usize) -> String {
    vis_codec::json::to_string(&script.calls.lock()[index].request.messages).unwrap()
}

#[test]
fn child_discards_parent_pressure_and_uses_its_own_warning_after_resume() {
    run(async {
        let home = Home::new();
        let script = Arc::new(Script::default());
        script.measured.set(Some(300));
        let h = Harness::start(
            &home,
            Scripted {
                script: script.clone(),
                titles: false,
            },
            "{}",
        )
        .await;
        let parent = h.session(Some("Parent")).await;
        let parent_hint = |used, can_fold: bool| {
            let budget = Budget {
                model_input_limit: 10000,
                auto_compress_above: 9000,
            };
            text_message(
                Role::User,
                pressure_hint(used, budget, || {
                    can_fold.then(|| "session.fold(PARENT_SCOPE)".into())
                })
                .unwrap(),
            )
            .with_kind(MessageKind::PressureHint)
        };
        let mut history = vec![
            text_message(Role::User, "Relevant parent work").with_kind(MessageKind::UserRequest),
            text_message(Role::User, "Saved parent fact").with_kind(MessageKind::FoldSummary),
        ];
        history.extend((0..8).map(|_| parent_hint(9100, true)));
        history.push(parent_hint(9100, false));
        let checkpoint =
            vis_codec::json::to_string(&DelegationCheckpoint::from_messages(&history)).unwrap();
        let child = child_of(&h, &parent, checkpoint).await;

        script.measured.set(Some(675));
        script.reply("Child finding");
        completed(&h, &child, "Start").await;
        let first = sent(&script, 0);
        assert!(first.contains("Relevant parent work"));
        assert!(first.contains("Saved parent fact"));
        assert!(first.contains("PARENT-MEMORY"));
        assert!(!first.contains("PARENT_SCOPE"));
        assert!(!first.contains("Keep tool output small."));

        for (index, used, warning) in [
            (1, 810, "FOLD SOON"),
            (2, 901, "FOLD NOW"),
            (3, 300, "ACTION REQUIRED"),
        ] {
            resume(&h, &child, 2000 + index as u64).await;
            script.measured.set(Some(used));
            script.reply("Child follow-up answer");
            completed(&h, &child, "Continue").await;
            let prompt = sent(&script, index);
            assert!(prompt.contains("Child finding"));
            // The context of the parent stays where it was, so the prompt cache holds.
            assert!(prompt.contains("Relevant parent work"));
            assert!(prompt.contains("Saved parent fact"));
            assert!(!prompt.contains("PARENT_SCOPE"));
            let calls = script.calls.lock();
            let hints: Vec<_> = calls[index]
                .request
                .messages
                .iter()
                .flat_map(|m| &m.parts)
                .filter_map(|part| match &part.content {
                    Content::Text { text } if pressure_message(text) => Some(text.as_str()),
                    _ => None,
                })
                .collect();
            assert_eq!(hints.len(), 1, "{hints:?}");
            assert!(hints[0].starts_with(warning), "{hints:?}");
        }
        let db = home.db();
        assert!(db.session_pressure(&parent).unwrap().measurement.is_none());
        let measurement = db.session_pressure(&child).unwrap().measurement.unwrap();
        assert_eq!(measurement.latest_measured_input_tokens, Some(300));
        assert_eq!(measurement.model_input_limit, Some(1000));
        assert_eq!(measurement.auto_compress_above, Some(900));
        h.stop().await;
    });
}

#[test]
fn resumed_child_rescues_its_own_history_without_writing_parent_folds() {
    run(async {
        let home = Home::new();
        let script = Arc::new(Script {
            overflow_first: true,
            compact: Some("CHILD_RESCUE_GIST"),
            ..Default::default()
        });
        script.measured.set(Some(300));
        let h = Harness::start(
            &home,
            Scripted {
                script: script.clone(),
                titles: false,
            },
            "{}",
        )
        .await;
        let parent = h.session(Some("Parent")).await;
        let checkpoint =
            vis_codec::json::to_string(&DelegationCheckpoint::from_messages(&[text_message(
                Role::User,
                "PARENT_CHECKPOINT_ONLY",
            )]))
            .unwrap();
        let child = child_of(&h, &parent, checkpoint).await;
        let db = home.db();
        let turn = db
            .turn_create(&NewTurn {
                session_id: child.clone(),
                user_request: Some("Earlier child task".into()),
                ..Default::default()
            })
            .unwrap();
        db.iteration_append(&NewIteration {
            turn_id: turn.clone(),
            forms: vec![StoredCall {
                src: Some("read()".into()),
                stdout: Some("all tests pass".into()),
                tool_name: Some(TOOL.into()),
                tool_call_id: Some("read".into()),
                ..StoredCall::default()
            }],
            ..Default::default()
        })
        .unwrap();
        db.turn_finish(
            &turn,
            &FinishTurn {
                status: Some(TurnStatus::Done),
                iteration_count: Some(1),
                ..Default::default()
            },
        )
        .unwrap();
        let parent_turn = db
            .turn_create(&NewTurn {
                session_id: parent.clone(),
                ..Default::default()
            })
            .unwrap();
        let parent_state = &db.turn_states(&parent_turn).unwrap()[0].state_id;
        let parent_intent = Intent {
            issued_turn: 1,
            issued_iteration: Some(2),
            scopes: ["t1/i1".into()].into(),
            gist: Some("PARENT_ONLY_FOLD".into()),
            ..Intent::default()
        };
        assert!(
            db.append_fold(
                &parent_turn,
                parent_state,
                db.fold_head(&parent).unwrap(),
                &[],
                &parent_intent
            )
            .unwrap()
            .is_some()
        );
        let parent_folds = db.fold_snapshot(&parent).unwrap();
        let (before, _) = db.fold_snapshot(&child).unwrap();
        assert!(
            h.store
                .agent_resume(child.clone(), 1, 2000)
                .await
                .unwrap()
                .is_some()
        );
        script.reply("Rescue done");
        completed(&h, &child, "Recover").await;
        assert_eq!(script.summaries.lock().len(), 1);
        assert!(sent(&script, 0).contains("all tests pass"));
        assert!(sent(&script, 0).contains("PARENT_CHECKPOINT_ONLY"));
        assert!(sent(&script, 1).contains("CHILD_RESCUE_GIST"));
        assert!(!sent(&script, 1).contains("all tests pass"));
        assert!(!sent(&script, 1).contains("PARENT_ONLY_FOLD"));
        assert_eq!(db.fold_snapshot(&parent).unwrap(), parent_folds);
        let (after, facts) = db.fold_snapshot(&child).unwrap();
        assert_ne!(before, after);
        let intent = &facts.intents[0];
        assert_eq!(intent.scopes, ["t1/i1".to_owned()].into());
        assert_eq!(intent.gist.as_deref(), Some("CHILD_RESCUE_GIST"));

        resume(&h, &child, 2001).await;
        script.reply("Next done");
        completed(&h, &child, "Next").await;
        assert!(sent(&script, 2).contains("CHILD_RESCUE_GIST"));
        assert!(!sent(&script, 2).contains("all tests pass"));
        h.stop().await;
    });
}
