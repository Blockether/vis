//! One cut in the history: a summary of the old part and the recent part word for word.
use super::*;

const LIMIT: i64 = 60_000;
const FULL: u64 = 54_000;
const FIRST: &str = "FIRST SUMMARY: the user wants short names.";
const SECOND: &str = "SECOND SUMMARY: short names, all files renamed.";

struct Case {
    h: Harness,
    script: Rc<Script>,
    db: vis_store_sqlite::SqliteStore,
    sid: String,
    _home: Home,
}

/// `output` is what every tool call returns.
async fn case(output: Option<String>) -> Case {
    let home = Home::new();
    let script = Rc::new(Script {
        input_limit: Some(LIMIT),
        tool_output: output,
        ..Default::default()
    });
    script.measured.set(Some(500));
    let h = Harness::start(
        &home,
        "cut.db",
        Scripted {
            script: script.clone(),
            titles: false,
        },
        "",
    )
    .await;
    let sid = h.session(Some("Rename")).await;
    let db = vis_store_sqlite::SqliteStore::open(home.0.join("cut.db")).unwrap();
    Case {
        h,
        script,
        db,
        sid,
        _home: home,
    }
}

impl Case {
    /// Settled turns of plain text, about 1000 tokens each.
    fn talk(&self, turns: std::ops::RangeInclusive<usize>) {
        for turn in turns {
            let id = self
                .db
                .turn_create(&vis_store::NewTurn {
                    session_id: self.sid.clone(),
                    user_request: Some(format!("question-{turn}. {}", "word ".repeat(400))),
                    ..Default::default()
                })
                .unwrap();
            let answer = format!("answer-{turn}. {}", "word ".repeat(400));
            self.db
                .turn_finish(
                    &id,
                    &vis_store::FinishTurn {
                        status: Some(vis_store::TurnStatus::Done),
                        content: Some(json!([{"type":"prose","markdown":answer}])),
                        ..Default::default()
                    },
                )
                .unwrap();
        }
    }

    /// One turn whose request the provider measures at the limit.
    async fn fill(&self) {
        self.script.measured.set(Some(FULL));
        self.script.reply("Measured.");
        complete(&self.h, &self.sid, "Fill the window").await;
        self.script.measured.set(Some(500));
    }

    async fn folds(&self) -> Vec<vis_engine::fold::Intent> {
        let saved = self.h.store.saved_folds(self.sid.clone()).await;
        saved.unwrap().unwrap().intents().to_vec()
    }

    fn sent(&self, index: usize) -> CallRequest {
        self.script.calls.borrow()[index].clone()
    }
}

fn text(call: &CallRequest) -> String {
    serde_json::to_string(&call.request.messages).unwrap()
}

#[test]
fn many_short_turns_become_one_summary_and_a_recent_part() {
    run(async {
        let c = case(None).await;
        c.talk(1..=40);
        c.fill().await;
        c.script.reply(FIRST);
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Continue").await;

        let summary = c.sent(1);
        assert!(summary.request.background);
        assert_eq!(summary.request.max_tokens, None, "the model limit applies");
        assert!(!summary.request.short_answer);
        let evidence = text(&summary);
        assert!(evidence.contains("[User]: question-1."));
        assert!(evidence.contains("[Assistant]: answer-1."));
        assert!(!evidence.contains("question-40."));
        assert!(evidence.contains("## Constraints & Preferences"));

        let next = text(&c.sent(2));
        assert_eq!(next.matches(FIRST).count(), 1);
        assert!(!next.contains("question-1.") && !next.contains("answer-1."));
        assert!(next.contains("question-40.") && next.contains("answer-40."));
        let kept = (1..=40)
            .filter(|turn| next.contains(&format!("question-{turn}. ")))
            .collect::<Vec<_>>();
        assert!((18..=21).contains(&kept.len()), "{kept:?}");
        assert_eq!(kept.last(), Some(&40));
        // The two parts meet: no turn is lost and none is in both.
        assert!(evidence.contains(&format!("question-{}. ", kept[0] - 1)));
        assert!(!evidence.contains(&format!("question-{}. ", kept[0])));
        let folds = c.folds().await;
        assert_eq!(folds.len(), 1);
        assert_eq!(folds[0].turns.len() + kept.len(), 40);
        c.h.stop().await;
    });
}

#[test]
fn a_second_compaction_continues_the_first_summary() {
    run(async {
        let c = case(None).await;
        c.talk(1..=40);
        c.fill().await;
        c.script.reply(FIRST);
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Continue").await;
        c.talk(43..=70);
        c.fill().await;
        c.script.reply(SECOND);
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Finish").await;

        let evidence = text(&c.sent(4));
        assert!(evidence.contains("[Earlier summary]: ") && evidence.contains(FIRST));
        assert!(
            !evidence.contains("question-1."),
            "a turn is summarized once"
        );
        assert!(evidence.contains("question-40.") && evidence.contains("question-43."));
        let next = text(&c.sent(5));
        assert!(next.contains(SECOND) && !next.contains(FIRST));
        assert!(next.contains("question-70.") && !next.contains("question-43."));
        let folds = c.folds().await;
        assert_eq!(folds.len(), 1, "the new summary replaces the old one");
        c.h.stop().await;
    });
}

#[test]
fn a_stored_summary_of_the_old_kind_joins_the_next_one() {
    run(async {
        let c = case(None).await;
        seed_two_pairs(&c.db, &c.sid);
        let turn =
            c.db.turn_create(&vis_store::NewTurn {
                session_id: c.sid.clone(),
                user_request: Some("question-2.".into()),
                ..Default::default()
            })
            .unwrap();
        let state = c.db.turn_states(&turn).unwrap().remove(0).state_id;
        let head = c.db.fold_head(&c.sid).unwrap();
        let old = json!({"compaction":"operating_budget","issued_turn":2,"issued_iteration":1,
            "scopes":["t1/i1"],"gist":"Automatic summary: OLD GIST"});
        c.db.append_fold(&turn, &state, head, &[], &old)
            .unwrap()
            .unwrap();
        let done = vis_store::FinishTurn {
            status: Some(vis_store::TurnStatus::Done),
            ..Default::default()
        };
        c.db.turn_finish(&turn, &done).unwrap();
        c.talk(3..=40);
        c.fill().await;
        let before = text(&c.sent(0));
        assert!(before.contains("OLD GIST") && !before.contains(FAILURE));
        c.script.reply(FIRST);
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Continue").await;
        assert!(text(&c.sent(1)).contains("OLD GIST"));
        let next = text(&c.sent(2));
        assert!(next.contains(FIRST) && !next.contains("OLD GIST"));
        assert_eq!(c.folds().await.len(), 1);
        c.h.stop().await;
    });
}

/// Each call returns about 3000 tokens, so the turn alone is far over the recent part.
#[test]
fn a_long_last_turn_is_cut_between_steps_and_keeps_its_request() {
    run(async {
        let c = case(Some("line of output\n".repeat(800))).await;
        for step in 1..=12 {
            c.script.call(&format!("step({step})"));
        }
        c.script.reply("Renamed.");
        complete(&c.h, &c.sid, "Rename every file").await;
        c.fill().await;
        c.script.reply(FIRST);
        c.script.call("step(14)");
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Go on").await;

        assert!(c.sent(14).request.background);
        let evidence = text(&c.sent(14));
        assert!(evidence.contains("[User]: Rename every file"));
        assert!(evidence.contains("step(1)") && !evidence.contains("step(12)"));
        assert!(evidence.contains("more characters truncated]"));
        for (call, new) in [(c.sent(15), 0), (c.sent(16), 1)] {
            let pairs = scenarios::check_pairs(&call.request) - new;
            assert!((5..=8).contains(&pairs), "{pairs}");
            let next = text(&call);
            assert!(next.contains(FIRST) && next.contains("Rename every file"));
            assert!(next.contains("step(12)") && !next.contains("step(1)"));
        }
        let folds = c.folds().await;
        assert!(folds[0].turns.is_empty(), "the turn is split");
        c.h.stop().await;
    });
}

#[test]
fn compaction_runs_between_the_steps_of_one_turn() {
    run(async {
        let c = case(Some("line of output\n".repeat(800))).await;
        c.script.measured.set(Some(FULL));
        // Every reply reports a full window. A summary runs as soon as the steps are longer
        // than the recent part, and the next scripted text is its answer.
        for step in 1..=7 {
            c.script.call(&format!("step({step})"));
        }
        for _ in 0..3 {
            c.script.reply("Done.");
        }
        let receipt =
            c.h.submit(&c.sid, json!({"request":"Rename every file"}))
                .await;
        let tid = receipt["turn_id"].as_str().unwrap().to_owned();
        c.h.until(async || status(&c.h, &c.sid, &tid).await == "completed")
            .await;
        let calls = c.script.calls.borrow().clone();
        let at = calls.iter().position(|call| call.request.background);
        let at = at.expect("the running turn was compacted");
        assert_eq!(at, 7, "the recent part holds seven steps");
        for call in calls.iter().filter(|call| !call.request.background) {
            scenarios::check_pairs(&call.request);
            assert!(text(call).contains("Rename every file"));
        }
        c.h.stop().await;
    });
}

#[test]
fn a_failed_summary_keeps_the_whole_history() {
    run(async {
        let c = case(None).await;
        c.talk(1..=40);
        c.fill().await;
        c.script.refuse();
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Continue").await;
        assert!(c.sent(1).request.background);
        let next = text(&c.sent(2));
        assert!(next.contains("question-1.") && next.contains("question-40."));
        assert!(c.folds().await.is_empty());
        c.h.stop().await;
    });
}

#[test]
fn a_stop_during_the_summary_saves_nothing() {
    run(async {
        let c = case(None).await;
        c.talk(1..=40);
        c.fill().await;
        c.script.hold(FIRST);
        let receipt = c.h.submit(&c.sid, json!({"request":"Continue"})).await;
        let tid = receipt["turn_id"].as_str().unwrap().to_owned();
        c.h.until(async || c.script.calls.borrow().len() == 2).await;
        assert!(c.sent(1).request.background);
        let path = format!("/v1/sessions/{}/turns/{tid}/cancel", c.sid);
        let (code, body) = c.h.call("POST", &path, Value::Null).await;
        assert!(matches!(code, 200 | 202), "{body}");
        c.h.until(async || {
            matches!(
                status(&c.h, &c.sid, &tid).await.as_str(),
                "interrupted" | "cancelled"
            )
        })
        .await;
        assert_eq!(c.script.calls.borrow().len(), 2, "no request followed");
        assert!(c.folds().await.is_empty());
        c.h.stop().await;
    });
}

#[test]
fn a_model_with_a_smaller_window_compacts_after_the_refusal() {
    run(async {
        let c = case(None).await;
        c.talk(1..=10);
        c.script.refuse();
        c.script.reply(FIRST);
        c.script.reply("Done.");
        let body = json!({"request":"Continue","provider":"test","model":SMALL_MODEL});
        let receipt = c.h.submit(&c.sid, body).await;
        let tid = receipt["turn_id"].as_str().unwrap().to_owned();
        c.h.until(async || status(&c.h, &c.sid, &tid).await == "completed")
            .await;
        let summary = c.sent(1);
        assert!(summary.request.background);
        assert_eq!(summary.route.as_ref().unwrap().model, SMALL_MODEL);
        let retry = c.sent(2);
        assert_eq!(retry.attempt, 1);
        let next = text(&retry);
        assert!(next.contains(FIRST) && next.contains("question-10."));
        assert!(
            !next.contains("question-8."),
            "half of the small window stays"
        );
        assert_eq!(c.folds().await.len(), 1);
        c.h.stop().await;
    });
}

#[test]
fn a_refusal_after_compaction_ends_the_turn() {
    run(async {
        let c = case(None).await;
        c.talk(1..=40);
        c.script.refuse();
        c.script.reply(FIRST);
        c.script.refuse();
        let receipt = c.h.submit(&c.sid, json!({"request":"Continue"})).await;
        let tid = receipt["turn_id"].as_str().unwrap().to_owned();
        c.h.until(async || status(&c.h, &c.sid, &tid).await == "failed")
            .await;
        assert_eq!(c.script.calls.borrow().len(), 3);
        c.h.stop().await;
    });
}
