//! One cut in the history: a summary of the old part and the recent part word for word.
use super::*;
use vis_engine::request_health::estimate_input;
use vis_gateway_core::store::Store as _;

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
    start(Script {
        tool_output: output,
        ..Default::default()
    })
    .await
}

/// Every call returns about 3000 tokens, every summary is `FIRST`, and the provider counts
/// each request.
async fn long_steps(count: fn(&canonical::CanonicalRequest) -> u64) -> Case {
    start(Script {
        tool_output: Some("line of output\n".repeat(800)),
        compact: Some(FIRST),
        count: Some(count),
        ..Default::default()
    })
    .await
}

async fn start(script: Script) -> Case {
    let home = Home::new();
    let script = Rc::new(Script {
        input_limit: Some(LIMIT),
        ..script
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
        self.talk_words(turns, 400);
    }

    /// Settled turns with this many words in each question and in each answer.
    fn talk_words(&self, turns: std::ops::RangeInclusive<usize>, words: usize) {
        for turn in turns {
            let id = self
                .db
                .turn_create(&vis_store::NewTurn {
                    session_id: self.sid.clone(),
                    user_request: Some(format!("question-{turn}. {}", "word ".repeat(words))),
                    ..Default::default()
                })
                .unwrap();
            let answer = format!("answer-{turn}. {}", "word ".repeat(words));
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

    /// One turn with this many tool steps.
    async fn work(&self, steps: usize, request: &str) {
        for step in 1..=steps {
            self.script.call(&format!("step({step})"));
        }
        self.script.reply("Done.");
        complete(&self.h, &self.sid, request).await;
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
        let c = long_steps(estimate_input).await;
        c.work(20, "Rename every file").await;
        assert_eq!(c.script.summaries.borrow().len(), 1);
        let calls = c.script.calls.borrow().clone();
        let at = calls.iter().position(|call| text(call).contains(FIRST));
        let at = at.expect("the running turn was compacted");
        assert!(
            (15..=18).contains(&at),
            "{at}: the turn first fills the window"
        );
        let pairs = scenarios::check_pairs(&calls[at].request);
        assert_eq!(pairs, 6, "the recent part holds six steps");
        for call in &calls {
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

/// The history is longer than the window, so the summary is made in parts.
#[test]
fn a_model_with_a_smaller_window_compacts_after_the_refusal() {
    run(async {
        let c = start(Script {
            compact: Some(FIRST),
            ..Default::default()
        })
        .await;
        c.talk_words(1..=20, 200);
        c.script.refuse();
        c.script.reply("Done.");
        let body = json!({"request":"Continue","provider":"test","model":SMALL_MODEL});
        let receipt = c.h.submit(&c.sid, body).await;
        let tid = receipt["turn_id"].as_str().unwrap().to_owned();
        c.h.until(async || status(&c.h, &c.sid, &tid).await == "completed")
            .await;

        let summaries = c.script.summaries.borrow().clone();
        assert!(summaries.len() > 1);
        for (index, call) in summaries.iter().enumerate() {
            assert!(call.request.background);
            assert_eq!(call.route.as_ref().unwrap().model, SMALL_MODEL);
            // 1.6 tokens for each unit of the estimate, as for the newer Claude models.
            assert!(estimate_input(&call.request) * 8 / 5 <= 3_200, "{index}");
            assert_eq!(text(call).contains(FIRST), index > 0, "{index}");
        }
        let evidence: String = summaries.iter().map(text).collect();
        let retry = c.sent(1);
        assert_eq!(retry.attempt, 1);
        let next = text(&retry);
        assert!(next.contains(FIRST) && next.contains("question-20. "));
        assert!(
            !next.contains("question-18. "),
            "half of the free room stays"
        );
        for turn in 1..=20 {
            for side in ["question", "answer"] {
                let name = format!("{side}-{turn}. ");
                let found = evidence.matches(&name).count() + next.matches(&name).count();
                assert_eq!(found, 1, "{name}");
            }
        }
        let words = evidence.matches("word ").count() + next.matches("word ").count();
        assert_eq!(words, 40 * 200, "no text is lost");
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

#[test]
fn a_fold_inside_a_turn_keeps_the_live_context() {
    run(async {
        let c = long_steps(estimate_input).await;
        let view = json!({"id":"cccccccc-0000-4000-8000-000000000003","session_id":c.sid,
            "placement":"attachment","agent_note":"REVIEW NOTE"});
        let row = vis_gateway_core::views::ViewRecord {
            owner: vis_gateway_core::views::Owner::Extension("build".into()),
            view,
            result: None,
            reload: None,
            logs: Default::default(),
        };
        c.h.store.view_put(row).await.unwrap();
        c.work(20, "Rename every file").await;
        assert_eq!(c.script.summaries.borrow().len(), 1);
        let calls = c.script.calls.borrow().clone();
        assert!(calls.iter().any(|call| text(call).contains(FIRST)));
        for call in &calls {
            let notes = text(call).matches("REVIEW NOTE").count();
            assert_eq!(notes, 1, "step {}", call.iteration);
        }
        c.h.stop().await;
    });
}

/// The request of a split turn never folds. With it, each summary would free one step.
#[test]
fn a_large_fixed_part_does_not_pay_for_a_summary_at_each_step() {
    run(async {
        let c = long_steps(estimate_input).await;
        c.work(30, &"word ".repeat(32_000)).await;
        assert_eq!(c.script.summaries.borrow().len(), 0);
        c.h.stop().await;
    });
}

#[test]
fn a_smaller_recent_part_makes_room_for_the_fixed_part() {
    run(async {
        // 1.6 tokens for each unit of the estimate, as for the newer Claude models.
        let c = long_steps(|request| estimate_input(request) * 8 / 5).await;
        c.work(30, &"word ".repeat(8_000)).await;
        let calls = c.script.calls.borrow().clone();
        let sizes: Vec<_> = calls
            .iter()
            .map(|call| estimate_input(&call.request) * 8 / 5)
            .collect();
        assert!(sizes.iter().all(|size| *size < FULL + 6_000), "{sizes:?}");
        let folds = sizes.windows(2).filter(|pair| pair[1] < pair[0]).count();
        assert_eq!(folds, c.script.summaries.borrow().len());
        assert!((3..=8).contains(&folds), "{folds}: {sizes:?}");
        c.h.stop().await;
    });
}

#[test]
fn a_summary_that_frees_nothing_is_not_repeated() {
    run(async {
        let c = long_steps(|_| FULL).await;
        c.work(30, "Rename every file").await;
        assert_eq!(c.script.summaries.borrow().len(), 1);
        c.h.stop().await;
    });
}

#[test]
fn a_second_summary_still_names_the_hidden_images() {
    use vis_store::{IterationStore, TurnStore};
    run(async {
        let c = case(None).await;
        let picture = |name: &str| {
            let turn =
                c.db.turn_create(&vis_store::NewTurn {
                    session_id: c.sid.clone(),
                    user_request: Some("Draw".into()),
                    ..Default::default()
                })
                .unwrap();
            c.db.iteration_append(&vis_store::NewIteration {
                turn_id: turn.clone(),
                attachments: vec![replay_png(name)],
                ..Default::default()
            })
            .unwrap();
            let done = vis_store::FinishTurn {
                status: Some(vis_store::TurnStatus::Done),
                ..Default::default()
            };
            c.db.turn_finish(&turn, &done).unwrap();
        };
        let named = |gist: &str| -> Vec<String> {
            let (_, ids) = gist.split_once("Image IDs (not shown): ").unwrap();
            ids.split(", ").map(str::to_owned).collect()
        };
        picture("one.png");
        c.talk(2..=40);
        c.fill().await;
        c.script.reply(FIRST);
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Continue").await;
        let first = named(c.folds().await[0].gist.as_deref().unwrap());
        assert_eq!(first.len(), 1);
        picture("two.png");
        c.talk(44..=70);
        c.fill().await;
        c.script.reply(SECOND);
        c.script.reply("Done.");
        complete(&c.h, &c.sid, "Finish").await;
        let second = named(c.folds().await[0].gist.as_deref().unwrap());
        assert_eq!(second.len(), 2, "{second:?}");
        assert!(second.contains(&first[0]));
        c.h.stop().await;
    });
}
