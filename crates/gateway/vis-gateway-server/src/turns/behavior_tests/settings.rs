//! The settings of a session in the model calls of its turns.

use super::*;
use vis_contract::turns::{CodexFastMode, CodexSpeed, ReasoningEffort, TurnFeatures};

/// Exact thinking levels instead of light, balanced and deep.
const EXACT: &str = "toggles: {simplified_thinking_modes: false}\n";

/// Save a setting as the clients do. `--toggles` of `vis -p` sends this body for a session.
async fn save(h: &Harness, scope: &str, target: Option<&str>, id: &str, value: Value) {
    let body = json!({"scope":scope,"target_id":target,"id":id,"action":"value","value":value});
    let (code, saved) = h.call("POST", "/v1/settings", body).await;
    assert_eq!(code, 200, "{saved}");
}

/// The call that the model gets for one turn with `body`, without the field that each turn sets.
async fn turn_call(h: &Harness, script: &Script, sid: &str, body: Value) -> CallRequest {
    script.reply("Done.");
    let turn = h.submit(sid, body).await;
    let tid = turn["turn_id"].as_str().unwrap();
    h.until(async || status(h, sid, tid).await == "completed")
        .await;
    let mut call = script.calls.lock().last().unwrap().clone();
    call.turn_features.as_mut().unwrap().thinking_display = None;
    call
}

fn plain() -> Value {
    json!({"request":"hello"})
}

#[test]
fn a_call_has_the_settings_that_its_session_shows() {
    let speed = |speed| TurnFeatures {
        codex_fast_mode: Some(CodexFastMode::Text(speed)),
        ..TurnFeatures::default()
    };
    let effort = |effort| TurnFeatures {
        reasoning_effort: Some(effort),
        ..TurnFeatures::default()
    };
    let refusal = TurnFeatures {
        refusal_fallback: Some(false),
        ..TurnFeatures::default()
    };
    let provider = TurnFeatures {
        provider_fallback: Some(false),
        ..TurnFeatures::default()
    };
    let none = TurnFeatures::default;
    #[rustfmt::skip]
    let cases = [
        ("{}", "session", "reasoning_level", json!("deep"), Some("deep"), none()),
        // The session shows light, balanced and deep, not this one.
        ("{}", "session", "reasoning_effort", json!("xhigh"), None, none()),
        (EXACT, "session", "reasoning_effort", json!("xhigh"), None, effort(ReasoningEffort::Xhigh)),
        // A model without exact levels keeps the simple one.
        (EXACT, "session", "reasoning_level", json!("quick"), Some("quick"), effort(ReasoningEffort::Medium)),
        ("{}", "session", "codex_fast_mode", json!("ultrafast"), None, speed(CodexSpeed::Ultrafast)),
        ("{}", "session", "refusal_fallback", json!(false), None, refusal.clone()),
        ("{}", "session", "provider_fallback", json!(false), None, provider.clone()),
        ("{}", "project", "provider_fallback", json!(false), None, provider),
        ("{}", "global", "refusal_fallback", json!(false), None, refusal),
    ];
    run(async {
        for (config, scope, id, value, level, features) in cases {
            let home = Home::new();
            let script = Arc::new(Script::default());
            let factories = Scripted {
                script: script.clone(),
                titles: false,
            };
            let h = Harness::start(&home, factories, config).await;
            let sid = h.session(Some("Settings")).await;
            if config == "{}" {
                let call = turn_call(&h, &script, &sid, plain()).await;
                assert_eq!(call.reasoning_default, None, "nobody chose a value");
                assert_eq!(*call.features(), none(), "nobody chose a value");
            }
            let (_, row) = h
                .call("GET", &format!("/v1/sessions/{sid}"), Value::Null)
                .await;
            let target = match scope {
                "session" => Some(sid.as_str()),
                "project" => Some(row["project_id"].as_str().unwrap()),
                _ => None,
            };
            save(&h, scope, target, id, value).await;
            let call = turn_call(&h, &script, &sid, plain()).await;
            assert_eq!(call.reasoning_default.as_deref(), level, "{scope} {id}");
            assert_eq!(*call.features(), features, "{scope} {id}");
            h.stop().await;
        }
    });
}

#[test]
fn a_turn_that_names_a_value_wins_over_the_settings() {
    run(async {
        let home = Home::new();
        let script = Arc::new(Script::default());
        let factories = Scripted {
            script: script.clone(),
            titles: false,
        };
        let h = Harness::start(&home, factories, EXACT).await;
        let sid = h.session(Some("Settings")).await;
        for (id, value) in [
            ("reasoning_level", json!("deep")),
            ("reasoning_effort", json!("max")),
            ("codex_fast_mode", json!("fast")),
            ("refusal_fallback", json!(false)),
            ("provider_fallback", json!(false)),
        ] {
            save(&h, "session", Some(&sid), id, value).await;
        }
        let named = json!({"codex_fast_mode":"normal","refusal_fallback":true,
            "provider_fallback":true});
        let body = json!({"request":"hello","reasoning_default":"quick","turn_features":named});
        let call = turn_call(&h, &script, &sid, body).await;
        assert_eq!(call.reasoning_default.as_deref(), Some("quick"));
        assert_eq!(json!(call.features()), named);

        let body = json!({"request":"hello","turn_features":{"reasoning_effort":"low"},
            "extra_body":{"service_tier":"default"}});
        let call = turn_call(&h, &script, &sid, body).await;
        assert_eq!(call.reasoning_default, None);
        assert_eq!(call.features().reasoning_effort, Some(ReasoningEffort::Low));
        assert_eq!(call.features().codex_fast_mode, None);
        h.stop().await;
    });
}

/// Another value changes the prefix that the provider has in its cache.
#[test]
fn a_new_setting_waits_for_the_next_turn() {
    run(async {
        let home = Home::new();
        let tools = Arc::<steps::Held>::default();
        let script = Arc::new(Script {
            tool_output: Some("read".into()),
            tools: Some(tools.clone()),
            ..Default::default()
        });
        let h = steps::harness(&home, script.clone()).await;
        let sid = h.session(Some("Settings")).await;
        save(&h, "session", Some(&sid), "reasoning_level", json!("deep")).await;
        script.reply("Start.");
        script.reply("Done.");
        let turn = h.submit(&sid, plain()).await;
        let tid = turn["turn_id"].as_str().unwrap();
        h.until(async || tools.started.load(Ordering::SeqCst) == 1)
            .await;
        save(&h, "session", Some(&sid), "reasoning_level", json!("quick")).await;
        tools.release.notify_one();
        h.until(async || status(&h, &sid, tid).await == "completed")
            .await;
        turn_call(&h, &script, &sid, plain()).await;
        let levels: Vec<_> = {
            let calls = script.calls.lock();
            calls.iter().map(|c| c.reasoning_default.clone()).collect()
        };
        assert_eq!(
            levels,
            ["deep", "deep", "quick"].map(|level| Some(level.to_owned()))
        );
        h.stop().await;
    });
}

#[test]
fn a_child_has_its_own_settings() {
    run(async {
        let home = Home::new();
        let script = Arc::new(Script::default());
        let h = steps::harness(&home, script.clone()).await;
        let leader = h.session(Some("Leader")).await;
        save(
            &h,
            "session",
            Some(&leader),
            "reasoning_level",
            json!("deep"),
        )
        .await;
        let checkpoint = json!(DelegationCheckpoint::from_messages(&[text_message(
            Role::User,
            "Inherited.",
        )]));
        let child = child_of(&h, &leader, checkpoint.to_string()).await;
        let call = turn_call(&h, &script, &child, plain()).await;
        assert_eq!(call.reasoning_default, None);
        save(
            &h,
            "session",
            Some(&child),
            "reasoning_level",
            json!("quick"),
        )
        .await;
        let call = turn_call(&h, &script, &child, plain()).await;
        assert_eq!(call.reasoning_default.as_deref(), Some("quick"));
        h.stop().await;
    });
}

/// The summary of the history runs on the route that it names, but as the session wants it.
#[test]
fn a_summary_has_the_settings_of_its_turn() {
    run(async {
        let home = Home::new();
        let script = Arc::new(Script {
            overflow_first: true,
            compact: Some("Earlier work settled."),
            ..Default::default()
        });
        script.measured.set(Some(500));
        let h = steps::harness(&home, script.clone()).await;
        let sid = h.session(None).await;
        seed_settled_tool_pair(&home, &sid);
        for (id, value) in [
            ("reasoning_level", json!("deep")),
            ("codex_fast_mode", json!("fast")),
            ("provider_fallback", json!(false)),
        ] {
            save(&h, "session", Some(&sid), id, value).await;
        }
        turn_call(&h, &script, &sid, plain()).await;
        h.stop().await;
        let summaries = script.summaries.lock();
        let [summary] = summaries.as_slice() else {
            panic!("the summary ran {} times", summaries.len());
        };
        assert_eq!(summary.reasoning_default.as_deref(), Some("deep"));
        let features = json!({"codex_fast_mode":"fast","provider_fallback":false});
        assert_eq!(json!(summary.features()), features);
    });
}
