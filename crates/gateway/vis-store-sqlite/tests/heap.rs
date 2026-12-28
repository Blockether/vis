//! The heap requests of the reads that run in each step of a turn.

use serde_json::json;
use vis_contract::{
    calls::StoredCall, context::Utilization, sessions::SessionGoal, usage::StoredHealth,
};
use vis_store::*;
use vis_store_sqlite::SqliteStore;
use vis_testkit::heap::{Counting, Used, used};

#[global_allocator]
static HEAP: Counting = Counting;

const STEPS: usize = 200;

/// A session with one long turn. Each step has a large result.
fn long_turn() -> (SqliteStore, String, String) {
    let db = SqliteStore::memory().unwrap();
    let sid = db
        .session_create(&NewSession {
            root: "/work".into(),
            title: Some("Work".into()),
            ..Default::default()
        })
        .unwrap();
    let turn = db
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("Do it.".into()),
            ..Default::default()
        })
        .unwrap();
    for step in 0..STEPS {
        let call: StoredCall = serde_json::from_value(json!({
            "src": "print(1)\n".repeat(50),
            "tool_name": "py3",
            "tool_call_id": format!("call_{step}"),
            "stdout": "word ".repeat(1600),
        }))
        .unwrap();
        db.iteration_append(&NewIteration {
            turn_id: turn.clone(),
            code: "print(1)\n".repeat(50),
            forms: vec![call],
            assistant_prose: Some("I look.".into()),
            llm_full_duration_ms: Some(1000),
            tokens: Some(Tokens {
                input: Some(1000),
                output: Some(50),
                ..Tokens::default()
            }),
            request_health: Some(StoredHealth {
                model_input_limit: Some(200_000),
                budget_tokens: Some(180_000),
                ..StoredHealth::default()
            }),
            ..Default::default()
        })
        .unwrap();
    }
    (db, sid, turn)
}

/// The second run, because the first one prepares the statements.
fn second<T>(read: impl Fn() -> T) -> (T, Used) {
    read();
    used(read)
}

/// A step reads these again and again. They must not cost more in a longer session.
#[test]
fn the_facts_of_a_session_cost_a_few_requests() {
    let (db, sid, turn) = long_turn();
    let goal: SessionGoal = serde_json::from_value(json!({
        "id": "goal", "objective": "Ship it.", "status": "active", "iteration_budget": null,
        "tokens_used": 0, "time_used_ms": 0, "revision": 1, "version": 1,
        "created_at": 1, "updated_at": 1, "iterations_used": 0,
    }))
    .unwrap();
    assert!(db.session_compare_goal(&sid, 0, &goal, None).unwrap());
    let state = db.turn_states(&turn).unwrap()[0].state_id.clone();
    let measured = Utilization {
        latest_measured_input_tokens: Some(1000),
        ..Utilization::default()
    };
    assert!(db.save_pressure(&turn, &state, &measured).unwrap());

    let (page, cost) = second(|| db.session_page(&sid).unwrap().unwrap());
    assert_eq!(page.session.goal, Some(goal.clone()));
    assert!(cost.requests <= 20 && cost.bytes <= 4096, "{cost:?}");

    let (found, cost) = second(|| db.session_goal(&sid).unwrap());
    assert_eq!(found, Some(goal));
    assert!(cost.requests <= 6, "{cost:?}");

    let (pressure, cost) = second(|| db.session_pressure(&sid).unwrap());
    assert_eq!(pressure.measurement, Some(measured));
    assert!(cost.requests <= 6, "{cost:?}");
}

/// The usage at the end of a turn needs numbers only. It must not read the calls of the turn.
#[test]
fn the_measures_of_a_turn_read_no_call() {
    let (db, _, turn) = long_turn();
    let (measures, cost) = second(|| db.turn_measures(&turn).unwrap());
    assert_eq!(measures.input_tokens, 1000 * STEPS as u64);
    assert!(cost.requests <= 12 && cost.bytes <= 4096, "{cost:?}");
}

/// Each call goes from its row into its type. A tree of JSON values between them has a request for
/// each key.
#[test]
fn a_step_costs_little_more_than_its_text() {
    let (db, _, turn) = long_turn();
    let options = IterationReadOptions {
        request_health: true,
    };
    let ids = [turn];
    let (turns, cost) = second(|| db.turns_iterations(&ids, options, None).unwrap());
    let steps = turns.values().next().unwrap();
    assert_eq!(steps.len(), STEPS);
    let text: usize = steps
        .iter()
        .map(|step| step.code.len() + serde_json::to_vec(&step.forms).unwrap().len())
        .sum();
    assert!(cost.requests <= 12 * STEPS, "{cost:?}");
    assert!(
        cost.bytes <= 2 * text + 6144 * STEPS,
        "{cost:?} for {text} bytes"
    );
}

/// The last request of a session is large, and the store does not read it.
#[test]
fn the_last_request_moves_as_text() {
    let (db, sid, _) = long_turn();
    let state = db.session_latest_state_id(&sid).unwrap().unwrap();
    let sent = json!({"messages": vec!["Do it.\n"; 50_000]}).to_string();
    db.session_set_prompt_cache(&state, &sent, i64::MAX)
        .unwrap();
    let (found, cost) = second(|| db.session_prompt_cache(&state).unwrap());
    assert_eq!(found.as_deref(), Some(&*sent));
    assert!(cost.requests <= 8, "{cost:?}");
    assert!(
        cost.bytes <= 2 * sent.len(),
        "{cost:?} for {} bytes",
        sent.len()
    );
}
