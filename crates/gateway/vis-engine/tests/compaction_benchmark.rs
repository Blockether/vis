//! Run with `cargo test -p vis-engine --test compaction_benchmark -- --ignored --nocapture`.
use std::{hint::black_box, time::Instant};

use serde_json::json;
use vis_engine::{
    cache::{Namespace, Reuse, Sample},
    fold::{FoldSnapshot, Intent},
    queue::Turn,
    request_health::{estimate_input, named_estimate},
    transcript::{Form, Step, ToolResult, project_history, text_message},
};
use vis_llm_providers::canonical::{CanonicalRequest, Content, Message, Role, Route, ToolCall};

const TURNS: u64 = 176;
const STEPS: usize = 2836;
const FOLDS: usize = 394;

fn history_turn(turn: u64) -> (Turn, Vec<Step>) {
    let row = serde_json::from_value(json!({
        "turn_id": format!("turn-{turn}"), "position": turn, "session_id": "synthetic",
        "created_at": turn, "status": "completed", "request_kind": "user",
        "request": format!("Run the checks for batch {turn}.")
    }))
    .unwrap();
    let steps = (1..=16 + u64::from(turn <= 20))
        .map(|position| tool_step(turn, position))
        .collect();
    (row, steps)
}

fn tool_step(turn: u64, position: u64) -> Step {
    let call = ToolCall {
        id: format!("run-{turn}-{position}"),
        name: "shell".into(),
        input: json!({"code": "check_batch()"}),
    };
    Step {
        position,
        turn_position: Some(turn),
        assistant: Message::new(
            Role::Assistant,
            vec![Content::ToolCall(call.clone()).into()],
        ),
        forms: vec![Form {
            call,
            code: "check_batch()".into(),
            display_language: None,
            started_at: None,
            finished_at: 0,
            result: ToolResult {
                stdout: Some(format!(
                    "Batch {turn}, step {position}: {}",
                    "check passed; ".repeat(96)
                )),
                ..Default::default()
            },
        }],
        result_delta: None,
        duration_ms: None,
        model_duration_ms: None,
        no_output_text: None,
        generated_images: Vec::new(),
        assistant_prose: None,
        usage: None,
        selected_route: None,
        model_fallback: None,
        routing_trace: Vec::new(),
        account: None,
        input: Vec::new(),
        follow_up: Vec::new(),
        answer: None,
        presentation: None,
        error: None,
    }
}

fn batch_folds(turn: u64) -> impl Iterator<Item = Intent> {
    [2, 6, 10]
        .into_iter()
        .take(2 + usize::from(turn <= 42))
        .map(move |start| Intent {
            compaction: None,
            issued_turn: turn,
            issued_iteration: Some(start + 3),
            turns: Default::default(),
            scopes: (start..start + 3)
                .map(|step| format!("t{turn}/i{step}"))
                .collect(),
            gist: Some(format!(
                "Batch {turn}, steps {start} through {}: checks passed.",
                start + 2
            )),
        })
}

fn project(history: &[(&Turn, &[Step])], intents: &[Intent]) -> Vec<Message> {
    let mut messages = vec![text_message(Role::System, "Synthetic benchmark prompt.")];
    messages.extend(project_history(history, &[], TURNS + 1, None, intents));
    messages
}

fn encoded_size(messages: &[Message]) -> usize {
    serde_json::to_vec(messages).unwrap().len()
}

#[test]
#[ignore = "synthetic timing run"]
fn long_running_compaction() {
    let rows: Vec<_> = (1..=TURNS).map(history_turn).collect();
    let history: Vec<_> = rows
        .iter()
        .map(|(turn, steps)| (turn, steps.as_slice()))
        .collect();
    let intents: Vec<_> = (1..=TURNS).flat_map(batch_folds).collect();
    assert_eq!(
        history.iter().map(|(_, steps)| steps.len()).sum::<usize>(),
        STEPS
    );
    assert_eq!(intents.len(), FOLDS);

    let before_ledger = Instant::now();
    let mut snapshot = FoldSnapshot::new(0, Vec::new());
    // Materialize each revision, as when a running session commits a fold.
    for revision in 1..=FOLDS {
        snapshot = black_box(FoldSnapshot::new(
            revision as u64,
            intents[..revision].to_vec(),
        ));
    }
    let ledger_build = before_ledger.elapsed();
    let before_roundtrip = Instant::now();
    let encoded = serde_json::to_vec(snapshot.intents()).unwrap();
    let decoded: Vec<Intent> = serde_json::from_slice(&encoded).unwrap();
    assert_eq!(decoded, intents);
    let ledger_roundtrip = before_roundtrip.elapsed();

    let before_plain = Instant::now();
    let plain = project(&history, &[]);
    let plain_elapsed = before_plain.elapsed();
    let before_projected = Instant::now();
    let mut compacted = project(&history, snapshot.intents());
    let compacted_elapsed = before_projected.elapsed();
    let (plain_bytes, projected_bytes) = (encoded_size(&plain), encoded_size(&compacted));
    assert_eq!(plain.len() - compacted.len(), 5 * FOLDS);
    assert!(projected_bytes < plain_bytes);

    let before_prefix = Instant::now();
    let route = Route {
        provider: "synthetic".into(),
        model: "synthetic".into(),
    };
    let ns = Namespace::from_material("synthetic-compaction", "");
    // Approximate input solely to scale weights; neither estimate is provider usage.
    let approx_input = |messages: &[Message]| encoded_size(messages).div_ceil(4) as u64;
    let pre_fold = project(&history, &intents[..FOLDS - 1]);
    let old = Sample::new(
        route.clone(),
        ns.clone(),
        0,
        approx_input(&pre_fold),
        &pre_fold,
        vec![
            0,
            project(&history[..TURNS as usize - 1], &intents[..FOLDS - 1]).len() - 1,
        ],
    );
    let reuse_after_fold = old.estimate(&ns, &compacted, 1, 60_000);
    assert!(matches!(reuse_after_fold, Some(Reuse::Estimated(n)) if n > 0 && n < old.input_tokens));
    let new = Sample::new(
        route,
        ns.clone(),
        1,
        approx_input(&compacted),
        &compacted,
        vec![0],
    );
    compacted.push(text_message(Role::User, "Next batch."));
    let reuse_after_append = new.estimate(&ns, &compacted, 2, 60_000);
    assert_eq!(reuse_after_append, Some(Reuse::Exact(new.input_tokens)));
    let prefix_elapsed = before_prefix.elapsed();

    println!(
        "{TURNS} turns, {STEPS} tool steps, {FOLDS} folds (debug_assertions={})",
        cfg!(debug_assertions)
    );
    println!(
        "projection: {plain_elapsed:?} plain, {compacted_elapsed:?} folded; {} -> {} messages",
        plain.len(),
        compacted.len() - 1
    );
    println!(
        "ledger: {ledger_build:?} across revisions, {ledger_roundtrip:?} final JSON round trip; {} serialized bytes, {} estimated heap bytes",
        encoded.len(),
        snapshot.encoded_len()
    );
    println!(
        "projection size (JSON proxy): {plain_bytes} -> {projected_bytes} bytes, {:.1}% saved",
        100.0 * (plain_bytes - projected_bytes) as f64 / plain_bytes as f64
    );
    println!(
        "prefix ({prefix_elapsed:?}, synthetic input tokens): final fold {reuse_after_fold:?}/{} prior input; append {reuse_after_append:?}/{} prior input",
        old.input_tokens, new.input_tokens
    );

    compacted.pop(); // Exclude the append probe from the folded request.
    for (stage, messages) in [("before", plain), ("after", compacted)] {
        let request = CanonicalRequest {
            messages,
            ..Default::default()
        };
        let (estimated, breakdown) = named_estimate(&request, None, &[], None);
        assert_eq!(estimated, estimate_input(&request));
        println!(
            "{}",
            json!({"stage":stage, "estimated_input_tokens":estimated, "breakdown":breakdown})
        );
    }
}
