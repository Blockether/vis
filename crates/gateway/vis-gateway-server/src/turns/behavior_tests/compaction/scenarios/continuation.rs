//! Commit before seeing the question. Only the delivered context reaches the reader.
use super::*;

#[derive(Debug, Clone, Copy)]
enum Policy {
    Full,
    Extract,
    DropUpdate,
    DropRule,
    Reverse,
}

// A deterministic extractor, not an LLM. The last three arms are negative controls.
fn commit(events: &[String], policy: Policy) -> Vec<(String, String)> {
    if matches!(policy, Policy::Full) {
        return vec![];
    }
    let mut kept: Vec<_> = events
        .iter()
        .filter(|line| line.starts_with("Confirmed ") || line.contains(" -> "))
        .map(String::as_str)
        .collect();
    match policy {
        Policy::DropUpdate => {
            kept.pop();
        }
        Policy::DropRule => kept.retain(|line| !line.contains(" -> ")),
        Policy::Reverse => kept.reverse(),
        _ => {}
    }
    vec![(format!("t1/i1-i{}", events.len()), kept.join("\n"))]
}

fn artifact(request: &CanonicalRequest) -> String {
    let mut text = String::new();
    for message in &request.messages {
        for part in &message.parts {
            match (&part.content, message.parts.kind()) {
                (Content::ToolResult { text: content, .. }, Some(MessageKind::ToolResult))
                | (Content::Text { text: content }, Some(MessageKind::FoldSummary)) => {
                    text.push_str(content);
                    text.push('\n');
                }
                _ => {}
            }
        }
    }
    text
}

// The reader has no seed, case ID, event stream, fold ledger or reference answer.
fn execute(context: &str, question: &str) -> Option<(u32, u32)> {
    let account = question.strip_prefix("Settle ")?;
    let key = format!("Confirmed {account}: ");
    let balance = context
        .lines()
        .rev()
        .find_map(|s| s.strip_prefix(&key))?
        .parse::<u32>()
        .ok()?;
    let rate = context
        .lines()
        .find_map(|s| s.strip_prefix("fee -> "))?
        .parse::<u32>()
        .ok()?;
    Some((
        balance,
        balance.checked_mul(100_u32.checked_sub(rate)?)? / 100,
    ))
}

#[test]
fn a_late_decision_requires_both_the_rule_and_the_latest_update() {
    run(async {
        for seed in [1, 2] {
            let rate = 2 + seed;
            let account = if seed % 2 == 0 { "north" } else { "south" };
            let other = if account == "north" { "south" } else { "north" };
            let question = format!("Settle {account}");
            let mut outcomes = [0; 5];
            for variant in [0, 1] {
                let units = 13 + seed + variant * 17;
                let expected = (100 * units, units * (100 - rate));
                let mut events = vec![
                    format!("fee -> {rate}"),
                    format!("Confirmed {account}: 900"),
                ];
                for n in 0..12 {
                    events.push(format!("Checked ledger {n}: {}", "unchanged ".repeat(90)));
                }
                events.insert(
                    2 + seed as usize,
                    format!("Confirmed {account}: {}", units * 100),
                );
                events.insert(2, format!("Confirmed {other}: 400"));
                let mut initial = None;
                let mut baseline = 0;
                for (i, policy) in [
                    Policy::Full,
                    Policy::Extract,
                    Policy::DropUpdate,
                    Policy::DropRule,
                    Policy::Reverse,
                ]
                .into_iter()
                .enumerate()
                {
                    let folds = commit(&events, policy);
                    let (before, after) = replay(&events, &question, &folds).await;
                    assert_eq!(
                        initial.get_or_insert_with(|| before.messages.clone()),
                        &before.messages
                    );
                    assert!(!artifact(&before).contains(&question));
                    let tokens = estimate_input(&after);
                    if folds.is_empty() {
                        baseline = tokens;
                        assert_eq!(check_pairs(&after), events.len());
                    } else {
                        assert_eq!(check_pairs(&after), 0);
                        assert!(tokens < baseline);
                    }
                    let context = artifact(&after);
                    if matches!(policy, Policy::Reverse) {
                        // Every required literal survives. A substring grader would pass.
                        assert!(context.contains(&events[0]));
                        assert!(context.contains(&format!("Confirmed {account}: {}", expected.0)));
                    }
                    let delivered = after
                        .messages
                        .iter()
                        .rev()
                        .find(|m| m.parts.kind() == Some(MessageKind::UserRequest))
                        .unwrap();
                    let Content::Text { text } = &delivered.parts[0].content else {
                        panic!("missing probe")
                    };
                    assert_eq!(text, &question);
                    let result = execute(&context, text);
                    outcomes[i] += usize::from(result == Some(expected));
                    println!(
                        "{}",
                        json!({"case":"settle", "seed":seed, "variant":variant, "policy":format!("{policy:?}"), "correct":result == Some(expected), "estimated_input_tokens":tokens})
                    );
                }
            }
            assert_eq!(outcomes, [2, 2, 0, 0, 0]);
        }
    });
}

/// Feed only CATCH's public toy trajectories. Score the output outside this process.
#[test]
#[ignore = "requires the pinned public CATCH toy trajectories"]
fn catch_toy_artifacts() {
    let data = std::fs::read_to_string(std::env::var_os("VIS_CATCH_TOY").unwrap()).unwrap();
    run(async {
        for line in data.lines() {
            let row: Value = serde_json::from_str(line).unwrap();
            let events: Vec<String> = row["events"]
                .as_array()
                .unwrap()
                .iter()
                .map(|event| {
                    assert_eq!(event["role"], "tool");
                    event["content"].as_str().unwrap().to_owned()
                })
                .collect();
            for policy in [
                Policy::Full,
                Policy::Extract,
                Policy::DropUpdate,
                Policy::DropRule,
            ] {
                let folds = commit(&events, policy);
                let (_, after) = replay(&events, "Continue.", &folds).await;
                assert_eq!(
                    check_pairs(&after),
                    if folds.is_empty() { events.len() } else { 0 }
                );
                println!(
                    "CATCH {}",
                    json!({"case_id":row["case_id"],"policy":format!("{policy:?}"),"artifact":artifact(&after)})
                );
            }
        }
    });
}
/// Treat the ordered event log as evidence, never as live user or system messages.
#[test]
#[ignore = "called by tools/bench/catch_vis.py with one pre-probe log"]
fn catch_pre_probe() {
    let dir = std::path::PathBuf::from(std::env::var_os("VIS_CATCH_CASE").unwrap());
    let log = std::fs::read_to_string(dir.join("events")).unwrap();
    let gist = std::fs::read_to_string(dir.join("gist")).unwrap();
    assert!(!log.is_empty() && !gist.is_empty());
    run(async {
        let (before, after) = replay(&[log], "Continue.", &[("t1/i1".into(), gist.clone())]).await;
        assert_eq!(check_pairs(&before), 1);
        assert_eq!(check_pairs(&after), 0);
        let memory = artifact(&after);
        assert_eq!(
            memory.trim_end(),
            format!("[Working memory: t1/i1]\n{gist}")
        );
        std::fs::write(dir.join("memory"), memory).unwrap();
    });
}
