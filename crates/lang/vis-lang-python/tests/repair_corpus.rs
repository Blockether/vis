//! The Python repair corpus, replayed against the Rust port.

use std::fs;

use serde_json::Value;
use vis_lang_python::repair::{self, RepairResult};

fn corpus() -> Vec<Value> {
    // Cargo runs integration tests from the package directory.
    let text = fs::read_to_string("tests/fixtures/repair_corpus.json")
        .expect("the repair corpus is readable");
    serde_json::from_str(&text).expect("the repair corpus is JSON")
}

fn strings(value: &Value, key: &str) -> Vec<String> {
    value
        .get(key)
        .and_then(Value::as_array)
        .map(|rows| {
            rows.iter()
                .filter_map(Value::as_str)
                .map(str::to_owned)
                .collect()
        })
        .unwrap_or_default()
}

#[test]
fn every_corpus_case_keeps_the_python_answer() {
    let cases = corpus();
    let mut failures = Vec::new();
    let mut changed_ok = 0;
    let mut unchanged_ok = 0;
    for case in &cases {
        let name = case["name"].as_str().unwrap_or("?");
        let source = case["source"].as_str().unwrap_or("");
        let expected = case["expected"].as_str().unwrap_or("");
        let fixes = strings(case, "fixes");
        let problems = strings(case, "problems");
        let result: RepairResult = repair::repair(source);
        let found: Vec<String> = result.problems.iter().map(|p| p.message.clone()).collect();
        if result.source == expected && result.notes() == fixes && found == problems {
            if result.changed {
                changed_ok += 1;
            } else {
                unchanged_ok += 1;
            }
            continue;
        }
        failures.push(format!(
            "{name}: source {} notes {} problems {}\n  got source {:?}\n  got notes {:?}\n  got problems {:?}",
            if result.source == expected { "ok" } else { "DIFF" },
            if result.notes() == fixes { "ok" } else { "DIFF" },
            if found == problems { "ok" } else { "DIFF" },
            result.source,
            result.notes(),
            found,
        ));
    }
    let pass = cases.len() - failures.len();
    println!(
        "corpus {} cases: {pass} pass ({changed_ok} changed, {unchanged_ok} unchanged), {} fail",
        cases.len(),
        failures.len()
    );
    for row in failures.iter().take(25) {
        println!("{row}");
    }
    assert!(
        failures.is_empty(),
        "{} corpus cases differ",
        failures.len()
    );
}
