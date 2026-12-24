use super::*;
use vis_contract::language::{
    BuildArtifact, BuildOutput, CoverageGap, CoverageResult, FileCoverage, GapKind, TestCounts,
    TestFailure, TestResult,
};
use vis_testkit::assert_schema;

fn assert_presentation(value: &Value) {
    assert_schema("activity", "presentation", value);
}

#[test]
fn format_and_lint_report_the_command_without_repeating_the_result() {
    let fixture = FormatResult {
        language: "go".into(),
        changed: vec!["a.py".into()],
        unchanged: vec!["b.py".into()],
        source: "result not for activity".into(),
        is_written: false,
        lines_added: 2,
        lines_removed: 1,
        command: vec!["my formatter".into(), "a'b.py".into()],
        chosen_by: "project".into(),
    };
    let value = format_presentation("Format", &fixture);
    assert_presentation(&value);
    assert_eq!(
        value["summary"],
        "1 of 2 files needs formatting (+2 −1 lines)"
    );
    assert_eq!(value["content"][1]["text"], "'my formatter' 'a'\"'\"'b.py'");
    assert!(!value.to_string().contains(&fixture.source));

    let rows = ["src/a.py", "test/b.py"].map(|path| Diagnostic {
        path: path.into(),
        line: 1,
        column: 2,
        level: Severity::Warning,
        message: "finding".into(),
        rule: "R01".into(),
    });
    // Several commands have no single command line, but the card still names them.
    let lint = LintResult::of("go", rows.to_vec(), 3).with_command(Vec::new(), "types + lint");
    let value = lint_presentation("Lint", &lint);
    assert_presentation(&value);
    assert!(value.to_string().contains("Checked by types + lint"));
    assert_eq!(value["verdict"], "failed");
    assert_eq!(value["summary"], "2 warnings in 2 of 3 files");
    assert_eq!(value["sections"][0]["headline"], "src");
    assert_eq!(value["sections"][0]["content"][0]["rows"][0][0], "a.py:1");
    let row = |path: &str, line: u64, level: Severity| Diagnostic {
        path: path.into(),
        line,
        column: 1,
        level,
        message: "finding".into(),
        rule: "R01".into(),
    };
    let rows = vec![
        row("a/a.py", 1, Severity::Warning),
        row("z/z.py", 1, Severity::Warning),
        row("z/z.py", 9, Severity::Error),
    ];
    let value = lint_presentation("Lint", &LintResult::of("go", rows, 2));
    assert_eq!(value["sections"][0]["headline"], "z", "errors come first");
    assert_eq!(value["sections"][0]["content"][0]["rows"][0][0], "z.py:9");
    let value = syntax_presentation("Check", &SyntaxResult::of("go", Vec::new(), 3));
    assert_presentation(&value);
    assert_eq!(value["verdict"], "passed");
    assert_eq!(value["summary"], "no syntax errors in 3 files");
}

#[test]
fn the_card_uses_the_runner_verdict() {
    let mut result = TestResult::of(
        "rust",
        TestCounts {
            total: 1,
            passed: 1,
            ..TestCounts::default()
        },
        10,
        vec![],
        "",
        None,
    );
    let card = test_presentation("Tests", &result);
    assert_presentation(&card);
    assert_eq!(card["summary"], "1 passed");
    assert_eq!(card["verdict"], "passed");
    assert!(card.get("aside").is_none());
    result.is_passed = false;
    assert_eq!(test_presentation("Tests", &result)["verdict"], "failed");
}

#[test]
fn tests_show_a_tally_nested_failure_compare_and_coverage_gaps() {
    let coverage = CoverageResult::of(
        "go",
        "lines",
        vec![FileCoverage {
            path: "src/a.py".into(),
            covered: 1,
            total: 4,
            branches_covered: 1,
            branches_total: 2,
            gaps: vec![CoverageGap {
                line: 12,
                end_line: 13,
                kind: GapKind::Branch,
                detail: "12 -> 13".into(),
            }],
        }],
    )
    .with_report("coverage.json");
    let failure = TestFailure {
        test: "top › sub › case".into(),
        path: "tests/a.py".into(),
        line: 3,
        message: "Assert failed\nExpected: 2\nActual: 3".into(),
    };
    let result = TestResult::of(
        "go",
        TestCounts {
            total: 3,
            passed: 1,
            failed: 1,
            skipped: 1,
        },
        29,
        vec![failure],
        "do not repeat runner output",
        Some(coverage),
    );
    let value = test_presentation("Tests", &result);
    assert_presentation(&value);
    assert_eq!(
        value["summary"],
        "1 failed, 1 passed, 1 skipped · 25.0% of 4 lines, 50.0% of 2 branches"
    );
    assert_eq!(value["content"][0]["type"], "tally");
    assert_eq!(
        value["content"][1]["rows"][0],
        json!(["src/a.py", "25.0%", "1/4", "1/2"])
    );
    assert_eq!(value["sections"][0]["trail"], json!(["top", "sub"]));
    assert_eq!(
        value["sections"][0]["content"][1]["rows"][0],
        json!({
            "label": "expected", "text": "2", "tone": "ok", "language": "go"
        })
    );
    assert_eq!(
        value["sections"][1]["content"][0]["rows"][0],
        json!(["12-13", "branch", "12 -> 13"])
    );
    assert!(!value.to_string().contains(&result.output));
}

// Regression: a vitest run that wrote no report drew `vitest run` as a failed test row
// under the head. The runner's name belongs in the head line, its reason in the body.
#[test]
fn a_run_without_a_report_names_its_runner_in_the_head_line() {
    let failure = TestFailure {
        test: "vitest run".into(),
        path: String::new(),
        line: 0,
        message: "vitest exited with status 0 and wrote no report.\n".into(),
    };
    let result = TestResult::of(
        "javascript",
        TestCounts {
            total: 0,
            passed: 0,
            failed: 1,
            skipped: 0,
        },
        10,
        vec![failure],
        "",
        None,
    );
    let value = test_presentation("js.run_tests", &result);
    assert_presentation(&value);
    assert_eq!(value["headline"], "js.run_tests · vitest run");
    assert_eq!(value["verdict"], "failed");
    assert!(value.get("sections").is_none());
    assert_eq!(
        value["content"][1]["text"],
        "vitest exited with status 0 and wrote no report."
    );
}

#[test]
fn build_repl_and_session_keep_content_in_reader_order() {
    let value = build_presentation(
        "Build",
        &BuildResult::of(
            "Go",
            "wheel",
            BuildOutput {
                artifacts: vec![BuildArtifact {
                    path: "app.whl".into(),
                    kind: "wheel".into(),
                    size_bytes: 4200,
                }],
                duration_ms: 80,
                ..BuildOutput::default()
            },
        ),
    );
    assert_presentation(&value);
    assert_eq!(
        value["content"][0]["rows"][0],
        json!(["app.whl", "wheel", "4.2 kB"])
    );
    let repl = ReplResult {
        language: "go".into(),
        id: "sample".into(),
        value: "2".into(),
        output: "printed".into(),
        error: String::new(),
        duration_ms: 2,
        is_running: true,
        code: "  x".into(),
        repairs: vec!["repaired".into()],
    };
    let value = repl_presentation("Evaluate", &repl);
    assert_presentation(&value);
    assert_eq!(value["summary"], "returned 2 in 2 ms after 1 repair");
    assert_eq!(value["content"][1]["text"], "  x");
    assert_eq!(value["content"][2]["text"], "Repairs");
    assert_eq!(value["content"][4]["text"], "Output");
    assert_eq!(value["content"][6]["text"], "Value");
    let value = session_presentation(
        "REPL",
        &ReplSession {
            language: repl.language,
            id: repl.id,
            directory: "/sample".into(),
            command: vec!["go".into()],
            is_running: true,
            state: "ready".into(),
            detail: "already running".into(),
        },
    );
    assert_presentation(&value);
    assert_eq!(value["summary"], "sample · already running");
}

#[test]
fn previews_clip_unicode_without_cutting_bytes_or_rewriting_results() {
    let massive = "🤗".repeat(4100);
    let clipped = clip(&massive);
    assert_eq!(clipped.lines().next().unwrap().chars().count(), 4000);
    assert!(clipped.ends_with("\n… truncated"));
    let heading = line(&massive, 200);
    assert!(heading.ends_with('…') && heading.len() <= 512);
    assert!(tail(&massive, 200).starts_with('…'));
}
