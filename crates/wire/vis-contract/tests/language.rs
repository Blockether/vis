use serde::de::DeserializeOwned;
use serde_json::{Value, json};
use vis_contract::language::{
    BuildArtifact, BuildOutput, BuildResult, CoverageGap, CoverageResult, Diagnostic, FileCoverage,
    FormatResult, LintResult, ReplResult, ReplSession, Severity, SyntaxResult, TestCounts,
    TestFailure, TestResult,
};
use vis_testkit::assert_schema;

fn decode<T: DeserializeOwned>(value: &Value) -> T {
    serde_json::from_value(value.clone()).expect("valid fixture fields")
}

fn number(args: &Value, key: &str) -> u64 {
    args[key].as_u64().expect("fixture integer")
}

fn text<'a>(args: &'a Value, key: &str) -> &'a str {
    args[key].as_str().expect("fixture text")
}

fn file_at(path: &str, covered: u64, total: u64) -> FileCoverage {
    FileCoverage {
        path: path.into(),
        covered,
        total,
        branches_covered: 0,
        branches_total: 0,
        gaps: Vec::new(),
    }
}

fn coverage_record(args: &Value, file: FileCoverage) -> CoverageResult {
    let input = &args["coverage_result"];
    CoverageResult::of(
        text(input, "language"),
        text(input, "unit"),
        vec![file, file_at("other.py", 4, 10)],
    )
}

fn test_record(args: &Value, failure: TestFailure, coverage: CoverageResult) -> TestResult {
    let input = &args["test_result"];
    TestResult::of(
        text(input, "language"),
        TestCounts {
            total: number(input, "total"),
            passed: number(input, "passed"),
            failed: number(input, "failed"),
            skipped: number(input, "skipped"),
        },
        number(input, "duration_ms"),
        vec![failure],
        "",
        Some(coverage),
    )
}

fn build_record(input: &Value, artifact: BuildArtifact, row: Diagnostic) -> BuildResult {
    BuildResult::of(
        text(input, "language"),
        text(input, "target"),
        BuildOutput {
            artifacts: vec![artifact],
            diagnostics: vec![row],
            ..BuildOutput::default()
        },
    )
}

fn results(args: &Value) -> Value {
    let row: Diagnostic = decode(&args["diagnostic"]);
    let gap: CoverageGap = decode(&args["coverage_gap"]);
    let mut file: FileCoverage = decode(&args["file_coverage"]);
    file.gaps.push(gap.clone());
    let coverage = coverage_record(args, file.clone());
    let failure: TestFailure = decode(&args["test_failure"]);
    let artifact: BuildArtifact = decode(&args["build_artifact"]);
    let lint = &args["lint_result"];
    let syntax = &args["syntax_result"];
    json!({
        "diagnostic": row,
        "format_result": decode::<FormatResult>(&args["format_result"]),
        "lint_result": LintResult::of(text(lint, "language"), vec![row.clone()], number(lint, "files")),
        "syntax_result": SyntaxResult::of(text(syntax, "language"), vec![row.clone()], number(syntax, "files")),
        "test_failure": failure,
        "coverage_gap": gap,
        "file_coverage": file,
        "coverage_result": coverage,
        "test_result": test_record(args, failure.clone(), coverage.clone()),
        "build_artifact": artifact,
        "build_result": build_record(&args["build_result"], artifact.clone(), row.clone()),
        "repl_result": decode::<ReplResult>(&args["repl_result"]),
        "repl_session": decode::<ReplSession>(&args["repl_session"]),
    })
}

#[test]
fn reference_records_are_byte_identical_and_follow_the_schema() {
    let fixture: Value = serde_json::from_str(include_str!(
        "../../../../contract/fixtures/language-parity.json"
    ))
    .unwrap();
    let mut records = results(&fixture["results"]);
    let expected = include_str!("../../../../contract/fixtures/language-parity-expected.json");
    records.sort_all_objects();
    assert_eq!(format!("{records}\n"), expected);
    for (name, value) in records.as_object().unwrap() {
        assert_schema("language-result", name, value);
    }
}

fn diagnostic(level: Severity) -> Diagnostic {
    Diagnostic {
        path: "test.py".into(),
        line: 1,
        column: 2,
        level,
        message: "finding".into(),
        rule: String::new(),
    }
}

#[test]
fn grouped_rows_follow_the_schema_and_restore_locations() {
    let rows = vec![
        diagnostic(Severity::Error),
        diagnostic(Severity::Error),
        diagnostic(Severity::Warning),
    ];
    let lint = LintResult::of("Go", rows, 1);
    let mut wire = json!(lint);
    assert_schema("language-result", "lint_result", &wire);
    assert_eq!(decode::<LintResult>(&wire), lint);
    wire["diagnostics"][0]["count"] = json!(42);
    assert!(serde_json::from_value::<LintResult>(wire).is_err());
    let failures = ["a", "b"].map(|test| TestFailure {
        test: test.into(),
        path: "test.go".into(),
        line: 12,
        message: "missing".into(),
    });
    let run = TestResult::of(
        "Go",
        TestCounts {
            total: 2,
            failed: 2,
            ..Default::default()
        },
        10,
        failures.to_vec(),
        "",
        None,
    );
    let wire = json!(run);
    assert_schema("language-result", "test_result", &wire);
    assert_eq!(wire["failures"][0]["also"][0]["test"], "b");
    assert_eq!(decode::<TestResult>(&wire), run);
}

#[test]
fn diagnostics_validate_level_and_drive_verdicts() {
    let mut invalid = json!(diagnostic(Severity::Error));
    invalid["level"] = json!("fatal");
    assert!(serde_json::from_value::<Diagnostic>(invalid).is_err());

    let rows = vec![
        diagnostic(Severity::Info),
        diagnostic(Severity::Error),
        diagnostic(Severity::Warning),
    ];
    let lint =
        LintResult::of("Go", rows.clone(), 1).with_command(vec!["ruff".into()], "preset:ruff");
    assert_eq!((lint.errors, lint.warnings, lint.is_clean), (1, 1, false));
    assert_eq!(lint.diagnostics, rows);
    assert_eq!(lint.command, ["ruff"]);
    assert_eq!(lint.chosen_by, "preset:ruff");
    assert!(!LintResult::of("Go", vec![diagnostic(Severity::Info)], 1).is_clean);
    assert!(LintResult::of("Go", Vec::new(), 3).is_clean);
    assert!(!SyntaxResult::of("Go", rows, 1).is_clean);
    assert!(SyntaxResult::of("Go", Vec::new(), 3).is_clean);
}

#[test]
fn builds_and_test_runs_use_runner_verdicts() {
    let warning = BuildOutput {
        diagnostics: vec![diagnostic(Severity::Warning)],
        ..BuildOutput::default()
    };
    let built = BuildResult::of("Go", "wheel", warning);
    assert_eq!((built.errors, built.warnings, built.is_built), (0, 1, true));
    let error = BuildOutput {
        diagnostics: vec![diagnostic(Severity::Error)],
        ..BuildOutput::default()
    };
    assert!(!BuildResult::of("Go", "wheel", error).is_built);
    let failed = BuildOutput {
        is_built: false,
        ..BuildOutput::default()
    };
    assert!(!BuildResult::of("Go", "wheel", failed).is_built);

    let plain = TestResult::of("Go", TestCounts::default(), 0, Vec::new(), "", None);
    assert!(!plain.is_passed);
    assert!(json!(plain).get("freshness").is_none());
    assert_eq!(json!(plain)["coverage"], Value::Null);
    let counts = TestCounts {
        total: 3,
        passed: 2,
        failed: 1,
        skipped: 0,
    };
    assert!(!TestResult::of("Go", counts, 0, Vec::new(), "", None).is_passed);
}

#[test]
fn coverage_orders_rounded_ties_and_sums_counts() {
    let mut file = file_at("b.py", 5004, 10_000);
    file.branches_covered = 1;
    file.branches_total = 16;
    let files = vec![
        file_at("z.py", 1, 2),
        file.clone(),
        file_at("a.py", 4996, 10_000),
        file_at("empty.py", 0, 0),
    ];
    let coverage = CoverageResult::of("Go", "lines", files).with_report("coverage.json");
    let paths: Vec<_> = coverage
        .files
        .iter()
        .map(|file| file.path.as_str())
        .collect();
    assert_eq!(paths, ["empty.py", "a.py", "b.py", "z.py"]);
    assert_eq!((coverage.covered, coverage.total), (10_001, 20_002));
    assert_eq!(
        (coverage.branches_covered, coverage.branches_total),
        (1, 16)
    );
    assert_eq!(coverage.percent(), 50.0);
    assert_eq!(coverage.branch_percent(), Some(6.2));
    assert_eq!(file.branch_percent(), Some(6.2));
    assert_eq!(coverage.files[0].branch_percent(), None);
    let empty = CoverageResult::of("Go", "lines", Vec::new());
    assert_eq!(empty.percent(), 0.0);
    assert_eq!(empty.branch_percent(), None);
}
