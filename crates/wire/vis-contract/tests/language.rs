use serde::de::DeserializeOwned;
use serde_json::{Value, json};
use vis_contract::language::{
    BuildArtifact, BuildResult, CoverageGap, CoverageResult, Diagnostic, FileCoverage,
    FormatResult, Level, LintResult, ReplResult, ReplSession, SyntaxResult, TestFailure,
    TestResult, counts,
};
use vis_testkit::assert_schema;

fn decode<T: DeserializeOwned>(value: &Value) -> T {
    serde_json::from_value(value.clone()).expect("valid fixture fields")
}

fn number(args: &Value, key: &str) -> u32 {
    decode(&args[key])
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

fn results(args: &Value) -> Value {
    let row: Diagnostic = decode(&args["diagnostic"]);
    let gap: CoverageGap = decode(&args["coverage_gap"]);
    let mut file: FileCoverage = decode(&args["file_coverage"]);
    file.gaps.push(gap.clone());
    let input = &args["coverage_result"];
    let coverage = CoverageResult::of(
        text(input, "language"),
        text(input, "unit"),
        vec![file.clone(), file_at("other.py", 4, 10)],
        String::new(),
    );
    let failure: TestFailure = decode(&args["test_failure"]);
    let artifact: BuildArtifact = decode(&args["build_artifact"]);
    let input = &args["test_result"];
    let test = TestResult {
        language: text(input, "language").into(),
        total: number(input, "total"),
        passed: number(input, "passed"),
        failed: number(input, "failed"),
        skipped: number(input, "skipped"),
        duration_ms: decode(&input["duration_ms"]),
        failures: vec![failure.clone()],
        coverage: Some(coverage.clone()),
        ..TestResult::default()
    };
    let input = &args["build_result"];
    let (errors, warnings) = counts(std::slice::from_ref(&row));
    let build = BuildResult {
        language: text(input, "language").into(),
        target: text(input, "target").into(),
        artifacts: vec![artifact.clone()],
        diagnostics: vec![row.clone()],
        errors,
        warnings,
        is_built: errors == 0,
        ..BuildResult::default()
    };
    let lint = &args["lint_result"];
    let syntax = &args["syntax_result"];
    json!({
        "diagnostic": row,
        "format_result": decode::<FormatResult>(&args["format_result"]),
        "lint_result": LintResult::of(text(lint, "language"), number(lint, "files"), vec![row.clone()]),
        "syntax_result": SyntaxResult::of(text(syntax, "language"), number(syntax, "files"), vec![row.clone()]),
        "test_failure": failure,
        "coverage_gap": gap,
        "file_coverage": file,
        "coverage_result": coverage,
        "test_result": test,
        "build_artifact": artifact,
        "build_result": build,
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

fn diagnostic(level: Level) -> Diagnostic {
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
        diagnostic(Level::Error),
        diagnostic(Level::Error),
        diagnostic(Level::Warning),
    ];
    let lint = LintResult::of("Go", 1, rows);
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
    let run = TestResult {
        language: "Go".into(),
        total: 2,
        failed: 2,
        duration_ms: 10,
        failures: failures.to_vec(),
        ..TestResult::default()
    };
    let wire = json!(run);
    assert_schema("language-result", "test_result", &wire);
    assert_eq!(wire["failures"][0]["also"][0]["test"], "b");
    assert_eq!(decode::<TestResult>(&wire), run);
}

#[test]
fn diagnostics_validate_level_and_drive_verdicts() {
    let mut invalid = json!(diagnostic(Level::Error));
    invalid["level"] = json!("fatal");
    assert!(serde_json::from_value::<Diagnostic>(invalid).is_err());

    let rows = vec![
        diagnostic(Level::Info),
        diagnostic(Level::Error),
        diagnostic(Level::Warning),
    ];
    let lint = LintResult::of("Go", 1, rows.clone());
    assert_eq!((lint.errors, lint.warnings, lint.is_clean), (1, 1, false));
    assert_eq!(lint.diagnostics, rows);
    assert!(!LintResult::of("Go", 1, vec![diagnostic(Level::Info)]).is_clean);
    assert!(LintResult::of("Go", 3, Vec::new()).is_clean);
    assert!(!SyntaxResult::of("Go", 1, rows).is_clean);
    assert!(SyntaxResult::of("Go", 3, Vec::new()).is_clean);
}

#[test]
fn coverage_puts_the_least_covered_file_first_and_sums_counts() {
    let mut file = file_at("b.py", 5004, 10_000);
    file.branches_covered = 1;
    file.branches_total = 16;
    let files = vec![
        file_at("z.py", 1, 2),
        file.clone(),
        file_at("a.py", 4996, 10_000),
        file_at("empty.py", 0, 0),
    ];
    let coverage = CoverageResult::of("Go", "lines", files, "coverage.json".into());
    let paths: Vec<_> = coverage
        .files
        .iter()
        .map(|file| file.path.as_str())
        .collect();
    assert_eq!(paths, ["a.py", "z.py", "b.py", "empty.py"]);
    assert_eq!((coverage.covered, coverage.total), (10_001, 20_002));
    assert_eq!(
        (coverage.branches_covered, coverage.branches_total),
        (1, 16)
    );
    assert_eq!(coverage.percent(), 50.0);
    assert_eq!(coverage.branch_percent(), Some(6.2));
    assert_eq!(file.branch_percent(), Some(6.2));
    assert_eq!(coverage.files[3].branch_percent(), None);
    let empty = CoverageResult::of("Go", "lines", Vec::new(), String::new());
    assert_eq!(empty.percent(), 0.0);
    assert_eq!(empty.branch_percent(), None);
}
