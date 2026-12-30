//! The text of each result of a language tool, as an agent and a user read it.
use serde_json::{Value, json};
use vis_lang::{
    BuildArtifact, BuildResult, CoverageGap, CoverageResult, Diagnostic, FileCoverage,
    FormatResult, GapKind, Level, LintResult, Present, ReplResult, ReplSession, ReplState,
    TestFailure, TestResult, elapsed_label, present, time_reply,
};

/// The answer of the tool. Beside its text it is the plain result, field for field.
fn shown(result: impl Present) -> Value {
    let plain = serde_json::to_string(&result).unwrap();
    let answer = serde_json::to_value(present(result)).unwrap();
    let fields = plain.strip_suffix('}').unwrap();
    let text = &answer["text"];
    assert_eq!(answer.to_string(), format!("{fields},\"text\":{text}}}"));
    answer
}

fn text(result: impl Present) -> String {
    shown(result)["text"].as_str().unwrap().to_owned()
}

/// The text after the gateway added the time of the round trip.
fn timed(result: impl Present, ms: u64) -> String {
    let mut answer = shown(result);
    time_reply(&mut answer, ms);
    answer["text"].as_str().unwrap().to_owned()
}

fn names(names: &[&str]) -> Vec<String> {
    names.iter().copied().map(str::to_owned).collect()
}

fn row(level: Level, place: (&str, u32, u32), rule: &str, message: &str) -> Diagnostic {
    let (path, line, column) = place;
    Diagnostic {
        path: path.into(),
        line,
        column,
        level,
        message: message.into(),
        rule: rule.into(),
    }
}

fn lint(rows: Vec<Diagnostic>) -> LintResult {
    LintResult::of("rust", 3, rows)
}

fn failure(test: &str, path: &str, line: u32, message: &str) -> TestFailure {
    TestFailure {
        test: test.into(),
        path: path.into(),
        line,
        message: message.into(),
    }
}

/// A run with `passed` and `failed` tests that says so itself.
fn tests(passed: u32, failed: u32, failures: Vec<TestFailure>) -> TestResult {
    TestResult {
        language: "javascript".into(),
        total: passed + failed,
        passed,
        failed,
        duration_ms: 840,
        is_passed: failed == 0 && passed > 0,
        failures,
        ..TestResult::default()
    }
}

fn evaluated(output: &str, value: &str, error: &str) -> ReplResult {
    ReplResult {
        language: "rust".into(),
        id: "/repo".into(),
        value: value.into(),
        output: output.into(),
        error: error.into(),
        duration_ms: 3,
        is_running: true,
        code: "code".into(),
        ..ReplResult::default()
    }
}

#[test]
fn a_format_names_the_files_or_shows_the_source() {
    let mut result = FormatResult {
        language: "rust".into(),
        changed: names(&["src/a.rs"]),
        unchanged: names(&["src/b.rs"]),
        lines_added: 2,
        lines_removed: 1,
        command: names(&["rustfmt", "--edition", "2024"]),
        ..FormatResult::default()
    };
    assert_eq!(
        text(result.clone()),
        "1 file would change (+2 -1)\nsrc/a.rs"
    );
    result.is_written = true;
    result.changed.push("src/c.rs".into());
    (result.lines_added, result.lines_removed) = (0, 3);
    assert_eq!(
        text(result.clone()),
        "2 files changed (+0 -3)\nsrc/a.rs\nsrc/c.rs"
    );
    assert_eq!(
        timed(result.clone(), 21),
        "2 files changed (+0 -3) · 21ms\nsrc/a.rs\nsrc/c.rs"
    );
    result.changed = (0..12).map(|at| format!("{at}.rs")).collect();
    result.lines_removed = 0;
    assert_eq!(
        text(result),
        "12 files changed\n0.rs\n1.rs\n2.rs\n3.rs\n4.rs\n5.rs\n6.rs\n7.rs\n8.rs\n9.rs\n\
         … 2 more in result[\"changed\"]"
    );
    assert_eq!(text(FormatResult::default()), "0 files would change");
    assert_eq!(
        timed(FormatResult::default(), 0),
        "0 files would change · <1ms"
    );
    for (source, plain, with_time) in [
        ("print(1)", "print(1)", "print(1)\n· 47ms"),
        ("a = 1\nb = 2\n", "a = 1\nb = 2", "a = 1\nb = 2\n· 47ms"),
        ("\n", "", "\n· 47ms"),
    ] {
        let result = FormatResult {
            source: source.into(),
            lines_added: 1,
            ..FormatResult::default()
        };
        assert_eq!(text(result.clone()), plain);
        assert_eq!(timed(result.clone(), 47), with_time);
        assert_eq!(shown(result)["source"], source);
    }
}

#[test]
fn a_check_counts_and_names_what_ran() {
    assert_eq!(text(lint(vec![])), "0 errors, 0 warnings");
    assert_eq!(timed(lint(vec![]), 1534), "0 errors, 0 warnings · 1.53s");
    let named = LintResult {
        chosen_by: "tsc + npm run lint".into(),
        ..lint(vec![row(Level::Error, ("a.ts", 3, 0), "TS1", "bad")])
    };
    assert_eq!(
        text(named.clone()),
        "Checked by tsc + npm run lint\n1 error, 0 warnings\na.ts:3 TS1 bad"
    );
    assert_eq!(
        timed(named, 5),
        "Checked by tsc + npm run lint · 5ms\n1 error, 0 warnings\na.ts:3 TS1 bad"
    );
}

#[test]
fn a_finding_gives_the_place_and_the_reason_without_noise() {
    let rows = vec![
        row(Level::Info, ("i.py", 9, 1), "", "consider"),
        row(Level::Warning, ("a.py", 1, 8), "F401", "unused"),
        row(Level::Error, ("z.ts", 7, 0), "TS1", "wrong type \n"),
        row(Level::Warning, ("a.py", 4, 8), "F401", "unused"),
        row(Level::Warning, ("b.py", 2, 8), "F401", "unused"),
        row(Level::Error, ("", 0, 0), "", "no such module"),
        row(Level::Error, ("c.py", 0, 5), "E9", "  "),
        row(Level::Warning, ("a.py", 0, 0), "F401", "unused"),
    ];
    assert_eq!(
        text(lint(rows)),
        "3 errors, 4 warnings\nz.ts:7 TS1 wrong type\nno such module\nc.py E9\n\
         Warnings:\na.py:1:8 F401 unused\n  also :4, b.py:2, a.py\nInfo:\ni.py:9:1 consider"
    );
    let same = |level| (1..=9).map(move |line| row(level, ("a.rs", line, 1), "dead", "never read"));
    assert_eq!(
        text(lint(same(Level::Warning).collect())),
        "0 errors, 9 warnings\na.rs:1:1 dead never read\n  also :2, :3, :4, :5, :6, :7 and 2 more"
    );
    let levels = [Level::Warning, Level::Info];
    assert_eq!(
        text(lint(levels.into_iter().flat_map(same).collect())),
        "0 errors, 9 warnings\nWarnings:\na.rs:1:1 dead never read\n  \
         also :2, :3, :4, :5, :6, :7 and 2 more\nInfo:\na.rs:1:1 dead never read\n  \
         also :2, :3, :4, :5, :6, :7 and 2 more"
    );
}

#[test]
fn an_error_shows_before_a_long_list_of_warnings() {
    let mut rows: Vec<_> = (1..=12)
        .map(|line| row(Level::Warning, ("a", line, 0), "", &format!("minor {line}")))
        .collect();
    rows.push(row(Level::Error, ("z", 1, 0), "", "broken"));
    let result = lint(rows);
    let answer = shown(result);
    assert_eq!(answer["diagnostics"].as_array().unwrap().len(), 13);
    assert_eq!(
        answer["text"],
        "1 error, 12 warnings\nz:1 broken\nWarnings:\na:1 minor 1\na:2 minor 2\na:3 minor 3\n\
         a:4 minor 4\na:5 minor 5\na:6 minor 6\na:7 minor 7\na:8 minor 8\na:9 minor 9\n\
         … 3 more in result[\"diagnostics\"]"
    );
}

#[test]
fn a_long_message_is_cut_and_names_the_field() {
    let long = format!("start{}end", "x".repeat(5000));
    let answer = shown(lint(vec![row(Level::Error, ("a", 1, 0), "", &long)]));
    assert_eq!(
        answer["text"],
        format!(
            "1 error, 0 warnings\na:1 start{}\n…\n{}end\nFull messages in result[\"diagnostics\"]",
            "x".repeat(835),
            "x".repeat(357)
        )
    );
    assert_eq!(answer["diagnostics"][0]["message"], long);
    // No other row explains the output of a whole script, so more of it shows.
    let script = text(lint(vec![row(Level::Error, ("", 0, 0), "", &long)]));
    assert_eq!(script.chars().filter(|c| *c == 'x').count(), 3_992);
}

#[test]
fn a_test_run_shows_its_counts_and_failures() {
    assert_eq!(text(tests(2, 0, vec![])), "2 passed · 840ms");
    let skipped = TestResult {
        skipped: 3,
        ..tests(2, 1, vec![])
    };
    assert_eq!(text(skipped), "2 passed, 1 failed, 3 skipped · 840ms");
    let failures = vec![
        failure("adds", "a.test.ts", 0, "boom"),
        failure("suite › subtracts", "a.test.ts", 12, "boom"),
        failure("b.test.ts", "/repo/b.test.ts", 0, "did not load\n  at b"),
        failure("", "", 0, "no place"),
        failure("no path", "", 3, ""),
    ];
    let failed = tests(4, 5, failures);
    assert_eq!(
        text(failed.clone()),
        "4 passed, 5 failed · 840ms\na.test.ts adds boom\n  also :12\n\
         /repo/b.test.ts did not load\n  at b\nno place\n:3 no path"
    );
    let logged = TestResult {
        output: "FAIL a.test.ts\nboom at line 12\n".into(),
        ..failed.clone()
    };
    assert_eq!(
        text(logged).lines().last(),
        Some("Runner log in result[\"output\"]")
    );
    let known = TestResult {
        output: " boom\n".into(),
        ..failed.clone()
    };
    assert_eq!(text(known), text(failed));
    let rows = (0..12).map(|at| failure("t", "a.py", at, &format!("bad {at}")));
    let many = text(tests(0, 12, rows.collect()));
    assert!(many.starts_with("0 passed, 12 failed · 840ms\na.py t bad 0\na.py:1 t bad 1\n"));
    assert!(many.ends_with("\na.py:9 t bad 9\n… 2 more in result[\"failures\"]"));
}

#[test]
fn a_run_without_a_verdict_shows_why() {
    let run = |total, failed, output: &str| TestResult {
        total,
        failed,
        is_passed: false,
        output: output.into(),
        ..tests(0, 0, vec![])
    };
    for (total, failed, expected) in [
        (0, 0, "No tests ran. · 840ms"),
        (0, 1, "Runner failed before reporting any tests. · 840ms"),
        (3, 0, "0 passed · 840ms\nTest run did not pass."),
        (3, 1, "0 passed, 1 failed · 840ms"),
    ] {
        assert_eq!(text(run(total, failed, "")), expected);
        assert_eq!(
            text(run(total, failed, "\nexit 2\n")),
            format!("{expected}\nexit 2")
        );
    }
    let rows = TestResult {
        failures: vec![failure("", "conftest.py", 1, "ImportError")],
        ..run(0, 0, "Traceback")
    };
    assert_eq!(
        text(rows),
        "Runner failed before reporting any tests. · 840ms\nconftest.py:1 ImportError\n\
         Runner log in result[\"output\"]"
    );
    let long = format!("top\n{}\nExit code 2", "ż".repeat(3000));
    assert_eq!(
        text(run(3, 1, &long)),
        format!(
            "0 passed, 1 failed · 840ms\nExcerpt from result[\"output\"]\ntop\n{}\n…\n{}\nExit code 2",
            "ż".repeat(696),
            "ż".repeat(288)
        )
    );
    // A run that passed has no log. Only the reason for missing coverage shows.
    let passed = TestResult {
        output: "log\nNo coverage: missing plugin\nmore".into(),
        ..tests(2, 0, vec![])
    };
    assert_eq!(
        text(passed),
        "2 passed · 840ms\nNo coverage: missing plugin"
    );
}

#[test]
fn coverage_shows_its_share_and_the_least_covered_files() {
    let file = |path: &str, covered, gaps: &[(u32, u32)]| FileCoverage {
        path: path.into(),
        covered,
        total: 9,
        branches_covered: 1,
        branches_total: 2,
        gaps: gaps
            .iter()
            .map(|&(line, end_line)| CoverageGap {
                line,
                end_line,
                kind: GapKind::Line,
                ..CoverageGap::default()
            })
            .collect(),
    };
    let result = |files| TestResult {
        coverage: Some(CoverageResult::of("rust", "lines", files, "r".into())),
        ..tests(1, 0, vec![])
    };
    let long: Vec<_> = (1..9).map(|line| (line, line)).collect();
    let answer = shown(result(vec![
        file("full.py", 9, &[]),
        file("a.py", 7, &[(3, 3), (5, 8)]),
        file("b.py", 1, &long),
    ]));
    assert_eq!(
        answer["text"],
        "1 passed · 840ms\n\
         Coverage: 63.0% of lines (17/27), 50.0% of branches (3/6)\n\
         11.1% b.py never ran: 1, 2, 3, 4, 5, 6 and 2 more\n\
         77.8% a.py never ran: 3, 5-8"
    );
    assert_eq!(answer["coverage"]["files"][0]["covered"], 1);
    // A line that ran in part is a gap too, also in a file whose lines all ran.
    let mut whole = file("whole.rs", 9, &[(4, 4), (4, 4), (5, 5), (6, 6)]);
    whole.gaps[0].kind = GapKind::Branch;
    whole.gaps[1].kind = GapKind::Expression;
    // Line 5 leads to line 6, so only line 6 shows.
    whole.gaps[2].kind = GapKind::Branch;
    let mut part = CoverageResult::of("rust", "lines", vec![whole], String::new());
    part.is_partial = true;
    part.unmeasured = (0..6).map(|at| format!("{at}.rs")).collect();
    let part = TestResult {
        coverage: Some(part),
        ..tests(1, 0, vec![])
    };
    assert_eq!(
        text(part),
        "1 passed · 840ms\n\
         Coverage by the selected tests: 100.0% of lines (9/9), 50.0% of branches (1/2)\n\
         100.0% whole.rs never ran: 6; ran in part: 4\n\
         Not measured: 6 source files that this run did not load or that the project leaves out: \
         0.rs, 1.rs, 2.rs, 3.rs, 4.rs\n\
         … 1 more files in result[\"coverage\"][\"unmeasured\"]"
    );
    let nothing = text(result(vec![]));
    assert!(
        nothing.contains("\nNo coverage: the run measured no source file."),
        "{nothing}"
    );
    let many = (0..7).map(|at| file(&format!("{at}.py"), 2, &[]));
    let text = text(result(many.collect()));
    assert!(text.ends_with("4.py\n… 2 more files in result[\"coverage\"][\"files\"]"));
}

#[test]
fn a_build_shows_its_verdict_and_the_evidence() {
    let built = BuildResult {
        language: "rust".into(),
        target: "app".into(),
        artifacts: vec![BuildArtifact {
            path: "target/debug/app".into(),
            kind: "binary".into(),
            size_bytes: 9,
        }],
        duration_ms: 12_345,
        output: "Finished".into(),
        is_built: true,
        ..BuildResult::default()
    };
    assert_eq!(text(built.clone()), "Build succeeded · 12.34s");
    let failed = BuildResult {
        is_built: false,
        output: "error: linker failed\n".into(),
        ..built.clone()
    };
    assert_eq!(
        text(failed.clone()),
        "Build failed · 12.34s\nerror: linker failed"
    );
    let located = BuildResult {
        diagnostics: vec![
            row(Level::Warning, ("src/a.rs", 2, 5), "unused", "unused `x`"),
            row(Level::Error, ("src/a.rs", 1, 5), "E0308", "mismatched"),
        ],
        errors: 1,
        warnings: 1,
        ..failed
    };
    assert_eq!(
        text(located.clone()),
        "Build failed · 12.34s\nsrc/a.rs:1:5 E0308 mismatched\nWarnings:\n\
         src/a.rs:2:5 unused unused `x`\nRunner log in result[\"output\"]"
    );
    let warned = BuildResult {
        diagnostics: vec![located.diagnostics[0].clone()],
        ..built
    };
    assert_eq!(
        text(warned),
        "Build succeeded · 12.34s\nsrc/a.rs:2:5 unused unused `x`"
    );
}

#[test]
fn an_evaluation_shows_what_it_printed_and_gave() {
    for (output, value, error, expected) in [
        ("", "142", "", "142\n· 3ms"),
        ("a\n", "42", "", "a\n42\n· 3ms"),
        ("a", "42", "", "a\n42\n· 3ms"),
        ("half", "", "Trace\n  boom\n", "half\nTrace\n  boom\n· 3ms"),
        ("", "", "", "finished\n· 3ms"),
        (" \n", "", "", "finished\n· 3ms"),
    ] {
        assert_eq!(text(evaluated(output, value, error)), expected);
    }
    let repaired = ReplResult {
        repairs: names(&["added ) on line 2", "added ] on line 3"]),
        duration_ms: 0,
        ..evaluated("", "4", "")
    };
    assert_eq!(
        text(repaired.clone()),
        "4\n↳ repaired: added ) on line 2\n↳ repaired: added ] on line 3\n· <1ms"
    );
    let silent = ReplResult {
        value: String::new(),
        ..repaired
    };
    assert_eq!(
        text(silent),
        "\n↳ repaired: added ) on line 2\n↳ repaired: added ] on line 3\n· <1ms"
    );
    let output = "x".repeat(4000);
    let long = shown(evaluated(&output, "", "trace end"));
    assert_eq!(long["output"], output);
    assert_eq!(
        long["text"],
        format!(
            "{}\n…\n{}\ntrace end\n· 3ms",
            "x".repeat(700),
            "x".repeat(290)
        )
    );
    // The tool measured its own time.
    assert_eq!(timed(evaluated("", "4", ""), 950), "4\n· 3ms");
}

#[test]
fn a_session_shows_its_language_and_state() {
    for state in ReplState::ALL.iter().copied() {
        let session = ReplSession {
            language: "rust".into(),
            id: "/repo".into(),
            directory: "/repo".into(),
            command: names(&["driver"]),
            state,
            is_running: state != ReplState::Stopped,
            detail: "bindings kept".into(),
        };
        let word = state.wire();
        assert_eq!(text(session.clone()), format!("rust · {word}"));
        assert_eq!(timed(session, 5), format!("rust · {word} · 5ms"));
    }
}

#[test]
fn the_gateway_times_only_what_did_not_time_itself() {
    let mut refresh = json!({"not_loaded":[],"reloaded":["app"],"warning":"stale"});
    time_reply(&mut refresh, 21);
    assert_eq!(
        refresh.to_string(),
        r#"{"not_loaded":[],"reloaded":["app"],"warning":"stale","duration_ms":21}"#
    );
    time_reply(&mut refresh, 50);
    assert_eq!(refresh["duration_ms"], 21);
    // An answer that is no result of a tool with a text: a coverage report, a REPL refresh.
    for plain in [
        json!({"value":1}),
        json!({"meta":{"version":"7"},"files":{},"totals":{}}),
        json!({"session":{"state":"ready","is_running":true},"restarted":false}),
        json!({"reloaded":["app"]}),
        json!(["a", "b"]),
        json!([7]),
        json!("text"),
        Value::Null,
    ] {
        let mut reply = plain.clone();
        time_reply(&mut reply, 10);
        assert_eq!(reply, plain);
    }
}

#[test]
fn a_short_time_is_not_zero() {
    for (ms, expected) in [
        (0, "<1ms"),
        (1, "1ms"),
        (999, "999ms"),
        (1000, "1.00s"),
        (61_239, "61.23s"),
    ] {
        assert_eq!(elapsed_label(ms), expected);
    }
}
