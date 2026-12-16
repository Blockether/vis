use super::*;

#[test]
fn groups_verbs_in_order_and_routes_only_for_the_work_named() {
    let block = routing(
        "Clojure",
        "clj",
        &["run_tests", "format", "run_tests"],
        &[],
        None,
    )
    .unwrap();
    assert_eq!(
        block,
        concat!(
            "clj surface active — Clojure through its own toolchain:\n",
            "  clj.format · clj.run_tests\n",
            "Use these verbs, not a shell command, to format and test Clojure, and read the typed result.",
        )
    );
    let block = routing(
        "Go",
        "py",
        &["repl_eval", "repl_start", "check"],
        &[" note ", "  ", ""],
        None,
    )
    .unwrap();
    let lines: Vec<_> = block.lines().collect();
    assert_eq!(
        lines[1..3],
        ["  py.check", "  py.repl_start · py.repl_eval"]
    );
    assert!(lines[3].contains("to check Go"));
    assert!(lines[4].contains("nothing in the context"));
    assert!(lines[4].contains("`py.repl_status` tells you"));
    assert_eq!(lines[5], "note");
    let all = routing("Go", "go", VERBS, &[], None).unwrap();
    assert!(all.contains("to format, check, test and build Go"));
    let test_only = routing("JavaScript", "js", &["run_tests", "repl_start"], &[], None).unwrap();
    assert!(test_only.contains("to test JavaScript"));
    assert!(!test_only.contains("js.format") && !test_only.contains("js.check"));
    let repl_only = routing("Go", "go", &["repl_stop"], &[], None).unwrap();
    assert!(!repl_only.contains("not a shell command"));
}

const TOOLS: &[ToolSignature<'_>] = &[
    ToolSignature {
        verb: "repl_eval",
        parameters: "code, *, cwd=''",
        returns: Some("str | None"),
    },
    ToolSignature {
        verb: "repl_status",
        parameters: "cwd=''",
        returns: Some("collections.abc.Sequence[str]"),
    },
    ToolSignature {
        verb: "run_tests",
        parameters: "paths=(), *, keyword='', timeout_s=900",
        returns: Some("'TestResult'"),
    },
];

#[test]
fn signatures_show_arguments_defaults_and_short_type_names() {
    let block = routing(
        "Go",
        "py",
        &["repl_status", "repl_eval", "run_tests"],
        &[],
        Some(TOOLS),
    )
    .unwrap();
    let lines: Vec<_> = block.lines().collect();
    assert_eq!(
        lines[1..4],
        [
            "  py.run_tests(paths=(), *, keyword='', timeout_s=900) -> TestResult",
            "  py.repl_status(cwd='') -> Sequence[str]",
            "  py.repl_eval(code, *, cwd='') -> str | None",
        ]
    );
}

#[test]
fn rejects_empty_unknown_or_unserved_verbs() {
    assert_eq!(
        routing("Go", "py", &[], &[], None),
        Err(RoutingError::NoVerbs)
    );
    for old in ["format_code", "lint_code"] {
        assert!(matches!(
            routing("Go", "go", &[old], &[], None),
            Err(RoutingError::UnknownVerbs(_))
        ));
    }
    let err = routing(
        "Go",
        "py",
        &["check_syntax", "repl_restart", "coverage", "coverage"],
        &[],
        None,
    )
    .unwrap_err();
    assert_eq!(
        err.to_string(),
        "unknown language verbs: check_syntax, coverage, repl_restart"
    );
    assert_eq!(
        routing("Go", "py", &["run_tests", "check"], &[], Some(TOOLS)),
        Err(RoutingError::MissingTool("py.check".into()))
    );
}
