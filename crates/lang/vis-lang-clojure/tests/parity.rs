//! Shared fixtures for Clojure project tools.
//!
//! A request is what the library sees, so it can be checked without a host:
//! the declaration normalizes the arguments and `request` builds the JSON line.
//! The answers in the same fixture then check what the contract result says.

use serde_json::{Value, json};
use vis_extension::Error;
use vis_lang::ReplState;
use vis_lang_clojure::{
    answer::{Repl, read},
    declaration, map,
    request::{self, Args, Plan, ReplOp, Verb},
};

/// The words a fault carries to the caller.
fn said(error: Error) -> String {
    match error {
        Error::Handler(fault) | Error::Remote(fault) => fault.message,
        other => other.to_string(),
    }
}

fn fixtures() -> Vec<Value> {
    serde_json::from_str(include_str!("fixtures/tool_parity.json")).expect("the fixture is JSON")
}

/// The entry of the first case of a tool whose answer holds `key`.
fn case(tool: &str, key: &str) -> Value {
    fixtures()
        .into_iter()
        .find(|entry| {
            entry["tool"].as_str() == Some(tool)
                && entry
                    .get("answers")
                    .is_some_and(|answers| answers.get(key).is_some())
        })
        .unwrap_or_else(|| panic!("no {tool} case with {key}"))
}

/// The arguments a caller gives, with the positional word as its named argument.
fn arguments(entry: &Value) -> Value {
    let mut options = entry.get("options").cloned().unwrap_or_else(|| json!({}));
    if let Some(word) = entry
        .get("positional")
        .and_then(Value::as_array)
        .and_then(|rows| rows.first())
        .and_then(Value::as_str)
    {
        options["code"] = json!(word);
    }
    options
}

/// The code an evaluation sends: the repaired text when the reader changed it.
fn evaluated(entry: &Value, args: &Value) -> String {
    entry
        .get("repair")
        .and_then(|repair| repair.get("code"))
        .and_then(Value::as_str)
        .map(str::to_owned)
        .unwrap_or_else(|| {
            args.get("code")
                .and_then(Value::as_str)
                .unwrap_or_default()
                .to_owned()
        })
}

#[test]
fn every_case_sends_the_request_the_other_implementations_send() {
    let mut checked = 0;
    for entry in fixtures() {
        let tool = entry["tool"].as_str().expect("a case names its tool");
        let row = declaration::row(tool).expect("the tool is declared");
        let args = arguments(&entry);
        let Ok(args) = declaration::normalize(row, args) else {
            assert!(
                entry.get("request").is_none(),
                "{tool}: an argument was refused but a request was expected"
            );
            continue;
        };
        let code = evaluated(&entry, &args);
        let args: Args = read(args);
        let targets = request::list(&args.paths);
        let plan = Plan {
            targets: &targets,
            code: &code,
        };
        let Ok(ask) = request::ask(tool, &args, &plan) else {
            assert!(
                entry.get("request").is_none(),
                "{tool}: a refused call expected a request"
            );
            continue;
        };
        if let Some(wanted) = entry.get("request") {
            assert_eq!(
                &json!(ask.arg),
                wanted,
                "{tool}: the library hears another request"
            );
            checked += 1;
        }
    }
    assert!(checked >= 10, "only {checked} requests were checked");
}

#[test]
fn the_verb_of_every_tool_is_the_one_the_library_answers() {
    let mut verbs = Vec::new();
    for entry in fixtures() {
        let tool = entry["tool"].as_str().expect("a case names its tool");
        let row = declaration::row(tool).expect("the tool is declared");
        let args = arguments(&entry);
        let Ok(args) = declaration::normalize(row, args) else {
            continue;
        };
        let code = evaluated(&entry, &args);
        let args: Args = read(args);
        let plan = Plan {
            targets: &[],
            code: &code,
        };
        let Ok(ask) = request::ask(tool, &args, &plan) else {
            continue;
        };
        verbs.push((tool.to_owned(), ask.verb));
    }
    assert!(verbs.contains(&("format".into(), Verb::Format)));
    assert!(verbs.contains(&("check".into(), Verb::Lint)));
    assert!(verbs.contains(&("run_tests".into(), Verb::Test)));
    assert!(verbs.contains(&("repl_start".into(), Verb::Repl(ReplOp::Start))));
    assert!(verbs.contains(&("repl_status".into(), Verb::Repl(ReplOp::Status))));
    assert!(verbs.contains(&("repl_eval".into(), Verb::ReplEval)));
    assert!(verbs.contains(&("repl_refresh".into(), Verb::Repl(ReplOp::Refresh))));
}

#[test]
fn formatting_without_paths_or_source_is_refused() {
    let refused = fixtures()
        .into_iter()
        .find(|entry| entry["error"].as_str() == Some("format requires paths or source, not both"))
        .expect("the fixture has the case");
    let row = declaration::row("format").expect("declared");
    let args = declaration::normalize(row, arguments(&refused)).expect("the arguments are typed");
    let error = request::ask("format", &read(args), &Plan::default()).expect_err("it is refused");
    assert!(said(error).contains("paths or source, not both"));
    let dry = declaration::normalize(row, serde_json::json!({"dry": true})).expect("typed");
    assert_eq!(
        request::format_paths(&read(dry)).expect("the project"),
        ["."]
    );
}

#[test]
fn format_refuses_old_flags_and_unsafe_targets() {
    let row = declaration::row("format").expect("declared");
    for flag in ["is_written", "write"] {
        let error = declaration::normalize(row, json!({"paths": ["src"], flag: false}))
            .expect_err("the public tool refuses the old flag");
        assert_eq!(said(error), format!("Unknown argument {flag}."));
    }
    for dry in [json!("true"), json!(1), Value::Null] {
        let error = declaration::normalize(row, json!({"paths": "src", "dry": dry}))
            .expect_err("dry must be a boolean");
        assert!(said(error).contains("Argument dry must match"));
    }
    for call in [
        json!({"paths": []}),
        json!({"paths": " "}),
        json!({"paths": ["src", " "]}),
        json!({"paths": ["src", 1]}),
        json!({"paths": [], "source": ""}),
        json!({"paths": ["src"], "source": ""}),
        json!({"paths": ["src"]}),
    ] {
        let args = declaration::normalize(row, call.clone()).expect("typed arguments");
        assert!(
            request::ask("format", &read(args), &Plan::default()).is_err(),
            "{call}"
        );
    }
}

#[test]
fn formatted_files_report_what_changed_and_what_was_written() {
    let files = fixtures()
        .into_iter()
        .map(|entry| entry["answers"]["format"]["files"].clone())
        .find(Value::is_array)
        .expect("the fixture has formatted files");
    let result = map::format_files(read(files));
    assert_eq!(result.changed, ["src/a.clj"]);
    assert_eq!(result.unchanged, ["src/b.clj"]);
    assert!(result.is_written);
    assert_eq!(result.language, "clojure");
    let dry = json!([{"path": "src/a.clj", "changed": true, "wrote": false}]);
    let preview = map::format_files(read(dry));
    assert_eq!(preview.changed, ["src/a.clj"]);
    assert!(!preview.is_written);
}

#[test]
fn a_lint_keeps_the_findings_its_linter_reported() {
    let entry = case("check", "lint");
    let result = map::lint(read(entry["answers"]["lint"].clone()));
    assert_eq!(result.files, 1);
    assert_eq!(result.chosen_by, "clj-kondo + compiler");
    assert_eq!(result.diagnostics.len(), 2);
    assert_eq!(result.diagnostics[0].rule, "unresolved-symbol");
    assert_eq!(result.diagnostics[0].line, 2);
    assert_eq!(result.diagnostics[1].rule, "reflection");
    assert_eq!(result.diagnostics[1].column, 0);
    assert_eq!(
        result.diagnostics[1].level,
        vis_lang::results::Level::Warning
    );
}

#[test]
fn a_test_run_counts_its_cases_and_keeps_its_coverage() {
    let entry = case("run_tests", "test");
    let answer = read(entry["answers"]["test"].clone());
    let result = map::test_result(answer, 12, "/project").expect("it ran");
    assert_eq!(result.total, 2);
    assert_eq!((result.passed, result.failed, result.skipped), (1, 1, 1));
    assert!(!result.is_passed);
    assert_eq!(result.duration_ms, 12);
    assert_eq!(result.failures[0].test, "has-label");
    assert_eq!(result.failures[0].line, 4);
    let coverage = result.coverage.expect("coverage was measured");
    assert_eq!((coverage.covered, coverage.total), (3, 6));
    assert_eq!(coverage.files.len(), 2);
    let report = std::path::Path::new("/project").join("target/coverage/clofidence.json");
    assert_eq!(coverage.report, report.to_string_lossy());
    // The least covered file is first.
    let shares = coverage.files.iter().map(|file| (file.covered, file.total));
    assert_eq!(shares.collect::<Vec<_>>(), [(0, 2), (3, 4)]);
    assert_eq!(coverage.files[1].gaps[0].line, 6);
    assert_eq!(coverage.files[1].gaps[0].kind, vis_lang::GapKind::Branch);
}

#[test]
fn a_runner_that_never_started_is_a_setup_error() {
    let entry = fixtures()
        .into_iter()
        .find(|entry| {
            entry["tool"].as_str() == Some("run_tests")
                && entry["answers"]["test"]["error"] == "No Lazytest runner."
        })
        .expect("the fixture has the case");
    let answer = read(entry["answers"]["test"].clone());
    let said = map::test_result(answer, 1, "/project").expect_err("no test ran");
    assert!(said.contains("No Lazytest runner."), "{said}");
}

#[test]
fn a_stopped_repl_says_why_its_last_start_failed() {
    let entry = case("repl_status", "repl:status");
    let session = map::session(read(entry["answers"]["repl:status"].clone()), "/project");
    assert!(!session.is_running);
    assert_eq!(session.state, ReplState::Stopped);
    assert!(
        session.detail.contains("last start failed (exit 7)"),
        "{}",
        session.detail
    );
}

#[test]
fn a_repl_session_reports_all_four_states() {
    for (status, state, is_running) in [
        ("starting", ReplState::Warming, false),
        ("up", ReplState::Ready, true),
        ("busy", ReplState::Busy, true),
        ("down", ReplState::Stopped, false),
    ] {
        let session = map::session(
            read(json!({"result": "status", "status": status})),
            "/project",
        );
        assert_eq!(session.state, state);
        assert_eq!(session.is_running, is_running);
    }
}

#[test]
fn a_failed_evaluation_names_its_exception() {
    let answer = fixtures()
        .into_iter()
        .find_map(|entry| {
            let answer = entry["answers"]["repl-eval"].clone();
            answer["status"].as_array().is_some().then_some(answer)
        })
        .expect("the fixture has a failed evaluation");
    let result = map::repl_result(read(answer), "/project", "(/ 1 0)", 1100, vec![]);
    assert!(
        result.error.contains("ArithmeticException"),
        "{}",
        result.error
    );
    assert!(result.is_running);
}

#[test]
fn an_evaluation_that_timed_out_keeps_reading() {
    let entry = fixtures()
        .into_iter()
        .find(|entry| {
            entry["tool"].as_str() == Some("repl_eval")
                && entry["answers"]["repl-eval"]["timed_out"] == true
        })
        .expect("the fixture has the case");
    let result = map::repl_result(
        read(entry["answers"]["repl-eval"].clone()),
        "/project",
        "x",
        10,
        vec![],
    );
    assert!(!result.is_running);
    assert!(
        result.error.contains("Timed out after 10 ms"),
        "{}",
        result.error
    );
}

#[test]
fn code_that_cannot_be_repaired_is_not_evaluated() {
    let entry = fixtures()
        .into_iter()
        .find(|entry| {
            entry
                .get("repair")
                .is_some_and(|repair| repair.get("problem").is_some())
        })
        .expect("the fixture has the case");
    let problem = read(entry["repair"]["problem"].clone());
    let session = map::session(Repl::default(), "/project");
    let result = map::refused("(defn add2 [x]", problem, session);
    assert!(result.error.contains("it closes more than it opens"));
    assert!(
        result.error.contains("Unmatched delimiter"),
        "{}",
        result.error
    );
    assert!(
        result.error.contains("was not evaluated"),
        "{}",
        result.error
    );
    assert!(result.repairs.is_empty());
    assert_eq!(result.code, "(defn add2 [x]");
}

#[test]
fn long_test_logs_keep_the_cause_and_summary_within_budget() {
    let mut entry = case("run_tests", "test");
    let answer = &mut entry["answers"]["test"];
    answer["output"] = json!(format!("{}1 failed", "ż".repeat(8000)));
    let result = map::test_result(read(answer.clone()), 12, "/project").unwrap();
    assert!(result.output.chars().count() <= 4000);
    assert!(result.output.ends_with("1 failed"));
    assert_eq!(result.failures[0].test, "has-label");
    assert!(result.coverage.is_some());
    let setup = json!({"error":"Missing runner", "output":answer["output"]});
    let error = map::test_result(read(setup), 1, "/project").unwrap_err();
    assert!(error.chars().count() <= 1000);
    assert!(error.contains("Missing runner"));
}

#[test]
fn keyword_selects_one_var() {
    let args = json!({"keyword":"x-test/adds"});
    let ask = request::ask("run_tests", &read(args), &Plan::default()).unwrap();
    assert_eq!(ask.arg.vars, ["x-test/adds"]);
    let args = json!({"vars":["one"],"keyword":"two"});
    assert!(request::ask("run_tests", &read(args), &Plan::default()).is_err());
}

#[test]
fn scope_comes_from_explicit_selectors() {
    let row = declaration::row("run_tests").unwrap();
    assert!(declaration::normalize(row, json!({"affected": true})).is_err());
    let args = declaration::normalize(row, json!({"paths": "test/a_test.clj", "keyword": "adds"}))
        .unwrap();
    let ask = request::ask("run_tests", &read(args), &Plan::default()).unwrap();
    assert_eq!(ask.arg.paths, ["test/a_test.clj"]);
    assert_eq!(ask.arg.vars, ["adds"]);
}

#[test]
fn refresh_refuses_missing_or_malformed_namespace_names() {
    for names in [
        json!([]),
        json!("  "),
        json!(["app.core", null]),
        json!(["app.core", ""]),
    ] {
        let args = json!({"namespaces": names});
        assert!(request::ask("repl_refresh", &read(args), &Plan::default()).is_err());
    }
}

#[test]
fn an_install_is_on_unless_the_person_turns_it_off() {
    let declared = vis_lang_clojure::declaration();
    let setting = &declared["settings"][0];
    assert_eq!(setting["id"], vis_lang_clojure::dependencies::SETTING);
    assert_eq!(setting["type"], "boolean");
    assert_eq!(setting["default"], true);
    assert_eq!(setting["scopes"], json!(["global"]));
}

#[test]
fn tests_after_a_dependency_change_ask_for_a_clean_jvm() {
    let ask = request::ask("run_tests", &Args::default(), &Plan::default()).unwrap();
    assert!(json!(ask.arg).get("clean").is_none());
    assert_eq!(json!(ask.in_clean_jvm().arg)["clean"], true);
}
