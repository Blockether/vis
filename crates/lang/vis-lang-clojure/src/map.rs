//! What the Clojure library reports, as the shared language contract.
//!
//! The Rust keys are the wire keys: every language answers a lint, a test run
//! and a REPL evaluation the same way.

use serde_json::Value;
use vis_lang::line_changes;
use vis_lang::results::{
    CoverageGap, CoverageResult, Diagnostic, FileCoverage, FormatResult, Level, LintResult,
    ReplResult, ReplSession, TestFailure, TestResult,
};

/// The language every result names.
pub const LANGUAGE: &str = "clojure";

/// Text of a key that the library may leave out.
fn text<'a>(value: &'a Value, key: &str) -> &'a str {
    value.get(key).and_then(Value::as_str).unwrap_or_default()
}

/// Number of a key that the library may leave out.
fn number(value: &Value, key: &str) -> u64 {
    value.get(key).and_then(Value::as_u64).unwrap_or(0)
}

/// Words of a key that the library may leave out.
fn words(value: &Value, key: &str) -> Vec<String> {
    value
        .get(key)
        .and_then(Value::as_array)
        .map(|rows| rows.iter().map(text_of).collect())
        .unwrap_or_default()
}

fn text_of(value: &Value) -> String {
    value.as_str().map(str::to_owned).unwrap_or_default()
}

/// One clj-kondo or compiler finding as a contract diagnostic.
pub fn diagnostic(finding: &Value) -> Diagnostic {
    let level = match text(finding, "level") {
        "error" => Level::Error,
        "info" => Level::Info,
        _ => Level::Warning,
    };
    let rule = match text(finding, "type") {
        "" => text(finding, "provider"),
        named => named,
    };
    Diagnostic {
        path: text(finding, "file").to_owned(),
        line: u32::try_from(number(finding, "row")).unwrap_or(0),
        column: u32::try_from(number(finding, "col")).unwrap_or(0),
        level,
        message: text(finding, "message").to_owned(),
        rule: rule.to_owned(),
    }
}

/// A formatted source string, and the lines it changed.
pub fn format_source(source: &str, result: &Value) -> FormatResult {
    let formatted = text(result, "text").to_owned();
    let (lines_added, lines_removed) = line_changes(source, &formatted);
    FormatResult {
        language: LANGUAGE.into(),
        source: formatted,
        lines_added: lines_added as u64,
        lines_removed: lines_removed as u64,
        ..FormatResult::default()
    }
}

/// The files formatting read, split into rewritten and unchanged.
pub fn format_files(files: &[Value]) -> FormatResult {
    let mut changed = Vec::new();
    let mut unchanged = Vec::new();
    let (mut added, mut removed) = (0_u64, 0_u64);
    let mut wrote = false;
    for file in files {
        let path = text(file, "path").to_owned();
        if file.get("changed").and_then(Value::as_bool) == Some(true) {
            let (more, less) = line_changes(text(file, "before"), text(file, "after"));
            added += more as u64;
            removed += less as u64;
            wrote |= file.get("wrote").and_then(Value::as_bool) == Some(true);
            changed.push(path);
        } else {
            unchanged.push(path);
        }
    }
    FormatResult {
        language: LANGUAGE.into(),
        changed,
        unchanged,
        source: String::new(),
        is_written: wrote,
        lines_added: added,
        lines_removed: removed,
        ..FormatResult::default()
    }
}

/// A lint answer, with its findings in the order the linter reported them.
pub fn lint(result: &Value) -> LintResult {
    let findings: Vec<Diagnostic> = result
        .get("findings")
        .and_then(Value::as_array)
        .map(|rows| rows.iter().map(diagnostic).collect())
        .unwrap_or_default();
    let mut lint = LintResult::of(
        LANGUAGE,
        u32::try_from(number(result, "files")).unwrap_or(0),
        findings,
    );
    lint.chosen_by = "clj-kondo + compiler".into();
    lint
}

/// One failing test as a contract failure.
fn failure(fault: &Value) -> TestFailure {
    let name = match text(fault, "test") {
        "" => text(fault, "ns"),
        named => named,
    };
    TestFailure {
        test: name.to_owned(),
        path: text(fault, "file").to_owned(),
        line: u32::try_from(number(fault, "line")).unwrap_or(0),
        message: text(fault, "message").to_owned(),
    }
}

/// A library coverage gap as a contract gap.
fn gap(one: &Value) -> CoverageGap {
    let line = u32::try_from(number(one, "line")).unwrap_or(0);
    CoverageGap {
        line,
        end_line: u32::try_from(number(one, "end_line")).unwrap_or(line),
        kind: match text(one, "kind") {
            "" => "expression".into(),
            named => named.into(),
        },
        detail: text(one, "detail").to_owned(),
    }
}

/// A library coverage answer, or `None` when it measured nothing.
pub fn coverage(measured: &Value, root: &str) -> Option<CoverageResult> {
    if measured.is_null() || !text(measured, "error").is_empty() {
        return None;
    }
    let files: Vec<FileCoverage> = measured
        .get("files")
        .and_then(Value::as_array)
        .map(|rows| {
            rows.iter()
                .map(|one| FileCoverage {
                    path: text(one, "path").to_owned(),
                    covered: number(one, "covered"),
                    total: number(one, "total"),
                    branches_covered: number(one, "branches_covered"),
                    branches_total: number(one, "branches_total"),
                    gaps: one
                        .get("gaps")
                        .and_then(Value::as_array)
                        .map(|gaps| gaps.iter().map(gap).collect())
                        .unwrap_or_default(),
                })
                .collect()
        })
        .unwrap_or_default();
    let covered = files.iter().map(|file| file.covered).sum();
    let total = files.iter().map(|file| file.total).sum();
    let report = text(measured, "report");
    Some(CoverageResult {
        language: LANGUAGE.into(),
        unit: match text(measured, "unit") {
            "" => "expressions".into(),
            named => named.into(),
        },
        covered,
        total,
        files,
        report: if report.is_empty() {
            String::new()
        } else {
            std::path::Path::new(root)
                .join(report)
                .to_string_lossy()
                .into_owned()
        },
        branches_covered: rows_sum(measured, "branches_covered"),
        branches_total: rows_sum(measured, "branches_total"),
    })
}

fn rows_sum(measured: &Value, key: &str) -> u64 {
    measured
        .get("files")
        .and_then(Value::as_array)
        .map(|rows| rows.iter().map(|row| number(row, key)).sum())
        .unwrap_or(0)
}

/// Keep the cause at the start and the runner summary at the end.
fn brief_log(output: String, limit: usize) -> String {
    const GAP: &str = "\n…\n";
    if output.chars().nth(limit).is_none() {
        return output;
    }
    let head = limit / 4;
    let tail = limit.saturating_sub(head + GAP.chars().count());
    let place = |(at, _)| at;
    let start = output.char_indices().nth(head).map_or(0, place);
    let end = output.char_indices().nth_back(tail.saturating_sub(1));
    let end = end.map_or(output.len(), place);
    let part = |range| output.get(range).unwrap_or_default();
    format!("{}{GAP}{}", part(0..start), part(end..output.len()))
}

/// A library test answer as a contract result, with its coverage when measured.
///
/// `Err` carries the runner's own output when it stopped before any test ran:
/// that is a setup error, not one failed test.
pub fn test_result(result: &Value, elapsed_ms: u64, root: &str) -> Result<TestResult, String> {
    let failures: Vec<TestFailure> = result
        .get("failures")
        .and_then(Value::as_array)
        .map(|rows| rows.iter().map(failure).collect())
        .unwrap_or_default();
    let total = {
        let total = number(result, "total");
        if total == 0 {
            number(result, "selected")
        } else {
            total
        }
    };
    let skipped = number(result, "skipped");
    let mut failed = number(result, "fail");
    let mut output = text(result, "output").to_owned();
    let error = text(result, "error");
    if !error.is_empty() && !output.contains(error) {
        output = if output.is_empty() {
            error.to_owned()
        } else {
            format!("{error}\n\n{output}")
        };
    }
    let timed_out = result.get("timed_out").and_then(Value::as_bool) == Some(true);
    if !error.is_empty() && total == 0 && failed == 0 && failures.is_empty() && !timed_out {
        return Err(brief_log(output, 1000));
    }
    let passed_verdict = result.get("is_pass").and_then(Value::as_bool) == Some(true);
    if !passed_verdict && failed == 0 {
        failed = u64::try_from(failures.len()).unwrap_or(1).max(1);
    }
    let measured = result.get("coverage");
    let measured_coverage = measured.and_then(|value| coverage(value, root));
    if let Some(measured) = measured
        && measured_coverage.is_none()
    {
        let why = match text(measured, "error") {
            "" => "the library returned no coverage".to_owned(),
            named => named.to_owned(),
        };
        output = if output.is_empty() {
            format!("No coverage: {why}")
        } else {
            format!("{output}\n\nNo coverage: {why}")
        };
    }
    let counted = total.max(failed);
    Ok(TestResult {
        language: LANGUAGE.into(),
        total: u32::try_from(counted).unwrap_or(u32::MAX),
        passed: u32::try_from(counted - failed).unwrap_or(0),
        failed: u32::try_from(failed).unwrap_or(u32::MAX),
        skipped: u32::try_from(skipped).unwrap_or(0),
        duration_ms: elapsed_ms,
        failures,
        output: brief_log(output, 4000),
        is_passed: counted > 0 && passed_verdict && failed == 0,
        coverage: measured_coverage,
    })
}

/// The last line the launcher printed. It names the cause; the command and the
/// head of the log only say how it started.
fn last_log_line(fields: &Value) -> Option<String> {
    fields
        .get("log_tail")
        .and_then(Value::as_array)?
        .iter()
        .map(text_of)
        .rfind(|line| !line.trim().is_empty())
}

/// The error text of a failed REPL start: one sentence with the cause, then
/// where the log is. Never the command and never the whole log.
pub fn start_failure(result: &Value) -> String {
    let mut said = match text(result, "message") {
        "" => "The nREPL did not start.".to_owned(),
        named => named.to_owned(),
    };
    if let Some(cause) = last_log_line(result) {
        said.push_str(" — ");
        said.push_str(&cause);
    }
    if !text(result, "log").is_empty() {
        said.push_str(&format!(" (log {})", text(result, "log")));
    }
    said
}

/// A REPL lifecycle answer as a contract session, its detail in plain words.
pub fn session(result: &Value, directory: &str) -> ReplSession {
    let state = match text(result, "status") {
        "starting" => "warming",
        "up" => "ready",
        "busy" => "busy",
        _ => "stopped",
    };
    let is_running = matches!(state, "ready" | "busy");
    let happened = match text(result, "result") {
        "status" => state.to_owned(),
        named => named.to_owned(),
    };
    let mut detail = vec![happened.replace('-', " ")];
    if let Some(port) = result
        .get("port")
        .filter(|port| port.as_u64().is_some_and(|p| p > 0))
    {
        detail.push(format!("port {port}"));
    }
    if let Some(pid) = result
        .get("pid")
        .filter(|pid| pid.as_u64().is_some_and(|p| p > 0))
    {
        detail.push(format!("pid {pid}"));
    }
    if !text(result, "message").is_empty() {
        detail.push(text(result, "message").to_owned());
    }
    if text(result, "status") == "starting" && !text(result, "log").is_empty() {
        detail.push(format!("log {}", text(result, "log")));
    }
    let failure = result.get("last_failure").filter(|row| !row.is_null());
    if let Some(failure) = failure
        && !is_running
    {
        detail.push(match failure.get("exit").and_then(Value::as_i64) {
            Some(code) => format!("last start failed (exit {code})"),
            None => "last start failed".to_owned(),
        });
    }
    let mut detail = detail
        .into_iter()
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join(" · ");
    if let Some(failure) = failure
        && !is_running
        && let Some(cause) = last_log_line(failure)
    {
        detail.push('\n');
        detail.push_str(&cause);
    }
    ReplSession {
        language: LANGUAGE.into(),
        id: match text(result, "id") {
            "" => directory.to_owned(),
            named => named.to_owned(),
        },
        directory: match text(result, "cwd") {
            "" => directory.to_owned(),
            named => named.to_owned(),
        },
        command: words(result, "cmd"),
        state: state.into(),
        is_running,
        detail,
    }
}

/// One evaluation in a kept REPL.
pub fn repl_result(
    result: &Value,
    root: &str,
    code: &str,
    timeout_ms: u64,
    repairs: Vec<String>,
) -> ReplResult {
    let printed = text(result, "out").to_owned();
    let stderr = text(result, "err");
    // A failed evaluation names its exception; a healthy one that merely wrote
    // to stderr keeps that as output.
    let status = result.get("status").cloned().unwrap_or(Value::Null);
    let broke = !text(result, "error_message").is_empty()
        || status
            .as_array()
            .is_some_and(|rows| rows.iter().any(|row| row == "eval-error"));
    let named = [text(result, "error_message"), text(result, "context")]
        .iter()
        .filter(|part| !part.trim().is_empty())
        .copied()
        .collect::<Vec<_>>()
        .join(" ");
    let timed_out = result.get("timed_out").and_then(Value::as_bool) == Some(true);
    let mut error = if broke { named } else { String::new() };
    if error.is_empty() && broke {
        error = stderr.to_owned();
    }
    if timed_out && error.is_empty() {
        error = format!("Timed out after {timeout_ms} ms.");
    }
    ReplResult {
        language: LANGUAGE.into(),
        id: match text(result, "repl") {
            "" => root.to_owned(),
            named => named.to_owned(),
        },
        value: text(result, "value").to_owned(),
        output: if broke {
            printed
        } else {
            format!("{printed}{stderr}")
        },
        error,
        duration_ms: number(result, "ms"),
        is_running: !timed_out,
        code: match text(result, "code") {
            "" => code.to_owned(),
            named => named.to_owned(),
        },
        repairs,
    }
}

/// The answer for code the REPL did not get: where it stopped reading, and why.
pub fn refused(code: &str, problem: &Value, why: &str, session: &ReplSession) -> ReplResult {
    ReplResult {
        language: LANGUAGE.into(),
        id: session.id.clone(),
        value: String::new(),
        output: String::new(),
        error: format!(
            "Line {}, column {}: {}. The code was not evaluated.\n\
             No safe repair exists: {why}.\n\
             Balance the delimiters, then evaluate again.",
            number(problem, "line"),
            number(problem, "column"),
            match text(problem, "message") {
                "" => "the code does not read".to_owned(),
                named => named.to_owned(),
            }
        ),
        duration_ms: 0,
        is_running: session.is_running,
        code: code.to_owned(),
        repairs: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::start_failure;
    use serde_json::json;

    #[test]
    fn a_failed_repl_start_names_one_cause_and_the_log() {
        // User report: the failure printed the whole command and the whole tail.
        let said = start_failure(&json!({
            "message": "nREPL launcher exited before accepting connections (exit 1).",
            "cmd": ["clojure", "-M:dev:test:vis/nrepl-launch"],
            "log": "/tmp/vis-nrepl.log",
            "log_tail": ["Unexpected argument: --port", "java: No such file or directory"],
        }));
        assert_eq!(
            said,
            "nREPL launcher exited before accepting connections (exit 1). \
             — java: No such file or directory (log /tmp/vis-nrepl.log)"
        );
        assert!(!said.contains("clojure -M"));
        assert_eq!(said.lines().count(), 1);
    }
}
