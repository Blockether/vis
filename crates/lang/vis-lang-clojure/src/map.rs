//! What the Clojure library reports, as the shared language contract.
//!
//! The Rust keys are the wire keys: every language answers a lint, a test run
//! and a REPL evaluation the same way.

use crate::answer::{
    Evaluated, Failure, Finding, FindingLevel, FormattedFile, Gap, Linted, Measured, ReaderProblem,
    Repl, ReplStatus, Tested,
};
use vis_lang::line_changes;
use vis_lang::results::{
    CoverageGap, CoverageResult, Diagnostic, FileCoverage, FormatResult, Level, LintResult,
    ReplResult, ReplSession, TestFailure, TestResult,
};

/// The language every result names.
pub const LANGUAGE: &str = "clojure";

/// `text`, or `other` when it is empty.
fn or(text: String, other: &str) -> String {
    if text.is_empty() {
        other.to_owned()
    } else {
        text
    }
}

/// One clj-kondo or compiler finding as a contract diagnostic.
fn diagnostic(finding: Finding) -> Diagnostic {
    Diagnostic {
        path: finding.file,
        line: finding.row,
        column: finding.col,
        level: match finding.level {
            FindingLevel::Error => Level::Error,
            FindingLevel::Info => Level::Info,
            FindingLevel::Warning => Level::Warning,
        },
        message: finding.message,
        rule: or(finding.rule, &finding.provider),
    }
}

/// A formatted source string, and the lines it changed.
pub fn format_source(source: &str, formatted: String) -> FormatResult {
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
pub fn format_files(files: Vec<FormattedFile>) -> FormatResult {
    let mut result = FormatResult {
        language: LANGUAGE.into(),
        ..FormatResult::default()
    };
    for file in files {
        if file.is_changed {
            let (more, less) = line_changes(&file.before, &file.after);
            result.lines_added += more as u64;
            result.lines_removed += less as u64;
            result.is_written |= file.is_written;
            result.changed.push(file.path);
        } else {
            result.unchanged.push(file.path);
        }
    }
    result
}

/// A lint answer, with its findings in the order the linter reported them.
pub fn lint(result: Linted) -> LintResult {
    let findings = result.findings.into_iter().map(diagnostic).collect();
    let mut lint = LintResult::of(LANGUAGE, result.files, findings);
    lint.chosen_by = "clj-kondo + compiler".into();
    lint
}

/// One failing test as a contract failure.
fn failure(fault: Failure) -> TestFailure {
    TestFailure {
        test: or(fault.test, &fault.ns),
        path: fault.file,
        line: fault.line,
        message: fault.message,
    }
}

/// A library coverage gap as a contract gap.
fn gap(one: Gap) -> CoverageGap {
    CoverageGap {
        line: one.line,
        end_line: one.end_line,
        kind: or(one.kind, "expression"),
        detail: one.detail,
    }
}

/// A library coverage answer, or why it measured nothing.
fn coverage(measured: Measured, root: &str) -> Result<CoverageResult, String> {
    if !measured.error.is_empty() {
        return Err(measured.error);
    }
    let files = measured.files.into_iter().map(|one| FileCoverage {
        path: one.path,
        covered: one.covered,
        total: one.total,
        branches_covered: one.branches_covered,
        branches_total: one.branches_total,
        gaps: one.gaps.into_iter().map(gap).collect(),
    });
    let files: Vec<FileCoverage> = files.collect();
    let report = if measured.report.is_empty() {
        String::new()
    } else {
        std::path::Path::new(root)
            .join(measured.report)
            .to_string_lossy()
            .into_owned()
    };
    Ok(CoverageResult {
        language: LANGUAGE.into(),
        unit: or(measured.unit, "expressions"),
        covered: files.iter().map(|file| file.covered).sum(),
        total: files.iter().map(|file| file.total).sum(),
        branches_covered: files.iter().map(|file| file.branches_covered).sum(),
        branches_total: files.iter().map(|file| file.branches_total).sum(),
        files,
        report,
    })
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
pub fn test_result(result: Tested, elapsed_ms: u64, root: &str) -> Result<TestResult, String> {
    let failures: Vec<TestFailure> = result.failures.into_iter().map(failure).collect();
    let total = match result.total {
        0 => result.selected,
        total => total,
    };
    let mut failed = result.fail;
    let (mut output, error) = (result.output, result.error);
    if !error.is_empty() && !output.contains(&error) {
        output = if output.is_empty() {
            error.clone()
        } else {
            format!("{error}\n\n{output}")
        };
    }
    let ran_nothing = total == 0 && failed == 0 && failures.is_empty();
    if !error.is_empty() && ran_nothing && !result.is_timed_out {
        return Err(brief_log(output, 1000));
    }
    if !result.is_pass && failed == 0 {
        failed = u64::try_from(failures.len()).unwrap_or(1).max(1);
    }
    let coverage = match result.coverage.map(|measured| coverage(measured, root)) {
        None => None,
        Some(Ok(measured)) => Some(measured),
        Some(Err(why)) => {
            if !output.is_empty() {
                output.push_str("\n\n");
            }
            output.push_str(&format!("No coverage: {why}"));
            None
        }
    };
    let counted = total.max(failed);
    Ok(TestResult {
        language: LANGUAGE.into(),
        total: u32::try_from(counted).unwrap_or(u32::MAX),
        passed: u32::try_from(counted - failed).unwrap_or(0),
        failed: u32::try_from(failed).unwrap_or(u32::MAX),
        skipped: u32::try_from(result.skipped).unwrap_or(0),
        duration_ms: elapsed_ms,
        failures,
        output: brief_log(output, 4000),
        is_passed: counted > 0 && result.is_pass && failed == 0,
        coverage,
    })
}

/// The last line the launcher printed. It names the cause; the command and the
/// head of the log only say how it started.
fn last_line(log_tail: &[String]) -> Option<&String> {
    log_tail.iter().rfind(|line| !line.trim().is_empty())
}

/// The error text of a failed REPL start: one sentence with the cause, then
/// where the log is. Never the command and never the whole log.
pub fn start_failure(result: Repl) -> String {
    let mut said = or(result.message, "The nREPL did not start.");
    if let Some(cause) = last_line(&result.log_tail) {
        said.push_str(" — ");
        said.push_str(cause);
    }
    if !result.log.is_empty() {
        said.push_str(&format!(" (log {})", result.log));
    }
    said
}

/// A REPL lifecycle answer as a contract session, its detail in plain words.
pub fn session(result: Repl, directory: &str) -> ReplSession {
    let (state, is_running) = match result.status {
        ReplStatus::Starting => ("warming", false),
        ReplStatus::Up => ("ready", true),
        ReplStatus::Busy => ("busy", true),
        ReplStatus::Down => ("stopped", false),
    };
    let happened = match result.result.as_str() {
        "status" => state,
        named => named,
    };
    let mut detail = vec![happened.replace('-', " ")];
    if result.port > 0 {
        detail.push(format!("port {}", result.port));
    }
    if result.pid > 0 {
        detail.push(format!("pid {}", result.pid));
    }
    detail.push(result.message);
    if result.status == ReplStatus::Starting && !result.log.is_empty() {
        detail.push(format!("log {}", result.log));
    }
    let failure = result.last_failure.filter(|_| !is_running);
    if let Some(failure) = &failure {
        detail.push(match failure.exit {
            Some(code) => format!("last start failed (exit {code})"),
            None => "last start failed".to_owned(),
        });
    }
    detail.retain(|part| !part.is_empty());
    let mut detail = detail.join(" · ");
    if let Some(cause) = failure.as_ref().and_then(|row| last_line(&row.log_tail)) {
        detail.push('\n');
        detail.push_str(cause);
    }
    ReplSession {
        language: LANGUAGE.into(),
        id: or(result.id, directory),
        directory: or(result.cwd, directory),
        command: result.cmd,
        state: state.into(),
        is_running,
        detail,
    }
}

/// One evaluation in a kept REPL.
pub fn repl_result(
    result: Evaluated,
    root: &str,
    code: &str,
    timeout_ms: u64,
    repairs: Vec<String>,
) -> ReplResult {
    // A failed evaluation names its exception; a healthy one that merely wrote
    // to stderr keeps that as output.
    let broke =
        !result.error_message.is_empty() || result.status.iter().any(|word| word == "eval-error");
    let mut error = String::new();
    let mut output = result.out;
    if broke {
        let mut named = vec![result.error_message, result.context];
        named.retain(|part| !part.trim().is_empty());
        error = or(named.join(" "), &result.err);
    } else {
        output.push_str(&result.err);
    }
    if result.is_timed_out && error.is_empty() {
        error = format!("Timed out after {timeout_ms} ms.");
    }
    ReplResult {
        language: LANGUAGE.into(),
        id: or(result.repl, root),
        value: result.value,
        output,
        error,
        duration_ms: result.ms,
        is_running: !result.is_timed_out,
        code: or(result.code, code),
        repairs,
    }
}

/// The answer for code the REPL did not get: where it stopped reading, and why.
pub fn refused(code: &str, problem: ReaderProblem, session: ReplSession) -> ReplResult {
    let why = problem.why.as_deref();
    ReplResult {
        language: LANGUAGE.into(),
        id: session.id,
        value: String::new(),
        output: String::new(),
        error: format!(
            "Line {}, column {}: {}. The code was not evaluated.\n\
             No safe repair exists: {}.\n\
             Balance the delimiters, then evaluate again.",
            problem.line,
            problem.column,
            or(problem.message, "the code does not read"),
            why.unwrap_or("no delimiter repair was found"),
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
    use crate::answer::read;
    use serde_json::json;

    #[test]
    fn a_failed_repl_start_names_one_cause_and_the_log() {
        // User report: the failure printed the whole command and the whole tail.
        let said = start_failure(read(json!({
            "message": "nREPL launcher exited before accepting connections (exit 1).",
            "cmd": ["clojure", "-M:dev:test:vis/nrepl-launch"],
            "log": "/tmp/vis-nrepl.log",
            "log_tail": ["Unexpected argument: --port", "java: No such file or directory"],
        })));
        assert_eq!(
            said,
            "nREPL launcher exited before accepting connections (exit 1). \
             — java: No such file or directory (log /tmp/vis-nrepl.log)"
        );
        assert!(!said.contains("clojure -M"));
        assert_eq!(said.lines().count(), 1);
    }
}
