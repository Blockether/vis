//! pytest's JUnit report, as a test result.
//!
//! Counts and failures come from the report pytest writes, never from its
//! printed output. `junit_family=xunit1` keeps the file and line of each case.

use quick_xml::{Reader, XmlVersion, events::BytesStart, events::Event};
use vis_lang::{TestFailure, TestResult};

/// Why a report could not be read.
#[derive(Debug, Eq, PartialEq)]
pub struct Report(String);

impl std::fmt::Display for Report {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str(&self.0)
    }
}

impl std::error::Error for Report {}

/// The JUnit XML pytest wrote, as a test result.
///
/// # Errors
/// The report is not JUnit XML.
pub fn result_of(report: &str, output: &str, duration_ms: u64) -> Result<TestResult, Report> {
    let mut reader = Reader::from_str(report);
    reader.config_mut().trim_text(false);
    let mut totals = Totals::default();
    let mut current: Option<Case> = None;
    let mut problem: Option<Problem> = None;
    loop {
        let event = reader
            .read_event()
            .map_err(|_| Report("pytest did not write a JUnit report".into()))?;
        match event {
            Event::Eof => break,
            Event::Start(start) => match name_of(&start).as_slice() {
                b"testsuite" => totals.add(&start),
                b"testcase" => current = Some(Case::of(&start)),
                b"failure" | b"error" => problem = Some(Problem::of(&start)),
                _ => {}
            },
            Event::Empty(start) => match name_of(&start).as_slice() {
                b"testsuite" => totals.add(&start),
                b"failure" | b"error" => {
                    if let Some(case) = current.as_ref() {
                        totals.record(case, &Problem::of(&start));
                    }
                }
                _ => {}
            },
            Event::Text(text) => {
                if let Some(problem) = problem.as_mut() {
                    problem.text.push_str(&String::from_utf8_lossy(&text));
                }
            }
            Event::CData(data) => {
                if let Some(problem) = problem.as_mut() {
                    problem.text.push_str(&String::from_utf8_lossy(&data));
                }
            }
            Event::End(end) => match end.name().as_ref() {
                b"failure" | b"error" => {
                    if let (Some(case), Some(problem)) = (current.as_ref(), problem.take()) {
                        totals.record(case, &problem);
                    }
                }
                b"testcase" => current = None,
                _ => {}
            },
            _ => {}
        }
    }
    Ok(TestResult {
        language: "python".into(),
        total: totals.total,
        passed: totals
            .total
            .saturating_sub(totals.failed)
            .saturating_sub(totals.skipped),
        failed: totals.failed,
        skipped: totals.skipped,
        duration_ms,
        output: output.trim().to_owned(),
        is_passed: totals.total > 0 && totals.failed == 0 && totals.failures.is_empty(),
        failures: totals.failures,
        coverage: None,
    })
}

#[derive(Default)]
struct Totals {
    total: u32,
    failed: u32,
    skipped: u32,
    failures: Vec<TestFailure>,
    failed_cases: std::collections::HashMap<Case, usize>,
}

impl Totals {
    fn add(&mut self, suite: &BytesStart<'_>) {
        self.total += count(suite, "tests");
        self.failed += count(suite, "failures") + count(suite, "errors");
        self.skipped += count(suite, "skipped");
    }

    // pytest emits another testcase for a failed teardown, but counts one test.
    fn record(&mut self, case: &Case, problem: &Problem) {
        let failure = case.failure(problem);
        if problem.error
            && let Some(index) = self.failed_cases.remove(case)
        {
            self.failures[index]
                .message
                .push_str(&format!("\n{}", failure.message));
            self.failed = self.failed.saturating_sub(1);
        } else {
            if !problem.error {
                self.failed_cases.insert(case.clone(), self.failures.len());
            }
            self.failures.push(failure);
        }
    }
}

#[derive(Clone, Hash, Eq, PartialEq)]
struct Case {
    name: String,
    classname: String,
    file: String,
    line: u32,
}

impl Case {
    fn of(start: &BytesStart<'_>) -> Self {
        let line = attr(start, "line")
            .and_then(|line| line.trim().parse::<u32>().ok())
            .map_or(0, |line| line + 1);
        Self {
            name: attr(start, "name").unwrap_or_default(),
            classname: attr(start, "classname").unwrap_or_default(),
            file: attr(start, "file").unwrap_or_default(),
            line,
        }
    }

    /// The case's name under its classes, nested names joined with ' › '.
    fn test_name(&self) -> String {
        let module = if self.file.is_empty() {
            String::new()
        } else {
            let replaced = self.file.replace('\\', "/");
            let file = Path::new(&replaced);
            file.with_extension("").to_string_lossy().replace('/', ".")
        };
        let prefix = format!("{module}.");
        if !module.is_empty() && self.classname.starts_with(&prefix) {
            let classes = &self.classname[prefix.len()..];
            let mut parts: Vec<&str> = classes.split('.').collect();
            parts.push(&self.name);
            return parts.join(" › ");
        }
        self.name.clone()
    }

    fn failure(&self, problem: &Problem) -> TestFailure {
        let said = if problem.message.trim().is_empty() {
            problem.text.clone()
        } else {
            problem.message.clone()
        };
        TestFailure {
            test: self.test_name(),
            path: self.file.clone(),
            line: self.line,
            message: said.trim().to_owned(),
        }
    }
}

struct Problem {
    error: bool,
    message: String,
    text: String,
}

impl Problem {
    fn of(start: &BytesStart<'_>) -> Self {
        Self {
            error: name_of(start) == b"error",
            message: attr(start, "message").unwrap_or_default(),
            text: String::new(),
        }
    }
}

use std::path::Path;

fn name_of(start: &BytesStart<'_>) -> Vec<u8> {
    start.name().as_ref().to_vec()
}

fn count(start: &BytesStart<'_>, key: &str) -> u32 {
    attr(start, key)
        .and_then(|value| value.trim().parse::<u32>().ok())
        .unwrap_or(0)
}

fn attr(start: &BytesStart<'_>, key: &str) -> Option<String> {
    start
        .attributes()
        .flatten()
        .find(|attribute| attribute.key.as_ref() == key.as_bytes())
        .and_then(|attribute| attribute.normalized_value(XmlVersion::Implicit1_0).ok())
        .map(|value| value.into_owned())
}

#[cfg(test)]
mod tests {
    use super::*;

    const REPORT: &str = r#"<?xml version="1.0" encoding="utf-8"?>
<testsuites>
  <testsuite name="pytest" errors="1" failures="1" skipped="1" tests="4" time="0.12">
    <testcase classname="tests.test_math" name="test_add" file="tests/test_math.py" line="2" time="0.01"/>
    <testcase classname="tests.test_math.TestSums" name="test_zero" file="tests/test_math.py" line="9" time="0.01">
      <failure message="assert 1 == 2">def test_zero():
&gt;       assert 1 == 2
E       assert 1 == 2</failure>
    </testcase>
    <testcase classname="tests.test_math" name="test_skip" file="tests/test_math.py" line="14" time="0.0">
      <skipped type="pytest.skip" message="no reason"/>
    </testcase>
    <testcase classname="tests.test_math" name="test_boom" file="tests/test_math.py" line="18" time="0.01">
      <error message="fixture 'db' not found">/tmp/x.py:1: FixtureLookupError</error>
    </testcase>
  </testsuite>
</testsuites>"#;

    #[test]
    fn counts_come_from_the_suite_and_names_join_their_classes() {
        let result = result_of(REPORT, " 4 tests  ", 7).unwrap();
        // passed counts what neither failed nor skipped, as the Python tool does.
        assert_eq!(
            (result.total, result.passed, result.failed, result.skipped),
            (4, 1, 2, 1)
        );
        assert_eq!(result.duration_ms, 7);
        assert_eq!(result.output, "4 tests");
        assert!(!result.is_passed);
        assert_eq!(result.failures.len(), 2);
        assert_eq!(result.failures[0].test, "TestSums › test_zero");
        assert_eq!(result.failures[0].line, 10);
        assert_eq!(result.failures[0].path, "tests/test_math.py");
        assert_eq!(result.failures[0].message, "assert 1 == 2");
        assert_eq!(result.failures[1].test, "test_boom");
        assert_eq!(result.failures[1].message, "fixture 'db' not found");
    }

    #[test]
    fn empty_discovery_is_not_a_pass() {
        assert!(
            !result_of(r#"<testsuite tests="0"/>"#, "", 0)
                .unwrap()
                .is_passed
        );
    }

    #[test]
    fn a_test_and_its_teardown_fail_only_once() {
        let xml = r#"<testsuite tests="2" failures="1" errors="1">
            <testcase name="bad"><failure message="assert"/></testcase>
            <testcase name="bad"><error message="failed on teardown with error"/></testcase>
            <testcase name="good"/></testsuite>"#;
        let result = result_of(xml, "", 0).unwrap();
        assert_eq!((result.total, result.failed, result.passed), (2, 1, 1));
        assert_eq!(result.failures.len(), 1);
        assert!(result.failures[0].message.contains("teardown"));
    }

    #[test]
    fn a_clean_suite_passes_and_a_broken_report_is_refused() {
        let clean = result_of(
            r#"<testsuite tests="1" failures="0" errors="0" skipped="0"><testcase classname="a" name="b"/></testsuite>"#,
            "",
            0,
        )
        .unwrap();
        assert!(clean.is_passed);
        assert_eq!(clean.total, 1);
        assert!(result_of("<not xml", "", 0).is_err());
    }
}
