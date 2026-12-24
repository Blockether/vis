//! pytest's JUnit report, as a test result.
//!
//! Counts and failures come from the report pytest writes, never from its
//! printed output. `junit_family=xunit1` keeps the file and line of each case.

use std::path::Path;
use vis_lang::junit::{self, Node};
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
    let document = junit::Document::parse(report)
        .map_err(|_| Report("pytest did not write a JUnit report".into()))?;
    let mut totals = Totals::default();
    for node in document.descendants().filter(Node::is_element) {
        match node.tag_name().name() {
            "testsuite" => totals.add(node),
            "testcase" => {
                let mut problems = junit::problems(node);
                if let Some(first) = problems.next() {
                    let case = Case::of(node);
                    totals.record(&case, first);
                    for problem in problems {
                        totals.record(&case, problem);
                    }
                }
            }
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
    fn add(&mut self, suite: Node<'_, '_>) {
        self.total = self.total.saturating_add(count(suite, "tests"));
        self.failed = self
            .failed
            .saturating_add(count(suite, "failures"))
            .saturating_add(count(suite, "errors"));
        self.skipped = self.skipped.saturating_add(count(suite, "skipped"));
    }

    // pytest emits another testcase for a failed teardown, but counts one test.
    fn record(&mut self, case: &Case, problem: Node<'_, '_>) {
        let failure = case.failure(problem);
        if problem.has_tag_name("error")
            && let Some(index) = self.failed_cases.remove(case)
        {
            if let Some(first) = self.failures.get_mut(index) {
                first.message.push_str(&format!("\n{}", failure.message));
            }
            self.failed = self.failed.saturating_sub(1);
        } else {
            if !problem.has_tag_name("error") {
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
    fn of(start: Node<'_, '_>) -> Self {
        let line = start
            .attribute("line")
            .and_then(|line| line.trim().parse::<u32>().ok())
            .map_or(0, |line| line.saturating_add(1));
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
        if !module.is_empty()
            && let Some(classes) = self.classname.strip_prefix(&prefix)
        {
            let mut parts: Vec<&str> = classes.split('.').collect();
            parts.push(&self.name);
            return parts.join(" › ");
        }
        self.name.clone()
    }

    fn failure(&self, problem: Node<'_, '_>) -> TestFailure {
        let body = junit::body(problem);
        let mut message = problem
            .attribute("message")
            .filter(|s| !s.trim().is_empty())
            .map_or_else(|| body.clone(), str::to_owned)
            .trim()
            .to_owned();
        // pytest keeps the cause of a broken module in the body only.
        if message == "collection failure"
            && let Some(cause) = cause(&body)
        {
            message = cause;
        }
        let (mut path, mut line) = (self.file.clone(), self.line);
        match raised_at(&body) {
            Some((at, row)) if path.is_empty() || at == path => (path, line) = (at.into(), row),
            Some((at, row)) => message.push_str(&format!("\n  at {at}:{row}")),
            None => (),
        }
        TestFailure {
            test: self.test_name(),
            path,
            line,
            message,
        }
    }
}

/// The lines that pytest marks with `E`.
fn cause(body: &str) -> Option<String> {
    let lines: Vec<_> = body
        .lines()
        .filter_map(|line| line.strip_prefix("E "))
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .collect();
    (!lines.is_empty()).then(|| lines.join("\n"))
}

/// The last `path:line: ` of the trace inside the project: pytest prints these relative.
fn raised_at(body: &str) -> Option<(&str, u32)> {
    body.lines().rev().find_map(|line| {
        let (place, _) = line.split_once(": ")?;
        let (path, row) = place.rsplit_once(':')?;
        let is_project = Path::new(path).is_relative()
            && !path.starts_with("..")
            && !path.contains("site-packages")
            && path.ends_with(".py")
            && !path.contains(char::is_whitespace);
        let row = row.parse().ok()?;
        is_project.then_some((path, row))
    })
}

fn count(start: Node<'_, '_>, key: &str) -> u32 {
    start
        .attribute(key)
        .and_then(|value| value.trim().parse::<u32>().ok())
        .unwrap_or(0)
}

fn attr(start: Node<'_, '_>, key: &str) -> Option<String> {
    start.attribute(key).map(str::to_owned)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn failure_text_keeps_entities_and_cdata() {
        let xml = r#"<testsuite tests="1" failures="1"><testcase name="cmp"><failure>a &lt; b <![CDATA[&& c]]></failure></testcase></testsuite>"#;
        let result = result_of(xml, "", 1).unwrap();
        assert_eq!(result.failures[0].message, "a < b && c");
    }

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
    fn a_module_that_does_not_load_gives_its_cause_and_place() {
        // The report pytest 9 writes.
        let xml = r#"<testsuite errors="1" tests="1"><testcase classname="" name="tests.test_broken"><error message="collection failure">ImportError while importing test module '/repo/tests/test_broken.py'.
Traceback:
/usr/lib/py/importlib/__init__.py:88: in import_module
    return _bootstrap._gcd_import(name[level:], package, level)
tests/test_broken.py:3: in &lt;module&gt;
    from cart import nothing
E   ImportError: cannot import name 'nothing' from 'cart'</error></testcase></testsuite>"#;
        let failure = &result_of(xml, "", 0).unwrap().failures[0];
        assert_eq!((&*failure.path, failure.line), ("tests/test_broken.py", 3));
        assert_eq!(
            failure.message,
            "ImportError: cannot import name 'nothing' from 'cart'"
        );
    }

    #[test]
    fn a_failure_names_the_line_that_raised() {
        let failure = |raised: &str| {
            let xml = format!(
                r#"<testsuite failures="1" tests="1"><testcase classname="tests.test_a" name="test_x" file="tests/test_a.py" line="2"><failure message="KeyError: 'a'">    def test_x():
tests/test_a.py:5:
E       KeyError: 'a'

{raised}: KeyError</failure></testcase></testsuite>"#
            );
            result_of(&xml, "", 0).unwrap().failures.remove(0)
        };
        let own = failure("tests/test_a.py:6");
        assert_eq!((own.line, &*own.message), (6, "KeyError: 'a'"));
        let deeper = failure("cart/total.py:12");
        assert_eq!(
            (&*deeper.path, deeper.line, &*deeper.message),
            ("tests/test_a.py", 3, "KeyError: 'a'\n  at cart/total.py:12")
        );
        assert_eq!(failure("/usr/lib/py/json.py:9").line, 3);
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
