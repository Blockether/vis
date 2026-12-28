//! Results of language tools: a format, a lint, a test run, a build or a REPL evaluation. Each
//! language answers with the same fields. Coverage percentages are accessors, not fields.

pub mod grouped;
use serde::{Deserialize, Serialize};
use std::fmt;

macro_rules! shape {
    ($(#[$meta:meta])* pub struct $name:ident { $($body:tt)* }) => {
        $(#[$meta])*
        #[derive(Clone, Debug, Default, Deserialize, PartialEq, Serialize)]
        #[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
        pub struct $name { $($body)* }
    };
}

// The worst comes first in the order. The doc comment is a part of each tool declaration.
/// How bad a finding is.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
#[serde(rename_all = "lowercase")]
pub enum Level {
    #[default]
    Error,
    Warning,
    Info,
}

impl Level {
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Error => "error",
            Self::Warning => "warning",
            Self::Info => "info",
        }
    }
}

shape! {
    /// One located finding from a linter, compiler or formatter.
    pub struct Diagnostic {
        /// File the finding is about; empty for a source string.
        pub path: String,
        /// 1-based line, or 0 when the tool located nothing.
        pub line: u32,
        /// 1-based column, or 0 when the tool located nothing.
        pub column: u32,
        pub level: Level,
        /// What the tool reported.
        pub message: String,
        /// Rule that fired; empty when the tool names none.
        #[serde(default)]
        pub rule: String,
    }
}

impl fmt::Display for Diagnostic {
    /// `path:line:column level [rule] message`, as compilers print it.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let path = if self.path.is_empty() {
            "source"
        } else {
            &self.path
        };
        let mut row = path.to_owned();
        if self.line != 0 {
            row.push_str(&format!(":{}", self.line));
            if self.column != 0 {
                row.push_str(&format!(":{}", self.column));
            }
        }
        row.push(' ');
        row.push_str(self.level.as_str());
        if !self.rule.is_empty() {
            row.push(' ');
            row.push_str(&self.rule);
        }
        row.push(' ');
        row.push_str(&self.message);
        f.write_str(row.trim_end())
    }
}

/// Count findings at error and warning level, in that order.
#[must_use]
pub fn counts(diagnostics: &[Diagnostic]) -> (u32, u32) {
    diagnostics
        .iter()
        .fold((0, 0), |(errors, warnings), row| match row.level {
            Level::Error => (errors.saturating_add(1), warnings),
            Level::Warning => (errors, warnings.saturating_add(1)),
            Level::Info => (errors, warnings),
        })
}

shape! {
    /// What formatting changed.
    pub struct FormatResult {
        pub language: String,
        /// Files whose contents were rewritten.
        pub changed: Vec<String>,
        /// Files that were already formatted.
        pub unchanged: Vec<String>,
        /// Formatted text when a source string was formatted.
        #[serde(default)]
        pub source: String,
        /// Whether the files on disk were rewritten.
        #[serde(default)]
        pub is_written: bool,
        /// Lines formatting added, over every file or the source string.
        #[serde(default)]
        pub lines_added: u64,
        /// Lines formatting removed; a changed line counts as removed and added.
        #[serde(default)]
        pub lines_removed: u64,
        /// Command that ran, as argv; empty when the tool does not say.
        #[serde(default)]
        pub command: Vec<String>,
        /// Who chose the command: project, global, or preset:<name>.
        #[serde(default)]
        pub chosen_by: String,
    }
}

shape! {
    /// What a linter found.
    pub struct LintResult {
        pub language: String,
        /// Number of files the linter read.
        pub files: u32,
        /// Findings at error level.
        pub errors: u32,
        /// Findings at warning level.
        pub warnings: u32,
        /// The findings, in file order.
        #[serde(with="grouped")]
#[cfg_attr(feature="manifest", schemars(with="Vec<grouped::Group<Diagnostic, grouped::DiagnosticSite>>"))]
pub diagnostics: Vec<Diagnostic>,
        /// Whether the linter reported nothing at all.
        pub is_clean: bool,
        #[serde(default)]
        pub command: Vec<String>,
        #[serde(default)]
        pub chosen_by: String,
    }
}

impl LintResult {
    /// A result whose counts and verdict follow from `diagnostics`.
    #[must_use]
    pub fn of(language: impl Into<String>, files: u32, diagnostics: Vec<Diagnostic>) -> Self {
        let (errors, warnings) = counts(&diagnostics);
        Self {
            language: language.into(),
            files,
            errors,
            warnings,
            is_clean: diagnostics.is_empty(),
            diagnostics,
            ..Self::default()
        }
    }
}

shape! {
    /// Whether sources parse.
    pub struct SyntaxResult {
        pub language: String,
        /// Number of files or source strings the parser read.
        pub files: u32,
        /// The first error in each source that does not parse, in file order.
        #[serde(with="grouped")]
#[cfg_attr(feature="manifest", schemars(with="Vec<grouped::Group<Diagnostic, grouped::DiagnosticSite>>"))]
pub diagnostics: Vec<Diagnostic>,
        /// Whether every source parsed.
        pub is_clean: bool,
    }
}

impl SyntaxResult {
    /// A result that is clean exactly when no source failed to parse.
    #[must_use]
    pub fn of(language: impl Into<String>, files: u32, diagnostics: Vec<Diagnostic>) -> Self {
        Self {
            language: language.into(),
            files,
            is_clean: diagnostics.is_empty(),
            diagnostics,
        }
    }
}

shape! {
    /// One failing test.
    pub struct TestFailure {
        /// Test name as the runner spells it, nested names joined with ' › '.
        pub test: String,
        /// File containing the test; empty when unknown.
        pub path: String,
        /// 1-based line, or 0 when the runner located nothing.
        pub line: u32,
        /// Why it failed: the reason first, its details below.
        pub message: String,
    }
}

/// What a coverage gap is.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
#[serde(rename_all = "lowercase")]
pub enum GapKind {
    #[default]
    Line,
    Branch,
    Expression,
}

impl GapKind {
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Line => "line",
            Self::Branch => "branch",
            Self::Expression => "expression",
        }
    }
}

shape! {
    /// A place that never ran.
    pub struct CoverageGap {
        /// 1-based first line, or 0 when the tool located nothing.
        pub line: u32,
        /// 1-based last line; equal to `line` for one line.
        pub end_line: u32,
        pub kind: GapKind,
        /// What never ran, such as the source text or `12 -> 14`.
        pub detail: String,
    }
}

shape! {
    /// How much of one source file the tests ran, and where they did not.
    pub struct FileCoverage {
        pub path: String,
        /// Measured points that ran: lines, or expressions.
        pub covered: u64,
        /// Measured points in the file.
        pub total: u64,
        #[serde(default)]
        pub branches_covered: u64,
        #[serde(default)]
        pub branches_total: u64,
        /// Places that never ran, in line order.
        #[serde(default)]
        pub gaps: Vec<CoverageGap>,
    }
}

shape! {
    /// Coverage of one test run.
    pub struct CoverageResult {
        pub language: String,
        /// What the tool counts: lines, or expressions.
        pub unit: String,
        pub covered: u64,
        pub total: u64,
        /// Measured files, least covered first.
        pub files: Vec<FileCoverage>,
        /// Report file the run wrote, for other tools to read.
        #[serde(default)]
        pub report: String,
        #[serde(default)]
        pub branches_covered: u64,
        #[serde(default)]
        pub branches_total: u64,
        /// Source files that the run did not measure. The counts leave them out.
        #[serde(default)]
        pub unmeasured: Vec<String>,
        /// Whether the call selected some of the tests. Others can cover the gaps.
        #[serde(default)]
        pub is_partial: bool,
    }
}

#[expect(
    clippy::cast_precision_loss,
    clippy::as_conversions,
    reason = "Percent follows the reference ratio in double precision"
)]
fn percent(covered: u64, total: u64) -> f64 {
    if total == 0 {
        return 0.0;
    }
    let value = 100.0 * covered as f64 / total as f64;
    // Round the binary ratio once, like the reference round(value, 1).
    format!("{value:.1}").parse().unwrap_or(value)
}

impl FileCoverage {
    pub fn percent(&self) -> f64 {
        percent(self.covered, self.total)
    }

    pub fn branch_percent(&self) -> Option<f64> {
        (self.branches_total != 0).then(|| percent(self.branches_covered, self.branches_total))
    }
}

impl CoverageResult {
    /// The files, least covered first, and their sums. A file with nothing to measure is last.
    #[must_use]
    pub fn of(
        language: impl Into<String>,
        unit: impl Into<String>,
        mut files: Vec<FileCoverage>,
        report: String,
    ) -> Self {
        // covered / total, compared without a division.
        let share = |file: &FileCoverage| match file.total {
            0 => (1, 1),
            total => (u128::from(file.covered), u128::from(total)),
        };
        files.sort_by(|a, b| {
            let ((left, of_left), (right, of_right)) = (share(a), share(b));
            left.saturating_mul(of_right)
                .cmp(&right.saturating_mul(of_left))
                .then_with(|| a.path.cmp(&b.path))
        });
        let sum =
            |count: fn(&FileCoverage) -> u64| files.iter().map(count).fold(0, u64::saturating_add);
        Self {
            language: language.into(),
            unit: unit.into(),
            covered: sum(|file| file.covered),
            total: sum(|file| file.total),
            branches_covered: sum(|file| file.branches_covered),
            branches_total: sum(|file| file.branches_total),
            files,
            report,
            unmeasured: Vec::new(),
            is_partial: false,
        }
    }

    pub fn percent(&self) -> f64 {
        percent(self.covered, self.total)
    }

    pub fn branch_percent(&self) -> Option<f64> {
        (self.branches_total != 0).then(|| percent(self.branches_covered, self.branches_total))
    }
}

/// What a test run did.
#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
pub struct TestResult {
    pub language: String,
    /// Tests the runner executed.
    pub total: u32,
    pub passed: u32,
    /// Tests that failed or errored.
    pub failed: u32,
    pub skipped: u32,
    /// Wall time of the run in milliseconds.
    pub duration_ms: u64,
    #[serde(with = "grouped")]
    #[cfg_attr(
        feature = "manifest",
        schemars(with = "Vec<grouped::Group<TestFailure, grouped::TestSite>>")
    )]
    pub failures: Vec<TestFailure>,
    /// Tail of the runner's own output.
    #[serde(default)]
    pub output: String,
    /// Whether the run finished with no failure.
    pub is_passed: bool,
    /// Coverage of the run; absent unless it was asked for.
    #[serde(default)]
    pub coverage: Option<CoverageResult>,
}

impl Serialize for TestResult {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        #[derive(Serialize)]
        struct Report<'a> {
            language: &'a str,
            total: u32,
            passed: u32,
            failed: u32,
            skipped: u32,
            duration_ms: u64,
            is_passed: bool,
            #[serde(serialize_with = "grouped::serialize")]
            failures: &'a [TestFailure],
            #[serde(skip_serializing_if = "Option::is_none")]
            output: Option<&'a str>,
            #[serde(skip_serializing_if = "Option::is_none")]
            coverage: Option<&'a CoverageResult>,
        }
        let clean =
            self.is_passed && self.failed == 0 && self.failures.is_empty() && self.passed > 0;
        let output = if clean {
            self.output
                .lines()
                .find(|line| line.starts_with("No coverage:"))
        } else {
            Some(self.output.as_str())
        };
        Report {
            language: &self.language,
            total: self.total,
            passed: self.passed,
            failed: self.failed,
            skipped: self.skipped,
            duration_ms: self.duration_ms,
            is_passed: self.is_passed,
            failures: &self.failures,
            output,
            coverage: self.coverage.as_ref(),
        }
        .serialize(serializer)
    }
}

shape! {
    /// One file a build wrote.
    pub struct BuildArtifact {
        pub path: String,
        /// What it is: wheel, sdist, jar, uberjar, binary or archive.
        pub kind: String,
        /// Size of the file in bytes, or 0 when unknown.
        #[serde(default)]
        pub size_bytes: u64,
    }
}

shape! {
    /// What a build did.
    pub struct BuildResult {
        pub language: String,
        /// What was built, as the toolchain names it.
        pub target: String,
        pub artifacts: Vec<BuildArtifact>,
        #[serde(with="grouped")]
#[cfg_attr(feature="manifest", schemars(with="Vec<grouped::Group<Diagnostic, grouped::DiagnosticSite>>"))]
pub diagnostics: Vec<Diagnostic>,
        pub errors: u32,
        pub warnings: u32,
        pub duration_ms: u64,
        /// Tail of the toolchain's own output.
        #[serde(default)]
        pub output: String,
        /// Whether the build finished without an error.
        #[serde(default)]
        pub is_built: bool,
    }
}

shape! {
    /// One evaluation in a kept REPL.
    pub struct ReplResult {
        pub language: String,
        /// Stable id of the REPL, usually its project directory.
        pub id: String,
        /// Printed value of the last expression.
        pub value: String,
        /// Anything the evaluation printed.
        pub output: String,
        /// Error text; empty when the evaluation succeeded.
        pub error: String,
        pub duration_ms: u64,
        /// Whether the REPL is still available.
        pub is_running: bool,
        /// The evaluated code, pretty-printed when it parses.
        #[serde(default)]
        pub code: String,
        /// Structural repairs made to the code before it was evaluated.
        #[serde(default)]
        pub repairs: Vec<String>,
    }
}

/// A kept REPL process.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
pub struct ReplSession {
    pub language: String,
    pub id: String,
    /// Directory the REPL runs in.
    pub directory: String,
    /// Command that launched it.
    pub command: Vec<String>,
    /// One of warming, ready, busy or stopped.
    pub state: String,
    /// Whether the process is alive now.
    pub is_running: bool,
    /// What happened, for the transcript.
    #[serde(default)]
    pub detail: String,
}

impl grouped::Finding for Diagnostic {
    type Site = grouped::DiagnosticSite;
    fn key(&self) -> (&str, &str, &str) {
        (self.level.as_str(), &self.rule, &self.message)
    }
    fn site(&self, position: usize) -> Self::Site {
        Self::Site {
            position,
            path: self.path.clone(),
            line: self.line,
            column: self.column,
        }
    }
    fn at(&self, s: Self::Site) -> (usize, Self) {
        (
            s.position,
            Self {
                path: s.path,
                line: s.line,
                column: s.column,
                level: self.level,
                rule: self.rule.clone(),
                message: self.message.clone(),
            },
        )
    }
}
impl grouped::Finding for TestFailure {
    type Site = grouped::TestSite;
    fn key(&self) -> (&str, &str, &str) {
        ("", "", &self.message)
    }
    fn site(&self, position: usize) -> Self::Site {
        Self::Site {
            position,
            path: self.path.clone(),
            line: self.line,
            test: self.test.clone(),
        }
    }
    fn at(&self, s: Self::Site) -> (usize, Self) {
        (
            s.position,
            Self {
                path: s.path,
                line: s.line,
                test: s.test,
                message: self.message.clone(),
            },
        )
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_diagnostic_prints_like_a_compiler() {
        let mut row = Diagnostic {
            path: "src/a.js".into(),
            line: 3,
            column: 7,
            level: Level::Warning,
            message: "unused x".into(),
            rule: "no-unused-vars".into(),
        };
        assert_eq!(
            row.to_string(),
            "src/a.js:3:7 warning no-unused-vars unused x"
        );
        row.path.clear();
        row.column = 0;
        row.rule.clear();
        assert_eq!(row.to_string(), "source:3 warning unused x");
    }

    #[test]
    fn repeats_keep_every_location_in_input_order() {
        let row = |line, rule: &str| Diagnostic {
            line,
            rule: rule.into(),
            message: "same".into(),
            ..Default::default()
        };
        let lint = LintResult::of("Go", 1, vec![row(1, "A"), row(2, "B"), row(3, "A")]);
        let wire = serde_json::to_value(&lint).unwrap();
        assert_eq!(wire["errors"], 3);
        assert_eq!(wire["diagnostics"][0]["count"], 2);
        assert_eq!(wire["diagnostics"][0]["also"][0]["line"], 3);
        assert_eq!(wire["diagnostics"].as_array().unwrap().len(), 2);
        assert_eq!(serde_json::from_value::<LintResult>(wire).unwrap(), lint);
    }

    #[test]
    fn clean_tests_omit_runner_noise_but_keep_coverage_warnings() {
        let mut run = TestResult {
            total: 3,
            passed: 3,
            duration_ms: 50,
            is_passed: true,
            output: "... 3 passed".into(),
            ..Default::default()
        };
        let wire = serde_json::to_value(&run).unwrap();
        assert!(wire.get("output").is_none());
        assert_eq!(wire["passed"], 3);
        assert!(wire.get("freshness").is_none());
        assert_eq!(wire["duration_ms"], 50);
        run.output.push_str("\nNo coverage: missing plugin");
        assert!(
            serde_json::to_value(run).unwrap()["output"]
                .as_str()
                .unwrap()
                .contains("missing plugin")
        );
    }

    #[test]
    fn keys_and_levels_stay_the_wire_contract() {
        let lint = LintResult::of(
            "javascript",
            2,
            vec![Diagnostic {
                level: Level::Error,
                ..Diagnostic::default()
            }],
        );
        let wire = serde_json::to_value(&lint).unwrap();
        assert_eq!(wire["diagnostics"][0]["level"], "error");
        assert_eq!(
            (wire["errors"].clone(), wire["is_clean"].clone()),
            (json!(1), json!(false))
        );
        let back: LintResult = serde_json::from_value(wire).unwrap();
        assert_eq!(back, lint);
        assert!(
            serde_json::from_value::<Diagnostic>(json!({"path":"","line":0,"column":0,
            "level":"fatal","message":""}))
            .is_err()
        );
    }
}
