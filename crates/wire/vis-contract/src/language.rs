//! Wire records shared by language tools. Coverage percentages are accessors, not fields.

pub mod grouped;
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Severity {
    Error,
    Warning,
    Info,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum GapKind {
    Line,
    Branch,
    Expression,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Diagnostic {
    pub path: String,
    pub line: u64,
    pub column: u64,
    pub level: Severity,
    pub message: String,
    #[serde(default)]
    pub rule: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FormatResult {
    pub language: String,
    pub changed: Vec<String>,
    pub unchanged: Vec<String>,
    #[serde(default)]
    pub source: String,
    #[serde(default)]
    pub is_written: bool,
    #[serde(default)]
    pub lines_added: u64,
    #[serde(default)]
    pub lines_removed: u64,
    #[serde(default)]
    pub command: Vec<String>,
    #[serde(default)]
    pub chosen_by: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct LintResult {
    pub language: String,
    pub files: u64,
    pub errors: u64,
    pub warnings: u64,
    #[serde(with = "grouped")]
    pub diagnostics: Vec<Diagnostic>,
    pub is_clean: bool,
    #[serde(default)]
    pub command: Vec<String>,
    #[serde(default)]
    pub chosen_by: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SyntaxResult {
    pub language: String,
    pub files: u64,
    #[serde(with = "grouped")]
    pub diagnostics: Vec<Diagnostic>,
    pub is_clean: bool,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TestFailure {
    pub test: String,
    pub path: String,
    pub line: u64,
    pub message: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CoverageGap {
    pub line: u64,
    pub end_line: u64,
    pub kind: GapKind,
    pub detail: String,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FileCoverage {
    pub path: String,
    pub covered: u64,
    pub total: u64,
    #[serde(default)]
    pub branches_covered: u64,
    #[serde(default)]
    pub branches_total: u64,
    #[serde(default)]
    pub gaps: Vec<CoverageGap>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CoverageResult {
    pub language: String,
    pub unit: String,
    pub covered: u64,
    pub total: u64,
    pub files: Vec<FileCoverage>,
    #[serde(default)]
    pub report: String,
    #[serde(default)]
    pub branches_covered: u64,
    #[serde(default)]
    pub branches_total: u64,
}

/// Whether the checkout stayed unchanged for the duration of a test run.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
#[serde(rename_all = "lowercase")]
pub enum Freshness {
    Stable,
    Changed,
    #[default]
    Unknown,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TestResult {
    pub language: String,
    pub total: u64,
    pub passed: u64,
    pub failed: u64,
    pub skipped: u64,
    pub duration_ms: u64,
    #[serde(with = "grouped")]
    pub failures: Vec<TestFailure>,
    #[serde(default)]
    pub output: String,
    pub is_passed: bool,
    pub freshness: Freshness,
    pub coverage: Option<CoverageResult>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct BuildArtifact {
    pub path: String,
    pub kind: String,
    #[serde(default)]
    pub size_bytes: u64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct BuildResult {
    pub language: String,
    pub target: String,
    pub artifacts: Vec<BuildArtifact>,
    #[serde(with = "grouped")]
    pub diagnostics: Vec<Diagnostic>,
    pub errors: u64,
    pub warnings: u64,
    pub duration_ms: u64,
    #[serde(default)]
    pub output: String,
    #[serde(default)]
    pub is_built: bool,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ReplResult {
    pub language: String,
    pub id: String,
    pub value: String,
    pub output: String,
    pub error: String,
    pub duration_ms: u64,
    pub is_running: bool,
    #[serde(default)]
    pub code: String,
    #[serde(default)]
    pub repairs: Vec<String>,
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

fn finding_counts(rows: &[Diagnostic]) -> (u64, u64) {
    rows.iter()
        .fold((0_u64, 0_u64), |(errors, warnings), row| match row.level {
            Severity::Error => (errors.saturating_add(1), warnings),
            Severity::Warning => (errors, warnings.saturating_add(1)),
            Severity::Info => (errors, warnings),
        })
}

impl LintResult {
    /// A lint is clean only if it reported no findings, including info.
    pub fn of(language: impl Into<String>, diagnostics: Vec<Diagnostic>, files: u64) -> Self {
        let (errors, warnings) = finding_counts(&diagnostics);
        Self {
            language: language.into(),
            files,
            errors,
            warnings,
            is_clean: diagnostics.is_empty(),
            diagnostics,
            command: Vec::new(),
            chosen_by: String::new(),
        }
    }

    pub fn with_command(mut self, command: Vec<String>, chosen_by: impl Into<String>) -> Self {
        self.command = command;
        self.chosen_by = chosen_by.into();
        self
    }
}

impl SyntaxResult {
    pub fn of(language: impl Into<String>, diagnostics: Vec<Diagnostic>, files: u64) -> Self {
        Self {
            language: language.into(),
            files,
            is_clean: diagnostics.is_empty(),
            diagnostics,
        }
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
    /// Sort by rounded percent, then larger file first, then path.
    pub fn of(
        language: impl Into<String>,
        unit: impl Into<String>,
        mut files: Vec<FileCoverage>,
    ) -> Self {
        files.sort_by(|a, b| {
            a.percent()
                .total_cmp(&b.percent())
                .then_with(|| b.total.cmp(&a.total))
                .then_with(|| a.path.cmp(&b.path))
        });
        Self {
            language: language.into(),
            unit: unit.into(),
            covered: files
                .iter()
                .map(|file| file.covered)
                .fold(0, u64::saturating_add),
            total: files
                .iter()
                .map(|file| file.total)
                .fold(0, u64::saturating_add),
            branches_covered: files
                .iter()
                .map(|file| file.branches_covered)
                .fold(0, u64::saturating_add),
            branches_total: files
                .iter()
                .map(|file| file.branches_total)
                .fold(0, u64::saturating_add),
            files,
            report: String::new(),
        }
    }

    pub fn with_report(mut self, report: impl Into<String>) -> Self {
        self.report = report.into();
        self
    }

    pub fn percent(&self) -> f64 {
        percent(self.covered, self.total)
    }

    pub fn branch_percent(&self) -> Option<f64> {
        (self.branches_total != 0).then(|| percent(self.branches_covered, self.branches_total))
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct TestCounts {
    pub total: u64,
    pub passed: u64,
    pub failed: u64,
    pub skipped: u64,
}

impl TestResult {
    /// Use the runner's counts, even when it did not report individual failures.
    pub fn of(
        language: impl Into<String>,
        counts: TestCounts,
        duration_ms: u64,
        failures: Vec<TestFailure>,
        output: impl Into<String>,
        coverage: Option<CoverageResult>,
    ) -> Self {
        Self {
            language: language.into(),
            total: counts.total,
            passed: counts.passed,
            failed: counts.failed,
            skipped: counts.skipped,
            duration_ms,
            output: output.into(),
            is_passed: counts.total > 0 && counts.failed == 0 && failures.is_empty(),
            freshness: Freshness::Unknown,
            failures,
            coverage,
        }
    }
}

#[derive(Clone, Debug)]
pub struct BuildOutput {
    pub artifacts: Vec<BuildArtifact>,
    pub diagnostics: Vec<Diagnostic>,
    pub duration_ms: u64,
    pub output: String,
    pub is_built: bool,
}

impl Default for BuildOutput {
    fn default() -> Self {
        Self {
            artifacts: Vec::new(),
            diagnostics: Vec::new(),
            duration_ms: 0,
            output: String::new(),
            is_built: true,
        }
    }
}

impl BuildResult {
    /// An error overrides a successful exit; a warning does not.
    pub fn of(language: impl Into<String>, target: impl Into<String>, build: BuildOutput) -> Self {
        let (errors, warnings) = finding_counts(&build.diagnostics);
        Self {
            language: language.into(),
            target: target.into(),
            artifacts: build.artifacts,
            diagnostics: build.diagnostics,
            errors,
            warnings,
            duration_ms: build.duration_ms,
            output: build.output,
            is_built: build.is_built && errors == 0,
        }
    }
}
impl grouped::Finding for Diagnostic {
    type Site = grouped::DiagnosticSite<u64>;
    fn key(&self) -> (&str, &str, &str) {
        let level = match self.level {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Info => "info",
        };
        (level, &self.rule, &self.message)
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
    type Site = grouped::TestSite<u64>;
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
