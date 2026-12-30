//! The text of a result. The fields of the result stay beside it for a program.
use crate::results::{
    BuildResult, CoverageGap, CoverageResult, Diagnostic, FileCoverage, FormatResult, GapKind,
    Level, LintResult, ReplResult, ReplSession, TestFailure, TestResult,
    grouped::{DiagnosticSite, Group, TestSite, group},
};
use serde::{Deserialize, Serialize, de::IgnoredAny};
use serde_json::Value;
use vis_contract::open;

/// A result that an agent and a user read as a text.
pub trait Present: Serialize {
    /// The whole text. It has the time of the call when the result has it.
    fn text(&self) -> String;
}

/// The answer of a tool: the fields of the result, and its text.
#[derive(Clone, Debug, Serialize)]
pub struct Presented<T> {
    #[serde(flatten)]
    result: T,
    /// A tool can add lines to it.
    pub text: String,
}

/// Put the text of a result beside its fields.
#[must_use]
pub fn present<T: Present>(result: T) -> Presented<T> {
    let mut text = result.text();
    text.truncate(text.trim_end().len());
    Presented { result, text }
}

impl<T> Presented<T> {
    /// Say above the result what happened to the environment of the project.
    #[must_use]
    pub fn noted(mut self, prepared: &crate::Prepared) -> Self {
        if let Some(note) = prepared.note() {
            self.text = format!("{note}\n{}", self.text);
        }
        self
    }
}

impl Present for FormatResult {
    fn text(&self) -> String {
        const SHOWN: usize = 10;
        if !self.source.is_empty() {
            return self.source.clone();
        }
        let verb = if self.is_written {
            "changed"
        } else {
            "would change"
        };
        let count = self.changed.len();
        let noun = if count == 1 { "file" } else { "files" };
        let mut text = format!("{count} {noun} {verb}");
        if self.lines_added != 0 || self.lines_removed != 0 {
            text.push_str(&format!(" (+{} -{})", self.lines_added, self.lines_removed));
        }
        for path in self.changed.iter().take(SHOWN) {
            text.push('\n');
            text.push_str(path);
        }
        if let Some(left) = hidden(count, SHOWN) {
            text.push_str(&format!("\n… {left} more in result[\"changed\"]"));
        }
        text
    }
}

impl Present for LintResult {
    fn text(&self) -> String {
        // Name what ran. A model that cannot see it runs the same checks again in the shell.
        let mut text = match self.chosen_by.as_str() {
            "" => String::new(),
            name => format!("Checked by {name}\n"),
        };
        text.push_str(&format!(
            "{}, {}",
            plural(self.errors, "error"),
            plural(self.warnings, "warning")
        ));
        append_rows(&mut text, rows(&self.diagnostics), "diagnostics");
        text
    }
}

impl Present for TestResult {
    fn text(&self) -> String {
        let rows = rows(&self.failures);
        let has_rows = !rows.is_empty();
        let mut text = match self.total {
            0 if self.failed > 0 || has_rows => "Runner failed before reporting any tests.".into(),
            0 => "No tests ran.".into(),
            _ => counted(self),
        };
        if !self.is_passed && self.failed == 0 && self.total != 0 {
            text.push_str("\nTest run did not pass.");
        }
        append_rows(&mut text, rows, "failures");
        if !self.is_passed {
            append_log(&mut text, &self.output, !has_rows);
        }
        if let Some(coverage) = &self.coverage {
            append_coverage(&mut text, coverage);
        } else if let Some(why) = self
            .output
            .lines()
            .find(|line| line.starts_with(NO_COVERAGE))
            && !text.contains(why)
        {
            text.push('\n');
            text.push_str(why);
        }
        time_first_line(&mut text, self.duration_ms);
        text
    }
}

impl Present for BuildResult {
    fn text(&self) -> String {
        let mut text = if self.is_built {
            "Build succeeded".to_owned()
        } else {
            "Build failed".to_owned()
        };
        append_rows(&mut text, rows(&self.diagnostics), "diagnostics");
        if !self.is_built {
            append_log(&mut text, &self.output, self.diagnostics.is_empty());
        }
        time_first_line(&mut text, self.duration_ms);
        text
    }
}

impl Present for ReplResult {
    fn text(&self) -> String {
        let mut text = self.output.clone();
        for part in [&self.value, &self.error] {
            if !part.is_empty() && !text.is_empty() && !text.ends_with('\n') {
                text.push('\n');
            }
            text.push_str(part);
        }
        for repair in &self.repairs {
            text.push_str("\n↳ repaired: ");
            text.push_str(repair);
        }
        let mut text = match text.trim_end() {
            "" => "finished".to_owned(),
            text => crate::run::excerpt(text).into_owned(),
        };
        time_last_line(&mut text, self.duration_ms);
        text
    }
}

impl Present for ReplSession {
    fn text(&self) -> String {
        format!("{} · {}", self.language, self.state.wire())
    }
}

/// The start of the output line that says why a run has no coverage.
pub const NO_COVERAGE: &str = "No coverage:";

/// How many files, and how many places of one file, the text of a result names.
const FILES: usize = 5;
const PLACES: usize = 6;

/// The share that ran, then the least covered files with the lines that never ran or ran in
/// part, then the files that the run did not measure.
fn append_coverage(text: &mut String, coverage: &CoverageResult) {
    if coverage.total == 0 {
        text.push_str(&format!(
            "\n{NO_COVERAGE} the run measured no source file. Look at the coverage settings of the project."
        ));
        return;
    }
    let by = if coverage.is_partial {
        " by the selected tests"
    } else {
        ""
    };
    text.push_str(&format!(
        "\nCoverage{by}: {:.1}% of {} ({}/{})",
        coverage.percent(),
        coverage.unit,
        coverage.covered,
        coverage.total
    ));
    if let Some(percent) = coverage.branch_percent() {
        text.push_str(&format!(
            ", {percent:.1}% of branches ({}/{})",
            coverage.branches_covered, coverage.branches_total
        ));
    }
    let has_gap = |file: &&FileCoverage| file.covered < file.total || !file.gaps.is_empty();
    for file in coverage.files.iter().filter(has_gap).take(FILES) {
        text.push_str(&format!("\n{:.1}% {}", file.percent(), file.path));
        // In a file that counts lines, an expression is a part of a line that ran.
        let is_part = |gap: &&CoverageGap| match gap.kind {
            GapKind::Line => false,
            GapKind::Branch => true,
            GapKind::Expression => coverage.unit == "lines",
        };
        let (mut parts, whole): (Vec<_>, Vec<_>) = file.gaps.iter().partition(is_part);
        // `if a {` ran in part, because the next line never ran. That line already says it.
        parts.retain(|part| {
            whole
                .iter()
                .all(|gap| gap.line != part.line.saturating_add(1))
        });
        let said = [("never ran", whole), ("ran in part", parts)];
        let said = said.iter().filter_map(|(what, gaps)| {
            let places = places(gaps)?;
            Some(format!(" {what}: {places}"))
        });
        text.push_str(&said.collect::<Vec<_>>().join(";"));
    }
    if let Some(left) = hidden(coverage.files.iter().filter(has_gap).count(), FILES) {
        text.push_str(&format!(
            "\n… {left} more files in result[\"coverage\"][\"files\"]"
        ));
    }
    append_unmeasured(text, &coverage.unmeasured);
}

/// The first lines of the gaps, or nothing when no gap has a line.
fn places(gaps: &[&CoverageGap]) -> Option<String> {
    let mut places: Vec<_> = gaps
        .iter()
        .filter(|gap| gap.line != 0)
        .map(|gap| match gap.end_line {
            end if end > gap.line => format!("{}-{end}", gap.line),
            _ => gap.line.to_string(),
        })
        .collect();
    // One line can have many branches.
    places.dedup();
    let left = hidden(places.len(), PLACES);
    places.truncate(PLACES);
    let mut said = places.join(", ");
    if let Some(left) = left {
        said.push_str(&format!(" and {left} more"));
    }
    (!said.is_empty()).then_some(said)
}

/// The files that the counts leave out. Without them a high share can hide untested files.
fn append_unmeasured(text: &mut String, files: &[String]) {
    if files.is_empty() {
        return;
    }
    let count = u32::try_from(files.len()).unwrap_or(u32::MAX);
    let named: Vec<_> = files.iter().take(FILES).map(String::as_str).collect();
    text.push_str(&format!(
        "\nNot measured: {} that this run did not load or that the project leaves out: {}",
        plural(count, "source file"),
        named.join(", ")
    ));
    if let Some(left) = hidden(files.len(), FILES) {
        text.push_str(&format!(
            "\n… {left} more files in result[\"coverage\"][\"unmeasured\"]"
        ));
    }
}

/// How many of `total` rows stay hidden after the first `shown`.
fn hidden(total: usize, shown: usize) -> Option<usize> {
    total.checked_sub(shown).filter(|left| *left > 0)
}

fn plural(n: u32, noun: &str) -> String {
    format!("{n} {noun}{}", if n == 1 { "" } else { "s" })
}

fn counted(run: &TestResult) -> String {
    let mut line = format!("{} passed", run.passed);
    for (count, word) in [(run.failed, "failed"), (run.skipped, "skipped")] {
        if count > 0 {
            line.push_str(&format!(", {count} {word}"));
        }
    }
    line
}

/// A finding or a failure as the text shows it, once for all its places.
struct Row<'a> {
    level: Level,
    path: &'a str,
    line: u32,
    column: u32,
    test: &'a str,
    rule: &'a str,
    message: &'a str,
    /// The path and the line of each other place.
    also: Vec<(String, u32)>,
}

impl<'a> From<Group<&'a Diagnostic, DiagnosticSite>> for Row<'a> {
    fn from(Group { first, also, .. }: Group<&'a Diagnostic, DiagnosticSite>) -> Self {
        Self {
            level: first.level,
            path: &first.path,
            line: first.line,
            column: first.column,
            test: "",
            rule: &first.rule,
            message: &first.message,
            also: also.into_iter().map(|at| (at.path, at.line)).collect(),
        }
    }
}

impl<'a> From<Group<&'a TestFailure, TestSite>> for Row<'a> {
    fn from(Group { first, also, .. }: Group<&'a TestFailure, TestSite>) -> Self {
        Self {
            level: Level::Error,
            path: &first.path,
            line: first.line,
            column: 0,
            test: &first.test,
            rule: "",
            message: &first.message,
            also: also.into_iter().map(|at| (at.path, at.line)).collect(),
        }
    }
}

impl Row<'_> {
    /// `path:line:column`, without the parts that the tool did not give.
    fn location(&self) -> String {
        let mut place = self.path.to_owned();
        for at in [self.line, self.column] {
            match at {
                0 => break,
                at => place.push_str(&format!(":{at}")),
            }
        }
        place
    }

    /// Where a repeated finding is too, the path only when it is another one.
    fn other_places(&self) -> Option<String> {
        const SHOWN: usize = 6;
        if self.also.is_empty() {
            return None;
        }
        let places: Vec<_> = self
            .also
            .iter()
            .take(SHOWN)
            .map(|(path, line)| match line {
                0 => path.clone(),
                line if path == self.path => format!(":{line}"),
                line => format!("{path}:{line}"),
            })
            .collect();
        let left = hidden(self.also.len(), SHOWN);
        let left = left.map_or_else(String::new, |n| format!(" and {n} more"));
        Some(format!("\n  also {}{left}", places.join(", ")))
    }

    /// Print the row. True when its message was cut.
    fn append_to(&self, text: &mut String) -> bool {
        // Output of a whole script has no path, and no other row explains it.
        let limit = if self.path.is_empty() { 4_000 } else { 1_200 };
        let message = self.message.trim();
        let shown = crate::run::clip(message, limit);
        // A file that did not load has its own name as the test.
        let test = if self.path.ends_with(self.test) {
            ""
        } else {
            self.test
        };
        let location = self.location();
        let parts = [&location, test, self.rule, &shown];
        let parts: Vec<_> = parts.into_iter().filter(|part| !part.is_empty()).collect();
        text.push('\n');
        text.push_str(&parts.join(" "));
        if let Some(places) = self.other_places() {
            text.push_str(&places);
        }
        shown.len() != message.len()
    }
}

/// The rows of findings or failures. Equal ones share a row, as they do on the wire.
fn rows<'a, T>(found: &'a [T]) -> Vec<Row<'a>>
where
    T: crate::results::grouped::Finding,
    Row<'a>: From<Group<&'a T, T::Site>>,
{
    group(found).into_iter().map(Row::from).collect()
}

/// Print the first rows. `field` has all of them.
fn append_rows(text: &mut String, mut rows: Vec<Row<'_>>, field: &str) {
    const SHOWN: usize = 10;
    // Errors first: a list of warnings must not hide one.
    rows.sort_by_key(|row| row.level);
    let is_mixed = rows.first().map(|row| row.level) != rows.last().map(|row| row.level);
    let mut last = Level::Error;
    let mut is_cut = false;
    for row in rows.iter().take(SHOWN) {
        if is_mixed && row.level != last {
            last = row.level;
            text.push_str(if last == Level::Warning {
                "\nWarnings:"
            } else {
                "\nInfo:"
            });
        }
        is_cut |= row.append_to(text);
    }
    if is_cut {
        text.push_str(&format!("\nFull messages in result[\"{field}\"]"));
    }
    if let Some(left) = hidden(rows.len(), SHOWN) {
        text.push_str(&format!("\n… {left} more in result[\"{field}\"]"));
    }
}

/// Print the runner log when no row explains the failure. Otherwise name its field.
fn append_log(text: &mut String, log: &str, is_only_evidence: bool) {
    let log = log.trim();
    if log.is_empty() || text.contains(log) {
        return;
    }
    if !is_only_evidence {
        text.push_str("\nRunner log in result[\"output\"]");
        return;
    }
    let excerpt = crate::run::excerpt(log);
    if excerpt.len() != log.len() {
        text.push_str("\nExcerpt from result[\"output\"]");
    }
    text.push('\n');
    text.push_str(&excerpt);
}

/// Show elapsed time without rounding a short call down to zero.
pub fn elapsed_label(ms: u64) -> String {
    match ms {
        0 => "<1ms".into(),
        1..1000 => format!("{ms}ms"),
        _ => format!("{}.{:02}s", ms / 1000, (ms % 1000) / 10),
    }
}

/// Add the time to the heading of a summary.
fn time_first_line(text: &mut String, ms: u64) {
    let at = text.find('\n').unwrap_or(text.len());
    text.insert_str(at, &format!(" · {}", elapsed_label(ms)));
}

/// Add the time below code or its output, which stays as it is.
fn time_last_line(text: &mut String, ms: u64) {
    if !text.ends_with('\n') {
        text.push('\n');
    }
    text.push_str(&format!("· {}", elapsed_label(ms)));
}

/// What a reply of a language tool says about its time.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Reply {
    /// The tool measured its own time.
    duration_ms: Option<u64>,
    /// The text of a presented result.
    text: Option<String>,
    /// The formatted source of a [`FormatResult`]. Then it is the text too.
    source: String,
    /// The namespaces of a Clojure refresh, which has no text.
    reloaded: Option<Vec<IgnoredAny>>,
    not_loaded: Option<Vec<IgnoredAny>>,
}

/// What [`time_reply`] writes in an answer.
#[derive(Serialize)]
#[serde(untagged)]
enum Timed {
    Text { text: String },
    Field { duration_ms: u64 },
}

/// Add the worker round trip only when the tool did not report its own time.
pub fn time_reply(value: &mut Value, ms: u64) {
    let Some(fields) = value.as_object_mut() else {
        return;
    };
    match Reply::deserialize(&*fields) {
        Ok(Reply {
            duration_ms: None,
            text: Some(mut text),
            source,
            ..
        }) => {
            if source.is_empty() {
                time_first_line(&mut text, ms);
            } else {
                time_last_line(&mut text, ms);
            }
            open::write_fields(fields, Timed::Text { text });
        }
        Ok(Reply {
            duration_ms: None,
            reloaded: Some(_),
            not_loaded: Some(_),
            ..
        }) => {
            open::write_fields(fields, Timed::Field { duration_ms: ms });
        }
        Ok(_) | Err(_) => {}
    }
}
