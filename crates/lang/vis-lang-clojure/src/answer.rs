//! What the Clojure library answers. A key that it leaves out is empty.
use serde::{Deserialize, Deserializer, de::DeserializeOwned};
use serde_json::Value;

/// The answer to one verb. An answer of another type is an empty one.
pub fn read<T: DeserializeOwned + Default>(answer: Value) -> T {
    T::deserialize(answer).unwrap_or_default()
}

/// A value of another type counts as absent, so one odd key does not hide an answer.
pub(crate) fn or_default<'de, D: Deserializer<'de>, T: DeserializeOwned + Default>(
    from: D,
) -> Result<T, D::Error> {
    Ok(read(Value::deserialize(from)?))
}

/// The rows that fit.
fn rows<'de, D: Deserializer<'de>, T: DeserializeOwned>(from: D) -> Result<Vec<T>, D::Error> {
    let rows: Vec<Value> = or_default(from)?;
    Ok(rows
        .into_iter()
        .filter_map(|row| T::deserialize(row).ok())
        .collect())
}

/// The call asked for coverage. An answer without it says why.
fn measured<'de, D: Deserializer<'de>>(from: D) -> Result<Option<Measured>, D::Error> {
    let measured: Option<Measured> = or_default(from)?;
    Ok(Some(measured.unwrap_or_else(|| Measured {
        error: "the library returned no coverage".into(),
        ..Measured::default()
    })))
}

/// `format`: the text of a source, or the files.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Formatted {
    #[serde(deserialize_with = "or_default")]
    pub text: String,
    #[serde(deserialize_with = "rows")]
    pub files: Vec<FormattedFile>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct FormattedFile {
    #[serde(deserialize_with = "or_default")]
    pub path: String,
    #[serde(deserialize_with = "or_default")]
    pub before: String,
    #[serde(deserialize_with = "or_default")]
    pub after: String,
    #[serde(rename = "changed", deserialize_with = "or_default")]
    pub is_changed: bool,
    #[serde(rename = "wrote", deserialize_with = "or_default")]
    pub is_written: bool,
}

/// `lint`.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Linted {
    #[serde(deserialize_with = "or_default")]
    pub files: u32,
    #[serde(deserialize_with = "rows")]
    pub findings: Vec<Finding>,
}

/// One finding of clj-kondo or the compiler.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Finding {
    #[serde(deserialize_with = "or_default")]
    pub file: String,
    #[serde(deserialize_with = "or_default")]
    pub row: u32,
    #[serde(deserialize_with = "or_default")]
    pub col: u32,
    #[serde(deserialize_with = "or_default")]
    pub level: FindingLevel,
    #[serde(deserialize_with = "or_default")]
    pub message: String,
    /// The rule of clj-kondo. The compiler gives its `provider` only.
    #[serde(rename = "type", deserialize_with = "or_default")]
    pub rule: String,
    #[serde(deserialize_with = "or_default")]
    pub provider: String,
}

#[derive(Clone, Copy, Debug, Default, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum FindingLevel {
    Error,
    Info,
    #[default]
    #[serde(other)]
    Warning,
}

/// `test`.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Tested {
    #[serde(deserialize_with = "or_default")]
    pub total: u64,
    /// The tests that the selectors chose, when the runner gives no total.
    #[serde(deserialize_with = "or_default")]
    pub selected: u64,
    #[serde(deserialize_with = "or_default")]
    pub skipped: u64,
    #[serde(deserialize_with = "or_default")]
    pub fail: u64,
    #[serde(deserialize_with = "or_default")]
    pub is_pass: bool,
    #[serde(rename = "timed_out", deserialize_with = "or_default")]
    pub is_timed_out: bool,
    #[serde(deserialize_with = "or_default")]
    pub output: String,
    #[serde(deserialize_with = "or_default")]
    pub error: String,
    #[serde(deserialize_with = "rows")]
    pub failures: Vec<Failure>,
    /// `None` when the call asked for none.
    #[serde(deserialize_with = "measured")]
    pub coverage: Option<Measured>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Failure {
    #[serde(deserialize_with = "or_default")]
    pub test: String,
    #[serde(deserialize_with = "or_default")]
    pub ns: String,
    #[serde(deserialize_with = "or_default")]
    pub file: String,
    #[serde(deserialize_with = "or_default")]
    pub line: u32,
    #[serde(deserialize_with = "or_default")]
    pub message: String,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Measured {
    /// Why there is no coverage.
    #[serde(deserialize_with = "or_default")]
    pub error: String,
    #[serde(deserialize_with = "or_default")]
    pub unit: String,
    /// The report file, relative to the project.
    #[serde(deserialize_with = "or_default")]
    pub report: String,
    #[serde(deserialize_with = "rows")]
    pub files: Vec<MeasuredFile>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct MeasuredFile {
    #[serde(deserialize_with = "or_default")]
    pub path: String,
    #[serde(deserialize_with = "or_default")]
    pub covered: u64,
    #[serde(deserialize_with = "or_default")]
    pub total: u64,
    #[serde(deserialize_with = "or_default")]
    pub branches_covered: u64,
    #[serde(deserialize_with = "or_default")]
    pub branches_total: u64,
    #[serde(deserialize_with = "rows")]
    pub gaps: Vec<Gap>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Gap {
    #[serde(deserialize_with = "or_default")]
    pub line: u32,
    #[serde(deserialize_with = "or_default")]
    pub end_line: u32,
    #[serde(deserialize_with = "or_default")]
    pub kind: String,
    #[serde(deserialize_with = "or_default")]
    pub detail: String,
}

/// `repl`: what happened to the nREPL, and its state now.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct Repl {
    /// The word for what happened. `status` when the call only asked.
    #[serde(deserialize_with = "or_default")]
    pub result: String,
    #[serde(deserialize_with = "or_default")]
    pub status: ReplStatus,
    #[serde(deserialize_with = "or_default")]
    pub id: String,
    #[serde(deserialize_with = "or_default")]
    pub cwd: String,
    #[serde(deserialize_with = "or_default")]
    pub port: u64,
    #[serde(deserialize_with = "or_default")]
    pub pid: u64,
    #[serde(deserialize_with = "rows")]
    pub cmd: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    pub message: String,
    /// The log file.
    #[serde(deserialize_with = "or_default")]
    pub log: String,
    #[serde(deserialize_with = "rows")]
    pub log_tail: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    pub last_failure: Option<LastFailure>,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum ReplStatus {
    Starting,
    Up,
    Busy,
    #[default]
    #[serde(other)]
    Down,
}

/// The last start that failed.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(default)]
pub struct LastFailure {
    #[serde(deserialize_with = "or_default")]
    pub exit: Option<i64>,
    #[serde(deserialize_with = "rows")]
    pub log_tail: Vec<String>,
}

/// `repl-check`: the code that the reader accepts, or why it does not.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Checked {
    #[serde(deserialize_with = "or_default")]
    pub code: Option<String>,
    #[serde(deserialize_with = "rows")]
    pub repairs: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    pub problem: Option<ReaderProblem>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct ReaderProblem {
    #[serde(deserialize_with = "or_default")]
    pub line: u64,
    #[serde(deserialize_with = "or_default")]
    pub column: u64,
    #[serde(deserialize_with = "or_default")]
    pub message: String,
    /// Why no repair is safe.
    #[serde(deserialize_with = "or_default")]
    pub why: Option<String>,
}

/// `repl-eval`.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Evaluated {
    /// The nREPL status words. `eval-error` names a failed evaluation.
    #[serde(deserialize_with = "rows")]
    pub status: Vec<String>,
    /// The name of the REPL.
    #[serde(deserialize_with = "or_default")]
    pub repl: String,
    #[serde(deserialize_with = "or_default")]
    pub value: String,
    #[serde(deserialize_with = "or_default")]
    pub out: String,
    #[serde(deserialize_with = "or_default")]
    pub err: String,
    #[serde(deserialize_with = "or_default")]
    pub error_message: String,
    /// The line of the error.
    #[serde(deserialize_with = "or_default")]
    pub context: String,
    /// The code that ran, when it is not the code of the call.
    #[serde(deserialize_with = "or_default")]
    pub code: String,
    #[serde(deserialize_with = "or_default")]
    pub ms: u64,
    #[serde(rename = "timed_out", deserialize_with = "or_default")]
    pub is_timed_out: bool,
}
