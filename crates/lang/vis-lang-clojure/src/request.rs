//! What one tool asks the Clojure library, without a host.
//!
//! Arguments in, one JSON-lines request out. All clients share these request fixtures.

use std::time::Duration;

use serde::{Deserialize, Deserializer};
use serde_json::{Map, Value, json};
use vis_extension::{Error, Result};
use vis_lang::json::or_default;

/// The arguments of every tool, after [`crate::declaration::normalize`] checked their types.
#[derive(Debug, Default, Deserialize)]
#[serde(default)]
pub struct Args {
    #[serde(deserialize_with = "or_default")]
    pub cwd: String,
    #[serde(deserialize_with = "words")]
    pub paths: Option<Vec<String>>,
    #[serde(deserialize_with = "or_default")]
    pub source: Option<String>,
    #[serde(rename = "dry", deserialize_with = "or_default")]
    pub is_dry: bool,
    #[serde(deserialize_with = "or_default")]
    pub keyword: String,
    #[serde(deserialize_with = "words")]
    pub include: Option<Vec<String>>,
    #[serde(deserialize_with = "words")]
    pub exclude: Option<Vec<String>>,
    #[serde(deserialize_with = "words")]
    pub namespaces: Option<Vec<String>>,
    #[serde(deserialize_with = "words")]
    pub vars: Option<Vec<String>>,
    #[serde(deserialize_with = "words")]
    pub aliases: Option<Vec<String>>,
    #[serde(deserialize_with = "or_default")]
    pub build: String,
    #[serde(rename = "coverage", deserialize_with = "or_default")]
    pub has_coverage: bool,
    #[serde(deserialize_with = "words")]
    pub prefixes: Option<Vec<String>>,
    /// Seconds that a test run or an evaluation may take.
    #[serde(deserialize_with = "or_default")]
    pub timeout: Option<f64>,
    #[serde(deserialize_with = "or_default")]
    pub port: u64,
    #[serde(deserialize_with = "or_default")]
    pub host: String,
    #[serde(deserialize_with = "or_default")]
    pub code: String,
    #[serde(deserialize_with = "or_default")]
    pub ns: String,
}

impl Args {
    /// Seconds a test call may take.
    pub fn test_seconds(&self) -> f64 {
        self.limit(900).as_secs_f64()
    }

    /// Milliseconds an evaluation waits for its own answer.
    pub fn eval_ms(&self) -> u64 {
        u64::try_from(self.limit(30).as_millis()).map_or(u64::MAX, |ms| ms.max(1))
    }

    /// The time limit of the call. A value that is no duration gives the default.
    fn limit(&self, default: u64) -> Duration {
        let given = |s| Duration::try_from_secs_f64(s).ok();
        let default = Duration::from_secs(default);
        self.timeout.and_then(given).unwrap_or(default)
    }
}

/// An array of words, or one word. An entry that is no word is blank.
fn words<'de, D: Deserializer<'de>>(from: D) -> std::result::Result<Option<Vec<String>>, D::Error> {
    Ok(match Value::deserialize(from)? {
        Value::String(one) => Some(vec![one]),
        Value::Array(rows) => {
            let words = rows.iter().map(|row| row.as_str().unwrap_or_default());
            Some(words.map(str::to_owned).collect())
        }
        Value::Null | Value::Bool(_) | Value::Number(_) | Value::Object(_) => None,
    })
}

/// What the library is asked to do, named as `cli.clj` names its verbs.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Verb {
    Ping,
    Repl(ReplOp),
    ReplEval,
    ReplCheck,
    Test,
    Format,
    Lint,
}

impl Verb {
    #[must_use]
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Ping => "ping",
            Self::Repl(_) => "repl",
            Self::ReplEval => "repl-eval",
            Self::ReplCheck => "repl-check",
            Self::Test => "test",
            Self::Format => "format",
            Self::Lint => "lint",
        }
    }
}

/// What the `repl` verb does with the nREPL of a project.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReplOp {
    Start,
    Stop,
    Status,
    Refresh,
    Connect,
}

impl ReplOp {
    #[must_use]
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Start => "start",
            Self::Stop => "stop",
            Self::Status => "status",
            Self::Refresh => "refresh",
            Self::Connect => "connect",
        }
    }
}

/// One request to the library: its verb and its argument.
#[derive(Debug)]
pub struct Ask {
    pub verb: Verb,
    pub arg: Value,
}

impl Ask {
    fn new(verb: Verb, arg: Value) -> Self {
        Self { verb, arg }
    }

    fn repl(op: ReplOp, arg: Value) -> Self {
        Self::new(Verb::Repl(op), arg)
    }

    /// Run the tests without the live REPL, whose classpath is old.
    #[must_use]
    pub fn in_clean_jvm(mut self) -> Self {
        if let Some(arg) = self.arg.as_object_mut() {
            arg.insert("clean".into(), true.into());
        }
        self
    }
}

/// Seconds a test call keeps back from its own limit to answer.
pub const TEST_ANSWER_MARGIN_S: f64 = 15.0;

/// What only a host knows: the project-relative paths and the code that runs.
#[derive(Debug, Default)]
pub struct Plan<'a> {
    /// Paths of `format` and `run_tests`, relative to the project root.
    pub targets: &'a [String],
    /// Code `repl_eval` evaluates: the repaired text when the reader changed it.
    pub code: &'a str,
}

/// The request of one tool, from its normalized arguments and the host's plan.
pub fn ask(id: &str, args: &Args, plan: &Plan<'_>) -> Result<Ask> {
    match id {
        "format" => format(args, plan),
        "check" => Ok(check(args)),
        "run_tests" => run_tests(args, plan),
        "repl_start" => Ok(repl_start(args)),
        "repl_refresh" => {
            let names = list(&args.namespaces);
            if names.is_empty() || args.namespaces.as_ref().map(Vec::len) != Some(names.len()) {
                return invalid("Give one or more nonempty namespace names.");
            }
            Ok(Ask::repl(ReplOp::Refresh, json!({"namespaces": names})))
        }
        "repl_status" => Ok(Ask::repl(ReplOp::Status, json!({}))),
        "repl_stop" => Ok(repl_stop(args)),
        "repl_connect" => Ok(repl_connect(args)),
        "repl_eval" => Ok(repl_eval(args, plan)),
        other => Err(Error::fault(
            "unknown-tool",
            format!("The worker declares no tool named {other}."),
            None,
        )),
    }
}

/// The exact paths the caller named, without dropping or trimming invalid entries.
pub fn format_paths(args: &Args) -> Result<Vec<&str>> {
    match (&args.source, &args.paths) {
        (Some(_), None) => Ok(vec![]),
        // A write names its files: other people edit in the project too.
        (None, paths) if args.is_dry && paths.as_ref().is_none_or(Vec::is_empty) => Ok(vec!["."]),
        (None, Some(paths)) if paths.is_empty() => invalid("format paths must not be empty"),
        (None, Some(paths)) if paths.iter().any(|path| path.trim().is_empty()) => {
            invalid("format paths must be non-blank strings")
        }
        (None, Some(paths)) => Ok(paths.iter().map(String::as_str).collect()),
        (None, None) | (Some(_), Some(_)) => invalid("format requires paths or source, not both"),
    }
}

/// The `write` key belongs to the private JVM protocol, not the public tool.
fn format(args: &Args, plan: &Plan<'_>) -> Result<Ask> {
    let paths = format_paths(args)?;
    if let Some(source) = &args.source {
        return Ok(Ask::new(Verb::Format, json!({"code": source})));
    }
    if plan.targets.len() != paths.len() || plan.targets.iter().any(|path| path.trim().is_empty()) {
        return invalid("format requires resolved paths");
    }
    Ok(Ask::new(
        Verb::Format,
        json!({"paths": plan.targets, "write": !args.is_dry}),
    ))
}

/// A lint of the given source, of the given paths, or of the whole project.
fn check(args: &Args) -> Ask {
    let paths = list(&args.paths);
    let source = args.source.as_deref().unwrap_or_default();
    let arg = if !source.is_empty() {
        json!({"code": source})
    } else if paths.is_empty() {
        json!({})
    } else {
        json!({"paths": paths})
    };
    Ask::new(Verb::Lint, arg)
}

/// The project's tests, keeping a margin of its own limit to answer in.
fn run_tests(args: &Args, plan: &Plan<'_>) -> Result<Ask> {
    let mut arg = Map::new();
    let paths = if plan.targets.is_empty() {
        list(&args.paths)
    } else {
        plan.targets.to_vec()
    };
    for (key, values) in [
        ("paths", paths),
        ("include", list(&args.include)),
        ("exclude", list(&args.exclude)),
        ("namespaces", list(&args.namespaces)),
        ("vars", list(&args.vars)),
        ("aliases", list(&args.aliases)),
    ] {
        if !values.is_empty() {
            arg.insert(key.into(), json!(values));
        }
    }
    let keyword = &args.keyword;
    if !keyword.is_empty() {
        if arg.contains_key("vars") || keyword.trim().is_empty() {
            return invalid("Give a test name as keyword or supply vars");
        }
        arg.insert("vars".into(), json!([keyword]));
    }
    insert_text(&mut arg, "build", &args.build);
    if args.has_coverage {
        arg.insert("coverage".into(), json!({"prefixes": list(&args.prefixes)}));
    }
    arg.insert("timeout_ms".into(), json!(answer_ms(args.test_seconds())));
    Ok(Ask::new(Verb::Test, Value::Object(arg)))
}

/// Milliseconds a test call runs for, given its own limit.
pub fn answer_ms(timeout_s: f64) -> i64 {
    let margin = TEST_ANSWER_MARGIN_S.min(timeout_s / 10.0);
    ((timeout_s - margin) * 1000.0).max(1.0) as i64
}

/// A managed nREPL for the given aliases.
fn repl_start(args: &Args) -> Ask {
    let aliases = list(&args.aliases);
    let arg = if aliases.is_empty() {
        json!({})
    } else {
        json!({"aliases": aliases})
    };
    Ask::repl(ReplOp::Start, arg)
}

/// Stop the managed nREPL, or detach from one this worker only attached to.
fn repl_stop(args: &Args) -> Ask {
    let mut arg = Map::new();
    insert_text(&mut arg, "build", &args.build);
    Ask::repl(ReplOp::Stop, Value::Object(arg))
}

/// Attach to an nREPL the person started.
fn repl_connect(args: &Args) -> Ask {
    let mut arg = Map::new();
    if args.port > 0 {
        arg.insert("port".into(), json!(args.port));
    }
    insert_text(&mut arg, "host", &args.host);
    insert_text(&mut arg, "build", &args.build);
    Ask::repl(ReplOp::Connect, Value::Object(arg))
}

/// One evaluation in the live REPL, of the code the reader accepted.
fn repl_eval(args: &Args, plan: &Plan<'_>) -> Ask {
    let code = if plan.code.is_empty() {
        &args.code
    } else {
        plan.code
    };
    let mut arg = Map::from_iter([
        ("code".to_owned(), json!(code)),
        ("timeout_ms".to_owned(), json!(args.eval_ms())),
    ]);
    insert_text(&mut arg, "ns", &args.ns);
    Ask::new(Verb::ReplEval, Value::Object(arg))
}

/// The library reads an absent key as the default.
fn insert_text(arg: &mut Map<String, Value>, key: &str, text: &str) {
    if !text.is_empty() {
        arg.insert(key.into(), text.into());
    }
}

/// The words of a list argument, without blank ones.
pub fn list(words: &Option<Vec<String>>) -> Vec<String> {
    let words = words.iter().flatten().map(|word| word.trim());
    words
        .filter(|word| !word.is_empty())
        .map(str::to_owned)
        .collect()
}

fn invalid<T>(message: &str) -> Result<T> {
    Err(Error::fault("invalid-arguments", message.to_owned(), None))
}

#[cfg(test)]
mod tests {
    use super::{ReplOp, Verb};

    #[test]
    fn the_wire_words_stay_the_same() {
        use ReplOp::{Connect, Refresh, Start, Status, Stop};
        use Verb::{Format, Lint, Ping, Repl, ReplCheck, ReplEval, Test};
        let verbs = [Ping, Repl(Start), ReplEval, ReplCheck, Test, Format, Lint];
        assert_eq!(
            verbs.map(Verb::as_str),
            [
                "ping",
                "repl",
                "repl-eval",
                "repl-check",
                "test",
                "format",
                "lint"
            ]
        );
        assert_eq!(
            [Start, Stop, Status, Refresh, Connect].map(ReplOp::as_str),
            ["start", "stop", "status", "refresh", "connect"]
        );
    }
}
