//! What one tool asks the Clojure library, without a host.
//!
//! Arguments in, one JSON-lines request out. All clients share these request fixtures.

use std::time::Duration;

use serde::{Deserialize, Deserializer, Serialize};
use serde_json::Value;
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
    /// Whether the call runs some of the tests only.
    pub fn selects_tests(&self) -> bool {
        let given = |words: &Option<Vec<String>>| words.as_ref().is_some_and(|it| !it.is_empty());
        let lists = [
            &self.paths,
            &self.include,
            &self.exclude,
            &self.namespaces,
            &self.vars,
        ];
        !self.keyword.is_empty() || lists.into_iter().any(given)
    }

    /// The time that a test call may take.
    pub fn test_limit(&self) -> Duration {
        self.limit(900)
    }

    /// Milliseconds a test call runs for, with a margin of its own limit to answer in.
    fn test_ms(&self) -> u64 {
        let limit = self.test_limit();
        let margin = TEST_ANSWER_MARGIN.min(limit / 10);
        whole_ms(limit.saturating_sub(margin))
    }

    /// Milliseconds an evaluation waits for its own answer.
    pub fn eval_ms(&self) -> u64 {
        whole_ms(self.limit(30))
    }

    /// The time limit of the call. A value that is no duration gives the default.
    fn limit(&self, default: u64) -> Duration {
        let given = |s| Duration::try_from_secs_f64(s).ok();
        let default = Duration::from_secs(default);
        self.timeout.and_then(given).unwrap_or(default)
    }
}

/// The milliseconds of a time limit, at least one.
fn whole_ms(limit: Duration) -> u64 {
    u64::try_from(limit.as_millis()).map_or(u64::MAX, |ms| ms.max(1))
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

    /// The operation of the `repl` verb.
    pub(crate) fn op(self) -> Option<&'static str> {
        if let Self::Repl(op) = self {
            Some(op.as_str())
        } else {
            None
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

/// The argument of a request, for all verbs. The library reads an absent field as its default.
#[derive(Clone, Debug, Default, PartialEq, Serialize)]
pub struct Arg {
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub paths: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub include: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub exclude: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub namespaces: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub vars: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub aliases: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub build: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub coverage: Option<Coverage>,
    /// Run the tests without the live REPL.
    #[serde(rename = "clean", skip_serializing_if = "std::ops::Not::not")]
    pub is_clean: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub code: Option<String>,
    /// Whether `format` changes the files.
    #[serde(rename = "write", skip_serializing_if = "Option::is_none")]
    pub is_write: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timeout_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ns: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub port: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub host: Option<String>,
}

/// The namespaces whose coverage a test run measures. Without a prefix the library chooses them.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct Coverage {
    pub prefixes: Vec<String>,
}

impl Arg {
    /// The argument for one text of code.
    #[must_use]
    pub fn of_code(code: &str) -> Self {
        Self {
            code: Some(code.to_owned()),
            ..Self::default()
        }
    }
}

/// One request to the library: its verb and its argument.
#[derive(Debug)]
pub struct Ask {
    pub verb: Verb,
    pub arg: Arg,
}

impl Ask {
    fn new(verb: Verb, arg: Arg) -> Self {
        Self { verb, arg }
    }

    fn repl(op: ReplOp, arg: Arg) -> Self {
        Self::new(Verb::Repl(op), arg)
    }

    /// Run the tests without the live REPL, whose classpath is old.
    #[must_use]
    pub fn in_clean_jvm(mut self) -> Self {
        self.arg.is_clean = true;
        self
    }
}

/// The time that a test call keeps back from its own limit to answer.
const TEST_ANSWER_MARGIN: Duration = Duration::from_secs(15);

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
            let namespaces = list(&args.namespaces);
            if namespaces.is_empty()
                || args.namespaces.as_ref().map(Vec::len) != Some(namespaces.len())
            {
                return invalid("Give one or more nonempty namespace names.");
            }
            let arg = Arg {
                namespaces,
                ..Arg::default()
            };
            Ok(Ask::repl(ReplOp::Refresh, arg))
        }
        "repl_status" => Ok(Ask::repl(ReplOp::Status, Arg::default())),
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
        return Ok(Ask::new(Verb::Format, Arg::of_code(source)));
    }
    if plan.targets.len() != paths.len() || plan.targets.iter().any(|path| path.trim().is_empty()) {
        return invalid("format requires resolved paths");
    }
    Ok(Ask::new(
        Verb::Format,
        Arg {
            paths: plan.targets.to_vec(),
            is_write: Some(!args.is_dry),
            ..Arg::default()
        },
    ))
}

/// A lint of the given source, of the given paths, or of the whole project.
fn check(args: &Args) -> Ask {
    let source = args.source.as_deref().unwrap_or_default();
    let arg = if source.is_empty() {
        Arg {
            paths: list(&args.paths),
            ..Arg::default()
        }
    } else {
        Arg::of_code(source)
    };
    Ask::new(Verb::Lint, arg)
}

/// The project's tests, keeping a margin of its own limit to answer in.
fn run_tests(args: &Args, plan: &Plan<'_>) -> Result<Ask> {
    let mut vars = list(&args.vars);
    let keyword = &args.keyword;
    if !keyword.is_empty() {
        if !vars.is_empty() || keyword.trim().is_empty() {
            return invalid("Give a test name as keyword or supply vars");
        }
        vars = vec![keyword.clone()];
    }
    let arg = Arg {
        paths: if plan.targets.is_empty() {
            list(&args.paths)
        } else {
            plan.targets.to_vec()
        },
        include: list(&args.include),
        exclude: list(&args.exclude),
        namespaces: list(&args.namespaces),
        vars,
        aliases: list(&args.aliases),
        build: given(&args.build),
        coverage: args.has_coverage.then(|| Coverage {
            prefixes: list(&args.prefixes),
        }),
        timeout_ms: Some(args.test_ms()),
        ..Arg::default()
    };
    Ok(Ask::new(Verb::Test, arg))
}

/// A managed nREPL for the given aliases.
fn repl_start(args: &Args) -> Ask {
    let arg = Arg {
        aliases: list(&args.aliases),
        ..Arg::default()
    };
    Ask::repl(ReplOp::Start, arg)
}

/// Stop the managed nREPL, or detach from one this worker only attached to.
fn repl_stop(args: &Args) -> Ask {
    let arg = Arg {
        build: given(&args.build),
        ..Arg::default()
    };
    Ask::repl(ReplOp::Stop, arg)
}

/// Attach to an nREPL the person started.
fn repl_connect(args: &Args) -> Ask {
    let arg = Arg {
        port: Some(args.port).filter(|port| *port > 0),
        host: given(&args.host),
        build: given(&args.build),
        ..Arg::default()
    };
    Ask::repl(ReplOp::Connect, arg)
}

/// One evaluation in the live REPL, of the code the reader accepted.
fn repl_eval(args: &Args, plan: &Plan<'_>) -> Ask {
    let code = if plan.code.is_empty() {
        &args.code
    } else {
        plan.code
    };
    let arg = Arg {
        timeout_ms: Some(args.eval_ms()),
        ns: given(&args.ns),
        ..Arg::of_code(code)
    };
    Ask::new(Verb::ReplEval, arg)
}

/// The text of an argument that the caller gave.
fn given(text: &str) -> Option<String> {
    (!text.is_empty()).then(|| text.to_owned())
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
