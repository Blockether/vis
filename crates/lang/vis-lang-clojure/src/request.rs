//! What one tool asks the Clojure library, without a host.
//!
//! Arguments in, one JSON-lines request out. All clients share these request fixtures.

use serde_json::{Map, Value, json};
use vis_extension::{Error, Result};

/// One request to the library: its verb, its `repl` op, and its argument.
#[derive(Debug)]
pub struct Ask {
    pub verb: &'static str,
    pub op: &'static str,
    pub arg: Value,
}

impl Ask {
    fn new(verb: &'static str, arg: Value) -> Self {
        Self { verb, op: "", arg }
    }

    fn repl(op: &'static str, arg: Value) -> Self {
        Self {
            verb: "repl",
            op,
            arg,
        }
    }
}

/// Seconds a test call keeps back from its own limit to answer.
pub const TEST_ANSWER_MARGIN_S: f64 = 15.0;

/// What only a host knows: the project-relative paths and the code that runs.
#[derive(Debug, Default)]
pub struct Plan<'a> {
    /// Paths of `format`, relative to the project root.
    pub targets: &'a [String],
    /// Code `repl_eval` evaluates: the repaired text when the reader changed it.
    pub code: &'a str,
}

/// The request of one tool, from its normalized arguments and the host's plan.
pub fn ask(id: &str, args: &Value, plan: &Plan<'_>) -> Result<Ask> {
    match id {
        "format" => format(args, plan),
        "check" => Ok(check(args)),
        "run_tests" => run_tests(args),
        "repl_start" => Ok(repl_start(args)),
        "repl_refresh" => {
            let names = list(args, "namespaces");
            if names.is_empty()
                || args["namespaces"]
                    .as_array()
                    .is_some_and(|rows| rows.len() != names.len())
            {
                return invalid("Give one or more nonempty namespace names.");
            }
            Ok(Ask::repl("refresh", json!({"namespaces": names})))
        }
        "repl_status" => Ok(Ask::repl("status", json!({}))),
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
pub fn format_paths(args: &Value) -> Result<Vec<&str>> {
    let source = text(args, "source");
    let paths = args.get("paths").filter(|value| !value.is_null());
    match (source, paths) {
        (Some(_), None) => Ok(vec![]),
        // A write names its files: other people edit in the project too.
        (None, paths)
            if flag(args, "dry")
                && paths.is_none_or(|paths| paths.as_array().is_some_and(Vec::is_empty)) =>
        {
            Ok(vec!["."])
        }
        (None, Some(paths)) => {
            let paths = match paths {
                Value::String(path) => vec![Some(path.as_str())],
                Value::Array(paths) => paths.iter().map(Value::as_str).collect(),
                _ => return invalid("format paths must be strings"),
            };
            if paths.is_empty() {
                return invalid("format paths must not be empty");
            }
            paths
                .into_iter()
                .map(|path| {
                    path.filter(|path| !path.trim().is_empty()).ok_or_else(|| {
                        Error::fault(
                            "invalid-arguments",
                            "format paths must be non-blank strings",
                            None,
                        )
                    })
                })
                .collect()
        }
        _ => invalid("format requires paths or source, not both"),
    }
}

/// The `write` key belongs to the private JVM protocol, not the public tool.
fn format(args: &Value, plan: &Plan<'_>) -> Result<Ask> {
    let paths = format_paths(args)?;
    if let Some(source) = text(args, "source") {
        return Ok(Ask::new("format", json!({"code": source})));
    }
    if plan.targets.len() != paths.len() || plan.targets.iter().any(|path| path.trim().is_empty()) {
        return invalid("format requires resolved paths");
    }
    Ok(Ask::new(
        "format",
        json!({"paths": plan.targets, "write": !flag(args, "dry")}),
    ))
}

/// A lint of the given source, of the given paths, or of the whole project.
fn check(args: &Value) -> Ask {
    let paths = list(args, "paths");
    let source = text(args, "source").unwrap_or_default();
    let arg = if !source.is_empty() {
        json!({"code": source})
    } else if paths.is_empty() {
        json!({})
    } else {
        json!({"paths": paths})
    };
    Ask::new("lint", arg)
}

/// The project's tests, keeping a margin of its own limit to answer in.
fn run_tests(args: &Value) -> Result<Ask> {
    let paths = list(args, "paths");
    let mut arg = Map::new();
    if !paths.is_empty() {
        arg.insert("paths".into(), json!(paths));
    }
    for key in ["include", "exclude", "namespaces", "vars", "aliases"] {
        let values = list(args, key);
        if !values.is_empty() {
            arg.insert(key.into(), json!(values));
        }
    }
    if let Some(keyword) = text(args, "keyword").filter(|name| !name.is_empty()) {
        if arg.contains_key("vars") || keyword.trim().is_empty() {
            return invalid("Give a test name as keyword or supply vars");
        }
        arg.insert("vars".into(), json!([keyword]));
    }
    if let Some(build) = text(args, "build").filter(|text| !text.is_empty()) {
        arg.insert("build".into(), json!(build));
    }
    if flag(args, "coverage") {
        arg.insert(
            "coverage".into(),
            json!({"prefixes": list(args, "prefixes")}),
        );
    }
    arg.insert("timeout_ms".into(), json!(answer_ms(timeout_s(args))));
    Ok(Ask::new("test", Value::Object(arg)))
}

/// Milliseconds a test call runs for, given its own limit.
pub fn answer_ms(timeout_s: f64) -> i64 {
    let margin = TEST_ANSWER_MARGIN_S.min(timeout_s / 10.0);
    ((timeout_s - margin) * 1000.0).max(1.0) as i64
}

/// Seconds a test call may take.
pub fn timeout_s(args: &Value) -> f64 {
    args.get("timeout_s")
        .and_then(Value::as_f64)
        .unwrap_or(900.0)
}

/// A managed nREPL for the given aliases.
fn repl_start(args: &Value) -> Ask {
    let aliases = list(args, "aliases");
    let arg = if aliases.is_empty() {
        json!({})
    } else {
        json!({"aliases": aliases})
    };
    Ask::repl("start", arg)
}

/// Stop the managed nREPL, or detach from one this worker only attached to.
fn repl_stop(args: &Value) -> Ask {
    let arg = match text(args, "build").filter(|text| !text.is_empty()) {
        Some(build) => json!({"build": build}),
        None => json!({}),
    };
    Ask::repl("stop", arg)
}

/// Attach to an nREPL the person started.
fn repl_connect(args: &Value) -> Ask {
    let mut arg = Map::new();
    if let Some(port) = args
        .get("port")
        .and_then(Value::as_u64)
        .filter(|port| *port > 0)
    {
        arg.insert("port".into(), json!(port));
    }
    if let Some(host) = text(args, "host").filter(|text| !text.is_empty()) {
        arg.insert("host".into(), json!(host));
    }
    if let Some(build) = text(args, "build").filter(|text| !text.is_empty()) {
        arg.insert("build".into(), json!(build));
    }
    Ask::repl("connect", Value::Object(arg))
}

/// One evaluation in the live REPL, of the code the reader accepted.
fn repl_eval(args: &Value, plan: &Plan<'_>) -> Ask {
    let code = if plan.code.is_empty() {
        text(args, "code").unwrap_or_default()
    } else {
        plan.code
    };
    let mut arg = Map::from_iter([
        ("code".to_owned(), json!(code)),
        (
            "timeout_ms".to_owned(),
            json!(
                args.get("timeout_ms")
                    .and_then(Value::as_u64)
                    .unwrap_or(30_000)
            ),
        ),
    ]);
    if let Some(ns) = text(args, "ns").filter(|text| !text.is_empty()) {
        arg.insert("ns".into(), json!(ns));
    }
    Ask::new("repl-eval", Value::Object(arg))
}

/// A text argument, when the call gave one.
pub fn text<'a>(args: &'a Value, key: &str) -> Option<&'a str> {
    args.get(key).and_then(Value::as_str)
}

/// A flag argument.
pub fn flag(args: &Value, key: &str) -> bool {
    args.get(key).and_then(Value::as_bool) == Some(true)
}

/// A list argument: an array of words, one word, or nothing.
pub fn list(args: &Value, key: &str) -> Vec<String> {
    match args.get(key) {
        Some(Value::Array(rows)) => rows
            .iter()
            .filter_map(Value::as_str)
            .map(str::trim)
            .filter(|word| !word.is_empty())
            .map(str::to_owned)
            .collect(),
        Some(Value::String(one)) if !one.trim().is_empty() => vec![one.trim().to_owned()],
        _ => Vec::new(),
    }
}

fn invalid<T>(message: &str) -> Result<T> {
    Err(Error::fault("invalid-arguments", message.to_owned(), None))
}
