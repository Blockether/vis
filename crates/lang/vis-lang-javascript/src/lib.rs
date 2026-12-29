// A panic here would end a tool call, or a thread of the gateway. Return an error.
#![cfg_attr(
    not(test),
    deny(
        clippy::unwrap_used,
        clippy::expect_used,
        clippy::panic,
        clippy::unreachable,
        clippy::string_slice
    )
)]

use std::path::{Path, PathBuf};
use vis_lang::fs::PathExt as _;
mod check;
mod deps;
mod format;
mod json;
mod look;
mod node;
mod pnp;
mod repl;
mod runner;
mod runtime;
use json::one_or_many;
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::time::Duration;
use vis_extension::{CallContext, Error, Extension, HandlerFuture, Result, Tool, encode_result};
use vis_lang::json::or_default;

/// The arguments of every tool but `format`. A value of another type counts as absent,
/// except for the two that a tool checks itself.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Args {
    #[serde(deserialize_with = "or_default")]
    cwd: String,
    #[serde(deserialize_with = "one_or_many")]
    paths: Vec<String>,
    #[serde(deserialize_with = "or_default")]
    keyword: String,
    max_failures: Option<Value>,
    timeout: Option<Value>,
    #[serde(deserialize_with = "or_default")]
    coverage: bool,
    #[serde(deserialize_with = "or_default")]
    lint: Option<bool>,
    #[serde(deserialize_with = "or_default")]
    runtime: String,
    #[serde(deserialize_with = "or_default")]
    nest: String,
    #[serde(deserialize_with = "or_default")]
    init: bool,
    #[serde(deserialize_with = "or_default")]
    env_file: String,
    #[serde(deserialize_with = "or_default")]
    code: Option<String>,
}

impl Args {
    /// `timeout` in seconds, or `default` when it is absent.
    fn timeout(&self, default: f64) -> Result<Duration> {
        let refused = || fault("timeout must be a positive number of seconds");
        let seconds = match &self.timeout {
            None => default,
            Some(value) => value
                .as_f64()
                .filter(|seconds| seconds.is_finite() && *seconds > 0.0)
                .ok_or_else(refused)?,
        };
        Duration::try_from_secs_f64(seconds).map_err(|_| refused())
    }
}

/// The folder of the project that a check or a test run is for.
fn project(base: &Path, args: &Args, is_check: bool) -> PathBuf {
    let first = args.paths.first().map_or("", String::as_str);
    let cwd = args.cwd.as_str();
    let start = base.join(if cwd.is_empty() { first } else { cwd });
    let start = start.real().unwrap_or(start);
    if !is_check {
        return vis_lang::project_root(&start, &["package.json", ".git"]);
    }
    let here = if start.file_exists() {
        start.parent().unwrap_or(&start)
    } else {
        &start
    };
    check::scope(here)
        .find(|path| check::recognized(path))
        .unwrap_or(here)
        .to_owned()
}

struct Method(&'static str);
impl Tool for Method {
    fn id(&self) -> &'static str {
        self.0
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("js")
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let base = cx
                .session_root()
                .await?
                .ok_or_else(|| fault("Missing session root"))?;
            if self.0 == "format" {
                let (result, prepared) = format::run(cx, &base, &given).await?;
                return noted(result, &prepared);
            }
            let args = Args::deserialize(&given).unwrap_or_default();
            let cwd = args.cwd.as_str();
            if matches!(self.0, "check" | "run_tests") {
                let root = project(&base, &args, self.0 == "check");
                if self.0 == "check" {
                    args.timeout(1.0)?;
                    let prepared = deps::attempt(cx, &root, "node").await?;
                    return noted(check::run(cx, &root, &args).await?, &prepared);
                }
                let selected = runtime::select(&root, &args.runtime)?;
                let (result, prepared) = runner::tests(cx, &root, &given, selected).await?;
                return noted(result, &prepared);
            }
            let root = base.join(cwd).real()?;
            let op = repl::Op::of(self.0).ok_or(Error::BadArguments)?;
            let told = if matches!(op, repl::Op::Eval | repl::Op::Start) {
                deps::attempt(cx, &root, runtime::select(&root, &args.runtime)?).await?
            } else {
                deps::Told::default()
            };
            if op == repl::Op::Eval && args.code.is_some() {
                repl::warm(cx, &root).await;
            }
            repl::call(cx, op, &root, &args, &told).await
        })
    }
    /// The method row of this tool in `declaration.json`.
    fn declaration(&self) -> Result<Value> {
        #[derive(Deserialize)]
        struct Declaration {
            groups: Vec<Group>,
        }
        #[derive(Deserialize)]
        struct Group {
            methods: Vec<Method>,
        }
        #[derive(Deserialize, Serialize)]
        struct Method {
            id: String,
            #[serde(flatten)]
            row: Map<String, Value>,
        }
        let declaration =
            Declaration::deserialize(declaration()).map_err(|_| Error::InvalidResult)?;
        let mut methods = declaration
            .groups
            .into_iter()
            .flat_map(|group| group.methods);
        methods
            .find(|method| method.id == self.0)
            .ok_or_else(|| fault(format!("declaration.json does not declare {}", self.0)))
            .and_then(encode_result)
    }
}
/// The result, with a line above it when the dependencies were not ready.
fn noted(result: impl vis_lang::Present, told: &deps::Told) -> Result<Value> {
    let mut shown = vis_lang::present(result);
    if let Some(note) = told.note() {
        shown.text = format!("{note}\n{}", shown.text);
    }
    encode_result(shown)
}
fn encoded(result: impl vis_lang::Present) -> Result<Value> {
    encode_result(vis_lang::present(result))
}
fn fault(message: impl Into<String>) -> Error {
    Error::fault("javascript", message, None)
}
/// The declaration file with the shared prompt.
#[derive(Serialize)]
struct Described {
    #[serde(flatten)]
    package: Value,
    prompt: &'static str,
}

/// The package declaration: name, alias, prompt, permissions and tool groups.
#[expect(
    clippy::expect_used,
    reason = "The text ships in the binary, and a test reads it."
)]
pub fn declaration() -> Value {
    let file = vis_lang::language_text!("declaration.json");
    let package = vis_lang::package(file, env!("CARGO_PKG_VERSION"));
    let declaration = Described {
        package: package.expect("declaration.json is valid JSON"),
        prompt: vis_lang::PROMPT,
    };
    encode_result(declaration).expect("The declaration is JSON")
}

/// The JavaScript tools with the shared language prompt.
pub fn extension() -> Extension {
    [
        "check",
        "format",
        "run_tests",
        "repl_start",
        "repl_status",
        "repl_eval",
        "repl_stop",
    ]
    .into_iter()
    .fold(Extension::new().prompt(vis_lang::PROMPT), |worker, id| {
        worker.tool(Method(id))
    })
}
