use vis_lang::fs::PathExt as _;
mod check;
mod format;
mod repl;
mod runner;
mod runtime;
use serde_json::Value;
use std::time::Duration;
use vis_extension::{CallContext, Error, Extension, HandlerFuture, Result, Tool, encode_result};

struct Method(&'static str);
impl Tool for Method {
    fn id(&self) -> &'static str {
        self.0
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("js")
    }
    fn call<'a>(&'a self, cx: &'a CallContext, args: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let base = cx
                .session_root()
                .await?
                .ok_or_else(|| fault("Missing session root"))?;
            if self.0 == "format" {
                return encode_result(format::run(cx, &base, &args).await?).map(vis_lang::present);
            }
            let cwd = text(&args, "cwd");
            if self.0 == "affected" {
                let mut snapshot = vis_lang::affected(cx).await?;
                if !cwd.is_empty() {
                    let root = base.join(cwd).real()?;
                    if !root.starts_with(&base) || !root.dir_exists() {
                        return Err(fault("cwd must be a directory in the session"));
                    }
                    snapshot.paths.retain(|p| base.join(p).starts_with(&root));
                }
                return encode_result(snapshot);
            }
            if matches!(self.0, "check" | "run_tests") {
                let first = args["paths"]
                    .as_str()
                    .or_else(|| args["paths"].get(0)?.as_str())
                    .unwrap_or_default();
                let start = base.join(if cwd.is_empty() { first } else { cwd });
                let start = start.real().unwrap_or(start);
                let here = if start.file_exists() {
                    start.parent().unwrap_or(&start)
                } else {
                    &start
                };
                let root = if self.0 == "check" {
                    check::scope(here)
                        .find(|path| check::recognized(path))
                        .unwrap_or(here)
                        .to_owned()
                } else {
                    vis_lang::project_root(&start, &["package.json", ".git"])
                };
                if self.0 == "check" {
                    return encode_result(check::run(cx, &root, &args).await?)
                        .map(vis_lang::present);
                }
                let selected = runtime::select(&root, text(&args, "runtime"))?;
                return runner::tests(cx, &base, &root, &args, selected).await;
            }
            let root = base.join(cwd).real()?;
            if self.0 == "repl_eval" && args["code"].is_string() {
                repl::warm(cx, &root).await;
            }
            repl::call(cx, self.0, &root, &args)
                .await
                .map(vis_lang::present)
        })
    }
    /// The method row of this tool in `declaration.json`.
    fn declaration(&self) -> Result<Value> {
        declaration()["groups"]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|group| group["methods"].as_array())
            .flatten()
            .find(|method| method["id"] == self.0)
            .cloned()
            .ok_or_else(|| fault(format!("declaration.json does not declare {}", self.0)))
    }
}
fn text<'a>(args: &'a Value, key: &str) -> &'a str {
    args[key].as_str().unwrap_or_default()
}
fn fault(message: impl Into<String>) -> Error {
    Error::fault("javascript", message, None)
}
/// Read `timeout` in seconds, or `default` when it is absent.
fn timeout(args: &Value, default: f64) -> Result<Duration> {
    let seconds = match args.get("timeout") {
        None | Some(Value::Null) => default,
        Some(value) => value
            .as_f64()
            .filter(|seconds| seconds.is_finite() && *seconds > 0.0)
            .ok_or_else(|| fault("timeout must be a positive number of seconds"))?,
    };
    Duration::try_from_secs_f64(seconds)
        .map_err(|_| fault("timeout must be a positive number of seconds"))
}
/// The package declaration, without `implementations`; the host adds its own.
const DECLARATION: &str = include_str!("../declaration.json");

/// The package declaration: name, alias, prompt, permissions and tool groups.
pub fn declaration() -> Value {
    let mut value: Value =
        serde_json::from_str(DECLARATION).expect("declaration.json is valid JSON");
    value["version"] = env!("CARGO_PKG_VERSION").into();
    value
}

/// The worker: the `js.*` tools and the fixed prompt.
pub fn extension() -> Extension {
    let prompt = declaration()["prompt"]
        .as_str()
        .unwrap_or_default()
        .to_owned();
    [
        "check",
        "format",
        "affected",
        "run_tests",
        "repl_start",
        "repl_status",
        "repl_eval",
        "repl_stop",
    ]
    .into_iter()
    .fold(Extension::new().prompt(prompt), |worker, id| {
        worker.tool(Method(id))
    })
}
