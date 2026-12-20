use crate::repl;
use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension::{
    CallContext, Error, ExtensionArgs, HandlerFuture, Tool, manifest,
    manifest::ExtensionArgs as ArgsSchema, schemars,
};
use vis_lang::{ReplResult, ReplSession};
const START_DOC: &str = "Start a Rust REPL for this session and directory, or keep the current one. Set background for a low-priority preheat. Background returns while warming, or stopped if the build slot is busy. Eval waits for readiness.";
const STATUS_DOC: &str = "Check whether this session has a live Rust REPL in this directory.";
const STOP_DOC: &str = "Stop this session's Rust REPL in this directory and discard its state.";
const EVAL_DOC: &str = "Evaluate Rust in the live REPL. Keep bindings and return output and the trailing expression. Starts automatically on first use.";
const DEFAULT_EVAL_TIMEOUT: f64 = 120.0;
/// A method row: the schema the SDK derives, plus the Activity and the tag.
pub(crate) fn row<A: ArgsSchema, T: schemars::JsonSchema>(
    id: &str,
    doc: &str,
    activity: Value,
    tag: &str,
) -> vis_extension::Result<Value> {
    let mut row = manifest::tool_declaration::<A, T>(id, doc)?;
    let fields = row.as_object_mut().ok_or(Error::InvalidResult)?;
    fields.insert("activity".into(), activity);
    fields.insert("tag".into(), json!(tag));
    Ok(row)
}
#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct DirectoryArgs {
    /// Project directory the REPL runs in.
    #[serde(default)]
    cwd: String,
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct StartArgs {
    #[serde(default)]
    cwd: String,
    /// Try a low-priority compiler preheat without waiting for readiness.
    #[serde(default)]
    background: bool,
}

/// Start a persistent REPL for a directory, or keep the live one.
pub struct ReplStartTool;

impl Tool for ReplStartTool {
    fn id(&self) -> &'static str {
        "repl_start"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: StartArgs = vis_extension::decode_args(given)?;
            let result: ReplSession = repl::start(cx, &args.cwd, args.background).await?;
            crate::encoded(result)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<StartArgs, ReplSession>(
            "repl_start",
            START_DOC,
            json!({"label": "Start Rust REPL", "presenter": "generic"}),
            "mutation",
        )
    }
}

/// Whether a directory has a live REPL, and what launched it.
pub struct ReplStatusTool;

impl Tool for ReplStatusTool {
    fn id(&self) -> &'static str {
        "repl_status"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: DirectoryArgs = vis_extension::decode_args(given)?;
            let result: ReplSession = repl::status(cx, &args.cwd).await?;
            crate::encoded(result)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<DirectoryArgs, ReplSession>(
            "repl_status",
            STATUS_DOC,
            json!({"label": "Check Rust REPL", "presenter": "generic", "show_start": false}),
            "observation",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct RefreshArgs {
    /// Project directory the REPL runs in.
    #[serde(default)]
    cwd: String,
    /// Replace the live REPL and discard its bindings.
    #[serde(default)]
    restart: bool,
}

pub struct ReplRefreshTool;
impl Tool for ReplRefreshTool {
    fn id(&self) -> &'static str {
        "repl_refresh"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<RefreshArgs, repl::RefreshResult>(
            self.id(),
            "Report checkout freshness and REPL state. Only restart=True replaces the live REPL and discards bindings.",
            json!({"label":"Refresh Rust REPL","presenter":"generic"}),
            "mutation",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: RefreshArgs = vis_extension::decode_args(given)?;
            crate::encoded(repl::refresh(cx, &args.cwd, args.restart).await?)
        })
    }
}

#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The wire carries an empty argument object."
)]
#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct BuildStatusArgs {}

#[derive(serde::Serialize, schemars::JsonSchema)]
struct BuildStatus {
    active: bool,
    waiting: usize,
    workers: usize,
}

pub struct BuildStatusTool;
impl Tool for BuildStatusTool {
    fn id(&self) -> &'static str {
        "build_status"
    }
    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }
    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<BuildStatusArgs, BuildStatus>(
            self.id(),
            "Show aggregate build queue counts for this checkout.",
            json!({"label":"Inspect Rust build queue","presenter":"generic"}),
            "observation",
        )
    }
    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let _: BuildStatusArgs = vis_extension::decode_args(given)?;
            let vis_lang::BuildStatus {
                active,
                waiting,
                workers,
            } = vis_lang::build_status(cx).await?;
            crate::encoded(BuildStatus {
                active,
                waiting,
                workers,
            })
        })
    }
}

/// Stop a directory's REPL. Safe when none is running.
pub struct ReplStopTool;

impl Tool for ReplStopTool {
    fn id(&self) -> &'static str {
        "repl_stop"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: DirectoryArgs = vis_extension::decode_args(given)?;
            let result: ReplSession = repl::stop(cx, &args.cwd).await?;
            crate::encoded(result)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<DirectoryArgs, ReplSession>(
            "repl_stop",
            STOP_DOC,
            json!({"label": "Stop Rust REPL", "presenter": "generic", "show_start": false}),
            "mutation",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct EvalArgs {
    /// Rust source to evaluate.
    #[serde(default, alias = "source")]
    code: String,
    /// Project directory the REPL runs in.
    #[serde(default)]
    cwd: String,
    /// Seconds to wait for the answer.
    #[serde(default)]
    timeout: Option<f64>,
}

/// Evaluate code in the live REPL, keeping globals between calls.
pub struct ReplEvalTool;

impl Tool for ReplEvalTool {
    fn id(&self) -> &'static str {
        "repl_eval"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("rs")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: EvalArgs = vis_extension::decode_args(given)?;
            let seconds = args.timeout.unwrap_or(DEFAULT_EVAL_TIMEOUT);
            let timeout = std::time::Duration::try_from_secs_f64(seconds)
                .ok()
                .filter(|limit| !limit.is_zero())
                .ok_or_else(|| {
                    vis_extension::Error::fault(
                        "rust",
                        "timeout must be a positive number of seconds",
                        None,
                    )
                })?;
            let result: ReplResult = repl::eval(cx, &args.cwd, &args.code, timeout).await?;
            crate::encoded(result)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<EvalArgs, ReplResult>(
            "repl_eval",
            EVAL_DOC,
            json!({"label": "Evaluate in Rust REPL", "presenter": "repl"}),
            "mutation",
        )
    }
}
