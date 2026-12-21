//! The Python tools this extension exports.
//!
//! Each tool is one method of the `py` group. The manifest derives its
//! parameters from the argument struct and its result from the contract type,
//! so the declaration cannot drift from what the tool reads.

use std::path::{Path, PathBuf};
use std::time::Duration;

use serde::Deserialize;
use serde_json::{Value, json};
use vis_extension::{
    CallContext, Error, ExtensionArgs, HandlerFuture, Tool, manifest,
    manifest::ExtensionArgs as ArgsSchema, schemars,
};
use vis_lang::{FormatResult, LintResult, OneOrMany, ReplResult, ReplSession, TestResult};

use crate::{errors, project, pytest, repl, ruff};

/// Method descriptions included in the manifest.
const FORMAT_DOC: &str = "Format Python with Ruff from the project or PATH.\n\nPass explicit paths to write files, or use dry=true to preview changes. Pass source instead of paths to format text in memory, even when it is empty.";
const CHECK_DOC: &str = "Check Python with Ruff and an installed project type checker.\n\nFindings keep ruff's own rule codes. Syntax errors and undefined names are reported as errors, and every other rule as a warning. With source, that text is linted under the project's settings, and its findings are reported against `<stdin>`. Source is not type-checked; use paths to check types. This tool does not write fixes.";
const TEST_DOC: &str = "Run pytest under the project's interpreter or system Python 3.12 or newer.\n\nCounts and failures come from the JUnit report pytest writes. With coverage, pytest runs under the project's coverage.py with branches. The result's coverage gives each file's covered lines and branches, and its gaps: the lines and branches that never ran. Read the original JSON with py.read_coverage(report=result['coverage']['report']). Empty discovery and nonzero exit do not pass.";
const REFRESH_DOC: &str = "Reload Python source modules in the live interpreter without restarting it. Pass one or more loaded module names in dependency order. Existing imports made with `from ... import ...` and existing instances can still point to old code. Refresh never discards REPL globals or restarts the interpreter.";
const START_DOC: &str = "Start a persistent interpreter for this directory, or keep the live one.\n\nIts globals live between calls. A live REPL is never replaced, because its globals are the work.\n\nWith sync_dependencies enabled, uv or Poetry installs dependencies when project files change. An upgrade installs the newest versions those files allow: a pinned version stays. A live REPL refuses upgrade; stop it first.";
const STATUS_DOC: &str = "Whether this directory has a live interpreter, and what launched it.";
const STOP_DOC: &str = "Stop this directory's interpreter and discard its globals. Confirm before using this to restart a live REPL. Safe when none is running.";
const EVAL_DOC: &str = "Evaluate code in the live interpreter, keeping globals between calls.\n\nThe value of a trailing expression comes back as its repr. The result also carries anything the code printed. The first eval in a recognized Python project starts the REPL without installing dependencies. Elsewhere or after a stop, call py.repl_start() first.";

/// How long an eval waits for its answer by default.
pub const DEFAULT_EVAL_TIMEOUT: Duration = Duration::from_secs(30);

/// A positive, finite wait in seconds, or the default.
fn seconds(given: Option<f64>) -> Result<Duration, Error> {
    let Some(value) = given else {
        return Ok(DEFAULT_EVAL_TIMEOUT);
    };
    Duration::try_from_secs_f64(value)
        .ok()
        .filter(|duration| !duration.is_zero())
        .ok_or_else(|| errors::arguments("timeout must be a positive number of seconds"))
}

/// The directory a call reads relative names from.
///
/// # Errors
/// The host refused the root, or the session has none.
async fn workspace(cx: &CallContext) -> Result<PathBuf, Error> {
    cx.session_root()
        .await?
        .ok_or_else(|| errors::failed("the session has no working directory"))
}

/// Every Python file under `paths`, or an error naming the empty answer.
fn python_files(root: &Path, paths: &[String]) -> Result<Vec<PathBuf>, Error> {
    let files = project::python_files(root, paths).map_err(|error| {
        errors::failed(format!(
            "the paths {paths:?} under {} cannot be read: {error}",
            root.display()
        ))
    })?;
    if files.is_empty() {
        return Err(errors::arguments("no Python file in the given paths"));
    }
    Ok(files)
}

/// A method row: the schema the SDK derives, plus the Activity and the tag.
fn row<A: ArgsSchema, T: schemars::JsonSchema>(
    id: &str,
    doc: &str,
    activity: Value,
    tag: &str,
) -> vis_extension::Result<Value> {
    let mut row = manifest::tool_declaration::<A, T>(id, doc)?;
    if let Some(fields) = row["parameters"].as_array_mut()
        && let Some(field) = fields
            .iter_mut()
            .find(|field| field["name"] == "timeout" && field["default"].is_null())
    {
        field["default"] = json!(DEFAULT_EVAL_TIMEOUT.as_secs());
    }
    let fields = row.as_object_mut().ok_or(Error::InvalidResult)?;
    fields.insert("activity".into(), activity);
    fields.insert("tag".into(), json!(tag));
    Ok(row)
}
#[derive(Debug, Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct FormatArgs {
    /// Explicit files or directories to format, relative to cwd or the workspace.
    #[serde(default, alias = "path", alias = "file", alias = "files")]
    paths: Option<OneOrMany>,
    /// Format this text in memory instead of using paths.
    #[serde(default, alias = "code")]
    source: Option<String>,
    /// Directory for relative paths; defaults to the workspace.
    #[serde(default)]
    cwd: String,
    /// Preview file changes without writing.
    #[serde(default)]
    dry: bool,
}

enum FormatTarget {
    Source(String),
    Files { paths: Vec<String>, dry: bool },
}

impl FormatArgs {
    fn target(self) -> Result<FormatTarget, Error> {
        match (self.source, self.paths) {
            (Some(_), Some(_)) => Err(errors::arguments("pass source or paths, not both")),
            (Some(source), None) => Ok(FormatTarget::Source(source)),
            (None, Some(paths))
                if !paths.0.is_empty() && paths.0.iter().all(|path| !path.trim().is_empty()) =>
            {
                Ok(FormatTarget::Files {
                    paths: paths.0,
                    dry: self.dry,
                })
            }
            (None, _) => Err(errors::arguments("pass source or nonempty paths to format")),
        }
    }
}

/// Format Python with Ruff from the project or PATH.
#[derive(Debug)]
pub struct FormatTool;

impl Tool for FormatTool {
    fn id(&self) -> &'static str {
        "format"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: FormatArgs = vis_extension::decode_args(given)?;
            let cwd = args.cwd.clone();
            let target = args.target()?;
            let workspace = workspace(cx).await?;
            let result: FormatResult = match target {
                FormatTarget::Source(source) => {
                    let root = project::root(&cwd, &[], &workspace);
                    ruff::format_source(cx, &source, &root, "").await?
                }
                FormatTarget::Files { paths, dry } => {
                    let root = project::root(&cwd, &paths, &workspace);
                    let base = if cwd.trim().is_empty() {
                        workspace
                    } else {
                        project::absolute(&cwd, &workspace)
                    };
                    let files = python_files(&base, &paths)?;
                    ruff::format_files(cx, &files, &root, dry).await?
                }
            };
            vis_extension::encode_result(result).map(vis_lang::present)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<FormatArgs, FormatResult>(
            "format",
            FORMAT_DOC,
            json!({"label": "Format Python code", "presenter": "format", "show_start": false}),
            "mutation",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct CheckArgs {
    /// Files or directories to lint.
    #[serde(default, alias = "path", alias = "file", alias = "files")]
    paths: OneOrMany,
    /// Lint this text instead of files.
    #[serde(default, alias = "code")]
    source: Option<String>,
    /// Project directory; inferred from paths when empty.
    #[serde(default)]
    cwd: String,
}

/// Check Python with Ruff and an installed project type checker.
#[derive(Debug)]
pub struct CheckTool;

impl Tool for CheckTool {
    fn id(&self) -> &'static str {
        "check"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: CheckArgs = vis_extension::decode_args(given)?;
            let workspace = workspace(cx).await?;
            let paths = args.paths.0;
            let root = project::root(&args.cwd, &paths, &workspace);
            let result: LintResult = if let Some(source) = args.source {
                let mut lint = ruff::check_source(cx, &source, &root, "").await?;
                lint.chosen_by = crate::typecheck::SOURCE_SKIPPED.into();
                lint
            } else {
                let paths = if paths.is_empty() {
                    vec![".".to_owned()]
                } else {
                    paths
                };
                let files = python_files(&root, &paths)?;
                let lint = ruff::check_files(cx, &files, &root).await?;
                crate::typecheck::combine(cx, &root, &files, lint).await?
            };
            let checker = result.chosen_by.clone();
            vis_extension::encode_result(result).map(|value| {
                let mut value = vis_lang::present(value);
                if let Some(text) = value["text"].as_str() {
                    value["text"] = json!(format!("{checker}\n{text}"));
                }
                value
            })
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<CheckArgs, LintResult>(
            "check",
            CHECK_DOC,
            json!({"label": "Check Python code", "presenter": "lint"}),
            "verification",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct TestArgs {
    /// Test files or directories; pytest discovers when empty.
    #[serde(default, alias = "path", alias = "file", alias = "files")]
    paths: OneOrMany,
    /// Project directory; inferred from paths when empty.
    #[serde(default)]
    cwd: String,
    /// Value for pytest's -k selection.
    #[serde(default, alias = "k", alias = "keywords")]
    keyword: String,
    /// Stop after this many failures (pytest --maxfail); 0 runs every test.
    #[serde(default, alias = "maxfail", alias = "max_fail")]
    max_failures: u32,
    /// Also measure coverage: lines, branches and gaps (coverage.py).
    #[serde(default)]
    coverage: bool,
}

#[derive(Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct ReadCoverageArgs {
    /// Opaque coverage.report from this session.
    report: String,
}

/// Read the original coverage.py JSON without exposing the worker's filesystem.
#[derive(Debug)]
pub struct ReadCoverageTool;

impl Tool for ReadCoverageTool {
    fn id(&self) -> &'static str {
        "read_coverage"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: ReadCoverageArgs = vis_extension::decode_args(given)?;
            crate::coverage::read(cx, &args.report).await
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<ReadCoverageArgs, std::collections::BTreeMap<String, Value>>(
            self.id(),
            "Read a coverage.py JSON report from this session's worker. It retains up to 16 reports, 32 MiB total.",
            json!({"label": "Read Python coverage", "presenter": "generic"}),
            "observation",
        )
    }
}

/// Run pytest under the project's interpreter or system Python 3.12 or newer.
#[derive(Debug)]
pub struct RunTestsTool;

impl Tool for RunTestsTool {
    fn id(&self) -> &'static str {
        "run_tests"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: TestArgs = vis_extension::decode_args(given)?;
            let workspace = workspace(cx).await?;
            let root = project::root(&args.cwd, &args.paths.0, &workspace);
            let options = pytest::Options {
                paths: &args.paths.0,
                root: &root,
                keyword: &args.keyword,
                max_failures: args.max_failures,
            };
            let result = pytest::run(cx, &options, args.coverage).await?;
            let hint = result.coverage.as_ref().map(|coverage| {
                if coverage.report.is_empty() {
                    "Coverage JSON exceeds the 32 MiB worker limit.".to_owned()
                } else {
                    format!(
                        "Read coverage with await py.read_coverage(report='{}')",
                        coverage.report
                    )
                }
            });
            let mut shown = vis_lang::present(vis_extension::encode_result(result)?);
            if let Some(hint) = hint {
                shown["text"] = json!(format!(
                    "{}\n{hint}",
                    shown["text"].as_str().unwrap_or_default(),
                ));
            }
            Ok(shown)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<TestArgs, TestResult>(
            "run_tests",
            TEST_DOC,
            json!({"label": "Run Python tests", "presenter": "tests"}),
            "verification",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct ReplStartArgs {
    /// Project directory the interpreter runs in.
    #[serde(default)]
    cwd: String,
    /// Install the newest versions the dependency files allow.
    #[serde(default)]
    upgrade: bool,
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
struct DirectoryArgs {
    /// Project directory the interpreter runs in.
    #[serde(default)]
    cwd: String,
}

/// Start a persistent interpreter for a directory, or keep the live one.
#[derive(Debug)]
pub struct ReplStartTool;

impl Tool for ReplStartTool {
    fn id(&self) -> &'static str {
        "repl_start"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: ReplStartArgs = vis_extension::decode_args(given)?;
            let result: ReplSession = repl::start(cx, &args.cwd, args.upgrade).await?;
            vis_extension::encode_result(result).map(vis_lang::present)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<ReplStartArgs, ReplSession>(
            "repl_start",
            START_DOC,
            json!({"label": "Start Python REPL", "presenter": "generic"}),
            "mutation",
        )
    }
}

/// Whether a directory has a live interpreter, and what launched it.
#[derive(Debug)]
pub struct ReplStatusTool;

impl Tool for ReplStatusTool {
    fn id(&self) -> &'static str {
        "repl_status"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: DirectoryArgs = vis_extension::decode_args(given)?;
            let result: ReplSession = repl::status(cx, &args.cwd).await?;
            vis_extension::encode_result(result).map(vis_lang::present)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<DirectoryArgs, ReplSession>(
            "repl_status",
            STATUS_DOC,
            json!({"label": "Check Python REPL", "presenter": "generic", "show_start": false}),
            "observation",
        )
    }
}

/// Stop a directory's interpreter. Safe when none is running.
#[derive(Debug)]
pub struct ReplStopTool;

impl Tool for ReplStopTool {
    fn id(&self) -> &'static str {
        "repl_stop"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: DirectoryArgs = vis_extension::decode_args(given)?;
            let result: ReplSession = repl::stop(cx, &args.cwd).await?;
            vis_extension::encode_result(result).map(vis_lang::present)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<DirectoryArgs, ReplSession>(
            "repl_stop",
            STOP_DOC,
            json!({"label": "Stop Python REPL", "presenter": "generic", "show_start": false}),
            "mutation",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct RefreshArgs {
    /// Project directory the interpreter runs in.
    #[serde(default)]
    cwd: String,
    /// One or more loaded module names in dependency order.
    modules: OneOrMany,
    /// Seconds to wait for the answer.
    #[serde(default)]
    timeout: Option<f64>,
}

/// Reload project modules without replacing the live interpreter.
#[derive(Debug)]
pub struct ReplRefreshTool;

impl Tool for ReplRefreshTool {
    fn id(&self) -> &'static str {
        "repl_refresh"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: RefreshArgs = vis_extension::decode_args(given)?;
            let timeout = seconds(args.timeout)?;
            let result = repl::refresh(cx, &args.cwd, &args.modules.0, timeout).await?;
            vis_extension::encode_result(result).map(vis_lang::present)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<RefreshArgs, ReplResult>(
            "repl_refresh",
            REFRESH_DOC,
            json!({"label": "Refresh Python REPL", "presenter": "repl"}),
            "mutation",
        )
    }
}

#[derive(Debug, Default, Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct EvalArgs {
    /// Python source to evaluate.
    #[serde(alias = "source")]
    code: String,
    /// Project directory the interpreter runs in.
    #[serde(default)]
    cwd: String,
    /// Seconds to wait for the answer.
    #[serde(default)]
    timeout: Option<f64>,
}

/// Evaluate code in the live interpreter, keeping globals between calls.
#[derive(Debug)]
pub struct ReplEvalTool;

impl Tool for ReplEvalTool {
    fn id(&self) -> &'static str {
        "repl_eval"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: EvalArgs = vis_extension::decode_args(given)?;
            let timeout = seconds(args.timeout)?;
            let result: ReplResult = repl::eval(cx, &args.cwd, &args.code, timeout).await?;
            vis_extension::encode_result(result).map(vis_lang::present)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<EvalArgs, ReplResult>(
            "repl_eval",
            EVAL_DOC,
            json!({"label": "Evaluate in Python REPL", "presenter": "repl"}),
            "mutation",
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn waits_take_seconds_named_timeout() {
        let eval: EvalArgs = serde_json::from_value(json!({"code": "1", "timeout": 0.5})).unwrap();
        assert_eq!(eval.timeout, Some(0.5));
        let refresh: RefreshArgs =
            serde_json::from_value(json!({"modules": "sample", "timeout": 2})).unwrap();
        assert_eq!(refresh.timeout, Some(2.0));
        assert_eq!(refresh.modules.0, ["sample"]);
        assert!(serde_json::from_value::<RefreshArgs>(json!({})).is_err());
        assert!(serde_json::from_value::<EvalArgs>(json!({"timeout_ms": 300})).is_err());
        assert!(
            serde_json::from_value::<RefreshArgs>(json!({"modules": "sample", "timeout_ms": 300}))
                .is_err()
        );
        assert_eq!(seconds(Some(0.25)).unwrap(), Duration::from_millis(250));
        assert_eq!(seconds(None).unwrap(), DEFAULT_EVAL_TIMEOUT);
        for bad in [0.0, -1.0, f64::NAN, f64::INFINITY, f64::MAX] {
            assert!(seconds(Some(bad)).is_err());
        }
    }

    #[test]
    fn explicit_test_scope_accepts_paths_keywords_and_coverage() {
        let args: TestArgs = vis_extension::decode_args(json!({
            "paths": "test_one.py", "keyword": "one", "coverage": true, "maxfail": 1,
        }))
        .unwrap();
        assert_eq!(args.paths.0, ["test_one.py"]);
        assert_eq!(args.keyword, "one");
        assert!(args.coverage);
        assert_eq!(args.max_failures, 1);
        assert!(vis_extension::decode_args::<TestArgs>(json!({"affected": true})).is_err());
    }

    #[test]
    fn a_path_may_come_as_one_name_a_list_or_an_alias() {
        let one: FormatArgs = serde_json::from_value(json!({"path": "a.py"})).unwrap();
        assert_eq!(one.paths.unwrap().0, ["a.py"]);
        let many: FormatArgs = serde_json::from_value(json!({"files": ["a.py", "pkg"]})).unwrap();
        assert_eq!(many.paths.unwrap().0, ["a.py", "pkg"]);
        let none: CheckArgs = serde_json::from_value(json!({})).unwrap();
        assert!(none.paths.0.is_empty());
        let tests: TestArgs = serde_json::from_value(json!({"k": "slow", "maxfail": 2})).unwrap();
        assert_eq!((tests.keyword.as_str(), tests.max_failures), ("slow", 2));
        assert!(vis_extension::decode_args::<CheckArgs>(json!({"fix": true})).is_err());
        let dry: FormatArgs = serde_json::from_value(json!({"dry": true})).unwrap();
        assert!(dry.dry);
        let evaluated: EvalArgs = serde_json::from_value(json!({"source": "x"})).unwrap();
        assert_eq!(evaluated.code, "x");
    }

    #[test]
    fn format_requires_an_explicit_safe_target_and_defaults_to_writing() {
        let parse = |value| {
            let args: FormatArgs = vis_extension::decode_args(value)?;
            args.target()
        };
        assert!(matches!(
            parse(json!({"paths": "a.py"})).unwrap(),
            FormatTarget::Files { dry: false, .. }
        ));
        assert!(matches!(
            parse(json!({"paths": ["a.py"], "dry": true})).unwrap(),
            FormatTarget::Files { dry: true, .. }
        ));
        for options in [json!({"source": ""}), json!({"source": "", "dry": true})] {
            assert!(matches!(parse(options).unwrap(), FormatTarget::Source(s) if s.is_empty()));
        }
        for options in [
            json!({}),
            json!({"paths": []}),
            json!({"paths": ""}),
            json!({"paths": ["a.py", " "]}),
            json!({"cwd": "pkg"}),
            json!({"source": "", "paths": "a.py"}),
            json!({"source": "x=1", "paths": []}),
            json!({"paths": "a.py", "is_written": false}),
            json!({"paths": "a.py", "write": false}),
            json!({"paths": "a.py", "written": false}),
        ] {
            assert!(parse(options.clone()).is_err(), "accepted {options}");
        }
    }

    #[test]
    fn a_git_root_alone_does_not_widen_an_explicit_cwd() {
        let dir = std::env::temp_dir().join(format!("vis-py-cwd-{}", std::process::id()));
        std::fs::create_dir_all(dir.join(".git")).unwrap();
        std::fs::create_dir_all(dir.join("app/test")).unwrap();
        let root = project::root("app", &["test/test_sample.py".into()], &dir);
        let app = dir.join("app").canonicalize().unwrap();
        std::fs::remove_dir_all(dir).unwrap();
        assert_eq!(root, app);
    }

    #[test]
    fn the_project_of_a_call_is_the_nearest_marker_above_it() {
        let dir = std::env::temp_dir().join(format!("vis-py-root-{}", std::process::id()));
        let nested = dir.join("app/src");
        std::fs::create_dir_all(&nested).unwrap();
        std::fs::write(dir.join("app/pyproject.toml"), "").unwrap();
        let app = dir.join("app").canonicalize().unwrap();
        let shown = nested.display().to_string();
        assert_eq!(project::root("", std::slice::from_ref(&shown), &dir), app);
        assert_eq!(project::root(&shown, &[], &dir), app);
        std::fs::remove_dir_all(&dir).ok();
    }
}
