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
use vis_lang::{
    FormatResult, LintResult, OneOrMany, ReplResult, ReplSession, TestResult, project_root,
};

use crate::{errors, project, pytest, repl, ruff};

/// Method descriptions included in the manifest.
const FORMAT_DOC: &str = "Format Python with Ruff from the project or PATH.\n\nPass explicit paths to write files, or use dry=true to preview changes. Pass source instead of paths to format text in memory, even when it is empty.";
const CHECK_DOC: &str = "Check Python with Ruff and an installed project type checker.\n\nFindings keep ruff's own rule codes. Syntax errors and undefined names are reported as errors, and every other rule as a warning. With source, that text is linted under the project's settings, and its findings are reported against `<stdin>`. Source is not type-checked; use paths to check types. This tool does not write fixes.";
const TEST_DOC: &str = "Run pytest under the project's interpreter or system Python 3.12 or newer.\n\nCounts and failures come from the JUnit report pytest writes. With coverage, pytest runs under the project's coverage.py with branches. The result's coverage gives each file's covered lines and branches, and its gaps: the lines and branches that never ran. Read the original JSON with py.read_coverage(report=result['coverage']['report']). Empty discovery, nonzero exit and detected changes during the run do not pass. With affected=true, follow local Python imports back to tests. The summary reports full project discovery when dependencies are uncertain.";
const AFFECTED_DOC: &str = "Report the gateway's snapshot of changes against HEAD, including untracked files, deletions and both sides of renames. Paths are relative to the session root. An incomplete snapshot must not be used to narrow work.";
const REFRESH_DOC: &str = "Reload Python source modules in the live interpreter without restarting it. With no modules, find a single loaded module changed since the first eval or last successful refresh. Pass modules in dependency order to reload several explicitly. Existing imports made with `from ... import ...` and existing instances can still point to old code. Refresh never discards REPL globals or restarts the interpreter.";
const START_DOC: &str = "Start a persistent interpreter for this directory, or keep the live one.\n\nIts globals live between calls. A live REPL is never replaced, because its globals are the work.\n\nWith sync_dependencies enabled, uv or Poetry installs dependencies when project files change. An upgrade installs the newest versions those files allow: a pinned version stays. A live REPL refuses upgrade; stop it first.";
const STATUS_DOC: &str = "Whether this directory has a live interpreter, and what launched it.";
const STOP_DOC: &str = "Stop this directory's interpreter and discard its globals. Confirm before using this to restart a live REPL. Safe when none is running.";
const EVAL_DOC: &str = "Evaluate code in the live interpreter, keeping globals between calls.\n\nThe value of a trailing expression comes back as its repr. The result also carries anything the code printed. Output includes loaded modules whose paths changed before evaluation. Start the REPL first.";

/// How long an eval waits for its answer by default.
pub const DEFAULT_EVAL_TIMEOUT: Duration = Duration::from_secs(30);

/// The longest `watch_changes` waits, in seconds.
const MAX_WATCH_SECONDS: f64 = 30.0;

/// A positive, finite wait in seconds, or the default.
///
/// # Errors
/// The value is not a positive finite number of seconds, or exceeds `max`.
fn seconds(given: Option<f64>, default: Duration, max: Option<f64>) -> Result<Duration, Error> {
    let Some(value) = given else {
        return Ok(default);
    };
    if !value.is_finite() || value <= 0.0 || max.is_some_and(|max| value > max) {
        let bound = max.map_or(String::new(), |max| format!(" up to {max}"));
        return Err(errors::arguments(format!(
            "timeout must be a positive number of seconds{bound}"
        )));
    }
    Ok(Duration::from_secs_f64(value))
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

/// The project of one call: `cwd` when given, else the first path.
fn root_of(workspace: &Path, cwd: &str, paths: &[String]) -> PathBuf {
    let start = if cwd.trim().is_empty() {
        paths.first().map_or(".", String::as_str)
    } else {
        cwd
    };
    project_root(&project::absolute(start, workspace), &project::MARKERS)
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
                    let root = root_of(&workspace, &cwd, &[]);
                    ruff::format_source(cx, &source, &root, "").await?
                }
                FormatTarget::Files { paths, dry } => {
                    let root = root_of(&workspace, &cwd, &paths);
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
            let root = root_of(&workspace, &args.cwd, &paths);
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
    /// Consider the gateway snapshot; use full discovery when Python dependencies are uncertain.
    #[serde(default)]
    affected: bool,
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

/// The wire shape from the gateway, with a schema for tool discovery.
#[derive(schemars::JsonSchema, serde::Serialize)]
struct AffectedResult {
    revision: String,
    sequence: u64,
    paths: Vec<String>,
    complete: bool,
}

/// Report the gateway change snapshot.
#[derive(Debug)]
pub struct AffectedTool;

impl Tool for AffectedTool {
    fn id(&self) -> &'static str {
        "affected"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            vis_extension::decode_args::<AffectedArgs>(given)?;
            let snapshot = vis_lang::affected(cx).await?;
            vis_extension::encode_result(snapshot)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<AffectedArgs, AffectedResult>(
            "affected",
            AFFECTED_DOC,
            json!({"label": "Find changed files", "presenter": "generic"}),
            "observation",
        )
    }
}

#[expect(
    clippy::empty_structs_with_brackets,
    reason = "The wire carries an empty argument object, not null."
)]
#[derive(Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct AffectedArgs {}

#[derive(Deserialize, ExtensionArgs)]
#[serde(deny_unknown_fields)]
struct WatchArgs {
    /// Revision from a previous snapshot.
    revision: String,
    /// Seconds to wait, up to 30.
    timeout: f64,
}

/// Wait for a checkout change, without sharing REPL state.
#[derive(Debug)]
pub struct WatchTool;

impl Tool for WatchTool {
    fn id(&self) -> &'static str {
        "watch_changes"
    }

    fn namespace(&self) -> Option<&'static str> {
        Some("py")
    }

    fn call<'a>(&'a self, cx: &'a CallContext, given: Value) -> HandlerFuture<'a> {
        Box::pin(async move {
            let args: WatchArgs = vis_extension::decode_args(given)?;
            let timeout = seconds(Some(args.timeout), Duration::ZERO, Some(MAX_WATCH_SECONDS))?;
            let snapshot = vis_lang::wait_for_changes(cx, &args.revision, timeout).await?;
            vis_extension::encode_result(snapshot)
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        row::<WatchArgs, AffectedResult>(
            self.id(),
            "Wait for changed paths since a revision. On timeout the revision is unchanged. An incomplete history cannot narrow work.",
            json!({"label": "Wait for changed files", "presenter": "generic"}),
            "observation",
        )
    }
}

fn affected_test_scope(args: &TestArgs) -> Result<(), Error> {
    if args.affected && (!args.paths.0.is_empty() || !args.keyword.is_empty()) {
        return Err(errors::arguments(
            "affected=true uses project discovery; omit paths and keyword",
        ));
    }
    Ok(())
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
            affected_test_scope(&args)?;
            let before = vis_lang::affected(cx).await.ok().filter(|s| s.complete);
            let workspace = workspace(cx).await?;
            let mut paths = args.paths.0;
            let root = root_of(&workspace, &args.cwd, &paths);
            let mut notes = Vec::new();
            let selection;
            if args.affected {
                selection = match before.as_ref().filter(|_| root == workspace) {
                    Some(snapshot) => match crate::selection::tests(cx, &root, &snapshot.paths).await {
                        Ok(tests) => {
                            paths = tests;
                            format!("Affected selection: {}", paths.join(", "))
                        }
                        Err(reason) => format!("Affected selection: full project discovery ({reason})."),
                    },
                    None => "Affected selection: full project discovery (incomplete or different project snapshot).".to_owned(),
                };
                notes.push(selection.as_str());
            }
            let options = pytest::Options {
                paths: &paths,
                root: &root,
                keyword: &args.keyword,
                max_failures: args.max_failures,
            };
            let mut result = pytest::run(cx, &options, args.coverage).await?;
            if let Some(before) = before.filter(|_| root.starts_with(&workspace)) {
                match vis_lang::affected_since(cx, &before.revision).await {
                    Ok(after)
                        if after.complete
                            && after.paths.is_empty()
                            && after.revision == before.revision => {}
                    Ok(after) if after.complete => {
                        result.is_passed = false;
                        notes.push("Stale result: files changed during the test run.");
                    }
                    Ok(_) => {
                        result.is_passed = false;
                        notes.push("Cannot verify the test result: change history was lost during the run.");
                    }
                    Err(_) => {
                        result.is_passed = false;
                        notes.push(
                            "Cannot verify the test result: gateway change history is unavailable.",
                        );
                    }
                }
            } else {
                notes.push("Unverified: no complete gateway snapshot covers this project.");
                if args.affected {
                    result.is_passed = false;
                }
            }
            let hint;
            if let Some(coverage) = &result.coverage {
                hint = if coverage.report.is_empty() {
                    "Coverage JSON exceeds the 32 MiB worker limit.".to_owned()
                } else {
                    format!(
                        "Coverage JSON: await py.read_coverage(report='{}')",
                        coverage.report
                    )
                };
                notes.push(&hint);
            }
            if !result.is_passed && result.failed == 0 {
                notes.push("Test run did not pass.");
            }
            let mut shown = vis_lang::present(vis_extension::encode_result(result)?);
            if !notes.is_empty() {
                shown["text"] = json!(format!(
                    "{}\n{}",
                    shown["text"].as_str().unwrap_or_default(),
                    notes.join("\n")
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
    /// Loaded module names in dependency order. Empty uses the gateway snapshot.
    #[serde(default)]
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
            let timeout = seconds(args.timeout, DEFAULT_EVAL_TIMEOUT, None)?;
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
    #[serde(default, alias = "source")]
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
            let timeout = seconds(args.timeout, DEFAULT_EVAL_TIMEOUT, None)?;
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
        let refresh: RefreshArgs = serde_json::from_value(json!({"timeout": 2})).unwrap();
        assert_eq!(refresh.timeout, Some(2.0));
        let watch: WatchArgs =
            serde_json::from_value(json!({"revision": "r", "timeout": 1.5})).unwrap();
        assert_eq!((watch.revision.as_str(), watch.timeout), ("r", 1.5));
        assert!(serde_json::from_value::<EvalArgs>(json!({"timeout_ms": 300})).is_err());
        assert!(serde_json::from_value::<RefreshArgs>(json!({"timeout_ms": 300})).is_err());
        assert!(
            serde_json::from_value::<WatchArgs>(json!({"since": "r", "wait_ms": 500})).is_err()
        );
        assert_eq!(
            seconds(Some(0.25), DEFAULT_EVAL_TIMEOUT, None).unwrap(),
            Duration::from_millis(250)
        );
        assert_eq!(
            seconds(None, DEFAULT_EVAL_TIMEOUT, None).unwrap(),
            DEFAULT_EVAL_TIMEOUT
        );
        for bad in [0.0, -1.0, f64::NAN, f64::INFINITY] {
            assert!(seconds(Some(bad), DEFAULT_EVAL_TIMEOUT, None).is_err());
        }
        assert!(seconds(Some(31.0), Duration::ZERO, Some(MAX_WATCH_SECONDS)).is_err());
    }

    #[test]
    fn affected_tests_cannot_be_narrowed_by_path_or_keyword() {
        for (options, allowed) in [
            (json!({"affected": true}), true),
            (
                json!({"affected": true, "coverage": true, "maxfail": 1}),
                true,
            ),
            (json!({"affected": true, "paths": "test_one.py"}), false),
            (json!({"affected": true, "k": "one"}), false),
            (json!({"paths": "test_one.py", "k": "one"}), true),
        ] {
            let args = vis_extension::decode_args(options).unwrap();
            assert_eq!(affected_test_scope(&args).is_ok(), allowed);
        }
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
    fn the_project_of_a_call_is_the_nearest_marker_above_it() {
        let dir = std::env::temp_dir().join(format!("vis-py-root-{}", std::process::id()));
        let nested = dir.join("app/src");
        std::fs::create_dir_all(&nested).unwrap();
        std::fs::write(dir.join("app/pyproject.toml"), "").unwrap();
        let app = dir.join("app").canonicalize().unwrap();
        let shown = nested.display().to_string();
        assert_eq!(root_of(&dir, "", std::slice::from_ref(&shown)), app);
        assert_eq!(root_of(&dir, &shown, &[]), app);
        std::fs::remove_dir_all(&dir).ok();
    }
}
