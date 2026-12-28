//! The Python tools this extension exports.
//!
//! Each tool is one method of the `py` group. The manifest derives its
//! parameters from the argument struct and its result from the contract type,
//! so the declaration cannot drift from what the tool reads.

use std::path::{Path, PathBuf};
use std::time::Duration;

use serde::Deserialize;
use serde_json::Value;
use vis_extension::{CallContext, Error, ExtensionArgs, HandlerFuture, Tool};
use vis_lang::{
    Declaration, FormatResult, LintResult, OneOrMany, Prepared, Presenter, ReplResult, ReplSession,
    Signal, TestResult, tool_row,
};

use crate::{environment, errors, project, pytest, repl, ruff, typecheck};

/// Method descriptions included in the manifest.
const FORMAT_DOC: &str = "Does ruff format on the files in paths. dry=True alone is ruff format --check of the project.\n\nRuff comes from the project or PATH. Pass explicit paths to write files, or use dry=true to preview changes. Pass source instead of paths to format text in memory, even when it is empty.";
const CHECK_DOC: &str = "Does ruff check and the pyright, mypy or ty of the project in one call.\n\nBoth run at the same time. The type checker comes from the environment of the project, which is prepared first. Without one only Ruff runs, and the text starts with \"Types NOT checked\".\n\nFindings keep ruff's own rule codes. Syntax errors and undefined names are reported as errors, and every other rule as a warning. With source, that text is linted under the project's settings, and its findings are reported against `<stdin>`. Source is not type-checked; use paths to check types. This tool does not write fixes.";
const TEST_DOC: &str = "Does pytest with the Python of the project.\n\nWhen the dependency files changed, it installs them first and says so. Paths can be relative to cwd, to the project or to the workspace. Without a project Python it uses the system Python 3.12 or newer. Counts and failures come from the JUnit report pytest writes. With coverage, pytest runs under the project's coverage.py with branches. The result's coverage gives each file's covered lines and branches, and its gaps: the lines and branches that never ran. Read the original JSON with py.read_coverage(report=result['coverage']['report']). Empty discovery and nonzero exit do not pass.";
const REFRESH_DOC: &str = "Reload Python source modules in the live interpreter without restarting it. Pass one or more loaded module names in dependency order. Existing imports made with `from ... import ...` and existing instances can still point to old code. Refresh never discards REPL globals or restarts the interpreter.";
const START_DOC: &str = "Start a persistent interpreter for this directory, or keep the live one.\n\nIts globals live between calls. A live REPL is never replaced, because its globals are the work.\n\nWhen the dependency files changed, the tool of the project installs them first: uv, Poetry, Pipenv or pip. The setting sync_dependencies turns that off. An upgrade installs the newest versions those files allow: a pinned version stays. A live REPL refuses upgrade; stop it first.";
const STATUS_DOC: &str = "Whether this directory has a live interpreter, and what launched it.";
const STOP_DOC: &str = "Stop this directory's interpreter and discard its globals. Confirm before using this to restart a live REPL. Safe when none is running.";
const EVAL_DOC: &str = "Evaluate code in the live interpreter, keeping globals between calls.\n\nThe value of a trailing expression comes back as its repr. The result also carries anything the code printed. The first eval in a recognized Python project starts the REPL as py.repl_start() does. Elsewhere or after a stop, call py.repl_start() first.";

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
            // A write names its files: other people edit in the project too.
            (None, None) if self.dry => Ok(FormatTarget::Files {
                paths: vec![".".into()],
                dry: true,
            }),
            (None, _) => Err(errors::arguments(
                "give the files to write in paths, or a text in source; dry=True alone checks the project",
            )),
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
            vis_extension::encode_result(vis_lang::present(result))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<FormatArgs, FormatResult>(
            "format",
            FORMAT_DOC,
            Declaration::named("Format Python code", Presenter::Format).quiet(),
            Signal::Mutation,
        )
    }
}

/// Name the Python that ran at the end of the summary line.
fn name_python(text: &mut String, label: &str) {
    let at = text.find('\n').unwrap_or(text.len());
    text.insert_str(at, &format!(" · {label}"));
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
            let project::Located { root, paths } = project::locate(&args.cwd, &paths, &workspace);
            if let Some(source) = args.source {
                let lint = ruff::check_source(cx, &source, &root, "").await?;
                return vis_extension::encode_result(typecheck::of_source(lint));
            }
            let paths = if paths.is_empty() {
                vec![".".to_owned()]
            } else {
                paths
            };
            let files = python_files(&root, &paths)?;
            // Ruff needs no environment, so a failed install must not hide its findings.
            let ready = match environment::prepare(cx, &root).await {
                Ok(ready) => ready,
                Err(Error::Handler(fault)) => environment::Ready {
                    prepared: Prepared::Stale(fault.message),
                    python: environment::own_python(&root),
                },
                Err(error) => return Err(error),
            };
            let python = ready.python.as_ref().map(|chosen| &*chosen.python);
            let (lint, types) = vis_lang::join(
                ruff::check_files(cx, &files, &root),
                typecheck::run(cx, &root, python, &files),
            )
            .await;
            let types = types?;
            // Ruff alone runs no Python.
            let ran = ready.python.as_ref().filter(|_| types.is_ok());
            let mut shown = typecheck::combine(lint?, types);
            if let Some(python) = ran {
                name_python(&mut shown.text, &python.label);
            }
            vis_extension::encode_result(shown.noted(&ready.prepared))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<CheckArgs, LintResult>(
            "check",
            CHECK_DOC,
            Declaration::named("Check Python code", Presenter::Lint),
            Signal::Verification,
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
    /// Seconds before the run is stopped.
    #[serde(default = "default_test_timeout")]
    timeout: f64,
}

fn default_test_timeout() -> f64 {
    pytest::RUN_TIMEOUT.as_secs_f64()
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
        tool_row::<ReadCoverageArgs, std::collections::BTreeMap<String, Value>>(
            self.id(),
            "Read a coverage.py JSON report from this session's worker. It retains up to 16 reports, 32 MiB total.",
            Declaration::named("Read Python coverage", Presenter::Generic),
            Signal::Observation,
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
            let project::Located { root, paths } =
                project::locate(&args.cwd, &args.paths.0, &workspace);
            let timeout = seconds(Some(args.timeout))?;
            let ready = environment::prepare(cx, &root).await?;
            let python = ready.interpreter(cx, &root).await?;
            let options = pytest::Options {
                python: &python.argv(),
                paths: &paths,
                root: &root,
                keyword: &args.keyword,
                max_failures: args.max_failures,
                timeout,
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
            let mut shown = vis_lang::present(result);
            name_python(&mut shown.text, &python.label);
            if let Some(hint) = hint {
                shown.text.push('\n');
                shown.text.push_str(&hint);
            }
            vis_extension::encode_result(shown.noted(&ready.prepared))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<TestArgs, TestResult>(
            "run_tests",
            TEST_DOC,
            Declaration::named("Run Python tests", Presenter::Tests),
            Signal::Verification,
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
            let started = repl::start(cx, &args.cwd, args.upgrade).await?;
            let mut shown = vis_lang::present(started.result);
            if let Some(python) = &started.python {
                name_python(&mut shown.text, python);
            }
            vis_extension::encode_result(shown.noted(&started.prepared))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<ReplStartArgs, ReplSession>(
            "repl_start",
            START_DOC,
            Declaration::named("Start Python REPL", Presenter::Generic),
            Signal::Mutation,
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
            vis_extension::encode_result(vis_lang::present(result))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<DirectoryArgs, ReplSession>(
            "repl_status",
            STATUS_DOC,
            Declaration::named("Check Python REPL", Presenter::Generic).quiet(),
            Signal::Observation,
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
            vis_extension::encode_result(vis_lang::present(result))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<DirectoryArgs, ReplSession>(
            "repl_stop",
            STOP_DOC,
            Declaration::named("Stop Python REPL", Presenter::Generic).quiet(),
            Signal::Mutation,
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
    #[schemars(extend("default" = DEFAULT_EVAL_TIMEOUT.as_secs()))]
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
            vis_extension::encode_result(vis_lang::present(result))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<RefreshArgs, ReplResult>(
            "repl_refresh",
            REFRESH_DOC,
            Declaration::named("Refresh Python REPL", Presenter::Repl),
            Signal::Mutation,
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
    #[schemars(extend("default" = DEFAULT_EVAL_TIMEOUT.as_secs()))]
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
            let done = repl::eval(cx, &args.cwd, &args.code, timeout).await?;
            let mut shown = vis_lang::present(done.result);
            if let Some(python) = &done.python {
                // The last line is the summary: the output of the code is above it.
                shown.text.push_str(&format!(" · {python}"));
            }
            vis_extension::encode_result(shown.noted(&done.prepared))
        })
    }

    fn declaration(&self) -> vis_extension::Result<Value> {
        tool_row::<EvalArgs, ReplResult>(
            "repl_eval",
            EVAL_DOC,
            Declaration::named("Evaluate in Python REPL", Presenter::Repl),
            Signal::Mutation,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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
    fn a_dry_format_without_paths_checks_the_project() {
        let target = |given| {
            serde_json::from_value::<FormatArgs>(given)
                .unwrap()
                .target()
        };
        assert!(target(json!({})).is_err());
        let FormatTarget::Files { paths, dry } = target(json!({"dry": true})).unwrap() else {
            panic!("expected files")
        };
        assert_eq!((paths, dry), (vec![".".to_owned()], true));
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
}
