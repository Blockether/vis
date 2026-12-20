//! The Clojure tools this extension exports.
//!
//! Every tool reads plain arguments, asks [`request`] what the Clojure library
//! should hear, and answers a contract result. The library does the work one
//! JSON request away, in the session jail. The JVM checks delimiters before
//! `repl_eval` reads the code, so code with unbalanced delimiters is repaired
//! first when its indentation shows the missing closers, and is not evaluated
//! when no repair is safe.

use std::{
    path::{Path, PathBuf},
    time::{Duration, Instant},
};

use serde::Serialize;
use serde_json::{Value, json};
use vis_extension::{CallContext, Error, Result};
use vis_lang::project_root;

use crate::{
    bridge, map,
    request::{self, Ask, Plan},
};

/// Files that name a Clojure project. A Git root is a fallback for explicit tools.
pub(crate) const MARKERS: [&str; 6] = [
    "deps.edn",
    "project.clj",
    "shadow-cljs.edn",
    "bb.edn",
    "build.boot",
    ".git",
];
/// Seconds an evaluation waits for the JVM reader to check its delimiters.
const CHECK_TIMEOUT_S: u64 = 60;

/// Run one declared tool. Its arguments are already normalized.
pub async fn call(cx: &CallContext, id: &str, args: Value) -> Result<Value> {
    match id {
        "format" => format(cx, &args).await,
        "check" => check(cx, &args).await,
        "run_tests" => run_tests(cx, &args).await,
        "affected" => {
            let mut changes = vis_lang::affected(cx).await?;
            if let Some(cwd) = request::text(&args, "cwd").filter(|s| !s.is_empty()) {
                let root = root_of(cx, cwd, &[]).await?;
                project_changes(cx, &root, &mut changes).await?;
            }
            encode(changes)
        }
        "watch_changes" => {
            let since = request::text(&args, "since").ok_or(Error::BadArguments)?;
            let seconds = args.get("timeout").and_then(Value::as_f64).unwrap_or(30.0);
            let wait = std::time::Duration::try_from_secs_f64(seconds.min(30.0))
                .map_err(|_| Error::BadArguments)?;
            encode(vis_lang::wait_for_changes(cx, since, wait).await?)
        }
        "repl_refresh" => repl_refresh(cx, &args).await,
        "repl_start" => repl_start(cx, &args).await,
        "repl_status" | "repl_stop" | "repl_connect" => repl_op(cx, id, &args).await,
        "repl_eval" => repl_eval(cx, &args).await,
        other => Err(Error::fault(
            "unknown-tool",
            format!("The worker declares no tool named {other}."),
            None,
        )),
    }
}

/// Keep session-relative paths (including deletions) under the selected project.
fn scope_paths(paths: &mut Vec<String>, base: &Path, root: &Path) {
    paths.retain(|path| base.join(path).starts_with(root));
}

pub(crate) async fn project_changes(
    cx: &CallContext,
    root: &Path,
    changes: &mut vis_lang::Affected,
) -> Result<PathBuf> {
    let base = cx.session_root().await?.ok_or_else(|| {
        Error::fault(
            "clojure-root",
            "The session has no root for changed paths.",
            None,
        )
    })?;
    if !root.starts_with(&base) && !base.starts_with(root) {
        return Err(Error::fault(
            "clojure-root",
            "The project is outside the session root.",
            None,
        ));
    }
    scope_paths(&mut changes.paths, &base, root);
    Ok(base)
}

pub(crate) fn change_note(complete: bool, paths: &[String]) -> String {
    if !complete {
        return "[Clojure REPL: incomplete change history; loaded code may be stale.]\n".into();
    }
    if paths.is_empty() {
        return String::new();
    }
    let shown = &paths[..paths.len().min(8)];
    format!(
        "[Clojure REPL: {} path(s) changed since start or automatic refresh; loaded code may be stale: {shown:?}]\n",
        paths.len()
    )
}

/// Format a source string, or the files a caller named.
async fn format(cx: &CallContext, args: &Value) -> Result<Value> {
    let (root, ask) = format_ask(&workspace(cx).await?, args)?;
    let answer = send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?;
    match ask.arg.get("code").and_then(Value::as_str) {
        Some(source) => encode(map::format_source(source, &answer)),
        None => {
            let files = answer
                .get("files")
                .and_then(Value::as_array)
                .cloned()
                .unwrap_or_default();
            encode(map::format_files(&files))
        }
    }
}

/// Check source with clj-kondo and the compiler.
async fn check(cx: &CallContext, args: &Value) -> Result<Value> {
    let (root, ask) = rooted_ask(cx, "check", args).await?;
    let answer = send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?;
    encode(map::lint(&answer))
}

/// Run the project's own tests, with coverage when asked for.
async fn run_tests(cx: &CallContext, args: &Value) -> Result<Value> {
    let (root, mut ask) = rooted_ask(cx, "run_tests", args).await?;
    let affected = request::flag(args, "affected");
    let before = vis_lang::affected(cx).await?;
    if affected
        && before.complete
        && let Some(base) = cx.session_root().await?
    {
        request::changed_tests(&mut ask, &base, &before.paths);
    }
    let started = Instant::now();
    let answer = send(
        cx,
        &root,
        &ask,
        Duration::from_secs_f64(request::timeout_s(args)),
    )
    .await?;
    let elapsed_ms = u64::try_from(started.elapsed().as_millis()).unwrap_or(u64::MAX);
    let mut mapped = map::test_result(&answer, elapsed_ms, &root.to_string_lossy())
        .map_err(|said| Error::fault("clojure-error", said, None))?;
    let scope = if let Some(names) = answer["isolated"].as_array() {
        Some(format!(
            "Selected isolated test namespaces: {}.",
            json!(names)
        ))
    } else if affected {
        let reason = if before.complete {
            "namespace dependencies (including test helpers) may be loaded dynamically"
        } else {
            "the change list was incomplete"
        };
        Some(format!("Ran the full selected suite: {reason}."))
    } else {
        None
    };
    let stable = vis_lang::affected_since(cx, &before.revision)
        .await
        .is_ok_and(|after| {
            verified(
                before.complete,
                &before.revision,
                after.complete,
                &after.revision,
            ) && after.paths.is_empty()
        });
    if !stable {
        mapped.is_passed = false;
        mapped.output = format!(
            "Test inputs changed or could not be verified. Rerun on a stable checkout.\n{}",
            mapped.output
        );
    }
    // The shared serializer omits runner logs for clean runs. Scope is not a log.
    let mut report = encode(mapped)?;
    if let Some(scope) = scope {
        let log = report["output"].as_str().unwrap_or_default();
        report["output"] = json!(format!("{scope}\n{log}").trim_end());
    }
    Ok(report)
}

pub(crate) fn verified(complete: bool, revision: &str, still_complete: bool, after: &str) -> bool {
    complete && still_complete && !revision.is_empty() && revision == after
}

/// Refresh the existing nREPL, never booting or replacing its server.
async fn repl_refresh(cx: &CallContext, args: &Value) -> Result<Value> {
    let root = eval_root(cx, request::text(args, "cwd").unwrap_or_default()).await?;
    if !has_repl(cx, &root).await {
        return Err(Error::fault(
            "clojure-repl",
            "No live nREPL to refresh.",
            None,
        ));
    }
    let ask = request::ask("repl_refresh", args, &Plan::default())?;
    send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await
}

/// Start a project nREPL, or keep the live one.
async fn repl_start(cx: &CallContext, args: &Value) -> Result<Value> {
    let (root, ask) = rooted_ask(cx, "repl_start", args).await?;
    let answer = send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?;
    if matches!(
        answer.get("result").and_then(Value::as_str),
        Some("failed" | "no-launcher")
    ) {
        return Err(Error::fault(
            "clojure-repl",
            map::start_failure(&answer),
            None,
        ));
    }
    encode(map::session(&answer, &root.to_string_lossy()))
}

/// Ask the project's kept JVM about its REPL, or attach it to another.
async fn repl_op(cx: &CallContext, id: &str, args: &Value) -> Result<Value> {
    let (root, ask) = rooted_ask(cx, id, args).await?;
    let answer = if id == "repl_status" {
        bridge::repl_status(cx, &root).await?
    } else {
        send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?
    };
    encode(map::session(&answer, &root.to_string_lossy()))
}

/// The request of a project-wide tool, and the project it belongs to.
async fn rooted_ask(cx: &CallContext, id: &str, args: &Value) -> Result<(PathBuf, Ask)> {
    let paths = request::list(args, "paths");
    let cwd = request::text(args, "cwd").unwrap_or_default();
    let root = root_of(cx, cwd, &paths).await?;
    let mut ask = request::ask(id, args, &Plan::default())?;
    if id == "run_tests" && cwd.is_empty() && !paths.is_empty() {
        rebase_paths(&mut ask, &workspace(cx).await?, &root);
    }
    Ok((root, ask))
}

/// The runner resolves paths under the inferred project, not the original workspace.
fn rebase_paths(ask: &mut Ask, workspace: &Path, root: &Path) {
    if workspace == root {
        return;
    }
    let Some(paths) = ask.arg["paths"].as_array_mut() else {
        return;
    };
    for path in paths {
        if let Some(text) = path.as_str()
            && !Path::new(text).is_absolute()
            && let Ok(relative) = workspace.join(text).strip_prefix(root)
        {
            *path = json!(if relative.as_os_str().is_empty() {
                Path::new(".")
            } else {
                relative
            });
        }
    }
}

/// One request to the kept JVM of `root`.
async fn send(cx: &CallContext, root: &Path, ask: &Ask, timeout: Duration) -> Result<Value> {
    bridge::call(cx, root, ask.verb, ask.arg.clone(), ask.op, timeout).await
}

/// The project a tool works in, and the request it sends there.
fn format_ask(workspace: &Path, args: &Value) -> Result<(PathBuf, Ask)> {
    let paths = request::format_paths(args)?;
    let cwd = request::text(args, "cwd").unwrap_or_default();
    let base = at(workspace, if cwd.is_empty() { "." } else { cwd });
    let named: Vec<PathBuf> = paths.iter().map(|path| at(&base, path)).collect();
    for path in &named {
        if !path
            .metadata()
            .is_ok_and(|meta| meta.is_file() || meta.is_dir())
        {
            return Err(Error::fault(
                "invalid-arguments",
                format!(
                    "format target is not an existing file or directory: {}",
                    path.display()
                ),
                None,
            ));
        }
    }
    let start = if cwd.is_empty() && !named.is_empty() {
        named[0].clone()
    } else {
        base.clone()
    };
    let root = project_root(&start, &MARKERS);
    let targets: Vec<String> = named.iter().map(|path| relative(&root, path)).collect();
    let plan = Plan {
        targets: &targets,
        code: "",
    };
    Ok((root, request::ask("format", args, &plan)?))
}

/// Evaluate code in the project's live REPL, keeping its state between calls.
async fn repl_eval(cx: &CallContext, args: &Value) -> Result<Value> {
    let given = request::text(args, "code").unwrap_or_default().to_owned();
    let root = eval_root(cx, request::text(args, "cwd").unwrap_or_default()).await?;
    let checked = bridge::call(
        cx,
        &root,
        "repl-check",
        json!({"code": given}),
        "",
        Duration::from_secs(CHECK_TIMEOUT_S),
    )
    .await?;
    if let Some(problem) = checked.get("problem").filter(|problem| !problem.is_null()) {
        let why = problem
            .get("why")
            .and_then(Value::as_str)
            .unwrap_or("no delimiter repair was found");
        let session = status_session(cx, &root).await?;
        return encode(map::refused(&given, problem, why, &session));
    }
    let code = checked
        .get("code")
        .and_then(Value::as_str)
        .unwrap_or(&given)
        .to_owned();
    let repairs: Vec<String> = checked
        .get("repairs")
        .and_then(Value::as_array)
        .map(|rows| {
            rows.iter()
                .filter_map(Value::as_str)
                .map(str::to_owned)
                .collect()
        })
        .unwrap_or_default();
    let plan = Plan {
        targets: &[],
        code: &code,
    };
    let ask = request::ask("repl_eval", args, &plan)?;
    let result = bridge::call(
        cx,
        &root,
        ask.verb,
        ask.arg,
        ask.op,
        bridge::DEFAULT_TIMEOUT.max(Duration::from_secs_f64(eval_seconds(args) + 30.0)),
    )
    .await?;
    encode(map::repl_result(
        &result,
        &root.to_string_lossy(),
        &code,
        eval_ms(args),
        repairs,
    ))
}

/// Milliseconds an evaluation waits for its own answer.
fn eval_ms(args: &Value) -> u64 {
    args.get("timeout_ms")
        .and_then(Value::as_u64)
        .unwrap_or(30_000)
}

/// Seconds an evaluation may take, including the reader and the JVM.
fn eval_seconds(args: &Value) -> f64 {
    (eval_ms(args) as f64 / 1000.0 + 30.0).max(60.0)
}

/// The project an evaluation runs in.
///
/// A REPL lives in the JVM of its own project. A call without `cwd` uses the
/// workspace project; when that project has no REPL and exactly one other has
/// one, the evaluation runs there.
async fn eval_root(cx: &CallContext, cwd: &str) -> Result<PathBuf> {
    let root = root_of(cx, cwd, &[]).await?;
    if !cwd.is_empty() || has_repl(cx, &root).await {
        return Ok(root);
    }
    let mut others = Vec::new();
    for one in bridge::served().await {
        let path = PathBuf::from(&one);
        if path != root && has_repl(cx, &path).await {
            others.push(one);
        }
    }
    match others.as_slice() {
        [] => Ok(root),
        [only] => Ok(PathBuf::from(only)),
        many => Err(Error::fault(
            "clojure-repl",
            format!(
                "no REPL running in {}; REPLs run in {} — pass cwd to choose one",
                shown(&root),
                many.iter()
                    .map(|one| shown(Path::new(one)))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            None,
        )),
    }
}

/// The REPL status of a project, or a session that says it is down.
async fn status_session(cx: &CallContext, root: &Path) -> Result<vis_lang::results::ReplSession> {
    let result = bridge::repl_status(cx, root).await?;
    Ok(map::session(&result, &root.to_string_lossy()))
}

/// True when the kept JVM of `root` runs a REPL. It never starts one.
async fn has_repl(cx: &CallContext, root: &Path) -> bool {
    bridge::repl_status(cx, root)
        .await
        .ok()
        .and_then(|result| {
            result
                .get("status")
                .and_then(Value::as_str)
                .map(|status| matches!(status, "up" | "starting" | "busy"))
        })
        .unwrap_or(false)
}

/// The nearest Clojure project of the session working copy.
async fn root_of(cx: &CallContext, cwd: &str, paths: &[String]) -> Result<PathBuf> {
    let workspace = workspace(cx).await?;
    let named = if !cwd.is_empty() {
        cwd.to_owned()
    } else {
        paths.first().cloned().unwrap_or_else(|| ".".to_owned())
    };
    Ok(project_root(&at(&workspace, &named), &MARKERS))
}

/// The working copy of the session.
async fn workspace(cx: &CallContext) -> Result<PathBuf> {
    if let Some(root) = cx.project_root().await? {
        return Ok(root);
    }
    if let Some(root) = cx.session_root().await? {
        return Ok(root);
    }
    std::env::current_dir().map_err(|error| Error::fault("clojure-root", error.to_string(), None))
}

/// `path` as the project names it: relative to `root`, and `.` for the root.
fn relative(root: &Path, path: &Path) -> String {
    match path.strip_prefix(root) {
        Ok(tail) if tail.as_os_str().is_empty() => ".".to_owned(),
        Ok(tail) => tail.to_string_lossy().into_owned(),
        Err(_) => path.to_string_lossy().into_owned(),
    }
}

/// `path` under `base`, with `~` and absolute paths kept.
fn at(base: &Path, path: &str) -> PathBuf {
    let expanded = match path.strip_prefix('~') {
        Some(tail) => home().join(tail.trim_start_matches(['/', '\\'])),
        None => PathBuf::from(path),
    };
    if expanded.is_absolute() {
        expanded
    } else {
        base.join(expanded)
    }
}

/// `path` with the home directory spelled `~`.
fn shown(path: &Path) -> String {
    let text = path.to_string_lossy();
    let home = home();
    match home.to_str() {
        Some(home) if !home.is_empty() && text.starts_with(home) => {
            format!("~{}", &text[home.len()..])
        }
        _ => text.into_owned(),
    }
}

fn home() -> PathBuf {
    std::env::var_os("HOME")
        .or_else(|| std::env::var_os("USERPROFILE"))
        .map(PathBuf::from)
        .unwrap_or_default()
}

fn encode<T: Serialize>(value: T) -> Result<Value> {
    vis_extension::encode_result(value)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_project_names_its_root_as_a_dot() {
        assert_eq!(relative(Path::new("/p"), Path::new("/p")), ".");
        assert_eq!(
            relative(Path::new("/p"), Path::new("/p/src/a.clj")),
            "src/a.clj"
        );
        assert_eq!(relative(Path::new("/p"), Path::new("/q/a.clj")), "/q/a.clj");
    }

    #[test]
    fn format_does_not_send_a_batch_with_a_missing_target() {
        let workspace = std::env::current_dir().unwrap();
        let error = format_ask(
            &workspace,
            &json!({"paths": ["Cargo.toml", "missing-format-target.clj"]}),
        )
        .expect_err("the batch is rejected before the JVM sees it");
        let Error::Handler(fault) = error else {
            panic!("expected a handler fault");
        };
        assert!(fault.message.contains("missing-format-target.clj"));
    }

    #[test]
    fn an_evaluation_keeps_its_own_limit_and_a_margin() {
        assert_eq!(eval_ms(&json!({})), 30_000);
        assert_eq!(eval_ms(&json!({"timeout_ms": 1100})), 1100);
        assert_eq!(eval_seconds(&json!({"timeout_ms": 1100})), 60.0);
    }
}

#[cfg(test)]
mod revision_tests {
    use super::*;

    #[test]
    fn nested_refresh_and_eval_only_see_project_changes() {
        let mut paths = vec![
            "sub/src/x.clj".into(),
            "sub2/deps.edn".into(),
            "README.md".into(),
        ];
        scope_paths(&mut paths, Path::new("/repo"), Path::new("/repo/sub"));
        assert_eq!(paths, ["sub/src/x.clj"]);
        assert!(change_note(true, &paths).contains("sub/src/x.clj"));
        assert!(change_note(true, &[]).is_empty());
        assert!(change_note(false, &[]).contains("incomplete"));
    }

    #[test]
    fn inferred_test_root_does_not_duplicate_subproject() {
        let mut ask = request::ask(
            "run_tests",
            &json!({"paths":["sub/test/a_test.clj::one", "a.b"]}),
            &Plan::default(),
        )
        .unwrap();
        rebase_paths(&mut ask, Path::new("/repo"), Path::new("/repo/sub"));
        assert_eq!(ask.arg["paths"], json!(["test/a_test.clj::one", "a.b"]));
    }

    #[test]
    fn unverified_run_cannot_pass() {
        assert!(!verified(true, "before", true, "after"));
        assert!(!verified(false, "same", false, "same"));
        assert!(verified(true, "same", true, "same"));
    }
}
