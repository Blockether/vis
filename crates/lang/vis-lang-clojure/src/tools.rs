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

use serde_json::Value;
use vis_extension::{CallContext, Error, Result};
use vis_lang::{Prepared, Present, project_root};

use crate::{
    answer::{Checked, Evaluated, Formatted, Linted, Repl, ReplStatus, Tested, read},
    bridge,
    dependencies::{self, Purpose, ReplFiles},
    map,
    request::{self, Args, Ask, Plan, Verb},
};

/// Files that name a Clojure project. A Git root is a fallback for explicit tools.
const MARKERS: [&str; 6] = [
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
    let args: Args = read(args);
    match id {
        "format" => format(cx, &args).await,
        "check" => check(cx, &args).await,
        "run_tests" => run_tests(cx, &args).await,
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

/// Format a source string, or the files a caller named.
async fn format(cx: &CallContext, args: &Args) -> Result<Value> {
    let (root, ask) = format_ask(&workspace(cx).await?, args)?;
    let answer = send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?;
    let answer: Formatted = read(answer);
    match &args.source {
        Some(source) => encode(map::format_source(source, answer.text)),
        None => encode(map::format_files(answer.files)),
    }
}

/// Check source with clj-kondo and the compiler.
async fn check(cx: &CallContext, args: &Args) -> Result<Value> {
    let (root, ask) = rooted_ask(cx, "check", args).await?;
    let answer = send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?;
    encode(map::lint(read::<Linted>(answer)))
}

/// Run the project's own tests, with coverage when asked for.
async fn run_tests(cx: &CallContext, args: &Args) -> Result<Value> {
    let (root, mut ask) = rooted_ask(cx, "run_tests", args).await?;
    let aliases = request::list(&args.aliases);
    let prepared = dependencies::prepare(cx, &root, Purpose::Tests, &aliases).await?;
    let mut repl = old_repl(cx, &root).await;
    if let Some(said) = &mut repl {
        if dependencies::has_test_command(&root, &aliases) {
            ask = ask.in_clean_jvm();
            said.push_str(" These tests did not run in it.");
        } else {
            said.push_str(" These tests ran in it, because the project has no test command.");
        }
    }
    let started = Instant::now();
    let timeout = args.test_limit();
    let mut answer: Tested = read(send(cx, &root, &ask, timeout).await?);
    let notes = repl.into_iter().chain([std::mem::take(&mut answer.note)]);
    let notes: Vec<_> = notes.filter(|note| !note.is_empty()).collect();
    let elapsed_ms = u64::try_from(started.elapsed().as_millis()).unwrap_or(u64::MAX);
    let mut mapped =
        map::test_result(answer, elapsed_ms, &root.to_string_lossy()).map_err(|said| {
            let lines: Vec<_> = notes.iter().map(String::as_str).chain([&*said]).collect();
            Error::fault("clojure-error", lines.join("\n"), None)
        })?;
    if let Some(found) = &mut mapped.coverage {
        found.is_partial = args.selects_tests();
        let sources = vis_lang::coverage::Sources {
            suffixes: &[".clj", ".cljc"],
            manifest: Some("deps.edn"),
            is_source: |path: &str| {
                let is_test = |part| matches!(part, "test" | "tests" | "dev");
                !path.split('/').any(is_test) && !path.ends_with("_test.clj")
            },
            has_code: |text: &str| text.contains("(def"),
        };
        sources.add_unmeasured(cx, &root, found).await;
    }
    encode_noted(mapped, &prepared, notes)
}

/// Refresh the existing nREPL, never booting or replacing its server.
async fn repl_refresh(cx: &CallContext, args: &Args) -> Result<Value> {
    let ask = request::ask("repl_refresh", args, &Plan::default())?;
    let root = eval_root(cx, &args.cwd).await?;
    if !has_repl(cx, &root).await {
        return Err(Error::fault(
            "clojure-repl",
            "No live nREPL to refresh.",
            None,
        ));
    }
    send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await
}

/// Start a project nREPL, or keep the live one.
async fn repl_start(cx: &CallContext, args: &Args) -> Result<Value> {
    let (root, ask) = rooted_ask(cx, "repl_start", args).await?;
    let aliases = request::list(&args.aliases);
    let prepared = dependencies::prepare(cx, &root, Purpose::Repl, &aliases).await?;
    let files = ReplFiles::read(&root);
    let answer: Repl = read(send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?);
    if matches!(answer.result.as_str(), "failed" | "no-launcher") {
        return Err(Error::fault(
            "clojure-repl",
            map::start_failure(answer),
            None,
        ));
    }
    let repl = if answer.result == "already-running" {
        old_repl(cx, &root).await
    } else {
        files.keep(&root);
        None
    };
    let session = map::session(answer, &root.to_string_lossy());
    encode_noted(session, &prepared, repl)
}

/// Say that the live REPL has an old classpath. Without a REPL it costs nothing.
async fn old_repl(cx: &CallContext, root: &Path) -> Option<String> {
    let said = dependencies::old_classpath(root)?;
    let repl = bridge::repl_status(cx, root).await.ok()?;
    if repl.status == ReplStatus::Down {
        dependencies::forget_repl(root);
        return None;
    }
    // An attached REPL has no process of its own here.
    (repl.pid > 0).then_some(said)
}

/// Ask the project's kept JVM about its REPL, or attach it to another.
async fn repl_op(cx: &CallContext, id: &str, args: &Args) -> Result<Value> {
    let (root, ask) = rooted_ask(cx, id, args).await?;
    let answer = if id == "repl_status" {
        bridge::repl_status(cx, &root).await?
    } else {
        read(send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT).await?)
    };
    if id == "repl_stop" {
        dependencies::forget_repl(&root);
    }
    let repl = old_repl(cx, &root).await;
    let session = map::session(answer, &root.to_string_lossy());
    encode_noted(session, &Prepared::Ready, repl)
}

/// The request of a project-wide tool, and the project it belongs to.
async fn rooted_ask(cx: &CallContext, id: &str, args: &Args) -> Result<(PathBuf, Ask)> {
    let mut paths = request::list(&args.paths);
    let root = root_of(cx, &args.cwd, &paths).await?;
    if id == "run_tests" && args.cwd.is_empty() && !paths.is_empty() {
        rebase_paths(&mut paths, &workspace(cx).await?, &root);
    }
    let plan = Plan {
        targets: &paths,
        code: "",
    };
    let ask = request::ask(id, args, &plan)?;
    Ok((root, ask))
}

/// The runner resolves paths under the inferred project, not the original workspace.
fn rebase_paths(paths: &mut [String], workspace: &Path, root: &Path) {
    if workspace == root {
        return;
    }
    for path in paths {
        if !Path::new(path).is_absolute() && workspace.join(&*path).starts_with(root) {
            *path = relative(root, &workspace.join(&*path));
        }
    }
}

/// One request to the kept JVM of `root`.
async fn send(cx: &CallContext, root: &Path, ask: &Ask, timeout: Duration) -> Result<Value> {
    bridge::call(cx, root, ask.verb, &ask.arg, timeout).await
}

/// The project a tool works in, and the request it sends there.
fn format_ask(workspace: &Path, args: &Args) -> Result<(PathBuf, Ask)> {
    let paths = request::format_paths(args)?;
    let cwd = args.cwd.as_str();
    let base = at(workspace, if cwd.is_empty() { "." } else { cwd });
    let named: Vec<PathBuf> = paths.iter().map(|path| at(&base, path)).collect();
    for path in &named {
        if !vis_lang::fs::metadata(path).is_ok_and(|meta| meta.is_file() || meta.is_dir()) {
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
    let start = if let Some(first) = named.first().filter(|_| cwd.is_empty()) {
        first.clone()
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
async fn repl_eval(cx: &CallContext, args: &Args) -> Result<Value> {
    let given = args.code.as_str();
    let root = eval_root(cx, &args.cwd).await?;
    let checked = bridge::call(
        cx,
        &root,
        Verb::ReplCheck,
        &request::Arg::of_code(given),
        Duration::from_secs(CHECK_TIMEOUT_S),
    )
    .await?;
    let checked: Checked = read(checked);
    if let Some(problem) = checked.problem {
        let session = status_session(cx, &root).await?;
        return encode(map::refused(given, problem, session));
    }
    let code = checked.code.unwrap_or_else(|| given.to_owned());
    let plan = Plan {
        targets: &[],
        code: &code,
    };
    let ask = request::ask("repl_eval", args, &plan)?;
    let limit = Duration::from_secs_f64(eval_seconds(args) + 30.0);
    let result = send(cx, &root, &ask, bridge::DEFAULT_TIMEOUT.max(limit)).await?;
    let result = map::repl_result(
        read::<Evaluated>(result),
        &root.to_string_lossy(),
        &code,
        args.eval_ms(),
        checked.repairs,
    );
    // An old classpath matters when the code fails, as with a missing namespace.
    let repl = if result.error.is_empty() {
        None
    } else {
        old_repl(cx, &root).await
    };
    encode_noted(result, &Prepared::Ready, repl)
}

/// Seconds an evaluation may take, including the reader and the JVM.
fn eval_seconds(args: &Args) -> f64 {
    (args.eval_ms() as f64 / 1000.0 + 30.0).max(60.0)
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
    Ok(map::session(result, &root.to_string_lossy()))
}

/// True when the kept JVM of `root` runs a REPL. It never starts one.
async fn has_repl(cx: &CallContext, root: &Path) -> bool {
    let repl = bridge::repl_status(cx, root).await;
    repl.is_ok_and(|repl| repl.status != ReplStatus::Down)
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
    let home = home.to_str().filter(|home| !home.is_empty());
    match home.and_then(|home| text.strip_prefix(home)) {
        Some(rest) => format!("~{rest}"),
        None => text.into_owned(),
    }
}

fn home() -> PathBuf {
    vis_lang::fs::var_os("HOME")
        .or_else(|| vis_lang::fs::var_os("USERPROFILE"))
        .map(PathBuf::from)
        .unwrap_or_default()
}

fn encode(result: impl Present) -> Result<Value> {
    vis_extension::encode_result(vis_lang::present(result))
}

/// The same, with what happened to the dependencies and then each note above the text.
fn encode_noted(
    result: impl Present,
    prepared: &Prepared,
    notes: impl IntoIterator<Item = String>,
) -> Result<Value> {
    let mut result = vis_lang::present(result);
    let mut lines: Vec<_> = notes.into_iter().collect();
    lines.push(result.text);
    result.text = lines.join("\n");
    vis_extension::encode_result(result.noted(prepared))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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
            &read(json!({"paths": ["Cargo.toml", "missing-format-target.clj"]})),
        )
        .expect_err("the batch is rejected before the JVM sees it");
        let Error::Handler(fault) = error else {
            panic!("expected a handler fault");
        };
        assert!(fault.message.contains("missing-format-target.clj"));
    }

    #[test]
    fn an_evaluation_keeps_its_own_limit_and_a_margin() {
        assert_eq!(Args::default().eval_ms(), 30_000);
        let short: Args = read(json!({"timeout": 1.1}));
        assert_eq!((short.eval_ms(), eval_seconds(&short)), (1100, 60.0));
        let wrong: Args = read(json!({"timeout": -1}));
        assert_eq!(wrong.eval_ms(), 30_000);
        assert_eq!(wrong.test_limit(), Duration::from_secs(900));
    }

    #[test]
    fn inferred_test_root_does_not_duplicate_subproject() {
        let mut paths = ["sub/test/a_test.clj::one", "a.b", "sub"].map(str::to_owned);
        rebase_paths(&mut paths, Path::new("/repo"), Path::new("/repo/sub"));
        assert_eq!(paths, ["test/a_test.clj::one", "a.b", "."]);
    }
}
