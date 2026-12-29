//! Which JavaScript runtime a project uses: Node.js or Bun, the Node that a
//! version file pins, the dotenv variables of a REPL and the built Nest entry.

use crate::{
    fault,
    json::{self, Manifest},
    node, pnp,
};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_extension::{CallContext, Error, Result};
use vis_lang::json::or_default;
use vis_lang::{RunError, run as run_tool};
use vis_lang::{Var, env, fs::PathExt as _};

/// How long `--version` of a runtime may take.
const VERSION_TIMEOUT: Duration = Duration::from_secs(10);
/// Names a dotenv file does not set: they would load other code into a REPL.
const SKIPPED: [Var; 2] = [Var::NodeOptions, Var::BunOptions];
/// Files that declare Bun, and files that declare another package manager.
const BUN_LOCKS: [&str; 2] = ["bun.lock", "bun.lockb"];
const OTHER_LOCKS: [&str; 3] = ["package-lock.json", "pnpm-lock.yaml", "yarn.lock"];

/// The separator of the `PATH` entries of this platform.
const PATH_SEPARATOR: char = if cfg!(windows) { ';' } else { ':' };

/// The runtime that the project asks for: `auto` detects, else the request runs.
pub fn select(root: &Path, requested: &str) -> Result<&'static str> {
    match requested {
        "node" => return Ok("node"),
        "bun" => return Ok("bun"),
        "" | "auto" => (),
        _ => return Err(fault("runtime must be auto, node or bun")),
    }
    Ok(selected(root, &path_var(), || node::is_likely(root)))
}

/// The runtime that the project declares. A project that declares none runs on
/// Node, or on Bun where only Bun is installed.
fn selected(root: &Path, path: &str, has_node: impl FnOnce() -> bool) -> &'static str {
    if detected(root) == "bun" || (which("bun", path).is_some() && !has_node()) {
        "bun"
    } else {
        "node"
    }
}

/// The runtime that `root` or its nearest parent up to the repository root declares.
fn detected(root: &Path) -> &'static str {
    for dir in root.ancestors() {
        if BUN_LOCKS.iter().any(|name| dir.join(name).entry_exists()) {
            return "bun";
        }
        let manager = Manifest::of(dir).package_manager;
        if manager.starts_with("bun@") {
            return "bun";
        }
        if !manager.is_empty()
            || OTHER_LOCKS.iter().any(|name| dir.join(name).entry_exists())
            || dir.join(".git").entry_exists()
        {
            break;
        }
    }
    "node"
}

/// A runtime that a run starts: the command word and the `PATH` that finds it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Launch {
    /// The command word that starts it: an absolute path, or `node` and `bun`.
    pub binary: String,
    /// `PATH` with the runtime's directory first; empty when it adds none.
    pub path: String,
    /// `NODE_OPTIONS` for a project of Yarn Plug'n'Play; empty for others.
    pub options: String,
}

impl Launch {
    /// Put `dirs` before the other folders of `PATH`, in their order.
    pub(crate) fn put_first(&mut self, dirs: &[PathBuf]) {
        for dir in dirs.iter().rev() {
            self.path = prepend_path(&self.path, &dir.to_string_lossy());
        }
    }

    /// The variables that a run adds: the selected Node first on `PATH`, and its options.
    pub(crate) fn env(&self) -> impl Iterator<Item = (Var, &str)> {
        [(Var::Path, &*self.path), (Var::NodeOptions, &*self.options)]
            .into_iter()
            .filter(|(_, value)| !value.is_empty())
    }
}

/// The runtime `selected`, ready to run in `root`, asked once whether it is one.
///
/// Any release fits: a project's tests and checks run on the release that the
/// project uses, and a runner that is too old for an option says so itself.
///
/// The answer carries the directory to put first on `PATH`, so that Jest,
/// Vitest and the project's own scripts run on the same Node. A Node or Bun
/// that only the shell's `PATH` knows is named literally, and the version check
/// leaves it to that shell.
pub async fn launch(cx: &CallContext, root: &Path, selected: &str) -> Result<Launch> {
    let current = path_var();
    if selected == "bun" {
        // Bun must be on PATH, so the shell resolves whatever name is left.
        let Some(bun) = which("bun", &current) else {
            return Ok(Launch {
                binary: "bun".into(),
                path: String::new(),
                options: String::new(),
            });
        };
        verify(cx, root, &check("Bun", Var::Path.name(), &bun, false)).await?;
        return Ok(Launch {
            binary: bun.to_string_lossy().into_owned(),
            path: String::new(),
            options: String::new(),
        });
    }
    let (node, _) = node::choose(cx, root).await?;
    let binary = node.binary;
    if node.release.is_none() {
        verify(cx, root, &check("Node", &node.source, &binary, true)).await?;
    }
    let path = binary
        .parent()
        .filter(|dir| !dir.as_os_str().is_empty())
        .map_or_else(
            || current.clone(),
            |dir| prepend_path(&current, &dir.to_string_lossy()),
        );
    Ok(Launch {
        binary: binary.to_string_lossy().into_owned(),
        path,
        options: pnp::node_options(root),
    })
}

/// The command word of a REPL's runtime, without checking its version.
///
/// A REPL reads the version from its driver handshake; a test run uses
/// [`launch`], which asks the runtime for it.
pub async fn program(cx: &CallContext, root: &Path, selected: &str) -> Result<String> {
    if selected != "node" {
        return Ok(selected.into());
    }
    let (node, _) = node::choose(cx, root).await?;
    Ok(node.binary.to_string_lossy().into_owned())
}

/// `PATH` with `first` before it.
pub(crate) fn path_after(first: Option<&Path>) -> String {
    let current = path_var();
    first.map_or(current.clone(), |dir| {
        prepend_path(&current, &dir.to_string_lossy())
    })
}

/// The `PATH` that the worker runs with.
fn path_var() -> String {
    env::text(Var::Path).unwrap_or_default()
}

/// Whether `path` is a program that this platform can start.
pub(crate) fn executable(path: &Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        path.meta()
            .is_ok_and(|meta| meta.is_file() && meta.permissions().mode() & 0o111 != 0)
    }
    #[cfg(not(unix))]
    {
        path.file_exists()
    }
}

/// The program `name` that `path` names, as a shell would find it.
pub(crate) fn which(name: &str, path: &str) -> Option<PathBuf> {
    all_on_path(name, path).next()
}

/// Each program `name` in the folders of `path`, in order.
pub(crate) fn all_on_path(name: &str, path: &str) -> impl Iterator<Item = PathBuf> {
    let names: Vec<String> = if cfg!(windows) {
        vec![
            format!("{name}.exe"),
            format!("{name}.cmd"),
            format!("{name}.bat"),
            name.to_owned(),
        ]
    } else {
        vec![name.to_owned()]
    };
    path.split(PATH_SEPARATOR)
        .filter(|dir| !dir.is_empty())
        .filter_map(move |dir| {
            names
                .iter()
                .map(|name| Path::new(dir).join(name))
                .find(|candidate| executable(candidate))
        })
}

/// `current` with `dir` first, on the separator of this platform.
fn prepend_path(current: &str, dir: &str) -> String {
    if current.is_empty() {
        return dir.to_owned();
    }
    format!("{dir}{PATH_SEPARATOR}{current}")
}

/// The numbers of a release version such as `v24.11.0`, or `None`.
fn release_parts(version: &str) -> Option<Vec<u32>> {
    let version = version.trim().strip_prefix('v').unwrap_or(version.trim());
    let parts: Vec<u32> = version
        .split('.')
        .map(str::parse::<u32>)
        .collect::<std::result::Result<Vec<_>, _>>()
        .ok()?;
    (parts.len() == 3).then_some(parts)
}

/// One version check: what to run and what it is.
struct Check<'a> {
    label: &'a str,
    source: &'a str,
    binary: &'a Path,
    /// Whether the runtime names its versions with a `v`, as Node does.
    asked_for_v: bool,
}

/// A check of `binary`, which `source` named.
fn check<'a>(label: &'a str, source: &'a str, binary: &'a Path, asked_for_v: bool) -> Check<'a> {
    Check {
        label,
        source,
        binary,
        asked_for_v,
    }
}

/// Why the `--version` answer of a runtime is unusable, or `None` when it names a release.
fn version_problem(answer: &str, check: &Check<'_>) -> Option<String> {
    let version = answer.trim();
    let is_release =
        release_parts(version).is_some() && (!check.asked_for_v || version.starts_with('v'));
    (!is_release).then(|| {
        format!(
            "{} ({}) did not report a {} version.",
            check.binary.display(),
            check.source,
            check.label
        )
    })
}

/// The versions that this worker already checked, by binary and its `mtime`.
static SEEN: std::sync::Mutex<BTreeMap<String, (Option<std::time::SystemTime>, String)>> =
    std::sync::Mutex::new(BTreeMap::new());

/// When `binary` was last written, or `None` for a name that only `PATH` knows.
fn stamp(binary: &Path) -> Option<std::time::SystemTime> {
    binary.meta().and_then(|meta| meta.modified()).ok()
}

/// The version that an unchanged `binary` already answered.
fn remembered(check: &Check<'_>) -> Option<String> {
    let key = check.binary.to_string_lossy().into_owned();
    let stamp = stamp(check.binary);
    let seen = SEEN
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    seen.get(&key)
        .filter(|(when, _)| *when == stamp)
        .map(|(_, version)| version.clone())
}

/// Keeps the answer of `check` for the next run of the same binary.
fn remember(check: &Check<'_>, version: &str) {
    let key = check.binary.to_string_lossy().into_owned();
    let stamp = stamp(check.binary);
    let mut seen = SEEN
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    seen.insert(key, (stamp, version.to_owned()));
}

/// The `--version` answer of a runtime at `binary`. It is asked once.
pub(crate) async fn ask(
    cx: &CallContext,
    root: &Path,
    label: &str,
    source: &str,
    binary: &Path,
    asked_for_v: bool,
) -> Result<String> {
    let check = check(label, source, binary, asked_for_v);
    verify(cx, root, &check).await?;
    Ok(remembered(&check).unwrap_or_default())
}

/// The `--version` answer of `check`, refused when the runtime is missing or wrong. A success is remembered, so a shell starts once per binary.
async fn verify(cx: &CallContext, root: &Path, check: &Check<'_>) -> Result<()> {
    // The checkers of one call start together. One of them asks, and the others read its answer.
    static ASKING: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());
    if remembered(check).is_some() {
        return Ok(());
    }
    let _asking = ASKING.lock().await;
    if remembered(check).is_some() {
        return Ok(());
    }
    let location = format!("{} ({})", check.binary.display(), check.source);
    let dir = check
        .binary
        .parent()
        .map(|dir| dir.to_string_lossy().into_owned())
        .unwrap_or_default();
    let ran = run_tool(
        cx,
        [
            check.binary.to_string_lossy().into_owned(),
            "--version".to_owned(),
        ],
    )
    .cwd(root)
    .env(Var::Path, prepend_path(&path_var(), &dir))
    .timeout(VERSION_TIMEOUT)
    .await;
    let ran = match ran {
        Ok(ran) => ran,
        Err(RunError::Missing(_)) => {
            return Err(missing(format!(
                "{} is not installed: {location}",
                check.label
            )));
        }
        Err(RunError::Timeout { .. }) => {
            return Err(missing(format!(
                "{} {location} did not answer --version.",
                check.label
            )));
        }
        Err(error) => return Err(error.into()),
    };
    if !ran.is_ok() {
        return Err(missing(format!(
            "{location} did not report a {} version.\n{}",
            check.label,
            ran.failure_details(root)
        )));
    }
    let answer = ran.out.trim().to_owned();
    match version_problem(&answer, check) {
        Some(reason) => Err(missing(format!("{reason}\n{}", ran.failure_details(root)))),
        None => {
            remember(check, &answer);
            Ok(())
        }
    }
}

/// A fault that says a tool is missing, as the contract spells it.
fn missing(message: impl Into<String>) -> Error {
    Error::fault("tool-missing", message.into(), None)
}

/// What the driver of a REPL loads before the first evaluation.
#[derive(Debug, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "lowercase")]
pub(crate) enum Profile {
    /// The built Nest entry, and whether it runs the app's `init`.
    Nest { entry: PathBuf, init: bool },
}

/// The profile that `nest` names. `None` when it is empty, so that the REPL is a plain one.
pub(crate) fn profile(root: &Path, wanted: &str, init: bool) -> Result<Option<Profile>> {
    if wanted.is_empty() {
        return Ok(None);
    }
    let entry = if wanted == "auto" {
        nest_entry(root)?
    } else {
        let named = root.join(wanted);
        if !named.file_exists() {
            return Err(fault(format!(
                "{} does not exist. Build the app first, for example with `nest build`.",
                settle(&named).display()
            )));
        }
        settle(&named)
    };
    Ok(Some(Profile::Nest { entry, init }))
}

/// `nest-cli.json`.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct NestCli {
    #[serde(deserialize_with = "or_default")]
    entry_file: String,
    #[serde(deserialize_with = "or_default")]
    source_root: String,
}

/// The newer of the two entries that `nest build` can write.
fn nest_entry(root: &Path) -> Result<PathBuf> {
    let config: NestCli = json::file(root.join("nest-cli.json"));
    let or = |value: String, fallback: &str| {
        if value.is_empty() {
            fallback.to_owned()
        } else {
            value
        }
    };
    let entry = format!("{}.js", or(config.entry_file, "main"));
    let source_root = or(config.source_root, "src");
    let candidates = [
        root.join("dist").join(&entry),
        root.join("dist").join(&source_root).join(&entry),
    ];
    let mut newest: Option<(std::time::SystemTime, PathBuf)> = None;
    for path in candidates.iter().filter(|path| path.file_exists()) {
        let when = modified(path);
        // A strict comparison keeps the newer layout when both were built at once.
        if newest.as_ref().is_none_or(|(best, _)| when > *best) {
            newest = Some((when, path.clone()));
        }
    }
    let Some((_, entry)) = newest else {
        let tried: Vec<String> = candidates
            .iter()
            .map(|path| path.display().to_string())
            .collect();
        return Err(fault(format!(
            "No built Nest entry in {} (tried {}). Build the app first, for example with\
             `nest build`, or name the entry file.",
            root.display(),
            tried.join(", ")
        )));
    };
    Ok(settle(&entry))
}

/// When a file was last written, or the epoch when that is unknown.
fn modified(path: &Path) -> std::time::SystemTime {
    path.meta()
        .and_then(|meta| meta.modified())
        .unwrap_or(std::time::UNIX_EPOCH)
}

/// A path with its symbolic links resolved, or itself when it does not exist.
fn settle(path: &Path) -> PathBuf {
    vis_lang::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// The variables of a dotenv file: `NAME=value`, optionally after `export`.
pub fn variables(raw: &str) -> BTreeMap<String, String> {
    variables_with_skipped(raw).0
}

/// The variables of a dotenv file, and the names it named but does not set.
pub fn variables_with_skipped(raw: &str) -> (BTreeMap<String, String>, Vec<String>) {
    let mut vars = BTreeMap::new();
    let mut skipped = Vec::new();
    for row in raw.lines() {
        let Some((name, value)) = assignment(row) else {
            continue;
        };
        if Var::of(name).is_some_and(|var| SKIPPED.contains(&var)) {
            skipped.push(name.to_owned());
            continue;
        }
        vars.insert(name.to_owned(), value);
    }
    (vars, skipped)
}

/// The name and the value of one dotenv line.
fn assignment(row: &str) -> Option<(&str, String)> {
    let row = row.trim();
    let row = match row.strip_prefix("export") {
        Some(rest) if rest.starts_with(char::is_whitespace) => rest.trim_start(),
        _ => row,
    };
    let end = row
        .bytes()
        .take_while(|byte| byte.is_ascii_alphanumeric() || *byte == b'_')
        .count();
    let name = row.get(..end)?;
    let first = name.as_bytes().first()?;
    if !(first.is_ascii_alphabetic() || *first == b'_') {
        return None;
    }
    let value = row.get(end..)?.trim_start().strip_prefix('=')?.trim_start();
    Some((name, dotenv_value(value)))
}

/// One dotenv value: quoted as written, else up to a ` #` comment.
fn dotenv_value(raw: &str) -> String {
    let raw = raw.trim();
    if let Some(quote) = raw.chars().next().filter(|ch| *ch == '"' || *ch == '\'')
        && let Some(end) = raw.get(1..).and_then(|rest| rest.find(quote))
    {
        let text = raw.get(1..1 + end).unwrap_or_default();
        return if quote == '"' {
            text.replace("\\n", "\n")
        } else {
            text.to_owned()
        };
    }
    let mut end = raw.len();
    for (at, ch) in raw.char_indices() {
        if ch == '#'
            && raw
                .get(..at)
                .is_some_and(|head| head.ends_with(char::is_whitespace))
        {
            end = at;
            break;
        }
    }
    raw.get(..end).unwrap_or_default().trim().to_owned()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::SystemTime;

    /// A directory tree that goes away with the test.
    struct Tree(PathBuf);

    impl Tree {
        fn new(name: &str) -> Self {
            let nanos = SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_or(0, |elapsed| elapsed.as_nanos());
            let root = std::env::temp_dir()
                .join(format!("javascript-{name}-{}-{nanos}", std::process::id()));
            std::fs::create_dir_all(&root).expect("a scratch tree");
            Self(root)
        }

        fn path(&self) -> &Path {
            &self.0
        }

        fn sub(&self, name: &str) -> PathBuf {
            let path = self.0.join(name);
            std::fs::create_dir_all(&path).expect("a directory");
            path
        }

        fn file(&self, name: &str, text: &str) -> PathBuf {
            let path = self.0.join(name);
            if let Some(parent) = path.parent() {
                std::fs::create_dir_all(parent).expect("a parent directory");
            }
            std::fs::write(&path, text).expect("a file");
            path
        }
    }

    impl Drop for Tree {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    /// A program this platform can start.
    fn tool(dir: &Path, name: &str) -> PathBuf {
        std::fs::create_dir_all(dir).expect("a bin directory");
        let path = dir.join(name);
        std::fs::write(&path, "#!/bin/sh\nexit 0\n").expect("a program");
        make_executable(&path);
        path
    }

    #[cfg(unix)]
    fn make_executable(path: &Path) {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755)).expect("a mode");
    }

    #[cfg(not(unix))]
    fn make_executable(_path: &Path) {}

    /// The name of an installed `node` on this platform.
    fn node_name() -> &'static str {
        if cfg!(windows) { "node.exe" } else { "node" }
    }

    /// The message of a fault.
    fn reason(error: Error) -> String {
        match error {
            Error::Handler(fault) => fault.message.clone(),
            other => other.to_string(),
        }
    }

    #[test]
    fn a_bun_lock_in_a_parent_selects_bun() {
        let tree = Tree::new("bun-lock");
        tree.file("bun.lock", "{}");
        let package = tree.sub("packages").join("app");
        std::fs::create_dir_all(&package).expect("a package");
        assert_eq!(select(&package, "auto").expect("a runtime"), "bun");
        assert_eq!(select(&package, "").expect("a runtime"), "bun");
    }

    #[test]
    fn a_bun_package_manager_selects_bun() {
        let tree = Tree::new("bun-manager");
        tree.file("package.json", r#"{"packageManager": "bun@1.4.5"}"#);
        assert_eq!(select(tree.path(), "auto").expect("a runtime"), "bun");
    }

    #[test]
    fn another_lock_selects_node() {
        for lock in OTHER_LOCKS {
            let tree = Tree::new("npm-lock");
            tree.file(lock, "{}");
            assert_eq!(
                select(tree.path(), "auto").expect("a runtime"),
                "node",
                "{lock} means Node"
            );
        }
        let tree = Tree::new("yarn-manager");
        tree.file("package.json", r#"{"packageManager": "yarn@4.0.0"}"#);
        assert_eq!(select(tree.path(), "auto").expect("a runtime"), "node");
    }

    #[test]
    fn the_detection_stops_at_the_repository_root() {
        let tree = Tree::new("repo-root");
        let repo = tree.sub("repo");
        std::fs::create_dir_all(repo.join(".git")).expect("a repository");
        std::fs::write(repo.join("bun.lock"), "{}").expect("a lock");
        let app = repo.join("app");
        std::fs::create_dir_all(&app).expect("an app");
        assert_eq!(select(&app, "auto").expect("a runtime"), "bun");

        std::fs::remove_file(repo.join("bun.lock")).expect("no lock");
        std::fs::write(tree.path().join("bun.lock"), "{}").expect("a lock above the repository");
        assert_eq!(select(&app, "auto").expect("a runtime"), "node");
    }

    #[test]
    fn a_requested_runtime_wins() {
        let tree = Tree::new("requested");
        tree.file("bun.lock", "{}");
        assert_eq!(select(tree.path(), "node").expect("a runtime"), "node");
        let npm = Tree::new("requested-npm");
        npm.file("package-lock.json", "{}");
        assert_eq!(select(npm.path(), "bun").expect("a runtime"), "bun");
    }

    #[test]
    fn an_unknown_runtime_is_refused() {
        let tree = Tree::new("unknown-runtime");
        let refused = reason(select(tree.path(), "deno").expect_err("a refusal"));
        assert!(refused.contains("runtime must be auto, node or bun"));
    }

    #[test]
    fn a_dotenv_file_sets_the_variables_it_names() {
        let vars = variables(
            "# a comment\n\
             PLAIN=1\n\
             export EXPORTED=2\n\
             export\tTABBED=3\n\
             SPACED = 4\n\
             export=5\n\
             INLINE=6 # not a value\n\
             _secret=7\n",
        );
        assert_eq!(vars.get("PLAIN").map(String::as_str), Some("1"));
        assert_eq!(vars.get("EXPORTED").map(String::as_str), Some("2"));
        assert_eq!(vars.get("TABBED").map(String::as_str), Some("3"));
        assert_eq!(vars.get("SPACED").map(String::as_str), Some("4"));
        assert_eq!(vars.get("export").map(String::as_str), Some("5"));
        assert_eq!(vars.get("INLINE").map(String::as_str), Some("6"));
        assert_eq!(vars.get("_secret").map(String::as_str), Some("7"));
    }

    #[test]
    fn a_line_that_is_no_assignment_is_skipped() {
        let vars = variables(
            "noise\n\
             1BAD=1\n\
             HAS SPACE=2\n\
             =3\n\
             \n\
             QUOTED=\"no closing quote\n",
        );
        assert_eq!(vars.get("1BAD"), None);
        assert_eq!(vars.get("HAS SPACE"), None);
        // A quote without its pair is part of the value, as in the Python version.
        assert_eq!(
            vars.get("QUOTED").map(String::as_str),
            Some("\"no closing quote")
        );
        assert_eq!(vars.len(), 1, "{vars:?}");
    }

    #[test]
    fn a_quoted_value_is_taken_as_written() {
        let vars = variables(
            "SINGLE='a # b'\n\
             DOUBLE=\"line\\nnext\"\n\
             BARE=a # b\n\
             EMPTY=\n",
        );
        assert_eq!(vars.get("SINGLE").map(String::as_str), Some("a # b"));
        assert_eq!(vars.get("DOUBLE").map(String::as_str), Some("line\nnext"));
        assert_eq!(vars.get("BARE").map(String::as_str), Some("a"));
        assert_eq!(vars.get("EMPTY").map(String::as_str), Some(""));
    }

    #[test]
    fn the_variables_of_a_file_are_not_expanded() {
        let vars = variables("A=1\nB=$A${A}\n");
        assert_eq!(vars.get("B").map(String::as_str), Some("$A${A}"));
    }

    #[test]
    fn the_variables_that_load_other_code_are_skipped() {
        let (vars, skipped) = variables_with_skipped(
            "NODE_OPTIONS=--require ./x.cjs\nBUN_OPTIONS=--preload ./x.ts\nKEPT=1\n",
        );
        assert_eq!(
            skipped,
            vec!["NODE_OPTIONS".to_owned(), "BUN_OPTIONS".to_owned()]
        );
        assert_eq!(vars.len(), 1);
        assert_eq!(vars.get("KEPT").map(String::as_str), Some("1"));
    }

    #[test]
    fn the_newer_of_the_two_nest_layouts_is_the_entry() {
        let tree = Tree::new("nest-newest");
        let older = tree.file("dist/main.js", "");
        std::thread::sleep(std::time::Duration::from_millis(1100));
        let newer = tree.file("dist/src/main.js", "");
        let built = profile(tree.path(), "auto", false).expect("a profile");
        let nest = |entry: &Path, init| {
            let entry = settle(entry);
            Some(Profile::Nest { entry, init })
        };
        assert_eq!(built, nest(&newer, false), "the newer build wins");
        let shown = serde_json::to_value(&built).expect("JSON");
        assert_eq!(
            shown,
            serde_json::json!({"kind": "nest", "entry": settle(&newer), "init": false})
        );

        std::fs::remove_file(&newer).expect("one build");
        let only = profile(tree.path(), "auto", false).expect("a profile");
        assert_eq!(only, nest(&older, false));
    }

    #[test]
    fn nest_cli_names_the_entry_and_the_source_root() {
        let tree = Tree::new("nest-cli");
        tree.file(
            "nest-cli.json",
            r#"{"entryFile": "bootstrap", "sourceRoot": "apps/api/src"}"#,
        );
        let built = tree.file("dist/apps/api/src/bootstrap.js", "");
        let found = profile(tree.path(), "auto", true).expect("a profile");
        let entry = settle(&built);
        assert_eq!(found, Some(Profile::Nest { entry, init: true }));
    }

    #[test]
    fn a_missing_build_names_both_layouts() {
        let tree = Tree::new("nest-missing");
        let refused = reason(profile(tree.path(), "auto", false).expect_err("a refusal"));
        assert!(refused.contains("No built Nest entry in"), "{refused}");
        let refused = refused.replace('\\', "/");
        assert!(refused.contains("dist/main.js"), "{refused}");
        assert!(refused.contains("dist/src/main.js"), "{refused}");
        assert!(refused.contains("nest build"), "{refused}");
    }

    #[test]
    fn an_explicit_entry_must_exist() {
        let tree = Tree::new("nest-explicit");
        let named = tree.file("dist/worker/main.js", "");
        let chosen = profile(tree.path(), "dist/worker/main.js", false).expect("a profile");
        let entry = settle(&named);
        assert_eq!(chosen, Some(Profile::Nest { entry, init: false }));

        let refused = reason(profile(tree.path(), "dist/gone.js", false).expect_err("a refusal"));
        assert!(refused.contains("dist/gone.js"), "{refused}");
        assert!(refused.contains("does not exist"), "{refused}");
    }

    #[test]
    fn a_machine_with_only_bun_runs_an_undeclared_project_on_bun() {
        let tree = Tree::new("only-bun");
        let root = tree.sub("project");
        let bin = tree.sub("bin");
        let path = bin.to_string_lossy().into_owned();
        assert_eq!(selected(&root, &path, || false), "node", "nothing is there");
        tool(&bin, if cfg!(windows) { "bun.exe" } else { "bun" });
        assert_eq!(selected(&root, &path, || false), "bun");
        assert_eq!(selected(&root, &path, || true), "node", "Node wins");
    }

    /// The check of one Node, for a `--version` answer.
    fn node_check() -> Check<'static> {
        check("Node", ".nvmrc", Path::new("/nvm/v24.11.0/bin/node"), true)
    }

    #[test]
    fn a_project_runs_on_its_own_release_however_old() {
        for answer in ["v24.11.0\n", " v22.18.0 ", "v20.20.2", "v18.20.8"] {
            assert_eq!(version_problem(answer, &node_check()), None, "{answer}");
        }
        let bun = check("Bun", "PATH", Path::new("/usr/bin/bun"), false);
        for answer in ["1.4.5", "1.2.15"] {
            assert_eq!(version_problem(answer, &bun), None, "{answer}");
        }
    }

    #[test]
    fn an_answer_that_is_no_node_version_is_refused() {
        for answer in ["", "22.18.0", "v24.11", "not a version", "v24.11.0-x"] {
            let refused = version_problem(answer, &node_check()).expect(answer);
            assert!(
                refused.contains("did not report a Node version"),
                "{refused}"
            );
        }
    }

    #[test]
    fn a_launch_offers_its_path_only_when_it_adds_one() {
        let launch = Launch {
            binary: "/nvm/v24.11.0/bin/node".into(),
            path: prepend_path("a", "/nvm/v24.11.0/bin"),
            options: String::new(),
        };
        assert_eq!(
            launch.env().collect::<Vec<_>>(),
            [(
                Var::Path,
                format!("/nvm/v24.11.0/bin{PATH_SEPARATOR}a").as_str()
            )]
        );
        let bun = Launch {
            path: String::new(),
            ..launch
        };
        assert_eq!(bun.env().next(), None);
    }

    #[test]
    fn a_version_that_a_binary_already_answered_is_not_asked_again() {
        let tree = Tree::new("version-cache");
        let binary = tool(&tree.sub("bin"), node_name());
        let check = check("Node", "PATH", &binary, true);
        assert_eq!(remembered(&check), None, "the first run asks");
        remember(&check, "v24.11.0");
        assert_eq!(remembered(&check).as_deref(), Some("v24.11.0"));
        // A rewritten binary is another Node, so it is asked again.
        std::thread::sleep(std::time::Duration::from_millis(1100));
        tool(&tree.sub("bin"), node_name());
        assert_eq!(remembered(&check), None);
    }
}
