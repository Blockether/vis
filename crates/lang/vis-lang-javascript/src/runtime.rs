//! Which JavaScript runtime a project uses: Node.js or Bun, the Node that a
//! version file pins, the dotenv variables of a REPL and the built Nest entry.

use crate::{fault, text};
use serde_json::Value;
use std::{
    collections::BTreeMap,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_extension::{CallContext, Error, Result};
use vis_lang::fs::PathExt as _;
use vis_lang::{RunError, run as run_tool};

/// The oldest Node that the tools run on: it strips TypeScript types by default.
pub const MIN_NODE: (u32, u32, u32) = (22, 18, 0);
/// The oldest Bun that the tools run on.
pub const MIN_BUN: (u32, u32, u32) = (1, 4, 5);

/// How long `--version` of a runtime may take.
const VERSION_TIMEOUT: Duration = Duration::from_secs(10);
/// Names a dotenv file does not set: they would load other code into a REPL.
const SKIPPED: [&str; 2] = ["NODE_OPTIONS", "BUN_OPTIONS"];
/// Files that declare Bun, and files that declare another package manager.
const BUN_LOCKS: [&str; 2] = ["bun.lock", "bun.lockb"];
const OTHER_LOCKS: [&str; 3] = ["package-lock.json", "pnpm-lock.yaml", "yarn.lock"];
/// Files that pin a Node version, in the order they win.
const PINS: [&str; 2] = [".nvmrc", ".node-version"];

/// The separator of the `PATH` entries of this platform.
const PATH_SEPARATOR: char = if cfg!(windows) { ';' } else { ':' };

/// The JSON of a file, or an empty value when it is missing or broken.
pub fn json(file: PathBuf) -> Value {
    vis_lang::fs::read(file)
        .ok()
        .and_then(|b| serde_json::from_slice(&b).ok())
        .unwrap_or_default()
}

/// The runtime that the project asks for: `auto` detects, else the request runs.
pub fn select(root: &Path, requested: &str) -> Result<&'static str> {
    match requested {
        "node" => return Ok("node"),
        "bun" => return Ok("bun"),
        "" | "auto" => (),
        _ => return Err(fault("runtime must be auto, node or bun")),
    }
    Ok(if detected(root) == "bun" {
        "bun"
    } else {
        "node"
    })
}

/// The runtime that `root` or its nearest parent up to the repository root declares.
fn detected(root: &Path) -> &'static str {
    for dir in root.ancestors() {
        if BUN_LOCKS.iter().any(|name| dir.join(name).entry_exists()) {
            return "bun";
        }
        let manifest = json(dir.join("package.json"));
        let manager = text(&manifest, "packageManager");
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
}

impl Launch {
    /// The variable that a run adds: the selected Node first on `PATH`.
    #[must_use]
    pub fn env(&self) -> Option<(&'static str, &str)> {
        (!self.path.is_empty()).then_some(("PATH", self.path.as_str()))
    }
}

/// The runtime `selected`, ready to run in `root`, with its version checked once.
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
            });
        };
        verify(cx, root, &check("Bun", "PATH", &bun, MIN_BUN, false)).await?;
        return Ok(Launch {
            binary: bun.to_string_lossy().into_owned(),
            path: String::new(),
        });
    }
    let (binary, source) = pinned(root, &nvm_home(), &current)?;
    verify(cx, root, &check("Node", &source, &binary, MIN_NODE, true)).await?;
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
    })
}

/// The command word of a REPL's runtime, without checking its version.
///
/// A REPL reads the version from its driver handshake; a test run uses
/// [`launch`], which refuses a runtime that is too old.
pub fn program(root: &Path, selected: &str) -> Result<String> {
    if selected != "node" {
        return Ok(selected.into());
    }
    let (binary, _) = pinned(root, &nvm_home(), &path_var())?;
    Ok(binary.to_string_lossy().into_owned())
}

/// The Node that `root` selects, and where it was named.
///
/// A `.nvmrc` wins over a `.node-version`, a pin wins over `PATH`, and `PATH`
/// wins over nvm's `default` alias. With no Node that this worker can see, the
/// name `node` is left to the shell's `PATH`.
fn pinned(root: &Path, home: &Path, path: &str) -> Result<(PathBuf, String)> {
    match pin_file(root) {
        Some(pin) => {
            let spec = read_spec(&pin).map_err(|error| {
                missing(format!(
                    "Cannot read the Node version in {}: {error}",
                    pin.display()
                ))
            })?;
            let binary = nvm_binary(home, &spec).ok_or_else(|| {
                let asked = if spec.is_empty() {
                    "(empty)".to_owned()
                } else {
                    format!("{spec:?}")
                };
                missing(format!(
                    "{} asks for Node {asked}, but it is not installed in {}.\
                     Check the version and run nvm install in the project.",
                    pin.display(),
                    home.display()
                ))
            })?;
            Ok((binary, pin_name(&pin)))
        }
        None => match which("node", path) {
            Some(binary) => Ok((absolute(&binary), "PATH".into())),
            None => Ok(match nvm_binary(home, "default") {
                Some(binary) => (binary, "nvm default".into()),
                None => (PathBuf::from("node"), "PATH".into()),
            }),
        },
    }
}

/// The nearest version file of `root` or a parent, up to the repository root.
fn pin_file(root: &Path) -> Option<PathBuf> {
    let mut fallback = None;
    for dir in root.ancestors() {
        let nvmrc = dir.join(PINS[0]);
        if nvmrc.file_exists() {
            return Some(nvmrc);
        }
        let node_version = dir.join(PINS[1]);
        if fallback.is_none() && node_version.file_exists() {
            fallback = Some(node_version);
        }
        if dir.join(".git").entry_exists() {
            break;
        }
    }
    fallback
}

/// The file name of a pin, as a result names it.
fn pin_name(pin: &Path) -> String {
    pin.file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_else(|| PINS[0].to_owned())
}

/// The version or alias that a version file names, without its comments.
fn read_spec(path: &Path) -> std::io::Result<String> {
    let raw = vis_lang::fs::read_to_string(path)?;
    Ok(raw
        .lines()
        .filter_map(|line| {
            let line = line.split('#').next().unwrap_or_default().trim();
            (!line.is_empty()).then(|| line.to_owned())
        })
        .collect::<Vec<_>>()
        .join(" "))
}

/// The directory that holds nvm's versions and aliases.
fn nvm_home() -> PathBuf {
    ["NVM_DIR", "NVM_HOME"]
        .into_iter()
        .find_map(|name| vis_lang::fs::var_os(name).map(PathBuf::from))
        .or_else(|| home().map(|home| home.join(".nvm")))
        .unwrap_or_else(|| PathBuf::from(".nvm"))
}

/// The home directory of the user that runs the worker.
fn home() -> Option<PathBuf> {
    let name = if cfg!(windows) { "USERPROFILE" } else { "HOME" };
    vis_lang::fs::var_os(name)
        .or_else(|| vis_lang::fs::var_os("HOME"))
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
}

/// The `PATH` that the worker runs with.
fn path_var() -> String {
    vis_lang::fs::var("PATH").unwrap_or_default()
}

/// The newest installed Node that `spec` names, or `None`.
///
/// `spec` is a full or partial version, `node`, `stable` or an nvm alias.
fn nvm_binary(home: &Path, spec: &str) -> Option<PathBuf> {
    let wanted = nvm_prefix(home, spec)?;
    let mut found: Option<(Vec<u32>, PathBuf)> = None;
    // nvm keeps its versions under `versions/node`; nvm-windows keeps them at home.
    for root in [home.join("versions").join("node"), home.to_path_buf()] {
        let Ok(entries) = vis_lang::fs::read_dir(&root) else {
            continue;
        };
        for entry in entries.flatten() {
            let Some(version) = release_parts(&entry.file_name().to_string_lossy()) else {
                continue;
            };
            if !version.starts_with(&wanted) {
                continue;
            }
            let Some(binary) = node_binary(&entry.path()) else {
                continue;
            };
            if found.as_ref().is_none_or(|(best, _)| version > *best) {
                found = Some((version, binary));
            }
        }
    }
    found.map(|(_, binary)| binary)
}

/// The version numbers that `spec` asks for, after following nvm aliases.
fn nvm_prefix(home: &Path, spec: &str) -> Option<Vec<u32>> {
    let mut spec = spec.trim().to_owned();
    let mut seen: Vec<String> = Vec::new();
    loop {
        if matches!(spec.as_str(), "node" | "stable") {
            return Some(Vec::new());
        }
        if let Some(parts) = prefix_parts(&spec) {
            return Some(parts);
        }
        if !alias(&spec) || seen.contains(&spec) {
            return None;
        }
        seen.push(spec.clone());
        spec = read_spec(&home.join("alias").join(&spec)).ok()?;
    }
}

/// Whether `name` is an nvm alias: `lts/iron`, `lts/*` or a plain name.
fn alias(name: &str) -> bool {
    fn simple(text: &str) -> bool {
        let mut chars = text.chars();
        let Some(first) = chars.next() else {
            return false;
        };
        (first.is_ascii_alphanumeric() || first == '_' || first == '-')
            && chars.all(|ch| ch.is_ascii_alphanumeric() || "._-".contains(ch))
    }
    simple(name)
        || name
            .strip_prefix("lts/")
            .is_some_and(|rest| rest == "*" || simple(rest))
}

/// The `node` binary inside one installed version directory.
fn node_binary(dir: &Path) -> Option<PathBuf> {
    let names: [&str; 2] = if cfg!(windows) {
        ["node.exe", "node.cmd"]
    } else {
        ["node", "node.exe"]
    };
    ["bin", ""].into_iter().find_map(|sub| {
        names
            .iter()
            .map(|name| dir.join(sub).join(name))
            .find(|path| executable(path))
    })
}

/// Whether `path` is a program that this platform can start.
fn executable(path: &Path) -> bool {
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
fn which(name: &str, path: &str) -> Option<PathBuf> {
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
        .find_map(|dir| {
            names
                .iter()
                .map(|name| Path::new(dir).join(name))
                .find(|candidate| executable(candidate))
        })
}

/// `path` with its relative parts settled, without asking the file system.
fn absolute(path: &Path) -> PathBuf {
    std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf())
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

/// The numbers of a pin, such as `24.11`, `v24` or `24`, or `None`.
fn prefix_parts(spec: &str) -> Option<Vec<u32>> {
    let spec = spec.trim().strip_prefix('v').unwrap_or(spec.trim());
    let parts: Vec<u32> = spec
        .split('.')
        .map(str::parse::<u32>)
        .collect::<std::result::Result<Vec<_>, _>>()
        .ok()?;
    (1..=3).contains(&parts.len()).then_some(parts)
}

/// One version check: what to run, what it is and the oldest release that fits.
struct Check<'a> {
    label: &'a str,
    source: &'a str,
    binary: &'a Path,
    minimum: (u32, u32, u32),
    /// Whether the runtime names its versions with a `v`, as Node does.
    asked_for_v: bool,
}

/// A check of `binary`, which `source` named.
fn check<'a>(
    label: &'a str,
    source: &'a str,
    binary: &'a Path,
    minimum: (u32, u32, u32),
    asked_for_v: bool,
) -> Check<'a> {
    Check {
        label,
        source,
        binary,
        minimum,
        asked_for_v,
    }
}

/// Why the `--version` answer of a runtime is unusable, or `None` when it fits.
fn version_problem(answer: &str, check: &Check<'_>) -> Option<String> {
    let version = answer.trim();
    let location = format!("{} ({})", check.binary.display(), check.source);
    if release_parts(version).is_none() || (check.asked_for_v && !version.starts_with('v')) {
        return Some(format!(
            "{location} did not report a {} version.",
            check.label
        ));
    }
    let numbers = release_parts(version).unwrap_or_default();
    let minimum = check.minimum;
    let wanted = vec![minimum.0, minimum.1, minimum.2];
    (numbers < wanted).then(|| {
        format!(
            "{} {version} from {} ({}) is too old. Use {} {}.{}.{} or newer.",
            check.label,
            check.source,
            check.binary.display(),
            check.label,
            minimum.0,
            minimum.1,
            minimum.2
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

/// The `--version` answer of `check`, refused when the runtime is missing, old
/// or wrong. A success is remembered, so a shell starts once per binary.
async fn verify(cx: &CallContext, root: &Path, check: &Check<'_>) -> Result<()> {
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
    .env("PATH", prepend_path(&path_var(), &dir))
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

/// The built Nest entry that a REPL loads, and whether it runs the app's `init`.
///
/// `null` when `nest` is empty, so that the REPL is a plain one.
pub fn profile(root: &Path, args: &Value) -> Result<Value> {
    let wanted = text(args, "nest");
    if wanted.is_empty() {
        return Ok(Value::Null);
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
    Ok(serde_json::json!({"kind":"nest","entry":entry,"init":args["init"]==true}))
}

/// The newer of the two entries that `nest build` can write.
fn nest_entry(root: &Path) -> Result<PathBuf> {
    let config = json(root.join("nest-cli.json"));
    let choice = |key: &str, fallback: &str| {
        config
            .get(key)
            .and_then(Value::as_str)
            .filter(|value| !value.is_empty())
            .unwrap_or(fallback)
            .to_owned()
    };
    let entry = format!("{}.js", choice("entryFile", "main"));
    let source_root = choice("sourceRoot", "src");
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
        if SKIPPED.contains(&name) {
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

    /// One Node that nvm has installed: its version directory and binary.
    fn installed(home: &Path, version: &str) -> PathBuf {
        let dir = home.join("versions").join("node").join(version);
        tool(&dir.join("bin"), node_name());
        dir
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
        let built = profile(tree.path(), &serde_json::json!({"nest": "auto"})).expect("a profile");
        assert_eq!(built["kind"], "nest");
        assert_eq!(built["init"], false);
        let entry = Path::new(built["entry"].as_str().expect("an entry"));
        assert_eq!(entry, settle(&newer), "the newer build wins");
        assert_ne!(entry, settle(&older));

        std::fs::remove_file(&newer).expect("one build");
        let only = profile(tree.path(), &serde_json::json!({"nest": "auto"})).expect("a profile");
        assert_eq!(
            Path::new(only["entry"].as_str().expect("an entry")),
            settle(&older)
        );
    }

    #[test]
    fn nest_cli_names_the_entry_and_the_source_root() {
        let tree = Tree::new("nest-cli");
        tree.file(
            "nest-cli.json",
            r#"{"entryFile": "bootstrap", "sourceRoot": "apps/api/src"}"#,
        );
        let built = tree.file("dist/apps/api/src/bootstrap.js", "");
        let found = profile(
            tree.path(),
            &serde_json::json!({"nest": "auto", "init": true}),
        )
        .expect("a profile");
        assert_eq!(
            Path::new(found["entry"].as_str().expect("an entry")),
            settle(&built)
        );
        assert_eq!(found["init"], true);
    }

    #[test]
    fn a_missing_build_names_both_layouts() {
        let tree = Tree::new("nest-missing");
        let refused = reason(
            profile(tree.path(), &serde_json::json!({"nest": "auto"})).expect_err("a refusal"),
        );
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
        let chosen = profile(
            tree.path(),
            &serde_json::json!({"nest": "dist/worker/main.js"}),
        )
        .expect("a profile");
        assert_eq!(
            Path::new(chosen["entry"].as_str().expect("an entry")),
            settle(&named)
        );

        let refused = reason(
            profile(tree.path(), &serde_json::json!({"nest": "dist/gone.js"}))
                .expect_err("a refusal"),
        );
        assert!(refused.contains("dist/gone.js"), "{refused}");
        assert!(refused.contains("does not exist"), "{refused}");
    }

    #[test]
    fn no_nest_means_no_profile() {
        let tree = Tree::new("nest-empty");
        assert_eq!(
            profile(tree.path(), &serde_json::json!({})).expect("no profile"),
            Value::Null
        );
    }

    #[test]
    fn a_pin_names_an_installed_release() {
        let tree = Tree::new("pin-exact");
        let home = tree.sub("home");
        installed(&home, "v22.18.0");
        let wanted = installed(&home, "v24.11.0");
        tree.file(".nvmrc", "v24.11.0\n");
        let (binary, source) = pinned(tree.path(), &home, "").expect("a Node");
        assert_eq!(binary, wanted.join("bin").join(node_name()));
        assert_eq!(source, ".nvmrc");
    }

    #[test]
    fn a_partial_pin_takes_the_newest_match() {
        for spec in ["24", "24.11", "v24.11"] {
            let tree = Tree::new("pin-partial");
            let home = tree.sub("home");
            installed(&home, "v24.9.0");
            let newest = installed(&home, "v24.11.0");
            installed(&home, "v24.10.1");
            installed(&home, "v26.1.0");
            tree.file(".nvmrc", &format!("{spec} # the project's line\n"));
            let (binary, _) = pinned(tree.path(), &home, "").expect("a Node");
            assert_eq!(binary, newest.join("bin").join(node_name()), "{spec}");
        }
    }

    #[test]
    fn an_nvm_alias_is_followed() {
        let tree = Tree::new("pin-alias");
        let home = tree.sub("home");
        let wanted = installed(&home, "v24.11.0");
        installed(&home, "v26.1.0");
        tree.file("home/alias/lts-iron", "24.11.0\n");
        tree.file("home/alias/lts/iron", "lts-iron\n");
        tree.file(".nvmrc", "lts/iron\n");
        let (binary, source) = pinned(tree.path(), &home, "").expect("a Node");
        assert_eq!(binary, wanted.join("bin").join(node_name()));
        assert_eq!(source, ".nvmrc");
    }

    #[test]
    fn a_default_alias_and_stable_name_every_installed_release() {
        let tree = Tree::new("pin-default");
        let home = tree.sub("home");
        let newest = installed(&home, "v26.1.0");
        installed(&home, "v22.18.0");
        for spec in ["node", "stable"] {
            tree.file(".nvmrc", spec);
            let (binary, _) = pinned(tree.path(), &home, "").expect("a Node");
            assert_eq!(binary, newest.join("bin").join(node_name()), "{spec}");
        }
    }

    #[test]
    fn a_pin_that_is_not_installed_names_the_file_and_the_home() {
        let tree = Tree::new("pin-missing");
        let home = tree.sub("home");
        installed(&home, "v22.18.0");
        let pin = tree.file(".nvmrc", "v24.11.0");
        let refused = reason(pinned(tree.path(), &home, "").expect_err("a refusal"));
        assert!(refused.contains(&pin.display().to_string()), "{refused}");
        assert!(refused.contains("\"v24.11.0\""), "{refused}");
        assert!(refused.contains(&home.display().to_string()), "{refused}");
        assert!(refused.contains("nvm install"), "{refused}");
    }

    #[test]
    fn a_node_version_file_is_the_fallback() {
        let tree = Tree::new("pin-node-version");
        let home = tree.sub("home");
        let near = installed(&home, "v24.11.0");
        installed(&home, "v26.1.0");
        tree.file("app/.node-version", "24.11.0\n");
        let app = tree.path().join("app");
        let (binary, source) = pinned(&app, &home, "").expect("a Node");
        assert_eq!(binary, near.join("bin").join(node_name()));
        assert_eq!(source, ".node-version");
    }

    #[test]
    fn an_nvmrc_wins_over_a_nearer_node_version() {
        let tree = Tree::new("pin-nvmrc");
        let home = tree.sub("home");
        let pinned_version = installed(&home, "v22.18.0");
        installed(&home, "v26.1.0");
        tree.file(".nvmrc", "22.18.0\n");
        tree.file("app/.node-version", "26.1.0\n");
        let app = tree.path().join("app");
        let (binary, source) = pinned(&app, &home, ".nvmrc").expect("a Node");
        assert_eq!(binary, pinned_version.join("bin").join(node_name()));
        assert_eq!(source, ".nvmrc");
    }

    #[test]
    fn a_pin_above_the_repository_root_is_ignored() {
        let tree = Tree::new("pin-above-repo");
        let home = tree.sub("home");
        installed(&home, "v24.11.0");
        tree.file(".nvmrc", "v24.11.0\n");
        std::fs::create_dir_all(tree.path().join("repo/.git")).expect("a repository");
        let app = tree.sub("repo/app");
        let bin = tree.sub("bin");
        let on_path = tool(&bin, node_name());
        let (binary, source) = pinned(&app, &home, &bin.to_string_lossy()).expect("a Node");
        assert_eq!(binary, on_path);
        assert_eq!(source, "PATH");
    }

    #[test]
    fn path_names_the_node_when_nothing_is_pinned() {
        let tree = Tree::new("pin-path");
        let home = tree.sub("home");
        installed(&home, "v22.18.0");
        let bin = tree.sub("bin");
        let on_path = tool(&bin, node_name());
        let empty = tree.path().join("empty");
        let path = format!("{}{PATH_SEPARATOR}{}", empty.display(), bin.display());
        let (binary, source) = pinned(tree.path(), &home, &path).expect("a Node");
        assert_eq!(binary, on_path);
        assert_eq!(source, "PATH");
    }

    #[test]
    fn the_nvm_default_alias_is_the_last_resort() {
        let tree = Tree::new("pin-last-resort");
        let home = tree.sub("home");
        let wanted = installed(&home, "v24.11.0");
        tree.file("home/alias/default", "24.11.0\n");
        let (binary, source) = pinned(tree.path(), &home, "").expect("a Node");
        assert_eq!(binary, wanted.join("bin").join(node_name()));
        assert_eq!(source, "nvm default");
    }

    #[test]
    fn a_node_that_only_the_shell_knows_is_named_literally() {
        // The worker's PATH may differ from the jail's, so the name is left to the shell.
        let tree = Tree::new("pin-nothing");
        let home = tree.sub("home");
        let (binary, source) = pinned(tree.path(), &home, "").expect("a Node");
        assert_eq!(binary, PathBuf::from("node"));
        assert_eq!(source, "PATH");
    }

    /// The check of one Node, for a `--version` answer.
    fn node_check() -> Check<'static> {
        check(
            "Node",
            ".nvmrc",
            Path::new("/nvm/v24.11.0/bin/node"),
            MIN_NODE,
            true,
        )
    }

    #[test]
    fn a_release_that_is_old_enough_fits() {
        assert_eq!(version_problem("v24.11.0\n", &node_check()), None);
        assert_eq!(version_problem(" v22.18.0 ", &node_check()), None);
    }

    #[test]
    fn an_old_release_is_refused_by_name() {
        let refused = version_problem("v22.17.0", &node_check()).expect("a refusal");
        assert!(refused.contains("Node v22.17.0 from .nvmrc"), "{refused}");
        assert!(refused.contains("/nvm/v24.11.0/bin/node"), "{refused}");
        assert!(refused.contains("Use Node 22.18.0 or newer"), "{refused}");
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
        let bun = check("Bun", "PATH", Path::new("/usr/bin/bun"), MIN_BUN, false);
        assert_eq!(version_problem("1.4.5", &bun), None);
        assert!(
            version_problem("1.4.4", &bun)
                .expect("a refusal")
                .contains("Use Bun 1.4.5 or newer")
        );
    }

    #[test]
    fn the_selected_node_goes_first_on_path() {
        let current = format!("a{PATH_SEPARATOR}b");
        assert_eq!(
            prepend_path(&current, "/nvm/v24.11.0/bin"),
            format!("/nvm/v24.11.0/bin{PATH_SEPARATOR}a{PATH_SEPARATOR}b")
        );
        assert_eq!(prepend_path("", "/nvm/bin"), "/nvm/bin");
    }

    #[test]
    fn a_launch_offers_its_path_only_when_it_adds_one() {
        let launch = Launch {
            binary: "/nvm/v24.11.0/bin/node".into(),
            path: prepend_path("a", "/nvm/v24.11.0/bin"),
        };
        assert_eq!(
            launch.env(),
            Some((
                "PATH",
                format!("/nvm/v24.11.0/bin{PATH_SEPARATOR}a").as_str()
            ))
        );
        let bun = Launch {
            path: String::new(),
            ..launch
        };
        assert_eq!(bun.env(), None);
    }

    #[test]
    fn a_version_that_a_binary_already_answered_is_not_asked_again() {
        let tree = Tree::new("version-cache");
        let binary = tool(&tree.sub("bin"), node_name());
        let check = check("Node", "PATH", &binary, MIN_NODE, true);
        assert_eq!(remembered(&check), None, "the first run asks");
        remember(&check, "v24.11.0");
        assert_eq!(remembered(&check).as_deref(), Some("v24.11.0"));
        // A rewritten binary is another Node, so it is asked again.
        std::thread::sleep(std::time::Duration::from_millis(1100));
        tool(&tree.sub("bin"), node_name());
        assert_eq!(remembered(&check), None);
    }

    #[test]
    fn an_alias_is_a_name_or_an_lts_line() {
        for name in [
            "lts/iron", "lts/*", "node", "stable", "24.11.0", "_mine", "my-alias",
        ] {
            assert!(alias(name), "{name} is an alias");
        }
        for name in ["", "/abs", "lts/", "lts//x", "has space", "*", "a/b"] {
            assert!(!alias(name), "{name} is no alias");
        }
    }
}
