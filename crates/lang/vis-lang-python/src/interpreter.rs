//! Which Python runs the project: its own virtualenv, Poetry, uv, or the system one.
//!
//! The project's own interpreter wins, so tests import the project's packages and
//! not the worker's. A bare directory still works through the newest Python 3.12
//! or newer that the session `PATH` has, as a real path that a jail can run.

use std::{
    collections::BTreeSet,
    ffi::OsStr,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use vis_extension::CallContext;

use crate::{errors, shell};

/// How long one probe of an interpreter may take.
pub const PROBE_TIMEOUT: Duration = Duration::from_secs(5);
/// The oldest Python the tools support.
pub const OLDEST_MINOR: u32 = 12;
/// Directories to search when `PATH` misses them: launchd leaves out Homebrew,
/// and a jailed worker may get no `PATH` at all.
const EXTRA_DIRECTORIES: [&str; 3] = ["/opt/homebrew/bin", "/usr/local/bin", "/usr/bin"];

/// What the project directory offers, before a probe runs.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Facts {
    /// Absolute interpreter of a project virtualenv, never resolved.
    pub venv: Option<PathBuf>,
    /// Whether the project holds a `poetry.lock`.
    pub poetry_lock: bool,
    /// Poetry on `PATH`.
    pub poetry: Option<String>,
    /// A `uv.lock`, or a real `[tool.uv]` table.
    pub is_uv: bool,
    /// uv on `PATH`.
    pub uv: Option<String>,
}

/// The interpreter a project selects, in the order the tools try them.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Choice {
    /// The project's own virtualenv.
    Venv,
    /// `poetry run python`, which installs on demand.
    PoetryRun,
    /// The interpreter `poetry env info --executable` names.
    PoetryEnv,
    /// `uv run python`, which installs on demand.
    UvRun,
    /// A supported system Python.
    System,
}

/// The choice for `facts`. Poetry and uv install on demand, so a project that
/// cannot sync goes through a probe of Poetry's environment instead.
#[must_use]
pub fn choose(facts: &Facts, can_sync: bool) -> Choice {
    if facts.venv.is_some() {
        return Choice::Venv;
    }
    if facts.poetry_lock && facts.poetry.is_some() {
        return if can_sync {
            Choice::PoetryRun
        } else {
            Choice::PoetryEnv
        };
    }
    if can_sync && facts.is_uv && facts.uv.is_some() {
        return Choice::UvRun;
    }
    Choice::System
}

/// The interpreter of a project-local virtualenv, at an absolute path.
///
/// Never resolved: `.venv/bin/python3` is a link chain that ends at the base
/// installation, and following it leaves the virtualenv.
#[must_use]
pub fn venv_python(root: &Path) -> Option<PathBuf> {
    let names = [
        "bin/python",
        "bin/python3",
        "Scripts/python.exe",
        "Scripts/python3.exe",
    ];
    for venv in [".venv", "venv"] {
        for name in names {
            let candidate = root.join(venv).join(name);
            if candidate.file_exists() {
                return Some(candidate);
            }
        }
    }
    None
}

/// A `uv.lock`, or a real `[tool.uv]` table in `pyproject.toml`.
///
/// The table is read from its header line, so `[tool.uvicorn]` and a commented
/// out `[tool.uv]` are not a uv project.
#[must_use]
pub fn is_uv_marked(root: &Path, pyproject: &str) -> bool {
    if root.join("uv.lock").file_exists() {
        return true;
    }
    pyproject.lines().map(str::trim).any(|line| {
        !line.starts_with('#') && (line.starts_with("[tool.uv]") || line.starts_with("[tool.uv."))
    })
}

/// Every executable Python 3 candidate on `path`, newest version first.
///
/// A directory inside a virtualenv is skipped: its interpreter belongs to an
/// activated environment, not to the person's tools.
#[must_use]
pub fn system_candidates(path: &OsStr) -> Vec<PathBuf> {
    let mut directories: Vec<PathBuf> = std::env::split_paths(path)
        .filter(|directory| directory.is_absolute())
        .filter(|directory| {
            !directory
                .parent()
                .is_some_and(|parent| parent.join("pyvenv.cfg").file_exists())
        })
        .collect();
    for extra in EXTRA_DIRECTORIES {
        directories.push(PathBuf::from(extra));
    }
    #[cfg(windows)]
    for root in windows_roots() {
        directories.extend(install_dirs(&root));
    }
    if let Ok(versions) = vis_lang::fs::read_dir("/Library/Frameworks/Python.framework/Versions") {
        let mut bins: Vec<PathBuf> = versions
            .filter_map(Result::ok)
            .map(|entry| entry.path().join("bin"))
            .collect();
        bins.sort();
        bins.reverse();
        directories.extend(bins);
    }
    let mut found = Vec::new();
    let mut seen = BTreeSet::new();
    for directory in directories {
        for candidate in names_in(&directory) {
            let key = vis_lang::fs::canonicalize(&candidate).unwrap_or_else(|_| candidate.clone());
            if candidate.file_exists() && seen.insert(key) {
                found.push(candidate);
            }
        }
    }
    found
}

/// Where the python.org installer puts Python on Windows: all users first,
/// since a Windows jail runs only those, then the current user.
#[cfg(windows)]
fn windows_roots() -> Vec<PathBuf> {
    let program_files = vis_lang::fs::var_os("ProgramFiles")
        .map_or_else(|| PathBuf::from(r"C:\Program Files"), PathBuf::from);
    let mut roots = vec![program_files];
    if let Some(local) = vis_lang::fs::var_os("LOCALAPPDATA") {
        roots.push(PathBuf::from(local).join("Programs").join("Python"));
    }
    roots
}

/// The `Python3NN` folders in `root`, newest first.
#[cfg_attr(
    all(not(windows), not(test)),
    expect(dead_code, reason = "only Windows has this install layout")
)]
fn install_dirs(root: &Path) -> Vec<PathBuf> {
    let mut found: Vec<(u32, PathBuf)> = vis_lang::fs::read_dir(root)
        .map(|entries| {
            entries
                .filter_map(Result::ok)
                .filter_map(|entry| {
                    let name = entry.file_name().to_string_lossy().to_ascii_lowercase();
                    let minor = name.strip_prefix("python3")?.parse().ok()?;
                    Some((minor, entry.path()))
                })
                .collect()
        })
        .unwrap_or_default();
    found.sort_by_key(|entry| std::cmp::Reverse(entry.0));
    found.into_iter().map(|(_, path)| path).collect()
}

/// `python3`, `python3.exe` and every `python3.N` in `directory`, newest first.
fn names_in(directory: &Path) -> Vec<PathBuf> {
    let mut versioned: Vec<(u32, PathBuf)> = match vis_lang::fs::read_dir(directory) {
        Ok(entries) => entries
            .filter_map(Result::ok)
            .filter_map(|entry| {
                let name = entry.file_name().to_string_lossy().into_owned();
                minor_of_path(&name).map(|minor| (minor, entry.path()))
            })
            .collect(),
        Err(_) => Vec::new(),
    };
    versioned.sort_by_key(|entry| std::cmp::Reverse(entry.0));
    let plain = [
        directory.join("python3"),
        directory.join("python3.exe"),
        directory.join("python.exe"),
    ];
    plain
        .into_iter()
        .chain(versioned.into_iter().map(|(_, path)| path))
        .collect()
}

/// The minor version that `python3.N` names, or `None` for another name.
fn minor_of_path(name: &str) -> Option<u32> {
    let version = name.strip_prefix("python3.")?.trim_end_matches(".exe");
    if version.is_empty() || !version.chars().all(|ch| ch.is_ascii_digit()) {
        return None;
    }
    version.parse().ok()
}

/// The argv prefix that launches the project's interpreter.
///
/// # Errors
/// No supported interpreter exists, or the host refused a probe.
pub async fn command(cx: &CallContext, root: &Path) -> Result<Vec<String>, vis_extension::Error> {
    command_with(cx, root, false).await
}

/// The argv prefix, choosing a launcher only when `can_sync` allows an installer.
///
/// # Errors
/// No supported interpreter exists, or the host refused a probe.
pub async fn command_with(
    cx: &CallContext,
    root: &Path,
    can_sync: bool,
) -> Result<Vec<String>, vis_extension::Error> {
    let facts = facts(cx, root).await?;
    let words = |path: &str, rest: &[&str]| {
        std::iter::once(path.to_owned())
            .chain(rest.iter().map(|word| (*word).to_owned()))
            .collect::<Vec<_>>()
    };
    match choose(&facts, can_sync) {
        Choice::Venv => Ok(vec![
            facts
                .venv
                .ok_or_else(no_python)?
                .to_string_lossy()
                .into_owned(),
        ]),
        Choice::PoetryRun => Ok(words(
            facts.poetry.as_deref().ok_or_else(no_python)?,
            &["run", "python"],
        )),
        Choice::PoetryEnv => match poetry_executable(cx, root, facts.poetry.as_deref()).await? {
            Some(executable) => Ok(vec![executable]),
            None => system_python(cx, root).await,
        },
        Choice::UvRun => Ok(words(
            facts.uv.as_deref().ok_or_else(no_python)?,
            &["run", "python"],
        )),
        Choice::System => system_python(cx, root).await,
    }
}

pub(crate) async fn facts(cx: &CallContext, root: &Path) -> Result<Facts, vis_extension::Error> {
    if let Some(venv) = venv_python(root) {
        return Ok(Facts {
            venv: Some(venv),
            ..Facts::default()
        });
    }
    let poetry_lock = root.join("poetry.lock").file_exists();
    let poetry = if poetry_lock {
        shell::which(cx, "poetry").await?
    } else {
        None
    };
    let pyproject = vis_lang::fs::read_to_string(root.join("pyproject.toml")).unwrap_or_default();
    let is_uv = is_uv_marked(root, &pyproject);
    let uv = if is_uv && poetry.is_none() {
        shell::which(cx, "uv").await?
    } else {
        None
    };
    Ok(Facts {
        venv: None,
        poetry_lock,
        poetry,
        is_uv,
        uv,
    })
}

async fn poetry_executable(
    cx: &CallContext,
    root: &Path,
    poetry: Option<&str>,
) -> Result<Option<String>, vis_extension::Error> {
    let Some(poetry) = poetry else {
        return Ok(None);
    };
    let done = vis_lang::run(cx, [poetry, "env", "info", "--executable"])
        .cwd(root)
        .timeout(PROBE_TIMEOUT)
        .await?;
    let executable = done.out.trim();
    Ok(done
        .is_ok()
        .then_some(executable)
        .filter(|path| Path::new(path).is_absolute() && Path::new(path).file_exists())
        .map(str::to_owned))
}

/// A system Python 3.12 or newer, as a real path that a jail can run.
///
/// # Errors
/// No candidate answers, or the host refused a probe.
pub async fn system_python(
    cx: &CallContext,
    root: &Path,
) -> Result<Vec<String>, vis_extension::Error> {
    let path = vis_lang::fs::var_os("PATH").unwrap_or_default();
    let probe = format!("import sys; sys.exit(sys.version_info < (3, {OLDEST_MINOR}))");
    for candidate in system_candidates(&path) {
        // Windows has no interpreter links to resolve, and a verbatim path
        // or a denied final-path query in the jail would only get in the way.
        #[cfg(windows)]
        let real = candidate;
        #[cfg(not(windows))]
        let real = vis_lang::fs::canonicalize(&candidate).unwrap_or(candidate);
        let call = vis_lang::run(
            cx,
            [
                real.to_string_lossy().into_owned(),
                "-I".into(),
                "-S".into(),
                "-c".into(),
                probe.clone(),
            ],
        )
        .cwd(root)
        .timeout(PROBE_TIMEOUT);
        if call.await.is_ok_and(|done| done.is_ok()) {
            return Ok(vec![real.to_string_lossy().into_owned()]);
        }
    }
    Err(no_python())
}

fn no_python() -> vis_extension::Error {
    errors::missing(format!(
        "Python 3.{} or newer is required. Install python3 or create a project .venv.",
        OLDEST_MINOR
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[expect(
        clippy::fn_params_excessive_bools,
        reason = "each flag is one independent project fact"
    )]
    fn facts(venv: bool, poetry_lock: bool, poetry: bool, is_uv: bool, uv: bool) -> Facts {
        Facts {
            venv: venv.then(|| PathBuf::from("/p/.venv/bin/python")),
            poetry_lock,
            poetry: poetry.then(|| "/usr/bin/poetry".to_owned()),
            is_uv,
            uv: uv.then(|| "/usr/bin/uv".to_owned()),
        }
    }

    // User report: on Windows py.run_tests said "Python 3.12 or newer is
    // required" with Python 3.13 installed in Program Files.
    #[test]
    fn windows_installs_are_found_newest_first() {
        let root = std::env::temp_dir().join(format!("lp-win-py-{}", std::process::id()));
        for name in ["Python312", "Python313", "Python27", "Notes"] {
            std::fs::create_dir_all(root.join(name)).unwrap();
        }
        let found = install_dirs(&root);
        let _ = std::fs::remove_dir_all(&root);
        assert_eq!(found, [root.join("Python313"), root.join("Python312")]);
    }

    #[test]
    fn the_project_interpreter_wins_over_every_launcher() {
        assert_eq!(
            choose(&facts(true, true, true, true, true), true),
            Choice::Venv
        );
        assert_eq!(
            choose(&facts(false, true, true, true, true), true),
            Choice::PoetryRun
        );
        assert_eq!(
            choose(&facts(false, true, true, true, true), false),
            Choice::PoetryEnv
        );
        assert_eq!(
            choose(&facts(false, false, false, true, true), true),
            Choice::UvRun
        );
        assert_eq!(
            choose(&facts(false, false, false, true, true), false),
            Choice::System
        );
        assert_eq!(
            choose(&facts(false, false, false, false, false), true),
            Choice::System
        );
        assert_eq!(
            choose(&facts(false, true, false, false, false), true),
            Choice::System
        );
    }

    #[test]
    fn a_virtualenv_is_read_before_it_is_resolved() {
        let dir = std::env::temp_dir().join(format!("vis-lang-python-venv-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(dir.join(".venv/bin")).unwrap();
        std::fs::write(dir.join(".venv/bin/python"), "").unwrap();
        assert_eq!(venv_python(&dir), Some(dir.join(".venv/bin/python")));
        std::fs::remove_dir_all(&dir).ok();
        assert_eq!(venv_python(&dir), None);
    }

    #[test]
    fn only_a_real_uv_table_names_a_uv_project() {
        let dir = std::env::temp_dir().join(format!("vis-lang-python-uv-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(&dir).unwrap();
        assert!(!is_uv_marked(&dir, "[tool.uvicorn]\nname = 'x'\n"));
        assert!(!is_uv_marked(&dir, "# [tool.uv]\n"));
        assert!(is_uv_marked(&dir, "[tool.uv]\n"));
        assert!(is_uv_marked(&dir, "[project]\n\n[tool.uv.sources]\n"));
        std::fs::write(dir.join("uv.lock"), "").unwrap();
        assert!(is_uv_marked(&dir, ""));
        std::fs::remove_dir_all(&dir).ok();
    }

    #[test]
    fn a_version_suffix_names_a_python_and_a_plain_name_does_not() {
        assert_eq!(minor_of_path("python3.13"), Some(13));
        assert_eq!(minor_of_path("python3"), None);
        assert_eq!(minor_of_path("python3.13.exe"), Some(13));
        assert_eq!(minor_of_path("python3.latest"), None);
    }
}
