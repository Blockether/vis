//! Which Python runs the project: its own virtualenv, the one of Poetry, or the system one.
//!
//! The project's own interpreter wins, so tests import the project's packages and
//! not the worker's. A bare directory still works through the newest Python 3.12
//! or newer that the session `PATH` has, as a real path that a jail can run.

use std::{
    cell::RefCell,
    collections::BTreeSet,
    ffi::OsStr,
    path::{Path, PathBuf},
    time::Duration,
};
use vis_lang::fs::PathExt as _;

use vis_extension::CallContext;

use crate::{
    environment, errors,
    manifest::Manifest,
    version::{Version, Wanted},
};

/// How long one probe of an interpreter may take.
pub const PROBE_TIMEOUT: Duration = Duration::from_secs(5);
/// The oldest Python the tools support.
pub const OLDEST_MINOR: u32 = 12;
thread_local! {
    // A worker has one thread and one PATH, so one search for each request is enough.
    static SYSTEM: RefCell<Vec<Known>> = const { RefCell::new(Vec::new()) };
}

/// The answer of one search for a system Python.
struct Known {
    wanted: Wanted,
    /// The project, when a shim decides.
    place: PathBuf,
    chosen: Chosen,
}

/// Directories to search when `PATH` misses them: launchd leaves out Homebrew,
/// and a jailed worker may get no `PATH` at all.
const EXTRA_DIRECTORIES: [&str; 3] = ["/opt/homebrew/bin", "/usr/local/bin", "/usr/bin"];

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

/// The interpreter of a call, and how its text names it.
#[derive(Clone, Debug)]
pub struct Chosen {
    /// The absolute path of the program.
    pub python: PathBuf,
    /// `Python 3.14 from .venv`.
    pub label: String,
}

impl Chosen {
    /// The Python of the environment in `folder`. `place` names that folder.
    pub(crate) fn of_environment(python: PathBuf, folder: &Path, place: &str) -> Self {
        let version = Version::of_environment(folder);
        let version = version.map_or_else(String::new, |version| format!(" {}", version.short()));
        Self {
            python,
            label: format!("Python{version} from {place}"),
        }
    }

    /// Say why the project gets this Python.
    #[must_use]
    pub(crate) fn because(mut self, why: &str) -> Self {
        self.label = format!("{}: {why}", self.label);
        self
    }

    /// The argv prefix that launches it.
    #[must_use]
    pub fn argv(&self) -> Vec<String> {
        vec![self.python.to_string_lossy().into_owned()]
    }
}

/// The argv prefix that launches the project's interpreter, without an install.
///
/// # Errors
/// No supported interpreter exists, or the host refused a probe.
pub async fn command(cx: &CallContext, root: &Path) -> Result<Vec<String>, vis_extension::Error> {
    Ok(choose(cx, root).await?.argv())
}

/// The interpreter of the project at `root`, without an install.
///
/// # Errors
/// No supported interpreter exists, or the host refused a probe.
pub async fn choose(cx: &CallContext, root: &Path) -> Result<Chosen, vis_extension::Error> {
    if let Some(own) = environment::own_python(root) {
        return Ok(own);
    }
    if root.join("poetry.lock").file_exists()
        && let Some(python) = environment::poetry_python(cx, root).await?
    {
        return Ok(python);
    }
    let wanted = Wanted::at(root, &Manifest::read(root));
    match system_python(cx, root, &wanted).await {
        Err(_) if !wanted.is_free() => {
            let why = format!("no installed Python fits {}", wanted.text());
            let any = system_python(cx, root, &Wanted::default()).await?;
            Ok(any.because(&why))
        }
        found => found,
    }
}

/// One Python to try.
struct Candidate {
    path: PathBuf,
    /// The active environment. Its link must stay a link: the target is another environment.
    active: Option<PathBuf>,
}

/// The folder of pyenv, mise or asdf whose programs start the version for the current folder.
fn is_shim(path: &Path) -> bool {
    path.parent()
        .is_some_and(|folder| folder.ends_with("shims"))
}

/// The active environment, the Pythons on `path`, and those of the version managers.
fn candidates(path: &OsStr, wanted: &Wanted) -> Vec<Candidate> {
    let installed = wanted
        .installed()
        .into_iter()
        .map(|path| Candidate { path, active: None });
    if wanted.is_named() {
        return installed.collect();
    }
    let active = ["VIRTUAL_ENV", "CONDA_PREFIX"]
        .into_iter()
        .filter_map(vis_lang::fs::var_os)
        .map(PathBuf::from)
        .filter_map(|folder| {
            Some(Candidate {
                path: environment::python_in(&folder)?,
                active: Some(folder),
            })
        });
    let system = system_candidates(path)
        .into_iter()
        .map(|path| Candidate { path, active: None });
    active.chain(system).chain(installed).collect()
}

/// The version of a candidate, and the program to start.
async fn probe(cx: &CallContext, root: &Path, tried: &Candidate) -> Option<(Version, PathBuf)> {
    const PROBE: &str =
        "import sys; print('.'.join(map(str, sys.version_info[:3]))); print(sys.executable)";
    let is_shim = is_shim(&tried.path);
    // Windows has no interpreter links to resolve, and a verbatim path or a denied
    // final-path query in the jail would only get in the way.
    let python = match vis_lang::fs::canonicalize(&tried.path) {
        Ok(real) if !cfg!(windows) && !is_shim && tried.active.is_none() => real,
        _ => tried.path.clone(),
    };
    let done = vis_lang::run(cx, [&*python.to_string_lossy(), "-I", "-S", "-c", PROBE])
        .cwd(root)
        .timeout(PROBE_TIMEOUT)
        .await
        .ok()
        .filter(vis_lang::ToolRun::is_ok)?;
    let mut lines = done.out.lines();
    let version = Version::read(lines.next()?)?;
    let real = lines.next().map(PathBuf::from).filter(|_| is_shim);
    Some((version, real.unwrap_or(python)))
}

/// The Python that a project without a virtualenv gets: the active virtualenv or Conda
/// environment when the host shows one, else a system Python, as a real path that a jail
/// can run. It is 3.12 or newer, unless only an older one fits the project.
///
/// # Errors
/// No candidate answers and fits, or the host refused a probe.
pub(crate) async fn system_python(
    cx: &CallContext,
    root: &Path,
    wanted: &Wanted,
) -> Result<Chosen, vis_extension::Error> {
    let path = vis_lang::fs::var_os("PATH").unwrap_or_default();
    // A shim gives each folder its own version.
    let has_shims = std::env::split_paths(&path).any(|folder| folder.ends_with("shims"));
    let place = if has_shims { root } else { Path::new("") };
    let known = SYSTEM.with_borrow(|known| {
        let mut known = known.iter();
        known
            .find(|known| known.wanted == *wanted && known.place == place)
            .map(|known| known.chosen.clone())
    });
    if let Some(known) = known.filter(|known| known.python.file_exists()) {
        return Ok(known);
    }
    let mut found = None;
    for tried in candidates(&path, wanted) {
        let Some((version, python)) = probe(cx, root, &tried).await else {
            continue;
        };
        let is_supported = version.is_supported(OLDEST_MINOR);
        if !wanted.fits(&version) || (wanted.is_free() || found.is_some()) && !is_supported {
            continue;
        }
        let shown = if is_shim(&tried.path) {
            &python
        } else {
            &tried.path
        };
        let version = version.short();
        let label = tried.active.as_ref().map_or_else(
            || format!("system Python {version} ({})", shown.display()),
            |folder| {
                format!(
                    "Python {version} from the active environment {}",
                    folder.display()
                )
            },
        );
        found = Some(Chosen { python, label });
        if is_supported {
            break;
        }
    }
    let chosen = found.ok_or_else(|| no_python(wanted))?;
    SYSTEM.with_borrow_mut(|known| {
        known.retain(|known| known.wanted != *wanted || known.place != place);
        known.push(Known {
            wanted: wanted.clone(),
            place: place.to_owned(),
            chosen: chosen.clone(),
        });
    });
    Ok(chosen)
}

fn no_python(wanted: &Wanted) -> vis_extension::Error {
    errors::missing(if wanted.is_free() {
        format!(
            "Python 3.{OLDEST_MINOR} or newer is required. Install python3 or create a project .venv."
        )
    } else {
        format!(
            "The project needs Python {}, and no installed Python fits. Vis looked in PATH, pyenv, mise and asdf. Install that version or create a project .venv.",
            wanted.text()
        )
    })
}

#[cfg(test)]
mod tests {
    use super::*;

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
    fn a_virtualenv_is_read_before_it_is_resolved() {
        let dir = std::env::temp_dir().join(format!("vis-lang-python-venv-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(dir.join(".venv/bin")).unwrap();
        std::fs::write(dir.join(".venv/bin/python"), "").unwrap();
        assert_eq!(
            environment::venv_python(&dir),
            Some(dir.join(".venv/bin/python"))
        );
        std::fs::remove_dir_all(&dir).ok();
        assert_eq!(environment::venv_python(&dir), None);
    }

    #[test]
    fn a_text_names_the_system_python_by_the_path_of_the_person() {
        let system = Chosen {
            python: "/real/python3.14".into(),
            label: "system Python 3.14 (/opt/homebrew/bin/python3)".into(),
        };
        assert_eq!(
            system.because("it has all the requirements").label,
            "system Python 3.14 (/opt/homebrew/bin/python3): it has all the requirements"
        );
    }

    #[test]
    fn a_version_suffix_names_a_python_and_a_plain_name_does_not() {
        assert_eq!(minor_of_path("python3.13"), Some(13));
        assert_eq!(minor_of_path("python3"), None);
        assert_eq!(minor_of_path("python3.13.exe"), Some(13));
        assert_eq!(minor_of_path("python3.latest"), None);
    }
}
