//! Project discovery and file selection, shared with the other language workers.

use std::path::{Path, PathBuf};
use vis_lang::fs::PathExt as _;

use vis_lang::{project_root, source_files};

/// Files that name a Python project. The nearest one above the start wins.
pub const MARKERS: [&str; 6] = [
    "pyproject.toml",
    "setup.cfg",
    "setup.py",
    "uv.lock",
    "requirements.txt",
    ".git",
];

/// The nearest recognized Python project, never a generic Git checkout.
pub(crate) fn recognized(start: &Path) -> Option<PathBuf> {
    start
        .ancestors()
        .find(|dir| {
            crate::environment::DEPENDENCY_FILES
                .iter()
                .any(|marker| dir.join(marker).file_exists())
        })
        .map(Path::to_owned)
}

/// Extensions that hold Python source.
pub const PYTHON_SUFFIXES: [&str; 2] = [".py", ".pyi"];

/// Most files one call returns.
pub const FILE_LIMIT: usize = 5000;

/// `path` as an absolute path. A relative name belongs to `workspace`.
#[must_use]
pub fn absolute(path: &str, workspace: &Path) -> PathBuf {
    let named = expand_home(path);
    if named.is_absolute() {
        named
    } else {
        workspace.join(named)
    }
}

/// `path` with a leading `~` replaced by the home directory.
#[must_use]
pub fn expand_home(path: &str) -> PathBuf {
    let home = || vis_lang::fs::var_os("HOME").map(PathBuf::from);
    if path == "~" {
        return home().unwrap_or_else(|| PathBuf::from(path));
    }
    match (path.strip_prefix("~/"), home()) {
        (Some(rest), Some(home)) => home.join(rest),
        _ => PathBuf::from(path),
    }
}

/// A Python project can set the root above an explicit cwd. A Git checkout alone cannot.
#[must_use]
pub fn root(cwd: &str, paths: &[String], workspace: &Path) -> PathBuf {
    if cwd.trim().is_empty() {
        let start = paths.first().map_or(".", String::as_str);
        return project_root(&absolute(start, workspace), &MARKERS);
    }
    let start = absolute(cwd, workspace);
    let root = project_root(&start, &MARKERS);
    if root.join(".git").entry_exists()
        && !MARKERS
            .iter()
            .any(|name| *name != ".git" && root.join(name).entry_exists())
    {
        return project_root(&start, &[]);
    }
    root
}

/// `paths` as the caller means them: a relative name belongs to `root`.
#[must_use]
pub fn in_root(root: &Path, paths: &[String]) -> Vec<PathBuf> {
    paths
        .iter()
        .map(|one| {
            if Path::new(one).is_absolute() {
                PathBuf::from(one)
            } else {
                root.join(one)
            }
        })
        .collect()
}

/// Every Python file under `paths`.
///
/// # Errors
/// A path does not exist, is the filesystem root, or cannot be read.
pub fn python_files(root: &Path, paths: &[String]) -> std::io::Result<Vec<PathBuf>> {
    let named = in_root(root, paths);
    source_files(&named, &PYTHON_SUFFIXES, FILE_LIMIT)
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Scratch(PathBuf);

    impl Drop for Scratch {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).ok();
        }
    }

    fn scratch(name: &str) -> Scratch {
        let dir =
            std::env::temp_dir().join(format!("vis-lang-python-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&dir).ok();
        std::fs::create_dir_all(&dir).unwrap();
        Scratch(std::fs::canonicalize(&dir).unwrap())
    }

    #[test]
    fn warmup_requires_a_python_project_marker() {
        let dir = scratch("recognized");
        std::fs::create_dir(dir.0.join(".git")).unwrap();
        let nested = dir.0.join("src");
        std::fs::create_dir(&nested).unwrap();
        assert_eq!(recognized(&nested), None);
        std::fs::write(dir.0.join("pyproject.toml"), "").unwrap();
        assert_eq!(recognized(&nested), Some(dir.0.clone()));
    }

    #[test]
    fn the_nearest_marker_names_the_project() {
        let dir = scratch("root");
        let nested = dir.0.join("app/src");
        std::fs::create_dir_all(&nested).unwrap();
        std::fs::write(dir.0.join("app/pyproject.toml"), "").unwrap();
        std::fs::write(nested.join("a.py"), "").unwrap();
        // The nearest marker above the start names the project, for a path and for a directory.
        let app = dir.0.join("app");
        assert_eq!(
            root("", &[nested.join("a.py").display().to_string()], &dir.0),
            app
        );
        assert_eq!(root(&nested.display().to_string(), &[], &dir.0), app);
        assert_eq!(root(&app.display().to_string(), &[], &dir.0), app);
    }

    #[test]
    fn a_relative_name_belongs_to_the_root_and_source_files_skip_build_output() {
        let dir = scratch("files");
        for file in ["a.py", "b.pyi", "c.txt", ".venv/d.py", "lib/e.py"] {
            let path = dir.0.join(file);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, "").unwrap();
        }
        let named = in_root(&dir.0, &["lib".into()]);
        assert_eq!(named, [dir.0.join("lib")]);
        let found = python_files(&dir.0, &[".".into()]).unwrap();
        let names: Vec<_> = found
            .iter()
            .map(|path| path.strip_prefix(&dir.0).unwrap())
            .collect();
        assert_eq!(names, ["a.py", "b.pyi", "lib/e.py"].map(Path::new));
        assert_eq!(
            python_files(&dir.0, &[dir.0.join("a.py").display().to_string()])
                .unwrap()
                .len(),
            1
        );
        assert!(python_files(&dir.0, &[dir.0.join("gone").display().to_string()]).is_err());
        assert!(python_files(&dir.0, &["a.py".into(), "gone".into()]).is_err());
    }

    #[test]
    fn a_tilde_names_the_home_directory() {
        let home = std::env::var_os("HOME").map(PathBuf::from);
        let expanded = expand_home("~/x");
        if let Some(home) = home {
            assert_eq!(expanded, home.join("x"));
        }
        assert_eq!(expand_home("/abs/x"), PathBuf::from("/abs/x"));
    }
}
