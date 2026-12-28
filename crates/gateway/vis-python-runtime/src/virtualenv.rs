//! The virtualenv that a command in a project uses without activation.

use std::path::{Path, PathBuf};

const FOLDERS: [&str; 2] = [".venv", "venv"];
/// The programs folder of a virtualenv, and its interpreter there.
const PROGRAMS: &str = if cfg!(windows) { "Scripts" } else { "bin" };
const PYTHON: &str = if cfg!(windows) {
    "python.exe"
} else {
    "python"
};

/// The interpreter of the usual virtualenv of `project`.
#[must_use]
pub fn interpreter(project: &Path) -> PathBuf {
    project.join(FOLDERS[0]).join(PROGRAMS).join(PYTHON)
}

/// The programs of the nearest virtualenv of `cwd`, up to the repository root.
/// Outside a repository only `cwd` itself counts.
#[must_use]
pub fn programs(cwd: &Path) -> Option<PathBuf> {
    let root = cwd.ancestors().find(|dir| dir.join(".git").exists());
    cwd.ancestors()
        .take_while(|dir| dir.starts_with(root.unwrap_or(cwd)))
        .flat_map(|dir| FOLDERS.map(|name| dir.join(name).join(PROGRAMS)))
        .find(|programs| programs.join(PYTHON).is_file())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn the_nearest_virtualenv_in_the_repository_wins() {
        let base = std::env::temp_dir().join(format!("vis-virtualenv-{}", std::process::id()));
        let file = |path: PathBuf| {
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, "").unwrap();
        };
        let (repo, own) = (base.join("repo"), base.join("repo/own"));
        for project in [&base, &repo] {
            file(interpreter(project));
        }
        file(own.join("venv").join(PROGRAMS).join(PYTHON));
        for path in ["repo/.git/HEAD", "repo/app/a", "bare/.git/HEAD", "loose/a"] {
            file(base.join(path));
        }
        let found =
            ["repo", "repo/app", "repo/own", "bare", "loose"].map(|cwd| programs(&base.join(cwd)));
        fs::remove_dir_all(&base).unwrap();
        let shared = Some(repo.join(".venv").join(PROGRAMS));
        let nearest = Some(own.join("venv").join(PROGRAMS));
        assert_eq!(found, [shared.clone(), shared, nearest, None, None]);
    }
}
