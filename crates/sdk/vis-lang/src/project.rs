//! Find the project a tool runs in and the files it reads.

use crate::fs::PathExt as _;
use ignore::{DirEntry, WalkBuilder};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeSet,
    ffi::OsStr,
    io,
    path::{Path, PathBuf},
};

/// Directories a source walk never enters: version control, caches and build output.
pub const IGNORED_DIRECTORIES: &[&str] = &[
    ".cpcache",
    ".git",
    ".gradle",
    ".hg",
    ".mypy_cache",
    ".pytest_cache",
    ".ruff_cache",
    ".shadow-cljs",
    ".svn",
    ".tox",
    ".venv",
    "__pycache__",
    "build",
    "dist",
    "node_modules",
    "target",
    "venv",
];

/// `path` with links resolved, absolute. Inside a Windows AppContainer the
/// final-path query is denied even for a granted file, so a path that exists
/// is then made absolute without resolving links.
///
/// # Errors
/// The path does not exist or cannot be read.
pub fn real_path(path: &Path) -> io::Result<PathBuf> {
    resolve(path, |path| crate::fs::canonicalize(path))
}

fn resolve(path: &Path, canonical: impl Fn(&Path) -> io::Result<PathBuf>) -> io::Result<PathBuf> {
    match canonical(path) {
        Err(error)
            if error.kind() == io::ErrorKind::PermissionDenied
                && crate::fs::metadata(path).is_ok() =>
        {
            std::path::absolute(path)
        }
        resolved => resolved,
    }
}

/// The nearest directory at or above `start` that holds one of `markers`,
/// such as `package.json`; `start` itself, or its directory, when none does.
#[must_use]
pub fn project_root(start: &Path, markers: &[&str]) -> PathBuf {
    let here = real_path(start).unwrap_or_else(|_| start.to_owned());
    let here = if here.file_exists() {
        here.parent().map_or_else(|| here.clone(), Path::to_owned)
    } else {
        here
    };
    here.ancestors()
        .find(|dir| markers.iter().any(|marker| dir.join(marker).entry_exists()))
        .unwrap_or(&here)
        .to_owned()
}

/// Every file under `paths` that ends with one of `suffixes` (each with its
/// dot), sorted, at most `limit`. The walk skips [`IGNORED_DIRECTORIES`] and what
/// Git ignores, and refuses the filesystem root, so a broad path gives a bounded
/// answer. A path with only ignored files gives those.
///
/// # Errors
/// A path does not exist, is the filesystem root, or cannot be read.
pub fn source_files(
    paths: &[impl AsRef<Path>],
    suffixes: &[&str],
    limit: usize,
) -> io::Result<Vec<PathBuf>> {
    let mut found = BTreeSet::new();
    for path in paths {
        let start = real_path(path.as_ref())?;
        if start.file_exists() {
            found.insert(start);
            continue;
        }
        if start.parent().is_none() {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "refusing to search the filesystem root {}; name a project directory or its files",
                    start.display()
                ),
            ));
        }
        let before = found.len();
        walk(&start, suffixes, limit, Rules::Git, &mut found)?;
        if found.len() == before {
            // The caller named a folder with only ignored files.
            walk(&start, suffixes, limit, Rules::None, &mut found)?;
        }
    }
    Ok(found.into_iter().take(limit).collect())
}

/// Whether a walk follows the ignore rules of Git.
#[derive(Clone, Copy, Eq, PartialEq)]
enum Rules {
    Git,
    None,
}

fn walk(
    dir: &Path,
    suffixes: &[&str],
    limit: usize,
    rules: Rules,
    found: &mut BTreeSet<PathBuf>,
) -> io::Result<()> {
    let is_dir = |entry: &DirEntry| entry.file_type().is_some_and(|kind| kind.is_dir());
    // The listing has the name and the type of each entry. The policy check of a path costs
    // much more, so only a folder and a file with a right suffix get it.
    // A link is followed as a file and never as a directory, so a cycle cannot loop.
    let is_wanted = move |entry: &DirEntry| {
        let name = entry.file_name().to_str().unwrap_or_default();
        !is_dir(entry)
            || entry.depth() == 0
            || (!IGNORED_DIRECTORIES.contains(&name) && entry.path().dir_exists())
    };
    let entries = WalkBuilder::new(dir)
        .standard_filters(rules == Rules::Git)
        .hidden(false)
        .require_git(false)
        .sort_by_file_name(OsStr::cmp)
        .filter_entry(is_wanted)
        .build();
    for entry in entries {
        if found.len() >= limit {
            break;
        }
        let entry = entry.map_err(io::Error::other)?;
        let name = entry.file_name().to_str().unwrap_or_default();
        let is_source = !is_dir(&entry) && suffixes.iter().any(|end| name.ends_with(end));
        if is_source && entry.path().file_exists() {
            found.insert(entry.into_path());
        }
    }
    Ok(())
}

/// A tool argument that takes one string or a list of them.
///
/// Models often pass `"src/app.js"` where a tool wants `["src/app.js"]`; a
/// bare string is then one entry, never a list of its characters.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
#[serde(from = "Spelled", into = "Vec<String>")]
pub struct OneOrMany(pub Vec<String>);

#[derive(Deserialize)]
#[cfg_attr(feature = "manifest", derive(schemars::JsonSchema))]
#[serde(untagged)]
enum Spelled {
    One(String),
    Many(Vec<String>),
}

impl From<Spelled> for OneOrMany {
    fn from(value: Spelled) -> Self {
        match value {
            Spelled::One(one) => Self(vec![one]),
            Spelled::Many(many) => Self(many),
        }
    }
}

impl From<OneOrMany> for Vec<String> {
    fn from(value: OneOrMany) -> Self {
        value.0
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    struct Scratch(PathBuf);
    impl Drop for Scratch {
        fn drop(&mut self) {
            fs::remove_dir_all(&self.0).ok();
        }
    }

    fn scratch(name: &str) -> Scratch {
        let dir = std::env::temp_dir().join(format!("vis-lang-{name}-{}", std::process::id()));
        fs::remove_dir_all(&dir).ok();
        fs::create_dir_all(&dir).unwrap();
        Scratch(fs::canonicalize(&dir).unwrap())
    }

    #[test]
    fn the_nearest_marker_names_the_project() {
        let dir = scratch("root");
        let nested = dir.0.join("app/src");
        fs::create_dir_all(&nested).unwrap();
        fs::write(dir.0.join("app/package.json"), "{}").unwrap();
        fs::write(nested.join("a.js"), "").unwrap();
        assert_eq!(
            project_root(&nested.join("a.js"), &["package.json"]),
            dir.0.join("app")
        );
        assert_eq!(project_root(&nested, &["deps.edn"]), nested);
    }

    #[test]
    fn a_walk_skips_build_output_and_stops_at_its_limit() {
        let dir = scratch("walk");
        for file in [
            "a.js",
            "b.ts",
            "c.md",
            "node_modules/x.js",
            "lib/d.js",
            "target/e.js",
        ] {
            let path = dir.0.join(file);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, "").unwrap();
        }
        let names = |found: Vec<PathBuf>| {
            found
                .iter()
                .map(|path| path.strip_prefix(&dir.0).unwrap().display().to_string())
                .collect::<Vec<_>>()
        };
        assert_eq!(
            names(source_files(&[&dir.0], &[".js", ".ts"], 100).unwrap()),
            ["a.js", "b.ts", "lib/d.js"]
        );
        assert_eq!(source_files(&[&dir.0], &[".js"], 1).unwrap().len(), 1);
        assert!(source_files(&[Path::new("/")], &[".js"], 10).is_err());
        assert!(source_files(&[dir.0.join("gone")], &[".js"], 10).is_err());
    }

    // User report: on Windows every jailed py.check said "Access is denied":
    // the AppContainer may open the file but not ask for its final path.
    #[test]
    fn a_denied_final_path_query_still_finds_the_file() {
        let dir = scratch("denied");
        let file = dir.0.join("a.py");
        fs::write(&file, "").unwrap();
        let deny = |_: &Path| Err(io::Error::from(io::ErrorKind::PermissionDenied));
        assert_eq!(resolve(&file, deny).unwrap(), file);
        assert!(resolve(&dir.0.join("gone.py"), deny).is_err());
    }
}
