//! The one set of ignore rules for each walk over workspace files.
//!
//! The rules follow Git. The lowest priority is the global `core.excludesFile`. Then come
//! the `info/exclude` file of the repository and the `.gitignore`, `.ignore` and
//! `.rgignore` files from the repository root down to the folder. A rule in a deeper file
//! overrides a rule in a higher file, and a `!` rule includes a path again. A walk does not
//! go into an ignored folder, thus a `!` rule cannot include a file below that folder.
//! Git has the same behavior. A walk never goes into a `.git` folder.
//!
//! The rules apply only to walks. A path that the user gives explicitly is not filtered.

use ignore::gitignore::{Gitignore, GitignoreBuilder};
use std::{
    fs::File,
    io::Read,
    path::{Path, PathBuf},
};

const MAX_RULE_BYTES: u64 = 1024 * 1024;
const RULE_FILES: [&str; 3] = [".gitignore", ".ignore", ".rgignore"];

/// Reads one ignore file in the workspace with the checks of the caller.
pub type Reader<'a> = dyn Fn(&Path) -> Option<Vec<u8>> + 'a;

/// The path of the global Git excludes file (`core.excludesFile`, else
/// `$XDG_CONFIG_HOME/git/ignore`).
pub fn global_excludes() -> Option<PathBuf> {
    ignore::gitignore::gitconfig_excludes_path()
}

/// True for a name that a walk never enters or shows.
pub fn is_git_folder(name: &std::ffi::OsStr) -> bool {
    name == ".git"
}

/// A stack of rules. Push each folder when the walk enters it and truncate to
/// the returned mark when the walk leaves it.
#[derive(Debug, Default)]
pub struct Ignores {
    stack: Vec<Gitignore>,
}

impl Ignores {
    /// The rules that apply to the entries of `folder`, without the files in
    /// `folder`. `top` is the highest folder to read when `folder` is not in a
    /// Git repository. Call [`Ignores::push`] for `folder` before you match its entries.
    pub fn new(global: Option<&Path>, top: &Path, folder: &Path, read: &Reader<'_>) -> Self {
        let mut ignores = Self::default();
        let start = match repository(folder) {
            Some(root) if top.starts_with(&root) => root,
            _ if folder.starts_with(top) => top.to_owned(),
            _ => folder.to_owned(),
        };
        if let Some(rules) = global.and_then(|path| from_file(&start, path)) {
            ignores.stack.push(rules);
        }
        let mut ancestors: Vec<_> = folder
            .ancestors()
            .skip(1)
            .take_while(|path| path.starts_with(&start))
            .collect();
        ancestors.reverse();
        for path in ancestors {
            ignores.push(path, read);
        }
        ignores
    }

    /// Add the rules of `folder`. Returns the mark for [`Ignores::truncate`].
    pub fn push(&mut self, folder: &Path, read: &Reader<'_>) -> usize {
        let mark = self.stack.len();
        if let Some(rules) = git_exclude(folder).and_then(|path| from_file(folder, &path)) {
            self.stack.push(rules);
        }
        for name in RULE_FILES {
            if let Some(rules) = read(&folder.join(name)).and_then(|bytes| build(folder, &bytes)) {
                self.stack.push(rules);
            }
        }
        mark
    }

    pub fn truncate(&mut self, mark: usize) {
        self.stack.truncate(mark);
    }

    /// True when the deepest rule that matches `path` ignores it.
    pub fn is_ignored(&self, path: &Path, is_folder: bool) -> bool {
        if path.file_name().is_some_and(is_git_folder) {
            return true;
        }
        self.stack
            .iter()
            .rev()
            .map(|rules| rules.matched(path, is_folder))
            .find(|found| !found.is_none())
            .is_some_and(|found| found.is_ignore())
    }
}

/// The nearest folder at or above `folder` that holds a `.git` entry.
fn repository(folder: &Path) -> Option<PathBuf> {
    folder
        .ancestors()
        .find(|path| path.join(".git").symlink_metadata().is_ok())
        .map(Path::to_owned)
}

/// The `info/exclude` file of the repository at `root`. A linked worktree
/// has a `.git` file that names its Git folder; the exclude file is in the
/// common Git folder.
fn git_exclude(root: &Path) -> Option<PathBuf> {
    let git = root.join(".git");
    let meta = git.symlink_metadata().ok()?;
    if meta.is_dir() {
        return Some(git.join("info/exclude"));
    }
    if !meta.is_file() {
        return None;
    }
    let text = String::from_utf8(bounded(&git)?).ok()?;
    let named = root.join(text.lines().next()?.strip_prefix("gitdir:")?.trim());
    let common = bounded(&named.join("commondir"))
        .and_then(|bytes| String::from_utf8(bytes).ok())
        .map_or_else(|| named.clone(), |text| named.join(text.trim()));
    Some(common.join("info/exclude"))
}

fn bounded(path: &Path) -> Option<Vec<u8>> {
    let mut bytes = Vec::new();
    File::open(path)
        .ok()?
        .take(MAX_RULE_BYTES.saturating_add(1))
        .read_to_end(&mut bytes)
        .ok()?;
    fits(&bytes).then_some(bytes)
}

fn fits(bytes: &[u8]) -> bool {
    u64::try_from(bytes.len()).is_ok_and(|len| len <= MAX_RULE_BYTES)
}

fn from_file(root: &Path, path: &Path) -> Option<Gitignore> {
    build(root, &bounded(path)?)
}

fn build(root: &Path, bytes: &[u8]) -> Option<Gitignore> {
    if !fits(bytes) {
        return None;
    }
    let text = std::str::from_utf8(bytes).ok()?;
    let mut builder = GitignoreBuilder::new(root);
    for row in text.lines() {
        let _ = builder.add_line(None, row);
    }
    builder.build().ok().filter(|rules| !rules.is_empty())
}
