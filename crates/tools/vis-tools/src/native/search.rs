use crate::{
    Access, Caller, Candidate, Candidates, Clock, Entry, Error, Files, GrepSpec, Listing,
    PathGrant, Policy, Search, WalkOptions,
};
use ignore::gitignore::{Gitignore, GitignoreBuilder};
#[cfg(unix)]
use rustix::{
    fs::{self, AtFlags, Dir, FileType},
    io::Errno,
};
use std::{
    ffi::OsStr,
    fmt,
    path::{Path, PathBuf},
};

#[cfg(unix)]
use super::files::{identity, open_dir, path_error};
#[cfg(windows)]
use super::windows::{open_dir, path_error, reparse};
#[cfg(unix)]
use std::os::unix::ffi::OsStrExt;

#[cfg(unix)]
type WalkError = Errno;
#[cfg(windows)]
type WalkError = std::io::Error;

#[cfg(unix)]
fn error_kind(error: &WalkError) -> Errno {
    *error
}
#[cfg(windows)]
use super::windows::kind as error_kind;

#[cfg(unix)]
use rustix::io::Errno as Kind;
#[cfg(windows)]
use std::io::ErrorKind as Kind;

#[cfg(unix)]
const MISSING: Kind = Kind::NOENT;
#[cfg(windows)]
const MISSING: Kind = Kind::NotFound;
#[cfg(unix)]
const NOT_DIRECTORY: Kind = Kind::NOTDIR;
#[cfg(windows)]
const NOT_DIRECTORY: Kind = Kind::NotADirectory;
#[cfg(unix)]
const CHANGED: Kind = Kind::STALE;
#[cfg(windows)]
const CHANGED: Kind = Kind::StaleNetworkFileHandle;

const MAX_CANDIDATES: usize = 20_000;

pub struct NativeSearch<'a> {
    workspace: PathBuf,
    policy: &'a dyn Policy,
    files: &'a dyn Files,
    clock: &'a dyn Clock,
}

impl fmt::Debug for NativeSearch<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("NativeSearch")
            .field("workspace", &self.workspace)
            .finish_non_exhaustive()
    }
}

impl<'a> NativeSearch<'a> {
    pub fn new(
        workspace: PathBuf,
        policy: &'a dyn Policy,
        files: &'a dyn Files,
        clock: &'a dyn Clock,
    ) -> Self {
        Self {
            workspace,
            policy,
            files,
            clock,
        }
    }

    fn display(&self, path: &Path) -> String {
        let short = path.strip_prefix(&self.workspace).unwrap_or(path);
        if short.as_os_str().is_empty() {
            ".".into()
        } else {
            short.to_string_lossy().into_owned()
        }
    }

    fn permits(&self, caller: &Caller, access: Access, path: &str) -> bool {
        self.policy
            .path(caller, access, path)
            .is_ok_and(|grant| grant.path == path)
    }

    fn ignore_at(&self, caller: &Caller, directory: &Path, file: &str) -> Option<Gitignore> {
        let requested = directory.join(file);
        let grant = self
            .policy
            .path(caller, Access::Read, requested.to_str()?)
            .ok()?;
        let bytes = self.files.read(caller, &grant, 1024 * 1024).ok()?;
        if bytes.len() > 1024 * 1024 {
            return None;
        }
        let text = std::str::from_utf8(&bytes).ok()?;
        let mut builder = GitignoreBuilder::new(directory);
        for row in text.lines() {
            let _ = builder.add_line(None, row);
        }
        builder.build().ok()
    }

    fn rules(&self, caller: &Caller, directory: &Path) -> Vec<Gitignore> {
        [".git/info/exclude", ".gitignore", ".ignore", ".rgignore"]
            .iter()
            .filter_map(|file| self.ignore_at(caller, directory, file))
            .collect()
    }

    fn ancestor_rules(&self, caller: &Caller, directory: &Path) -> Vec<Gitignore> {
        let mut ancestors: Vec<_> = directory
            .ancestors()
            .skip(1)
            .take_while(|path| path.starts_with(&self.workspace))
            .collect();
        ancestors.reverse();
        ancestors
            .into_iter()
            .flat_map(|path| self.rules(caller, path))
            .collect()
    }

    #[cfg(unix)]
    fn children(&self, path: &Path) -> Result<Vec<(PathBuf, bool, u64)>, WalkError> {
        let handle = open_dir(path)?;
        let original = identity(&fs::fstat(&handle)?);
        let mut dir = Dir::read_from(&handle)?;
        let mut entries = Vec::new();
        while let Some(entry) = dir.read() {
            let entry = entry?;
            let name = OsStr::from_bytes(entry.file_name().to_bytes());
            if name == "." || name == ".." {
                continue;
            }
            let Ok(stat) = fs::statat(&handle, name, AtFlags::SYMLINK_NOFOLLOW) else {
                continue;
            };
            let ty = FileType::from_raw_mode(stat.st_mode);
            if !matches!(ty, FileType::RegularFile | FileType::Directory) {
                continue;
            }
            entries.push((
                path.join(name),
                ty == FileType::Directory,
                stat.st_size.max(0) as u64,
            ));
        }
        if identity(&fs::fstat(open_dir(path)?)?) != original {
            return Err(Errno::STALE);
        }
        entries.sort_by(|a, b| a.0.cmp(&b.0));
        Ok(entries)
    }

    #[cfg(windows)]
    fn children(&self, path: &Path) -> Result<Vec<(PathBuf, bool, u64)>, WalkError> {
        let directory = open_dir(path)?;
        let mut entries = Vec::new();
        for entry in path.read_dir()? {
            let entry = entry?;
            let Ok(meta) = entry.metadata() else {
                continue;
            };
            if !reparse(&meta) && (meta.is_file() || meta.is_dir()) {
                entries.push((entry.path(), meta.is_dir(), meta.len()));
            }
        }
        if open_dir(path)?.id != directory.id {
            return Err(CHANGED.into());
        }
        entries.sort_by(|a, b| a.0.cmp(&b.0));
        Ok(entries)
    }

    fn ls_error(&self, caller: &Caller, root: &Path, error: WalkError) -> Error {
        let shown = self.display(root);
        match error_kind(&error) {
            MISSING => {
                let nearest = root.ancestors().skip(1).find(|path| {
                    path.to_str()
                        .is_some_and(|p| self.permits(caller, Access::List, p))
                        && open_dir(path).is_ok()
                });
                let extra = nearest
                    .map(|path| format!("; list `{}` first", self.display(path)))
                    .unwrap_or_default();
                Error::tool(format!("ls: no such directory `{shown}`{extra}."))
            }
            NOT_DIRECTORY => Error::tool(format!("ls: `{shown}` is a file; read it with `open`.")),
            CHANGED => Error::tool("ls: a directory changed during the call."),
            _ => path_error(error, &shown),
        }
    }
}

struct Walk<'a, 'b> {
    search: &'a NativeSearch<'b>,
    caller: &'a Caller,
    hidden: bool,
    ignored: bool,
    deadline: Option<u64>,
    paths: Vec<Candidate>,
    partial: bool,
}

impl Walk<'_, '_> {
    fn walk(
        &mut self,
        root: &Path,
        depth: usize,
        rules: &mut Vec<Gitignore>,
    ) -> Result<Vec<Entry>, WalkError> {
        let collect = self.deadline.is_some();
        if self
            .deadline
            .is_some_and(|deadline| self.search.clock.monotonic_ms() >= deadline)
        {
            self.partial = true;
            return Ok(Vec::new());
        }
        let mut entries = Vec::new();
        let items = self.search.children(root)?;
        if depth == 0 {
            return Ok(entries);
        }
        let prior = rules.len();
        if !self.ignored {
            rules.extend(self.search.rules(self.caller, root));
        }
        for (path, directory, size) in items {
            if self
                .deadline
                .is_some_and(|deadline| self.search.clock.monotonic_ms() >= deadline)
            {
                self.partial = true;
                break;
            }
            let Some(name) = path.file_name().and_then(OsStr::to_str) else {
                continue;
            };
            if !self.hidden && name.starts_with('.') {
                continue;
            }
            if !self.ignored
                && rules
                    .iter()
                    .rev()
                    .map(|rule| rule.matched(&path, directory))
                    .find(|m| !m.is_none())
                    .is_some_and(|m| m.is_ignore())
            {
                continue;
            }
            let Some(raw) = path.to_str() else {
                continue;
            };
            let access = if directory {
                if collect {
                    Access::Search
                } else {
                    Access::List
                }
            } else {
                Access::Read
            };
            if !self.search.permits(self.caller, access, raw) {
                continue;
            }
            if directory {
                let children = if depth > 1 {
                    self.walk(&path, depth - 1, rules).ok()
                } else {
                    None
                };
                if !collect {
                    entries.push(Entry {
                        name: name.into(),
                        path: raw.into(),
                        size,
                        directory,
                        children,
                    });
                }
            } else if collect {
                if self.paths.len() == MAX_CANDIDATES {
                    self.partial = true;
                    break;
                }
                self.paths.push(Candidate {
                    path: raw.into(),
                    display: self.search.display(&path),
                });
            } else {
                entries.push(Entry {
                    name: name.into(),
                    path: raw.into(),
                    size,
                    directory,
                    children: None,
                });
            }
            if self.partial {
                break;
            }
        }
        rules.truncate(prior);
        Ok(entries)
    }
}

fn density(terms: &[String], name: &str) -> Option<usize> {
    let name = name.rsplit('/').next().unwrap_or(name);
    if terms.is_empty() {
        return Some(0);
    }
    terms
        .iter()
        .filter_map(|term| {
            let case = term.chars().any(char::is_uppercase);
            let hay = if case {
                name.into()
            } else {
                name.to_lowercase()
            };
            let needle = if case {
                term.clone()
            } else {
                term.to_lowercase()
            };
            if hay.contains(&needle) {
                return Some(0);
            }
            let mut score = 0;
            let mut remain = hay.chars();
            for c in needle.chars() {
                score += remain.position(|other| other == c)? + 1;
            }
            (needle.chars().count() * 2 >= score).then_some(score)
        })
        .min()
}

impl Search for NativeSearch<'_> {
    fn list(
        &self,
        caller: &Caller,
        root: &PathGrant,
        options: &WalkOptions,
    ) -> Result<Listing, Error> {
        let path = Path::new(&root.path);
        if !self.permits(caller, Access::List, &root.path) {
            return Err(Error::tool("ls: a directory changed during the call."));
        }
        let mut walk = Walk {
            search: self,
            caller,
            hidden: options.hidden,
            ignored: options.ignored,
            deadline: None,
            paths: Vec::new(),
            partial: false,
        };
        let mut rules = if options.ignored {
            Vec::new()
        } else {
            self.ancestor_rules(caller, path)
        };
        let entries = walk
            .walk(path, options.depth, &mut rules)
            .map_err(|e| self.ls_error(caller, path, e))?;
        if self.policy.path(caller, Access::List, &root.path)?.path != root.path {
            return Err(Error::tool("ls: a directory changed during the call."));
        }
        Ok(Listing {
            path: self.display(path),
            entries,
        })
    }

    fn candidates(
        &self,
        caller: &Caller,
        roots: &[PathGrant],
        opts: &GrepSpec,
    ) -> Result<Candidates, Error> {
        let mut walk = Walk {
            search: self,
            caller,
            hidden: opts.hidden,
            ignored: opts.ignored,
            deadline: Some(opts.deadline_ms),
            paths: Vec::new(),
            partial: false,
        };
        for root in roots {
            if !self.permits(caller, Access::Search, &root.path) {
                continue;
            }
            let path = Path::new(&root.path);
            let mut rules = if opts.ignored {
                Vec::new()
            } else {
                self.ancestor_rules(caller, path)
            };
            match walk.walk(path, usize::MAX, &mut rules) {
                Err(e)
                    if error_kind(&e) == NOT_DIRECTORY
                        && self.permits(caller, Access::Read, &root.path) =>
                {
                    walk.paths.push(Candidate {
                        path: root.path.clone(),
                        display: self.display(path),
                    })
                }
                Err(e) if error_kind(&e) != MISSING => return Err(path_error(e, &root.display)),
                _ => {}
            }
            if walk.partial {
                break;
            }
        }
        let mut names = if opts.regex || opts.files_only {
            Vec::new()
        } else {
            walk.paths
                .iter()
                .filter_map(|p| Some((density(&opts.terms, &p.display)?, p.clone())))
                .collect::<Vec<_>>()
        };
        names.sort_by(|a, b| (a.0, &a.1.display).cmp(&(b.0, &b.1.display)));
        Ok(Candidates {
            content: walk.paths,
            names: names.into_iter().map(|(_, p)| p).collect(),
            timed_out: walk.partial,
            hint: None,
        })
    }
}
