use super::index::{self, Global, Index, Kind as Walk, Settings};
use crate::{
    Access, Caller, Candidate, Candidates, Clock, Entry, Error, Files, GrepSpec, Listing,
    PathGrant, Policy, Search, Skip, Skipped, WalkOptions,
};
use fff_search::{ListEntry, ListOptions, list_directory_with};
use std::{
    collections::{BTreeMap, HashMap, HashSet},
    fmt,
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};
use vis_codec::lock::Lock;

#[cfg(unix)]
use super::file_port::{open_dir, path_error};
#[cfg(windows)]
use super::file_windows::{open_dir, path_error, reparse};

#[cfg(unix)]
type WalkError = rustix::io::Errno;
#[cfg(windows)]
type WalkError = std::io::Error;

#[cfg(unix)]
fn error_kind(error: &WalkError) -> WalkError {
    *error
}
#[cfg(windows)]
use super::file_windows::kind as error_kind;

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

/// Fuzzy name matches that a search keeps after its page.
const EXTRA_NAMES: usize = 200;

/// Search and list through the FFF indexes of [`index`].
pub struct NativeSearch<'a> {
    root: PathBuf,
    policy: &'a dyn Policy,
    clock: &'a dyn Clock,
    settings: Option<Settings>,
    /// The sources of the last content search.
    searched: Lock<Vec<Source>>,
}

impl fmt::Debug for NativeSearch<'_> {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("NativeSearch")
            .field("root", &self.root)
            .finish_non_exhaustive()
    }
}

/// The index for one search root and the root's folder in it.
struct Source {
    index: Arc<Index>,
    prefix: String,
}

impl<'a> NativeSearch<'a> {
    pub fn new(
        root_dir: PathBuf,
        policy: &'a dyn Policy,
        _files: &'a dyn Files,
        clock: &'a dyn Clock,
    ) -> Self {
        Self {
            root: root_dir,
            policy,
            clock,
            settings: None,
            searched: Lock::default(),
        }
    }

    /// Use these settings in place of the settings of the session root.
    pub fn with_settings(mut self, settings: Settings) -> Self {
        self.settings = Some(settings);
        self
    }

    /// Use this global excludes file in place of the one in the Git configuration.
    pub fn with_global_excludes(mut self, path: Option<PathBuf>) -> Self {
        let mut settings = self.settings();
        settings.global = path.map_or(Global::Off, Global::File);
        self.settings = Some(settings);
        self
    }

    fn settings(&self) -> Settings {
        self.settings
            .clone()
            .unwrap_or_else(|| index::settings(&self.root))
    }

    fn display(&self, path: &Path) -> String {
        let short = path.strip_prefix(&self.root).unwrap_or(path);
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

    fn remaining(&self, deadline: u64) -> Duration {
        Duration::from_millis(deadline.saturating_sub(self.clock.monotonic_ms()))
    }

    /// The index for a folder. A folder in the session root uses the pooled
    /// index of the session root. A folder that the walk of that index skipped,
    /// such as an ignored folder that the caller names, gets its own walk.
    fn source(&self, root: &Path, settings: &Settings, ignored: bool) -> Result<Source, String> {
        let own = |kind| {
            Index::open(root, settings, kind).map(|index| Source {
                index: Arc::new(index),
                prefix: String::new(),
            })
        };
        if ignored {
            return own(Walk::Everything);
        }
        if let Ok(relative) = root.strip_prefix(&self.root) {
            let index = index::index(&self.root, settings)?;
            let prefix = relative
                .to_str()
                .filter(|s| !s.is_empty())
                .map(|s| format!("{}/", s.replace('\\', "/")))
                .unwrap_or_default();
            return Ok(Source { index, prefix });
        }
        index::index(root, settings).map_or_else(
            |_| own(Walk::Snapshot),
            |index| {
                Ok(Source {
                    index,
                    prefix: String::new(),
                })
            },
        )
    }

    /// The same source, with its own walk when the root is not in the index.
    fn ready_source(
        &self,
        root: &Path,
        settings: &Settings,
        ignored: bool,
        deadline: u64,
    ) -> Option<Source> {
        let source = self.source(root, settings, ignored).ok()?;
        if !source.index.ready(self.remaining(deadline)) {
            return None;
        }
        source.index.catch_up(self.remaining(deadline));
        if source.prefix.is_empty() || source.index.holds(&source.prefix) {
            return Some(source);
        }
        let own = Source {
            index: Arc::new(Index::open(root, settings, Walk::Snapshot).ok()?),
            prefix: String::new(),
        };
        own.index.ready(self.remaining(deadline)).then_some(own)
    }

    fn candidate(&self, source: &Source, relative: &str, hidden: bool) -> Option<Candidate> {
        let below = relative.strip_prefix(&source.prefix)?;
        if !hidden && below.split('/').any(|part| part.starts_with('.')) {
            return None;
        }
        let path = source.index.root().join(relative);
        Some(Candidate {
            display: self.display(&path),
            path: path.to_str()?.to_owned(),
        })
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

    /// Build the tree of a flat listing. A folder that the caller may not
    /// list is left out with its entries.
    fn tree(
        &self,
        caller: &Caller,
        root: &Path,
        listed: Vec<ListEntry>,
        depth: usize,
    ) -> Vec<Entry> {
        let mut below: HashMap<String, Vec<ListEntry>> = HashMap::new();
        for entry in listed {
            let parent = entry
                .relative_path
                .rsplit_once('/')
                .map(|(parent, _)| parent.to_owned())
                .unwrap_or_default();
            below.entry(parent).or_default().push(entry);
        }
        self.level(caller, root, &mut below, "", 1, depth)
    }

    fn level(
        &self,
        caller: &Caller,
        root: &Path,
        below: &mut HashMap<String, Vec<ListEntry>>,
        parent: &str,
        depth: usize,
        max: usize,
    ) -> Vec<Entry> {
        let mut entries = Vec::new();
        for item in below.remove(parent).unwrap_or_default() {
            if item.name == ".git" {
                continue;
            }
            let path = root.join(&item.relative_path);
            let Some(raw) = path.to_str() else {
                continue;
            };
            let Ok(meta) = std::fs::symlink_metadata(&path) else {
                continue;
            };
            #[cfg(windows)]
            let linked = reparse(&meta);
            #[cfg(not(windows))]
            let linked = meta.file_type().is_symlink();
            if linked || !(meta.is_dir() || meta.is_file()) {
                continue;
            }
            let access = if item.is_dir {
                Access::List
            } else {
                Access::Read
            };
            if !self.permits(caller, access, raw) {
                continue;
            }
            let children = (item.is_dir && depth < max).then(|| {
                self.level(
                    caller,
                    root,
                    below,
                    &item.relative_path,
                    depth.saturating_add(1),
                    max,
                )
            });
            entries.push(Entry {
                name: item.name,
                path: raw.into(),
                size: item.size,
                directory: item.is_dir,
                children,
            });
        }
        entries
    }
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
        open_dir(path).map_err(|e| self.ls_error(caller, path, e))?;
        let entries = if options.depth == 0 {
            Vec::new()
        } else {
            let settings = self.settings();
            let listed = list_directory_with(
                path,
                &ListOptions {
                    max_depth: options.depth,
                    include_hidden: options.hidden,
                    respect_ignore_files: !options.ignored,
                    follow_symlinks: false,
                },
                &settings.overlay(path),
            )
            .map_err(|error| Error::tool(format!("ls: {error}")))?;
            self.tree(caller, path, listed, options.depth)
        };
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
        let settings = self.settings();
        let mut content = Vec::new();
        let mut skipped = Vec::new();
        let mut searched = Vec::new();
        let mut listing = Vec::new();
        let mut ranked: BTreeMap<(usize, String), Candidate> = BTreeMap::new();
        let mut timed_out = false;
        let names = opts.wants_names() && !opts.terms.is_empty();
        let wanted = opts
            .offset
            .saturating_add(opts.limit)
            .saturating_add(EXTRA_NAMES);
        for root in roots {
            if !self.permits(caller, Access::Search, &root.path) {
                continue;
            }
            let path = Path::new(&root.path);
            match std::fs::metadata(path) {
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
                Err(error) => {
                    return Err(Error::tool(format!("{}: {error}", root.display)));
                }
                Ok(meta) if !meta.is_dir() => {
                    if self.permits(caller, Access::Read, &root.path) {
                        content.push(Candidate {
                            path: root.path.clone(),
                            display: self.display(path),
                        });
                    }
                    continue;
                }
                Ok(_) => {}
            }
            let Some(source) = self.ready_source(path, &settings, opts.ignored, opts.deadline_ms)
            else {
                timed_out = true;
                break;
            };
            let matched = source.index.grep(
                &opts.terms,
                opts.regex,
                &source.prefix,
                self.remaining(opts.deadline_ms),
            );
            if matched.as_ref().is_some_and(|found| !found.complete) {
                timed_out = true;
            }
            // A search that used the index already names its files. Do not read all paths then.
            let files = if let Some(found) = matched {
                let large = found
                    .large
                    .iter()
                    .filter_map(|file| self.candidate(&source, file, opts.hidden));
                let limit = usize::try_from(index::MAX_FILE_BYTES);
                let why = Skip::Over(limit.unwrap_or(usize::MAX));
                skipped.extend(large.map(|file| Skipped { file, why }));
                found.files
            } else if opts.terms.is_empty() {
                let files = source.index.files(&source.prefix);
                files.into_iter().map(|file| file.relative).collect()
            } else {
                source.index.text(&source.prefix)
            };
            let found = files
                .iter()
                .filter_map(|file| self.candidate(&source, file, opts.hidden));
            if opts.terms.is_empty() && !opts.files_only {
                listing.extend(found);
            } else {
                content.extend(found);
            }
            if names {
                for term in &opts.terms {
                    let found = source.index.fuzzy(term, &source.prefix, wanted);
                    for (rank, file) in found.iter().enumerate() {
                        if let Some(found) = self.candidate(&source, &file.relative, opts.hidden) {
                            ranked.entry((rank, found.display.clone())).or_insert(found);
                        }
                    }
                }
            }
            searched.push(source);
        }
        self.searched.replace(searched);
        listing.sort_by(|a, b| a.display.cmp(&b.display));
        let mut seen = HashSet::new();
        let names = listing
            .into_iter()
            .chain(ranked.into_values())
            .filter(|candidate| seen.insert(candidate.display.clone()))
            .collect();
        Ok(Candidates {
            content,
            skipped,
            names,
            timed_out,
        })
    }

    fn binary(&self, opts: &GrepSpec) -> Vec<Candidate> {
        let mut found = Vec::new();
        for source in self.searched.lock().iter() {
            let files = source.index.binary(&source.prefix);
            let files = files.iter();
            found.extend(files.filter_map(|file| self.candidate(source, file, opts.hidden)));
        }
        found
    }

    fn accessed(&self, path: &str) {
        index::accessed(Path::new(path));
    }

    fn changed(&self, path: &str) {
        index::edited(Path::new(path));
    }
}

#[cfg(all(test, unix))]
mod tests;
