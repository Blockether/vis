//! Warm file indexes from the Blockether fork of FFF.
//!
//! The process keeps one index for each session root and set of search
//! settings. All sessions of the root share it. A background scan builds the
//! index and a file watcher keeps it current. The watcher is a little late, so
//! a content search first compares the index with the disk.
//!
//! The ignore rules follow Git: the global `core.excludesFile`, the
//! `info/exclude` file of the repository, and the `.gitignore`, `.ignore` and
//! `.rgignore` files of each folder. A `!` rule includes a path again. The
//! index never holds the `.git` folder. The rules apply only to walks: a path
//! that the user gives by name is not filtered.

use fff_search::{
    Casing, ContentCacheBudget, FFFMode, FFFQuery, FileItem, FilePicker, FilePickerOptions,
    FuzzyQuery, FuzzySearchOptions, GrepMode, GrepSearchOptions, ListOptions, PaginationArgs,
    QueryParser, SharedFilePicker, SharedFrecency,
    frecency::FrecencyTracker,
    ignore::{GlobalExcludes, IgnoreOverlay},
    list_directory_with,
};
use serde::Deserialize;
use serde_json::Value;
use std::{
    collections::HashMap,
    fmt,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, MutexGuard, OnceLock, PoisonError, mpsc},
    time::{Duration, Instant, SystemTime},
};
use vis_contract::foreign;

/// The largest file that a search of a folder reads. Each search thread holds one whole file.
pub const MAX_FILE_BYTES: u64 = 10 * 1024 * 1024;
const SLOTS: usize = 24;
const REFRESH: Duration = Duration::from_secs(2);

/// Folders that a walk skips when `grep.always_exclude` is not set.
pub const DEFAULT_EXCLUDE: &[&str] = &[
    ".git/",
    "node_modules/",
    "target/",
    "build/",
    "dist/",
    "__pycache__/",
    ".venv/",
    ".gradle/",
    "vendor/",
    ".next/",
    "out/",
];

/// The source of the global Git excludes rules.
#[derive(Clone, Debug, Default, Eq, Hash, PartialEq)]
pub enum Global {
    /// Read `core.excludesFile` from the Git configuration.
    #[default]
    Git,
    /// Read this file.
    File(PathBuf),
    /// Read no global file.
    Off,
}

/// The search settings of one session root: the `grep` configuration keys.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct Settings {
    /// `.gitignore` patterns that stay in the index when Git ignores them
    /// (`grep.include_gitignored_paths`).
    pub include: Vec<String>,
    /// `.gitignore` patterns that are never in the index (`grep.always_exclude`).
    pub exclude: Vec<String>,
    pub global: Global,
}

impl Default for Settings {
    fn default() -> Self {
        Self {
            include: Vec::new(),
            exclude: DEFAULT_EXCLUDE.iter().map(|s| (*s).to_owned()).collect(),
            global: Global::Git,
        }
    }
}

/// The part of a configuration that the index reads.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Config {
    grep: Keys,
}

/// The `grep` keys of a configuration that decide what the index has.
#[derive(Default, Deserialize)]
struct Keys {
    include_gitignored_paths: Option<Vec<String>>,
    always_exclude: Option<Vec<String>>,
}

impl Settings {
    /// Read the `grep` keys of a merged configuration. A missing
    /// `always_exclude` keeps [`DEFAULT_EXCLUDE`].
    pub fn from_config(raw: &Value) -> Self {
        let Config { grep: keys } = foreign::view(raw);
        let filled = |patterns: Vec<String>| {
            let patterns = patterns.into_iter();
            patterns.filter(|s| !s.trim().is_empty()).collect()
        };
        let defaults = Self::default();
        Self {
            include: keys
                .include_gitignored_paths
                .map_or(defaults.include, filled),
            exclude: keys.always_exclude.map_or(defaults.exclude, filled),
            global: Global::Git,
        }
    }

    /// The FFF rules for a walk of `root`. A folder outside a Git
    /// repository still reads its `.gitignore` files.
    pub(super) fn overlay(&self, root: &Path) -> IgnoreOverlay {
        IgnoreOverlay {
            custom_ignore_filenames: vec![".rgignore".into()],
            exclude_globs: self.exclude.clone(),
            unignore_globs: self.include.clone(),
            include_hidden: true,
            ignore_outside_git: !root.ancestors().any(|path| path.join(".git").exists()),
            global_excludes: match &self.global {
                Global::Git => GlobalExcludes::Git,
                Global::File(path) => GlobalExcludes::File(path.clone()),
                Global::Off => GlobalExcludes::Off,
            },
        }
    }
}

/// One indexed file. `relative` uses `/` and starts at the index root.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct File {
    pub relative: String,
    pub size: u64,
    /// Seconds since the Unix epoch.
    pub modified: u64,
}

/// The files of a content search that can hold a match.
#[derive(Debug)]
pub struct Matched {
    pub files: Vec<String>,
    /// The text files over [`MAX_FILE_BYTES`], which the search did not read.
    pub large: Vec<String>,
    /// False when the time budget stopped the search.
    pub complete: bool,
}

/// One FFF file index.
pub struct Index {
    root: PathBuf,
    picker: SharedFilePicker,
    /// The start of the last [`Index::catch_up`], or of the first walk.
    checked: Mutex<SystemTime>,
}

impl fmt::Debug for Index {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        out.debug_struct("Index")
            .field("root", &self.root)
            .finish_non_exhaustive()
    }
}

impl Drop for Index {
    fn drop(&mut self) {
        self.picker.cancel();
        self.picker.shutdown_watches();
        let taken = self.picker.write().ok().and_then(|mut guard| guard.take());
        drop(taken);
    }
}

/// How an index walks its root.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Kind {
    /// Watched, with a content index, in the pool.
    Pooled,
    /// One walk with the ignore rules, for one search.
    Snapshot,
    /// One walk without ignore rules, for one search.
    Everything,
}

impl Index {
    /// Start an index. The scan runs in the background.
    pub fn open(root: &Path, settings: &Settings, kind: Kind) -> Result<Self, String> {
        let base_path = root
            .to_str()
            .ok_or_else(|| "The path is not UTF-8.".to_owned())?
            .to_owned();
        let picker = SharedFilePicker::default();
        let checked = Mutex::new(SystemTime::now());
        let pooled = kind == Kind::Pooled;
        let budget = ContentCacheBudget {
            // FFF skips a larger file and does not say so. `Matched::large` names it.
            max_file_size: MAX_FILE_BYTES,
            ..ContentCacheBudget::zero()
        };
        FilePicker::new_with_shared_state(
            picker.clone(),
            frecency().clone(),
            FilePickerOptions {
                base_path,
                enable_content_indexing: pooled,
                mode: FFFMode::Ai,
                cache_budget: Some(budget),
                watch: pooled,
                respect_ignore_files: kind != Kind::Everything,
                ignore_overlay: if kind == Kind::Everything {
                    IgnoreOverlay {
                        include_hidden: true,
                        ..IgnoreOverlay::default()
                    }
                } else {
                    settings.overlay(root)
                },
                enable_fs_root_scanning: !pooled,
                enable_home_dir_scanning: !pooled,
                ..FilePickerOptions::default()
            },
        )
        .map_err(|error| error.to_string())?;
        Ok(Self {
            root: root.to_owned(),
            picker,
            checked,
        })
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    /// Wait for the first scan. False when the time ran out.
    pub fn ready(&self, timeout: Duration) -> bool {
        self.picker.wait_for_scan(timeout)
    }

    /// Take the changes on disk into the index, so a search sees the files of a command that
    /// just ended. Searches that wait for the same check share it. False when the time ran out.
    pub fn catch_up(&self, timeout: Duration) -> bool {
        let asked = SystemTime::now();
        let mut checked = self.checked.lock().unwrap_or_else(PoisonError::into_inner);
        if *checked > asked {
            return true;
        }
        let start = SystemTime::now();
        let is_done = self
            .picker
            .refresh_changed(frecency(), *checked, timeout.min(REFRESH));
        if is_done {
            *checked = start;
        }
        is_done
    }

    /// Wait for a running scan without the lock that `catch_up` holds. False when the time ran out.
    pub fn settled(&self, timeout: Duration) -> bool {
        self.picker.wait_for_indexing_complete(timeout)
    }

    /// True when the index holds a file or a folder below `prefix`.
    pub fn holds(&self, prefix: &str) -> bool {
        let Ok(guard) = self.picker.read() else {
            return false;
        };
        let Some(picker) = guard.as_ref() else {
            return false;
        };
        prefix.is_empty() || picker.contains_directory(prefix)
    }

    /// The files below `prefix`, a relative folder that ends in `/`, or all
    /// files for an empty prefix.
    pub fn files(&self, prefix: &str) -> Vec<File> {
        let Ok(guard) = self.picker.read() else {
            return Vec::new();
        };
        let Some(picker) = guard.as_ref() else {
            return Vec::new();
        };
        picker
            .get_files()
            .iter()
            .filter(|item| !item.is_deleted())
            .filter_map(|item| {
                let relative = item.relative_path(picker);
                relative.starts_with(prefix).then_some(File {
                    relative,
                    size: item.size,
                    modified: item.modified,
                })
            })
            .collect()
    }

    /// Fuzzy file names, best first. The ranking uses the frecency of each file.
    pub fn fuzzy(&self, query: &str, prefix: &str, limit: usize) -> Vec<File> {
        let Ok(guard) = self.picker.read() else {
            return Vec::new();
        };
        let Some(picker) = guard.as_ref() else {
            return Vec::new();
        };
        let parsed = QueryParser::default().parse(query);
        let found = picker.fuzzy_search_in_directory(
            &parsed,
            None,
            FuzzySearchOptions {
                pagination: PaginationArgs { offset: 0, limit },
                ..FuzzySearchOptions::default()
            },
            prefix,
        );
        found
            .items
            .iter()
            .map(|item| File {
                relative: item.relative_path(picker),
                size: item.size,
                modified: item.modified,
            })
            .collect()
    }

    /// The files below `prefix` that can hold a line that matches one of
    /// `terms`. The result is a superset: the caller tests each line again.
    /// `None` when the terms need the caller's own scan.
    pub fn grep(
        &self,
        terms: &[String],
        regex: bool,
        prefix: &str,
        budget: Duration,
    ) -> Option<Matched> {
        if terms.is_empty() || !prefilters(terms, regex) {
            return None;
        }
        let guard = self.picker.read().ok()?;
        let picker = guard.as_ref()?;
        let options = GrepSearchOptions {
            max_file_size: MAX_FILE_BYTES,
            max_matches_per_file: 1,
            casing: Some(Casing::Insensitive),
            page_limit: usize::MAX,
            // The search tool sorts the matches by name.
            rank_files: false,
            mode: if regex {
                GrepMode::Regex
            } else {
                GrepMode::PlainText
            },
            time_budget_ms: u64::try_from(budget.as_millis()).unwrap_or(u64::MAX).max(1),
            enforce_time_budget: true,
            ..GrepSearchOptions::default()
        };
        let found = if regex || terms.len() == 1 {
            let text = if regex {
                terms
                    .iter()
                    .map(|term| format!("(?:{term})"))
                    .collect::<Vec<_>>()
                    .join("|")
            } else {
                terms.first()?.clone()
            };
            let query = FFFQuery {
                raw_query: &text,
                constraints: Vec::new(),
                fuzzy_query: FuzzyQuery::Text(&text),
                location: None,
            };
            let found = picker.grep_in_directory(&query, &options, prefix);
            if found.regex_fallback_error.is_some() || found.literal_fallback {
                return None;
            }
            Self::matched(picker, &found, prefix)
        } else {
            let patterns: Vec<&str> = terms.iter().map(String::as_str).collect();
            let found = picker.multi_grep(&patterns, &[], &options);
            Self::matched(picker, &found, prefix)
        };
        Some(found)
    }

    fn matched(picker: &FilePicker, found: &fff_search::GrepResult<'_>, prefix: &str) -> Matched {
        Matched {
            files: found
                .files
                .iter()
                .map(|item| item.relative_path(picker))
                .filter(|relative| relative.starts_with(prefix))
                .collect(),
            large: Self::select(picker, prefix, |item| {
                !item.is_binary() && item.size > MAX_FILE_BYTES
            }),
            complete: found.next_file_offset == 0,
        }
    }

    /// The files below `prefix` that this index takes for text.
    pub fn text(&self, prefix: &str) -> Vec<String> {
        self.select_all(prefix, |item| !item.is_binary())
    }

    /// The files below `prefix` that no search reads, by their extension or a NUL byte.
    /// A NUL byte is known only after the scan that reads the files, so wait for that one.
    pub fn binary(&self, prefix: &str) -> Vec<String> {
        self.picker.wait_for_indexing_complete(REFRESH);
        self.select_all(prefix, FileItem::is_binary)
    }

    fn select_all(&self, prefix: &str, wanted: impl Fn(&FileItem) -> bool) -> Vec<String> {
        let Ok(guard) = self.picker.read() else {
            return Vec::new();
        };
        let picker = guard.as_ref();
        picker.map_or_else(Vec::new, |picker| Self::select(picker, prefix, wanted))
    }

    fn select(
        picker: &FilePicker,
        prefix: &str,
        wanted: impl Fn(&FileItem) -> bool,
    ) -> Vec<String> {
        picker
            .get_files()
            .iter()
            .filter(|item| !item.is_deleted() && wanted(item))
            .map(|item| item.relative_path(picker))
            .filter(|relative| relative.starts_with(prefix))
            .collect()
    }

    // An edit replaces a regular file at the same path. Refresh its content
    // under the picker lock without rebuilding the walker's ignore rules.
    // The watcher still handles the event and updates the file's rank.
    fn replace_indexed(&self, path: &Path) -> bool {
        if matches!(
            path.file_name().and_then(|n| n.to_str()),
            Some(".gitignore" | ".ignore" | ".rgignore")
        ) {
            return false;
        }
        let Ok(mut guard) = self.picker.write() else {
            return false;
        };
        let Some(picker) = guard.as_mut() else {
            return false;
        };
        if picker.is_scan_active()
            || !picker.is_watcher_ready()
            || picker
                .get_file_by_path(path)
                .is_none_or(|item| item.is_deleted())
            || !path.symlink_metadata().is_ok_and(|m| m.is_file())
        {
            return false;
        }
        picker.handle_create_or_modify(path).is_some()
    }

    fn refresh(&self, paths: &[PathBuf]) {
        let _ = self.picker.refresh_paths(frecency(), paths, REFRESH);
    }

    fn track(&self, path: &Path, tracker: &FrecencyTracker) {
        if let Ok(mut guard) = self.picker.write()
            && let Some(picker) = guard.as_mut()
        {
            let _ = picker.update_single_file_frecency(path, tracker);
        }
    }
}

/// True when the FFF search finds every file that the caller's matcher finds.
/// A literal search folds only ASCII letters, and FFF reads `\n` in a term as
/// a line break.
fn prefilters(terms: &[String], regex: bool) -> bool {
    terms.iter().all(|term| {
        if regex {
            !term.contains("\\n")
        } else {
            term.is_ascii() && !term.contains('\\')
        }
    })
}

#[derive(Default)]
struct Pool {
    slots: HashMap<(PathBuf, Settings), (Arc<Index>, Instant)>,
    settings: HashMap<PathBuf, Settings>,
}

impl Pool {
    fn retire(&mut self, now: Instant, slots: usize, ttl: Duration) -> Vec<(Arc<Index>, Instant)> {
        let mut idle: Vec<_> = self
            .slots
            .iter()
            .filter(|(_, (index, _))| Arc::strong_count(index) == 1)
            .map(|(key, (_, used))| (*used, key.clone()))
            .collect();
        idle.sort_unstable_by_key(|(used, _)| *used);
        let mut retired = Vec::new();
        for (used, key) in idle {
            if self.slots.len() <= slots && now.saturating_duration_since(used) < ttl {
                break;
            }
            retired.extend(self.slots.remove(&key));
        }
        retired
    }
}

/// Retire idle indexes even when no new search roots are opened.
pub fn sweep_idle(ttl: Duration) {
    let retired = pool().retire(Instant::now(), SLOTS, ttl);
    // Dropping an index stops its watcher. Do not hold the pool lock then.
    drop(retired);
}

fn pool() -> MutexGuard<'static, Pool> {
    static POOL: OnceLock<Mutex<Pool>> = OnceLock::new();
    POOL.get_or_init(Mutex::default)
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
}

fn frecency() -> &'static SharedFrecency {
    static FRECENCY: OnceLock<SharedFrecency> = OnceLock::new();
    FRECENCY.get_or_init(SharedFrecency::default)
}

// A single LMDB commit can flush the device cache on macOS. Share it across
// sessions and cap both the backlog and the time we wait for more opens.
const ACCESS_QUEUE: usize = 1024;
const ACCESS_BATCH: usize = 256;
const ACCESS_WINDOW: Duration = Duration::from_millis(500);

enum Access {
    Open(PathBuf),
    Flush(mpsc::Sender<()>),
}

static ACCESSES: OnceLock<Option<mpsc::SyncSender<Access>>> = OnceLock::new();

/// Keep the frecency history in `directory`. Only the first call has an effect.
pub fn open_frecency(directory: &Path) {
    ACCESSES.get_or_init(|| {
        std::fs::create_dir_all(directory).ok()?;
        frecency()
            .init(FrecencyTracker::open(directory).ok()?)
            .ok()?;
        let (send, receive) = mpsc::sync_channel(ACCESS_QUEUE);
        std::thread::Builder::new()
            .name("vis-search-frecency".into())
            .spawn(move || record_accesses(receive, update_scores))
            .ok()?;
        Some(send)
    });
}

/// Give the last opens a chance to reach disk during gateway shutdown.
pub fn flush_frecency() {
    if let Some(Some(send)) = ACCESSES.get() {
        let (done, wait) = mpsc::channel();
        if send.try_send(Access::Flush(done)).is_ok() {
            let _ = wait.recv_timeout(Duration::from_secs(1));
        }
    }
}

fn record_accesses(receive: mpsc::Receiver<Access>, mut save: impl FnMut(&mut Vec<PathBuf>)) {
    let mut batch = Vec::new();
    while let Ok(mut event) = receive.recv() {
        let start = Instant::now();
        let reply = loop {
            match event {
                Access::Open(path) => batch.push(path),
                Access::Flush(reply) => break Some(reply),
            }
            if batch.len() == ACCESS_BATCH {
                break None;
            }
            let Some(left) = ACCESS_WINDOW.checked_sub(start.elapsed()) else {
                break None;
            };
            let Ok(next) = receive.recv_timeout(left) else {
                break None;
            };
            event = next;
        };
        if !batch.is_empty() {
            save(&mut batch);
            batch.clear();
        }
        if let Some(reply) = reply {
            let _ = reply.send(());
        }
    }
}

fn update_scores(batch: &mut Vec<PathBuf>) {
    let Ok(guard) = frecency().read() else {
        return;
    };
    let Some(tracker) = guard.as_ref() else {
        return;
    };
    if tracker.track_accesses(batch).is_err() {
        return;
    }
    // Count every open in the history. Refresh each in-memory score once.
    batch.sort_unstable();
    batch.dedup();
    for path in batch {
        for index in covering(path) {
            index.track(path, tracker);
        }
    }
}

/// Set the search settings of a session root. An index with other settings
/// for the root closes.
pub fn configure(root: &Path, settings: Settings) {
    let stale = {
        let mut pool = pool();
        if pool.settings.get(root) == Some(&settings) {
            return;
        }
        let keys: Vec<_> = pool
            .slots
            .keys()
            .filter(|(path, other)| path == root && *other != settings)
            .cloned()
            .collect();
        pool.settings.insert(root.to_owned(), settings);
        keys.into_iter()
            .filter_map(|key| pool.slots.remove(&key))
            .collect::<Vec<_>>()
    };
    drop(stale);
}

/// The settings of a session root, or the defaults.
pub fn settings(root: &Path) -> Settings {
    pool().settings.get(root).cloned().unwrap_or_default()
}

/// The folders below `root` that the ignore rules keep, from one walk without an index.
pub fn folders(root: &Path, settings: &Settings) -> Option<Vec<PathBuf>> {
    let options = ListOptions {
        max_depth: usize::MAX,
        include_hidden: true,
        respect_ignore_files: true,
        follow_symlinks: false,
    };
    let listed = list_directory_with(root, &options, &settings.overlay(root)).ok()?;
    let folders = listed.into_iter().filter(|entry| entry.is_dir);
    Some(
        folders
            .map(|entry| root.join(entry.relative_path))
            .collect(),
    )
}

/// The pooled index of `root`. The first call starts the scan.
pub fn index(root: &Path, settings: &Settings) -> Result<Arc<Index>, String> {
    let now = Instant::now();
    let key = (root.to_owned(), settings.clone());
    let found = {
        let mut pool = pool();
        if let Some((index, used)) = pool.slots.get_mut(&key) {
            *used = now;
            Some(Arc::clone(index))
        } else {
            None
        }
    };
    if let Some(index) = found {
        return Ok(index);
    }
    let fresh = Arc::new(Index::open(root, settings, Kind::Pooled)?);
    let (index, retired) = {
        let mut pool = pool();
        if let Some((existing, used)) = pool.slots.get_mut(&key) {
            *used = Instant::now();
            (Arc::clone(existing), Vec::new())
        } else {
            let now = Instant::now();
            let retired = pool.retire(now, SLOTS.saturating_sub(1), Duration::MAX);
            if pool.slots.len() < SLOTS {
                pool.slots.insert(key, (Arc::clone(&fresh), now));
            }
            (fresh, retired)
        }
    };
    drop(retired);
    Ok(index)
}

/// Start the pooled index of a session root in the background.
pub fn prewarm(root: PathBuf) {
    let _ = std::thread::Builder::new()
        .name("vis-search-prewarm".into())
        .spawn(move || {
            let settings = settings(&root);
            let _ = index(&root, &settings);
        });
}

fn covering(path: &Path) -> Vec<Arc<Index>> {
    let now = Instant::now();
    pool()
        .slots
        .values_mut()
        .filter(|(index, _)| path.starts_with(&index.root))
        .map(|(index, used)| {
            *used = now;
            Arc::clone(index)
        })
        .collect()
}

/// A slow or full history queue must never block a file read.
pub fn accessed(path: &Path) {
    // FFF keys are UTF-8. One invalid path would abort the whole transaction.
    if let Some(Some(send)) = ACCESSES.get()
        && path.to_str().is_some()
    {
        let _ = send.try_send(Access::Open(path.to_owned()));
    }
}

pub(super) fn edited(path: &Path) {
    for index in covering(path) {
        if !index.replace_indexed(path) {
            index.refresh(&[path.to_owned()]);
        }
    }
}

/// A tool changed these files. The next search sees the change.
pub fn changed(paths: &[PathBuf]) {
    for path in paths {
        for index in covering(path) {
            index.refresh(std::slice::from_ref(path));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn history_flush_counts_repeats_and_keeps_later_opens_separate() {
        let (send, receive) = mpsc::channel();
        let (done, wait) = mpsc::channel();
        for path in ["a", "b", "a"] {
            send.send(Access::Open(path.into())).unwrap();
        }
        send.send(Access::Flush(done)).unwrap();
        send.send(Access::Open("c".into())).unwrap();
        drop(send);
        let mut batches = Vec::new();
        record_accesses(receive, |paths| {
            batches.push(paths.clone());
            if batches.len() == 1 {
                assert!(wait.try_recv().is_err());
            }
        });
        wait.try_recv().unwrap();
        assert_eq!(
            batches,
            [
                vec![PathBuf::from("a"), "b".into(), "a".into()],
                vec!["c".into()]
            ]
        );
    }

    #[test]
    fn history_bounds_a_burst_and_drains_on_disconnect() {
        let (send, receive) = mpsc::channel();
        for _ in 0..=ACCESS_BATCH {
            send.send(Access::Open("a".into())).unwrap();
        }
        drop(send);
        let mut sizes = Vec::new();
        record_accesses(receive, |paths| sizes.push(paths.len()));
        assert_eq!(sizes, [ACCESS_BATCH, 1]);
    }

    #[test]
    fn idle_sweep_without_an_insert_keeps_only_indexes_still_in_use() {
        let mut pool = Pool::default();
        let now = Instant::now();
        let settings = Settings::default();
        let index = |name| {
            Arc::new(Index {
                root: PathBuf::from(name),
                picker: SharedFilePicker::default(),
                checked: Mutex::new(SystemTime::now()),
            })
        };
        let busy = index("busy");
        pool.slots
            .insert((busy.root.clone(), settings.clone()), (busy.clone(), now));
        pool.slots
            .insert((PathBuf::from("idle"), settings), (index("idle"), now));
        let ttl = Duration::from_secs(60);
        let later = now.checked_add(ttl).unwrap();
        assert_eq!(pool.retire(later, SLOTS, ttl).len(), 1);
        assert_eq!(pool.slots.len(), 1);
        drop(busy);
        assert_eq!(pool.retire(later, SLOTS, ttl).len(), 1);
        assert!(pool.slots.is_empty());
    }

    #[test]
    fn updating_a_path_keeps_its_index_warm() {
        let root = PathBuf::from("index-refresh-test");
        let key = (root.clone(), Settings::default());
        let now = Instant::now();
        let index = Arc::new(Index {
            root: root.clone(),
            picker: SharedFilePicker::default(),
            checked: Mutex::new(SystemTime::now()),
        });
        pool().slots.insert(
            key.clone(),
            (
                index.clone(),
                now.checked_sub(Duration::from_secs(60)).unwrap(),
            ),
        );
        changed(&[root.join("file")]);
        let (_, used) = pool().slots.remove(&key).unwrap();
        assert!(used >= now, "a file update did not refresh the idle clock");
    }

    #[test]
    fn edit_refreshes_only_live_indexed_files() {
        use std::fs;
        let root = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-index-edit-{}", std::process::id()));
        fs::create_dir(&root).unwrap();
        let file = root.join("code.rs");
        let rules = root.join(".gitignore");
        let ignored = root.join("ignored.rs");
        fs::write(&rules, "ignored.rs\n").unwrap();
        fs::write(&ignored, "excluded").unwrap();
        fs::write(&file, "old_token").unwrap();
        let index = Index::open(&root, &Settings::default(), Kind::Pooled).unwrap();
        let wait = Duration::from_secs(60);
        assert!(index.picker.wait_for_indexing_complete(wait));
        assert!(index.picker.wait_for_watcher(wait));
        let finds = |term: &str| {
            let hits = index.grep(&[term.to_owned()], false, "", wait).unwrap();
            assert!(hits.complete);
            hits.files.iter().any(|file| file == "code.rs")
        };
        assert!(finds("old_token"));
        fs::write(&file, "new_token").unwrap();
        // The tree is new, so a second scan follows the start of the watcher. An edit waits then.
        let start = Instant::now();
        while !index.replace_indexed(&file) {
            assert!(start.elapsed() < wait, "the second scan did not end");
            std::thread::sleep(Duration::from_millis(5));
        }
        assert!(finds("new_token"));
        assert!(!finds("old_token"));
        assert!(!index.replace_indexed(&rules));
        assert!(!index.replace_indexed(&ignored));
        fs::remove_file(&file).unwrap();
        assert!(!index.replace_indexed(&file));
        drop(index);
        fs::remove_dir_all(root).unwrap();
    }

    #[test]
    fn the_index_reads_files_up_to_the_size_limit() {
        let root = vis_testkit::current_workspace()
            .unwrap()
            .join("crates/gateway/vis-tools");
        let index = Index::open(&root, &Settings::default(), Kind::Snapshot).unwrap();
        let picker = index.picker.read().unwrap();
        let budget = picker.as_ref().unwrap().cache_budget();
        assert_eq!(budget.max_file_size, MAX_FILE_BYTES);
    }

    #[test]
    fn only_safe_terms_use_the_index_prefilter() {
        let terms = |items: &[&str]| items.iter().map(|s| (*s).to_owned()).collect::<Vec<_>>();
        for (items, regex, expected) in [
            (["needle", "Other"].as_slice(), false, true),
            (&["ünïcode"], false, false),
            (&["a\\nb"], false, false),
            (&["\\bword\\b", "ü+"], true, true),
            (&["one\\ntwo"], true, false),
        ] {
            assert_eq!(prefilters(&terms(items), regex), expected, "{items:?}");
        }
    }
}
