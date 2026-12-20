//! Keep only content fingerprints and Git object IDs, scoped to one granted root.
use super::{Git, Repository, checked, safe_path};
use serde_json::{Value, json};
use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    path::Path,
    sync::{Condvar, Mutex},
    time::{Duration, Instant},
};
use vis_codec::etag::sha256_hex;

#[derive(Default)]
pub(crate) struct Journal {
    snapshots: Mutex<VecDeque<Snapshot>>,
    changed: Condvar,
}

struct Snapshot {
    sequence: u64,
    changed: Option<BTreeSet<String>>,
    stamps: BTreeMap<String, String>,
    content: String,
    head: String,
    revision: String,
    dirty: BTreeMap<String, String>,
}

#[cfg(all(test, unix))]
pub(super) fn language_changes(root: &Path) -> Value {
    Journal::default().changes(root, None)
}

impl Journal {
    pub(crate) fn changes(&self, root: &Path, since: Option<&str>) -> Value {
        self.scan(root, since)
            .unwrap_or_else(|| json!({"complete":false,"revision":"","sequence":0,"paths":[]}))
    }

    pub(crate) fn wait(
        &self,
        root: &Path,
        since: &str,
        wait_ms: u64,
        cancel: &vis_guest::native::CallbackCancel,
    ) -> Option<Value> {
        let deadline = Instant::now().checked_add(Duration::from_millis(wait_ms))?;
        while !cancel.is_cancelled() {
            let current = self.changes(root, Some(since));
            if current.get("revision")?.as_str()? != since
                || !current.get("complete")?.as_bool()?
                || Instant::now() >= deadline
            {
                return Some(current);
            }
            // Wake immediately on another session's observation. Recheck the
            // filesystem periodically even when no other session is scanning.
            let timeout = deadline
                .saturating_duration_since(Instant::now())
                .min(Duration::from_secs(1));
            let guard = self.snapshots.lock().ok()?;
            drop(
                self.changed
                    .wait_timeout_while(guard, timeout, |history| {
                        history.back().is_some_and(|last| last.revision == since)
                            && !cancel.is_cancelled()
                    })
                    .ok()?,
            );
        }
        None
    }

    fn scan(&self, root: &Path, since: Option<&str>) -> Option<Value> {
        let mut repo = Repository::find(root).ok()??;
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .ok()?;
        repo.prepare(root, &runtime).ok()?;
        let git = repo.git(root, &runtime);
        if git.top().join(".gitmodules").try_exists().ok()? {
            return None;
        }
        // Serialize observations, including Git reads, so a slow scan cannot
        // publish an older state after a newer one.
        let mut history = self.snapshots.lock().ok()?;
        let mut next = snapshot(git)?;
        if history
            .back()
            .is_none_or(|last| last.content != next.content)
        {
            if let Some(last) = history.back_mut() {
                next.sequence = last.sequence.checked_add(1)?;
                next.changed = delta(git, last, &next).filter(bounded);
                last.stamps.clear();
            }
            next.revision = sha256_hex(format!("{}:{}", next.sequence, next.content).as_bytes());
            history.push_back(next);
            self.changed.notify_all();
            while history.len() > 16 {
                history.pop_front();
            }
        }
        let current = history.back()?;
        let paths = since.map_or_else(
            || Some(current.dirty.keys().cloned().collect()),
            |token| changes_since(&history, token),
        );
        Some(
            json!({"complete":paths.is_some(),"revision":current.revision,"sequence":current.sequence,"paths":paths.unwrap_or_default()}),
        )
    }
}

fn changes_since(history: &VecDeque<Snapshot>, token: &str) -> Option<BTreeSet<String>> {
    let mut entries = history.iter();
    entries.find(|item| item.revision == token)?;
    let mut paths = BTreeSet::new();
    for item in entries {
        paths.extend(item.changed.as_ref()?.iter().cloned());
        if !bounded(&paths) {
            return None;
        }
    }
    Some(paths)
}

// Read inode and change time even for clean tracked inputs: a compiler may
// have read a transient edit that Git no longer reports at the next scan.
#[cfg(unix)]
fn stamps(git: Git<'_>, dirty: &BTreeMap<String, String>) -> Option<BTreeMap<String, String>> {
    let files = checked(
        git.run(&["ls-files", "-z", "--cached", "--", "."]).ok()?,
        "Git files",
    )
    .ok()?;
    let names = std::str::from_utf8(&files).ok()?.split_terminator('\0');
    let mut stamps = BTreeMap::new();
    let mut file_stamp = crate::review::journal::file_stamps(git.0).ok()?;
    let deadline = Instant::now().checked_add(Duration::from_secs(3))?;
    for path in names.chain(dirty.keys().map(String::as_str)) {
        if !safe_path(path) || Instant::now() >= deadline || stamps.len() >= 100_000 {
            return None;
        }
        let stamp = match file_stamp(path) {
            Ok(value) => value,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => String::new(),
            Err(_) => return None,
        };
        stamps.insert(path.to_owned(), stamp);
    }
    Some(stamps)
}

#[cfg(not(unix))]
fn stamps(_: Git<'_>, _: &BTreeMap<String, String>) -> Option<BTreeMap<String, String>> {
    None
}

fn bounded(paths: &BTreeSet<String>) -> bool {
    paths.len() <= 4096 && paths.iter().map(String::len).sum::<usize>() <= 256 * 1024
}

fn delta(git: Git<'_>, old: &Snapshot, new: &Snapshot) -> Option<BTreeSet<String>> {
    let mut paths: BTreeSet<_> = old
        .dirty
        .keys()
        .chain(new.dirty.keys())
        .filter(|p| old.dirty.get(*p) != new.dirty.get(*p))
        .cloned()
        .collect();
    paths.extend(
        old.stamps
            .keys()
            .chain(new.stamps.keys())
            .filter(|p| old.stamps.get(*p) != new.stamps.get(*p))
            .cloned(),
    );
    if old.head != new.head {
        // Both object IDs came from Git, never from a worker's token.
        let diff = git
            .run(&[
                "diff",
                "--no-ext-diff",
                "--no-textconv",
                "--no-renames",
                "--relative",
                "--name-only",
                "-z",
                &old.head,
                &new.head,
                "--",
                ".",
            ])
            .ok()?;
        let bytes = checked(diff, "Git diff").ok()?;
        for path in std::str::from_utf8(&bytes).ok()?.split_terminator('\0') {
            if !safe_path(path) || paths.len() >= 4096 {
                return None;
            }
            paths.insert(path.to_owned());
        }
    }
    Some(paths)
}

fn snapshot(git: Git<'_>) -> Option<Snapshot> {
    let status = git
        .run(&[
            "--no-optional-locks",
            "status",
            "--porcelain=v2",
            "--branch",
            "--no-renames",
            "--untracked-files=all",
            "--ignore-submodules=all",
            "-z",
            "--",
            ".",
        ])
        .ok()?;
    let bytes = checked(status, "Git status").ok()?;
    let mut paths = BTreeSet::new();
    let mut head = None;
    for row in std::str::from_utf8(&bytes).ok()?.split_terminator('\0') {
        if let Some(oid) = row.strip_prefix("# branch.oid ") {
            if oid != "(initial)" && !oid.bytes().all(|b| b.is_ascii_hexdigit()) {
                return None;
            }
            head = Some(oid.to_owned());
        } else if !row.starts_with("# ") {
            let name = row
                .strip_prefix("? ")
                .or_else(|| row.strip_prefix("1 ")?.splitn(8, ' ').nth(7))?;
            if !safe_path(name) || paths.len() >= 4096 {
                return None;
            }
            let relative = git
                .top()
                .join(name)
                .strip_prefix(git.0)
                .ok()?
                .to_str()?
                .to_owned();
            paths.insert(if cfg!(windows) {
                relative.replace('\\', "/")
            } else {
                relative
            });
        }
    }
    if !bounded(&paths) {
        return None;
    }
    let dirty = fingerprints(git.0, paths)?;
    let head = head?;
    let stamps = stamps(git, &dirty)?;
    let content = sha256_hex(&serde_json::to_vec(&(&head, &dirty, &stamps)).ok()?);
    Some(Snapshot {
        head,
        revision: String::new(),
        sequence: 1,
        changed: None,
        stamps,
        content,
        dirty,
    })
}

#[cfg(unix)]
fn fingerprints(root: &Path, paths: BTreeSet<String>) -> Option<BTreeMap<String, String>> {
    let deadline = Instant::now().checked_add(Duration::from_secs(3))?;
    let mut result = BTreeMap::new();
    for path in paths {
        if Instant::now() >= deadline {
            return None;
        }
        let digest = match crate::review::journal::fingerprint(root, &path, deadline) {
            Ok(value) => value,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => String::new(),
            Err(_) => return None,
        };
        result.insert(path, digest);
    }
    Some(result)
}

#[cfg(not(unix))]
fn fingerprints(_: &Path, paths: BTreeSet<String>) -> Option<BTreeMap<String, String>> {
    // Never follow a reparse point on platforms without pinned traversal.
    paths.is_empty().then(BTreeMap::new)
}
