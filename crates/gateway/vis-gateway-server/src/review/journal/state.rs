//! Persist checkpoints and content independently; restore only unchanged live files.

use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet},
    ffi::CString,
    fs::File,
    io::{self, Read},
    path::{Path, PathBuf},
    process::{Output, Stdio},
    time::{Duration, Instant},
};

use super::{Blob, Change, Changes, Journal, MAX_BLOB, Snapshot, fs as safe};
use tokio::process::Command;
use vis_codec::etag::sha256_hex;

const SCAN_LIMIT: Duration = Duration::from_secs(2);

#[cfg(test)]
thread_local! {
    pub(super) static BEFORE_SCAN: std::cell::Cell<Option<Box<dyn FnOnce()>>> =
        const { std::cell::Cell::new(None) };
}

/// Stores hold a shared lock from the first scan through the last save. Skip a busy pool.
pub(crate) fn collect(home: &Path) -> io::Result<()> {
    let root = home.canonicalize()?.join("review");
    let review = match safe::root(&root) {
        Err(error) if missing(&error) => return Ok(()),
        other => other?,
    };
    let objects = safe::subdir(&review, &CString::new("objects")?)?;
    collect_pool(&root, &review, &objects)
}

pub(super) fn collect_pool(root: &Path, review: &File, objects: &File) -> io::Result<()> {
    match objects.try_lock() {
        Ok(()) => (),
        Err(std::fs::TryLockError::WouldBlock) => return Ok(()),
        Err(std::fs::TryLockError::Error(error)) => return Err(error),
    }
    // A fork can retain this descriptor even when a corrupt journal aborts the scan.
    let result = sweep(root, review, objects);
    result.and(objects.unlock())
}

// Collection holds the object pool lock across every journal. Buffer the
// decoder's byte iterator so one byte does not cost one system call.
pub(super) fn read_journal(input: impl Read) -> serde_json::Result<Journal> {
    serde_json::from_reader(io::BufReader::new(input))
}

fn sweep(root: &Path, review: &File, objects: &File) -> io::Result<()> {
    use std::os::unix::fs::MetadataExt;
    let journals = safe::subdir(review, &CString::new("journals")?)?;
    let mut live = BTreeSet::new();
    // Any unreadable journal or incomplete directory listing must abort before deletion.
    let path = root.join("journals");
    let entries = std::fs::read_dir(&path)?;
    let actual = std::fs::symlink_metadata(&path)?;
    let pinned = journals.metadata()?;
    if (actual.dev(), actual.ino()) != (pinned.dev(), pinned.ino()) {
        return Err(io::Error::other(
            "Review journals changed during collection",
        ));
    }
    for entry in entries {
        let name = entry?.file_name();
        let key = name.as_encoded_bytes();
        if !digest_name(key) {
            continue;
        }
        let file = safe::input(&journals, &CString::new(key)?)?;
        let journal: Journal = read_journal(file)?;
        live.extend(references(&journal).map(str::to_owned));
    }
    for name in safe::names(objects, Instant::now() + Duration::from_secs(30))? {
        if digest_name(name.as_bytes()) && !live.contains(name.to_str().map_err(io::Error::other)?)
        {
            safe::remove(objects, &name)?;
        }
    }
    Ok(())
}

fn digest_name(name: &[u8]) -> bool {
    name.len() == 64 && name.iter().all(u8::is_ascii_hexdigit)
}

#[derive(Debug, Default)]
struct Pending {
    bytes: usize,
    blobs: BTreeMap<String, Vec<u8>>,
}

fn references(journal: &Journal) -> impl Iterator<Item = &str> {
    journal
        .baseline
        .values()
        .chain(journal.steps.iter().flat_map(|step| {
            step.changes
                .values()
                .flat_map(|change| change.before.iter().chain(&change.after))
        }))
        .filter(|blob| blob.kept)
        .map(|blob| blob.digest.as_str())
}

#[derive(Debug)]
pub(super) struct Store {
    pub(super) root: PathBuf,
    workspace: File,
    excluded: Option<PathBuf>,
    pending: RefCell<Pending>,
    objects: File,
    journals: File,
}

impl Drop for Store {
    fn drop(&mut self) {
        // A fork can keep the descriptor open past the end of this step.
        let _ = self.objects.unlock();
    }
}

impl Store {
    #[cfg(test)]
    pub(super) fn clone_objects(&self) -> io::Result<File> {
        self.objects.try_clone()
    }

    pub(super) fn open(home: &Path, root: &Path) -> Result<Self, String> {
        let open = || {
            let root = root.canonicalize()?;
            if root.parent().is_none() {
                return Err(io::Error::other(
                    "Review requires a workspace narrower than the filesystem root.",
                ));
            }
            let workspace = safe::root(&root)?;
            let home = home.canonicalize()?;
            let review_path = home.join("review");
            if root.starts_with(&review_path) {
                return Err(io::Error::other("Review cannot capture its own store."));
            }
            // If the workspace contains VIS_HOME, none of its private state is workspace content.
            let excluded = if home == root { &review_path } else { &home };
            let excluded = excluded.strip_prefix(&root).ok().map(Path::to_path_buf);
            let review = safe::dir(&safe::root(&home)?, "review")?;
            let objects = safe::dir(&review, "objects")?;
            objects.lock_shared()?;
            let journals = safe::dir(&review, "journals")?;
            Ok(Self {
                root,
                workspace,
                excluded,
                pending: RefCell::default(),
                objects,
                journals,
            })
        };
        open().map_err(|error: io::Error| error.to_string())
    }

    pub(super) fn key(&self, sid: &str) -> String {
        use std::os::unix::ffi::OsStrExt;
        let mut key = self.root.as_os_str().as_bytes().to_vec();
        key.push(0);
        key.extend_from_slice(sid.as_bytes());
        sha256_hex(&key)
    }

    pub(super) fn allowed(&self, path: &str) -> bool {
        safe::valid(path)
            && !path.split('/').any(|part| {
                matches!(
                    part,
                    ".todos"
                        | ".cpcache"
                        | "__pycache__"
                        | ".pytest_cache"
                        | ".mypy_cache"
                        | ".ruff_cache"
                )
            })
            && !["-wal", "-shm", "-journal"].iter().any(|suffix| {
                path.strip_suffix(suffix).is_some_and(|db| {
                    db.ends_with(".db") || db.ends_with(".sqlite") || db.ends_with(".sqlite3")
                })
            })
            && !self
                .excluded
                .as_ref()
                .is_some_and(|excluded| Path::new(path).starts_with(excluded))
    }

    pub(super) fn load(&self, sid: &str) -> Result<Option<Journal>, String> {
        let name = c_name(&self.key(sid))?;
        match safe::input(&self.journals, &name) {
            Ok(file) => read_journal(file)
                .map(Some)
                .map_err(|error| error.to_string()),
            Err(error) if missing(&error) => Ok(None),
            Err(error) => Err(error.to_string()),
        }
    }

    pub(super) fn save(&self, sid: &str, journal: &Journal) -> Result<(), String> {
        let name = c_name(&self.key(sid))?;
        let data = serde_json::to_vec(journal).map_err(|error| error.to_string())?;
        // Serialize publication and rollback across workspaces sharing this object pool.
        let publish = || -> io::Result<()> {
            let lock = safe::subdir(&self.journals, &CString::new(".")?)?;
            lock.lock()?;
            let mut pending = self.pending.borrow_mut();
            let mut created = Vec::new();
            let mut commit = || -> io::Result<()> {
                for digest in references(journal).collect::<BTreeSet<_>>() {
                    let Some(bytes) = pending.blobs.get(digest) else {
                        continue;
                    };
                    let key = CString::new(digest)?;
                    match safe::input(&self.objects, &key) {
                        Ok(_) => continue,
                        Err(error) if missing(&error) => (),
                        Err(error) => return Err(error),
                    }
                    safe::write(&self.objects, &key, 0o600, bytes, || Ok(()))?;
                    created.push(key);
                }
                safe::write(&self.journals, &name, 0o600, &data, || Ok(()))
            };
            if let Err(error) = commit() {
                for key in created {
                    safe::remove(&self.objects, &key)?;
                }
                return Err(error);
            }
            for key in created {
                if let Some(bytes) = pending
                    .blobs
                    .remove(key.to_str().map_err(io::Error::other)?)
                {
                    pending.bytes -= bytes.len();
                }
            }
            Ok(())
        };
        publish().map_err(|error| error.to_string())
    }

    fn git(&self) -> Command {
        let mut git = Command::new("git");
        git.current_dir(&self.root)
            .env_clear()
            .env("GIT_OPTIONAL_LOCKS", "0")
            .env("GIT_TERMINAL_PROMPT", "0")
            .env("LC_ALL", "C")
            .stdin(Stdio::null())
            .kill_on_drop(true);
        for key in ["PATH", "HOME", "XDG_CONFIG_HOME"] {
            if let Some(value) = std::env::var_os(key) {
                git.env(key, value);
            }
        }
        git.args([
            "--literal-pathspecs",
            "-c",
            "core.fsmonitor=false",
            "-c",
            "core.untrackedCache=false",
        ]);
        git
    }

    /// Git in this workspace, or None when Git is missing or the workspace is no work tree.
    pub(super) fn work_tree(&self, deadline: Instant) -> io::Result<Option<WorkTree<'_>>> {
        let tree = WorkTree {
            store: self,
            runtime: tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()?,
            deadline,
        };
        let inside = match tree.run(&["rev-parse", "--is-inside-work-tree"]) {
            Ok(output) => output.status.success() && output.stdout == b"true\n",
            Err(error) if missing(&error) => false,
            Err(error) => return Err(error),
        };
        Ok(inside.then_some(tree))
    }

    fn git_paths(&self, path: &str, deadline: Instant) -> io::Result<Option<Vec<u8>>> {
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()?;
        let output = |args: &[&str]| -> io::Result<Output> {
            safe::check_deadline(deadline)?;
            runtime.block_on(async {
                tokio::time::timeout_at(deadline.into(), self.git().args(args).output()).await?
            })
        };
        let inside = match output(&["rev-parse", "--is-inside-work-tree"]) {
            Ok(output) => output.status.success() && output.stdout == b"true\n",
            Err(error) if missing(&error) => false,
            Err(error) => return Err(error),
        };
        if !inside {
            return Ok(None);
        }
        let output = output(&[
            "ls-files",
            "--cached",
            "--others",
            "--exclude-standard",
            "-z",
            "--",
            path,
        ])?;
        if !output.status.success() {
            return Err(io::Error::other(
                "Git could not list workspace files for Review.",
            ));
        }
        Ok(Some(output.stdout))
    }

    pub(super) fn snapshot(&self, cache: Option<&Snapshot>) -> Result<Snapshot, String> {
        self.scan(cache, Instant::now() + SCAN_LIMIT)
            .map_err(|error| error.to_string())
    }

    pub(super) fn scan(&self, cache: Option<&Snapshot>, deadline: Instant) -> io::Result<Snapshot> {
        #[cfg(test)]
        BEFORE_SCAN.with(|hook| {
            if let Some(hook) = hook.take() {
                hook();
            }
        });
        safe::check_deadline(deadline)?;
        let mut out = Snapshot::new();
        // git lists paths sorted, so files of one directory come together.
        let mut dirs = safe::LastDir::default();
        let Some(paths) = self.git_paths(".", deadline)? else {
            self.walk(Path::new(""), &self.workspace, cache, &mut out, deadline)?;
            return Ok(out);
        };
        for path in paths
            .split(|byte| *byte == 0)
            .filter_map(|path| std::str::from_utf8(path).ok())
        {
            safe::check_deadline(deadline)?;
            if self.allowed(path) && !out.contains_key(path) {
                self.capture(path, cache, &mut out, deadline, &mut dirs)?;
            }
        }
        Ok(out)
    }

    pub(super) fn snapshot_path(
        &self,
        path: &str,
        cache: Option<&Snapshot>,
    ) -> Result<Snapshot, String> {
        let capture = || {
            let deadline = Instant::now() + SCAN_LIMIT;
            let mut out = Snapshot::new();
            if self.allowed(path)
                && self.git_paths(path, deadline)?.is_none_or(|paths| {
                    paths
                        .split(|byte| *byte == 0)
                        .any(|name| name == path.as_bytes())
                })
            {
                self.capture(
                    path,
                    cache,
                    &mut out,
                    deadline,
                    &mut safe::LastDir::default(),
                )?;
            }
            Ok(out)
        };
        capture().map_err(|error: io::Error| error.to_string())
    }

    fn walk(
        &self,
        prefix: &Path,
        dir: &File,
        cache: Option<&Snapshot>,
        out: &mut Snapshot,
        deadline: Instant,
    ) -> io::Result<()> {
        for name in safe::names(dir, deadline)? {
            safe::check_deadline(deadline)?;
            let Ok(name_str) = name.to_str() else {
                continue;
            };
            let relative = prefix.join(name_str);
            let Some(path) = relative.to_str().filter(|path| self.allowed(path)) else {
                continue;
            };
            match safe::subdir(dir, &name) {
                Ok(subdir) => self.walk(&relative, &subdir, cache, out, deadline)?,
                Err(error) if matches!(error.raw_os_error(), Some(libc::ENOTDIR | libc::ELOOP)) => {
                    self.capture(path, cache, out, deadline, &mut safe::LastDir::default())?;
                }
                Err(error) if missing(&error) => (),
                Err(error) => return Err(error),
            }
        }
        Ok(())
    }

    fn capture(
        &self,
        path: &str,
        cache: Option<&Snapshot>,
        out: &mut Snapshot,
        deadline: Instant,
        dirs: &mut safe::LastDir,
    ) -> io::Result<()> {
        let mut read = || {
            let (dir, name) = dirs.parent(&self.workspace, path)?;
            safe::read(
                dir,
                &name,
                cache.and_then(|cache| cache.get(path)),
                Some(deadline),
            )
        };
        match read() {
            Ok((blob, bytes)) => {
                if let Some(bytes) = bytes {
                    self.stage(&blob, bytes)?;
                }
                out.insert(path.into(), blob);
                Ok(())
            }
            Err(error)
                if missing(&error)
                    || error.kind() == io::ErrorKind::Unsupported
                    || matches!(error.raw_os_error(), Some(libc::ENOTDIR | libc::ELOOP)) =>
            {
                Ok(())
            }
            Err(error) => Err(error),
        }
    }

    fn stage(&self, blob: &Blob, bytes: Vec<u8>) -> io::Result<()> {
        let mut pending = self.pending.borrow_mut();
        if pending.blobs.contains_key(&blob.digest) {
            return Ok(());
        }
        let name = CString::new(blob.digest.as_str())?;
        // Never reuse a new object while another publisher can still roll it back.
        self.journals.lock_shared()?;
        let found = safe::input(&self.objects, &name);
        self.journals.unlock()?;
        match found {
            Ok(_) => return Ok(()),
            Err(error) if missing(&error) => (),
            Err(error) => return Err(error),
        }
        if pending.bytes.saturating_add(bytes.len()) > 128 * 1024 * 1024 {
            return Err(io::Error::other(
                "Review snapshot exceeds 128 MiB of new content.",
            ));
        }
        pending.bytes += bytes.len();
        pending.blobs.insert(blob.digest.clone(), bytes);
        Ok(())
    }

    pub(super) fn bytes(&self, blob: &Blob) -> Result<Option<Vec<u8>>, String> {
        if !blob.kept {
            return Ok(None);
        }
        if blob.digest.len() != 64 || !blob.digest.bytes().all(|byte| byte.is_ascii_hexdigit()) {
            return Err("Invalid Review object key.".into());
        }
        let name = c_name(&blob.digest)?;
        let file = safe::input(&self.objects, &name).map_err(|error| error.to_string())?;
        let mut data = Vec::new();
        let limit = u64::try_from(MAX_BLOB).map_err(|error| error.to_string())?;
        file.take(limit.saturating_add(1))
            .read_to_end(&mut data)
            .map_err(|error| error.to_string())?;
        if data.len() > MAX_BLOB || sha256_hex(&data) != blob.digest {
            return Err("A saved Review file is corrupt.".into());
        }
        Ok(Some(data))
    }

    fn current(&self, path: &str) -> io::Result<Option<Blob>> {
        match safe::parent(&self.workspace, path, false) {
            Ok((dir, name)) => live(&dir, &name),
            Err(error) if missing(&error) => Ok(None),
            Err(error) => Err(error),
        }
    }

    fn restore(&self, path: &str, change: &Change) -> io::Result<bool> {
        if !self.allowed(path) {
            return Err(io::Error::other("Invalid Review path."));
        }
        let current = self.current(path)?;
        if current == change.before {
            return Ok(false);
        }
        if current != change.after {
            return Err(conflict());
        }
        let expected = change.after.as_ref();
        if let Some(prior) = &change.before {
            let bytes = self
                .bytes(prior)
                .map_err(io::Error::other)?
                .ok_or_else(|| io::Error::other("No saved copy (file exceeded 8 MiB)."))?;
            let (dir, name) = safe::parent(&self.workspace, path, expected.is_none())?;
            safe::write(&dir, &name, prior.mode & 0o777, &bytes, || {
                check_live(&dir, &name, expected)
            })?;
        } else {
            let (dir, name) = safe::parent(&self.workspace, path, false)?;
            check_live(&dir, &name, expected)?;
            safe::remove(&dir, &name)?;
        }
        Ok(true)
    }
}

pub(super) struct WorkTree<'a> {
    store: &'a Store,
    runtime: tokio::runtime::Runtime,
    deadline: Instant,
}

impl WorkTree<'_> {
    /// Run one Git command in the workspace before the deadline.
    pub(super) fn run(&self, args: &[&str]) -> io::Result<Output> {
        safe::check_deadline(self.deadline)?;
        self.runtime.block_on(async {
            tokio::time::timeout_at(self.deadline.into(), self.store.git().args(args).output())
                .await?
        })
    }
}

fn c_name(name: &str) -> Result<CString, String> {
    CString::new(name).map_err(|error| error.to_string())
}

fn missing(error: &io::Error) -> bool {
    error.kind() == io::ErrorKind::NotFound
}

fn conflict() -> io::Error {
    io::Error::other("File changed after the chosen checkpoint.")
}

fn live(dir: &File, name: &CString) -> io::Result<Option<Blob>> {
    match safe::read(dir, name, None, None) {
        Ok((blob, _)) => Ok(Some(blob)),
        Err(error) if missing(&error) => Ok(None),
        Err(error) => Err(error),
    }
}

fn check_live(dir: &File, name: &CString, expected: Option<&Blob>) -> io::Result<()> {
    if live(dir, name)?.as_ref() == expected {
        Ok(())
    } else {
        Err(conflict())
    }
}

pub(super) fn undo(store: &Store, plan: &Changes) -> (Changes, Vec<String>) {
    let mut applied = Changes::new();
    let mut refused = Vec::new();
    for (path, change) in plan {
        match store.restore(path, change) {
            Ok(true) => {
                applied.insert(
                    path.clone(),
                    Change {
                        before: change.after.clone(),
                        after: change.before.clone(),
                    },
                );
            }
            Ok(false) => (),
            Err(error) => refused.push(format!("{path}: {error}")),
        }
    }
    (applied, refused)
}
