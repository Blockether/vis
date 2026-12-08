//! Cache a verified package on filesystems with reliable Unix change times.

use super::{MAX_ENTRIES, NAME, Package, manifest_bytes, mark, sha256_hex};

#[cfg(target_os = "macos")]
mod darwin;
mod watch;
use std::{
    fs::{self, File, Metadata, OpenOptions},
    io,
    os::unix::fs::{MetadataExt, OpenOptionsExt},
    path::{Path, PathBuf},
    sync::Mutex,
    time::{Duration, Instant, SystemTime, UNIX_EPOCH},
};

#[derive(Debug, Default)]
pub(crate) struct Cache(Mutex<Option<Verified>>);

/// After a second event, use the metadata check for this long before a new
/// watch starts. Each start opens every entry.
const REARM_DELAY: Duration = Duration::from_secs(30);

#[derive(Debug)]
struct Verified {
    digest: String,
    stamp: Fingerprint,
    watch: Option<watch::Watch>,
    fired: Option<Instant>,
}

impl Verified {
    fn new(digest: String, stamp: Fingerprint) -> Self {
        let watch = watch::Watch::arm(&stamp.entries);
        Self {
            digest,
            stamp,
            watch,
            fired: None,
        }
    }

    fn matches(&mut self, package: &Package, unchanged: impl FnOnce(&Fingerprint) -> bool) -> bool {
        if self.stamp.manifest != package.manifest_sha256 {
            return false;
        }
        if self.quiet(package.root()) {
            return true;
        }
        if unchanged(&self.stamp) {
            self.rearm();
            return true;
        }
        false
    }

    /// True if the watch saw no change and the root path still names the
    /// watched directory. A rename of a parent directory sends no event.
    fn quiet(&self, root: &Path) -> bool {
        self.watch
            .as_ref()
            .is_some_and(|watch| watch.quiet(&self.stamp.entries))
            && root_metadata(root).is_some_and(|meta| {
                self.stamp
                    .entries
                    .first()
                    .is_some_and(|(path, entry)| path == root && *entry == Entry::from(&meta))
            })
    }

    /// Start a new watch after the metadata check found no change. The first
    /// read of a file can change only its access time, so the first event
    /// starts a new watch at once. Later events wait for `REARM_DELAY`.
    fn rearm(&mut self) {
        let recent = self.fired.is_some_and(|at| at.elapsed() < REARM_DELAY);
        if self.watch.take().is_some() {
            self.fired = Some(Instant::now());
        }
        if !recent {
            self.watch = watch::Watch::arm(&self.stamp.entries);
        }
    }
}

#[derive(Debug, Eq, PartialEq)]
struct Fingerprint {
    entries: Vec<(PathBuf, Entry)>,
    manifest: String,
    #[cfg(target_os = "macos")]
    directories: darwin::Directories,
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct Entry {
    device: u64,
    inode: u64,
    mode: u32,
    size: u64,
    mtime: (i64, i64),
    ctime: (i64, i64),
}

impl Cache {
    /// Review the package. Reuse the cached digest while the package is
    /// unchanged. Otherwise read it all and keep the digest for the next review.
    pub(super) fn review(&self, package: &Package, store: &Path) -> io::Result<String> {
        let root = package.root();
        // A concurrent session may be reviewing this same installed package.
        // Keep the lock until the completed digest and its stamp are published.
        let mut cached = self
            .0
            .lock()
            .map_err(|_| io::Error::other("Runtime review failed."))?;
        if let Some(verified) = cached.as_mut()
            && verified.matches(package, |old| unchanged(root, old))
        {
            mark(store, &package.marker(store, ".sha256")?, &verified.digest)?;
            return Ok(verified.digest.clone());
        }
        *cached = None;
        let before = fingerprint(root).filter(|v| v.manifest == package.manifest_sha256);
        let digest = package.full_review(store)?;
        if let Some(before) = before
            && fingerprint(root).as_ref() == Some(&before)
        {
            *cached = Some(Verified::new(digest.clone(), before));
        }
        Ok(digest)
    }

    pub(super) fn verify(&self, package: &Package, store: &Path, digest: &str) -> io::Result<()> {
        let root = package.root();
        self.verify_with(
            package,
            store,
            digest,
            |old| unchanged(root, old),
            || fingerprint(root),
        )
    }

    fn verify_with(
        &self,
        package: &Package,
        store: &Path,
        digest: &str,
        unchanged: impl FnOnce(&Fingerprint) -> bool,
        stamp: impl Fn() -> Option<Fingerprint>,
    ) -> io::Result<()> {
        let mut cached = self
            .0
            .lock()
            .map_err(|_| io::Error::other("Runtime review failed."))?;
        if let Some(verified) = cached.as_mut()
            && verified.digest == digest
            && verified.matches(package, unchanged)
        {
            return mark(store, &package.marker(store, ".sha256")?, digest);
        }
        *cached = None;
        let before = stamp().filter(|v| v.manifest == package.manifest_sha256);
        package.verify(store, digest)?;
        if let Some(before) = before
            && stamp().as_ref() == Some(&before)
        {
            *cached = Some(Verified::new(digest.to_owned(), before));
        }
        Ok(())
    }
}

fn fingerprint(root: &Path) -> Option<Fingerprint> {
    // A write in the same filesystem clock tick can leave ctime unchanged.
    let cutoff = SystemTime::now().checked_sub(Duration::from_secs(1))?;
    scan(root, &root_metadata(root)?, cutoff)
}

fn root_metadata(root: &Path) -> Option<Metadata> {
    if root.canonicalize().ok()? != root {
        return None;
    }
    let directory = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW | libc::O_DIRECTORY)
        .open(root)
        .ok()?;
    if !cacheable(&directory) {
        return None;
    }
    directory.metadata().ok()
}

fn unchanged(root: &Path, old: &Fingerprint) -> bool {
    let Some(cutoff) = SystemTime::now().checked_sub(Duration::from_secs(1)) else {
        return false;
    };
    root_metadata(root).is_some_and(|meta| same_entries(root, &meta, old, cutoff))
}

fn same_entries(root: &Path, root_meta: &Metadata, old: &Fingerprint, cutoff: SystemTime) -> bool {
    let Ok(cutoff) = cutoff.duration_since(UNIX_EPOCH) else {
        return false;
    };
    let Ok(cutoff) = i128::try_from(cutoff.as_nanos()) else {
        return false;
    };
    // An add, remove, or rename changes the parent directory's ctime. The
    // original scan checked every directory and its change time before caching.
    // Walk the recorded names to avoid opening and enumerating each directory.
    old.entries
        .first()
        .is_some_and(|(path, entry)| path == root && *entry == Entry::from(root_meta))
        && entries_unchanged(old, cutoff)
        && manifest_bytes(&root.join(NAME)).is_ok_and(|bytes| sha256_hex(&bytes) == old.manifest)
}

fn entries_unchanged(old: &Fingerprint, cutoff: i128) -> bool {
    if old
        .entries
        .iter()
        .any(|(_, entry)| ctime_nanos(entry.ctime) > cutoff)
    {
        return false;
    }
    #[cfg(target_os = "macos")]
    if let Some(matches) = darwin::unchanged(&old.directories, &old.entries) {
        return matches;
    }
    old.entries.iter().all(|(path, entry)| {
        fs::symlink_metadata(path).is_ok_and(|meta| *entry == Entry::from(&meta))
    })
}

impl From<&Metadata> for Entry {
    fn from(meta: &Metadata) -> Self {
        Self {
            device: meta.dev(),
            inode: meta.ino(),
            mode: meta.mode(),
            size: meta.size(),
            mtime: (meta.mtime(), meta.mtime_nsec()),
            ctime: (meta.ctime(), meta.ctime_nsec()),
        }
    }
}

fn ctime_nanos((secs, nanos): (i64, i64)) -> i128 {
    i128::from(secs)
        .saturating_mul(1_000_000_000)
        .saturating_add(i128::from(nanos))
}

fn scan(root: &Path, root_meta: &Metadata, cutoff: SystemTime) -> Option<Fingerprint> {
    let cutoff = i128::try_from(cutoff.duration_since(UNIX_EPOCH).ok()?.as_nanos()).ok()?;
    let mut pending = vec![root.to_owned()];
    let mut entries = Vec::new();
    while let Some(path) = pending.pop() {
        let meta = fs::symlink_metadata(&path).ok()?;
        if !(meta.is_dir() || meta.is_file())
            || meta.dev() != root_meta.dev()
            || (path == root && (!meta.is_dir() || meta.ino() != root_meta.ino()))
            || ctime_nanos((meta.ctime(), meta.ctime_nsec())) > cutoff
        {
            return None;
        }
        if meta.is_dir() {
            for entry in path.read_dir().ok()? {
                if entries.len() + pending.len() + 1 >= MAX_ENTRIES {
                    return None;
                }
                pending.push(entry.ok()?.path());
            }
        }
        entries.push((path, Entry::from(&meta)));
    }
    let manifest = sha256_hex(&manifest_bytes(&root.join(NAME)).ok()?);
    Some(Fingerprint {
        #[cfg(target_os = "macos")]
        directories: darwin::group(&entries)?,
        entries,
        manifest,
    })
}

fn cacheable(file: &File) -> bool {
    let Ok(fs) = rustix::fs::fstatfs(file) else {
        return false;
    };
    #[cfg(target_os = "macos")]
    return fs.f_flags & libc::MNT_LOCAL as u32 != 0
        && fs.f_fstypename[..5] == [b'a' as _, b'p' as _, b'f' as _, b's' as _, 0];
    #[cfg(target_os = "linux")]
    match fs.f_type as u64 {
        0x58465342 | 0x9123683E => true, // XFS or Btrfs.
        0xEF53 => ext4(file),            // Ext2 and ext3 report the same magic value.
        _ => false,
    }
}

#[cfg(target_os = "linux")]
fn ext4(file: &File) -> bool {
    use rustix::fs::{AtFlags, StatxFlags, statx};
    let Ok(stat) = statx(file, "", AtFlags::EMPTY_PATH, StatxFlags::MNT_ID) else {
        return false;
    };
    if stat.stx_mask & StatxFlags::MNT_ID.bits() == 0 {
        return false;
    }
    let id = stat.stx_mnt_id.to_string();
    fs::read_to_string("/proc/self/mountinfo").is_ok_and(|table| {
        table.lines().any(|line| {
            line.split_once(" - ").is_some_and(|(mount, fs)| {
                mount.split_ascii_whitespace().next() == Some(id.as_str())
                    && fs.split_ascii_whitespace().next() == Some("ext4")
            })
        })
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::native::{PackageDigestInput, Target, process::PrivateDir, review::portable_sha256};
    use std::{
        fs::FileTimes,
        os::unix::fs::symlink,
        sync::atomic::{AtomicUsize, Ordering},
    };
    use vis_testkit::load_fixture;

    #[cfg(target_os = "macos")]
    #[test]
    fn bulk_stats_agree_with_the_verified_apfs_tree() {
        let home = PrivateDir::make(&std::env::temp_dir()).unwrap();
        let root = home.path().canonicalize().unwrap();
        let Some(meta) = root_metadata(&root) else {
            return;
        };
        let path = root.join("nested/data");
        fs::create_dir(root.join("nested")).unwrap();
        fs::write(root.join(NAME), b"manifest").unwrap();
        fs::write(&path, b"original").unwrap();
        for i in 0..10 {
            fs::write(root.join("nested").join(i.to_string()), b"data").unwrap();
        }
        let before = scan(&root, &meta, SystemTime::now() + Duration::from_secs(2)).unwrap();
        assert_eq!(
            darwin::unchanged(&before.directories, &before.entries),
            Some(true)
        );

        let mtime = fs::metadata(&path).unwrap().modified().unwrap();
        fs::write(&path, b"modified").unwrap();
        File::open(&path)
            .unwrap()
            .set_times(FileTimes::new().set_modified(mtime))
            .unwrap();
        assert_eq!(
            darwin::unchanged(&before.directories, &before.entries),
            Some(false)
        );
    }

    #[test]
    fn a_second_review_reuses_the_digest_until_the_package_changes() {
        static HASHES: AtomicUsize = AtomicUsize::new(0);
        fn count(input: PackageDigestInput<'_>) -> io::Result<String> {
            HASHES.fetch_add(1, Ordering::Relaxed);
            std::thread::sleep(Duration::from_millis(40));
            portable_sha256(input)
        }
        let home = PrivateDir::make(&std::env::temp_dir()).unwrap();
        let store = home.path().canonicalize().unwrap().join("runtimes");
        let root = store.join("example/1.0.0");
        fs::create_dir_all(root.join("bin")).unwrap();
        let data = root.join("bin/example");
        fs::write(&data, b"original").unwrap();
        let descriptor = &load_fixture("runtime-package")["valid"]["An extension role with terminal grants"]
            ["value"];
        fs::write(root.join(NAME), serde_json::to_vec(descriptor).unwrap()).unwrap();
        // The stamp ignores entries that changed in the last second.
        std::thread::sleep(Duration::from_millis(1100));
        let package = Package::read_at(&root, Target::LinuxArm64)
            .unwrap()
            .with_sha256(count);
        // Concurrent roots share the initial review of the installed runtime.
        let start = std::sync::Barrier::new(4);
        std::thread::scope(|scope| {
            let callers: Vec<_> = (0..4)
                .map(|_| {
                    scope.spawn(|| {
                        start.wait();
                        package.review_and_pin(&store).unwrap()
                    })
                })
                .collect();
            for caller in callers {
                caller.join().unwrap();
            }
        });
        let digest = package.review_and_pin(&store).unwrap();
        assert_eq!(HASHES.load(Ordering::Relaxed), 1);
        for _ in 0..3 {
            assert_eq!(package.review_and_pin(&store).unwrap(), digest);
        }
        assert_eq!(
            HASHES.load(Ordering::Relaxed),
            1,
            "a new session reads no package bytes"
        );

        fs::write(&data, b"changed!").unwrap();
        assert!(
            package.review(&store).is_err(),
            "changed bytes fail the review marker"
        );
        assert!(HASHES.load(Ordering::Relaxed) > 1);
    }

    #[test]
    fn admission_checks_the_stamp_before_reusing_a_full_digest() {
        static HASHES: AtomicUsize = AtomicUsize::new(0);
        fn count(input: PackageDigestInput<'_>) -> io::Result<String> {
            HASHES.fetch_add(1, Ordering::Relaxed);
            portable_sha256(input)
        }
        let home = PrivateDir::make(&std::env::temp_dir()).unwrap();
        let store = home.path().canonicalize().unwrap().join("runtimes");
        let root = store.join("example/1.0.0");
        fs::create_dir_all(root.join("bin")).unwrap();
        let data = root.join("bin/example");
        fs::write(&data, b"original").unwrap();
        let descriptor = &load_fixture("runtime-package")["valid"]["An extension role with terminal grants"]
            ["value"];
        fs::write(root.join(NAME), serde_json::to_vec(descriptor).unwrap()).unwrap();
        let package = Package::read_at(&root, Target::LinuxArm64)
            .unwrap()
            .with_sha256(count);
        let digest = package.review_and_pin(&store).unwrap();
        assert_eq!(HASHES.load(Ordering::Relaxed), 1);

        // Use an eligible cutoff even on a test host with an unsupported temp volume.
        let stamp = || {
            scan(
                &root,
                &fs::metadata(&root).ok()?,
                SystemTime::now() + Duration::from_secs(2),
            )
        };
        let matches = |old: &Fingerprint| {
            same_entries(
                &root,
                &fs::metadata(&root).unwrap(),
                old,
                SystemTime::now() + Duration::from_secs(2),
            )
        };
        let admit = || {
            package
                .verified
                .verify_with(&package, &store, &digest, matches, stamp)
        };
        admit().unwrap();
        assert_eq!(HASHES.load(Ordering::Relaxed), 2);
        admit().unwrap();
        assert_eq!(HASHES.load(Ordering::Relaxed), 2);

        let old = stamp().unwrap();
        assert!(!same_entries(
            &root,
            &fs::metadata(&root).unwrap(),
            &old,
            UNIX_EPOCH,
        ));
        let mtime = fs::metadata(&data).unwrap().modified().unwrap();
        fs::write(&data, b"Original").unwrap();
        File::open(&data)
            .unwrap()
            .set_times(FileTimes::new().set_modified(mtime))
            .unwrap();
        let new = stamp().unwrap();
        let data_entry = |stamp: &Fingerprint| {
            stamp
                .entries
                .iter()
                .find(|(path, _)| path == &data)
                .unwrap()
                .1
                .mtime
        };
        assert_eq!(data_entry(&old), data_entry(&new));
        assert_ne!(old, new);
        assert!(admit().is_err());
        assert_eq!(HASHES.load(Ordering::Relaxed), 3);

        fs::write(&data, b"original").unwrap();
        admit().unwrap();
        symlink(&data, root.join("alias")).unwrap();
        assert!(stamp().is_none());
        assert!(admit().is_err());
        fs::remove_file(root.join("alias")).unwrap();
        admit().unwrap();
        let hashes = HASHES.load(Ordering::Relaxed);
        package
            .verified
            .verify_with(&package, &store, &digest, matches, || {
                panic!("a warm admission must not enumerate directories")
            })
            .unwrap();
        assert_eq!(HASHES.load(Ordering::Relaxed), hashes);

        let marker = package.marker(&store, ".sha256").unwrap();
        fs::write(marker, "wrong digest").unwrap();
        assert!(admit().is_err());
        assert_eq!(HASHES.load(Ordering::Relaxed), hashes);
    }

    #[test]
    fn a_quiet_watch_skips_the_metadata_walk_until_an_edit() {
        let home = PrivateDir::make(&std::env::temp_dir()).unwrap();
        let store = home.path().canonicalize().unwrap().join("runtimes");
        let root = store.join("example/1.0.0");
        fs::create_dir_all(root.join("bin")).unwrap();
        let data = root.join("bin/example");
        fs::write(&data, b"original").unwrap();
        let descriptor = &load_fixture("runtime-package")["valid"]["An extension role with terminal grants"]
            ["value"];
        fs::write(root.join(NAME), serde_json::to_vec(descriptor).unwrap()).unwrap();
        let package = Package::read_at(&root, Target::LinuxArm64).unwrap();
        let digest = package.review_and_pin(&store).unwrap();
        let stamp = || {
            scan(
                &root,
                &fs::metadata(&root).ok()?,
                SystemTime::now() + Duration::from_secs(2),
            )
        };
        let matches = |old: &Fingerprint| {
            same_entries(
                &root,
                &fs::metadata(&root).unwrap(),
                old,
                SystemTime::now() + Duration::from_secs(2),
            )
        };
        let cache = &package.verified;
        cache
            .verify_with(&package, &store, &digest, matches, stamp)
            .unwrap();
        let watched = cache.0.lock().unwrap().as_ref().unwrap().watch.is_some();
        if !watched {
            return; // This temporary volume or host has no watch.
        }
        for _ in 0..3 {
            cache
                .verify_with(
                    &package,
                    &store,
                    &digest,
                    |_| panic!("a quiet watch must not walk the package"),
                    || panic!("a quiet watch must not scan the package"),
                )
                .unwrap();
        }

        // Change the bytes in place and keep the old modification time.
        let mtime = fs::metadata(&data).unwrap().modified().unwrap();
        let mut file = OpenOptions::new().write(true).open(&data).unwrap();
        std::io::Write::write_all(&mut file, b"Original").unwrap();
        file.set_times(FileTimes::new().set_modified(mtime))
            .unwrap();
        assert!(
            cache
                .verify_with(&package, &store, &digest, matches, stamp)
                .is_err()
        );
        drop(file);
        fs::write(&data, b"original").unwrap();
        cache
            .verify_with(&package, &store, &digest, matches, stamp)
            .unwrap();
    }
}
