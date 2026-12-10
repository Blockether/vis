//! Verify a complete package, not only its executable or descriptor.

use crate::native::{Package, package::NAME};
use crate::runtime::package::MAX_DESCRIPTOR_BYTES;

#[cfg(any(target_os = "macos", target_os = "linux"))]
mod cache;
#[cfg(any(target_os = "macos", target_os = "linux"))]
pub(crate) use cache::Cache;
#[cfg(windows)]
mod cache_windows;
#[cfg(windows)]
pub(crate) use cache_windows::Cache;
use std::{
    fs::{self, File, Metadata, OpenOptions},
    io::{self, Read, Write},
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
};
use vis_codec::etag::{Sha256Hex, sha256_hex};

const MAX_ENTRIES: usize = 65_536;

pub(super) fn managed_release(store: &Path, id: &str) -> io::Result<Option<serde_json::Value>> {
    let path = store.join(format!(".managed-{id}.json"));
    let file = match input(&path) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error),
    };
    if file.metadata()?.len() > 4 * 1024 * 1024 {
        return Err(bad("The runtime install record is too large."));
    }
    serde_json::from_reader(file).map(Some).map_err(Into::into)
}

fn managed_digest(package: &Package, store: &Path) -> io::Result<Option<String>> {
    let d = package.descriptor();
    let Some(state) = managed_release(store, &d.id)? else {
        return Ok(None);
    };
    let rows = state
        .get("releases")
        .and_then(serde_json::Value::as_object)
        .ok_or_else(|| bad("Invalid runtime install record."))?;
    rows.get(&d.version)
        .map(|row| {
            row.get("tree_sha256")
                .and_then(serde_json::Value::as_str)
                .map(str::to_owned)
                .ok_or_else(|| bad("Invalid runtime install receipt."))
        })
        .transpose()
}

fn check_managed_digest(package: &Package, store: &Path, digest: &str) -> io::Result<()> {
    if managed_digest(package, store)?.is_some_and(|approved| approved != digest) {
        return Err(bad(
            "The package does not match the approved runtime install receipt.",
        ));
    }
    Ok(())
}
const MAX_BYTES: u64 = 8 * 1024 * 1024 * 1024;

/// The canonical byte stream for a package SHA-256 digest.
#[derive(Debug)]
pub struct PackageDigestInput<'a>(&'a Path, Option<&'a str>);

impl PackageDigestInput<'_> {
    /// Supply all package entries in the canonical digest order.
    pub fn feed(self, update: &mut dyn FnMut(&[u8])) -> io::Result<()> {
        tree_bytes(self.0, self.1, update)
    }
}

/// A host SHA-256 implementation. Return 64 lowercase hex characters.
pub type PackageSha256 = fn(PackageDigestInput<'_>) -> io::Result<String>;

pub(crate) fn portable_sha256(input: PackageDigestInput<'_>) -> io::Result<String> {
    let mut hash = Sha256Hex::default();
    input.feed(&mut |bytes| hash.update(bytes))?;
    Ok(hash.finish())
}

impl Package {
    /// Canonical digest used by the installed package store.
    pub fn digest(&self) -> io::Result<String> {
        (self.sha256)(PackageDigestInput(self.root(), Some(&self.manifest_sha256)))
    }

    /// Check the review marker or publish a marker for a new installed release.
    ///
    /// A package that the verified cache holds unchanged keeps its digest, so a
    /// new session does not read the whole package again.
    pub fn review(&self, store: &Path) -> io::Result<String> {
        if let Some(digest) = managed_digest(self, store)? {
            self.verify_admission(store, &digest)?;
            return Ok(digest);
        }
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        return self.verified.review(self, store);
        #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
        self.full_review(store)
    }

    /// Read the whole package, then check or publish its review marker.
    fn full_review(&self, store: &Path) -> io::Result<String> {
        let digest = self.digest()?;
        mark(store, &self.marker(store, ".sha256")?, &digest)?;
        Ok(digest)
    }

    /// Check that the existing review marker matches these package bytes.
    pub fn reviewed_digest(&self, store: &Path) -> io::Result<String> {
        let marker = input(&self.marker(store, ".sha256")?)?;
        let digest = self.digest()?;
        check_managed_digest(self, store, &digest)?;
        check_marker(marker, &digest)?;
        Ok(digest)
    }

    /// Review and pin the same release from one complete digest.
    pub fn review_and_pin(&self, store: &Path) -> io::Result<String> {
        let digest = self.review(store)?;
        mark(store, &self.marker(store, ".pin")?, &digest)?;
        Ok(digest)
    }

    /// Recheck a stored pin without approving any other bytes for its version.
    pub fn verify(&self, store: &Path, digest: &str) -> io::Result<()> {
        check_managed_digest(self, store, digest)?;
        if self.digest()? != digest {
            return Err(bad("Install the original runtime release bytes."));
        }
        mark(store, &self.marker(store, ".sha256")?, digest)
    }

    /// Recheck a pin during admission. A new or changed package needs a full digest.
    pub fn verify_admission(&self, store: &Path, digest: &str) -> io::Result<()> {
        check_managed_digest(self, store, digest)?;
        #[cfg(any(target_os = "macos", target_os = "linux", windows))]
        return self.verified.verify(self, store, digest);
        #[cfg(not(any(target_os = "macos", target_os = "linux", windows)))]
        self.verify(store, digest)
    }

    /// Check the CLI receipt for a verified package digest. Missing authority is not approval.
    pub fn cli_grants_approved(&self, store: &Path, digest: &str) -> io::Result<bool> {
        match input(&self.marker(store, ".cli-grants")?) {
            Ok(file) => Ok(check_marker(file, digest).is_ok()),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
            Err(error) => Err(error),
        }
    }

    /// Approve exactly the package digest that the operator reviewed.
    pub fn approve_cli_grants(&self, store: &Path, digest: &str) -> io::Result<()> {
        if self.review(store)? != digest {
            return Err(bad(
                "Review the command-line grants for the installed package again.",
            ));
        }
        mark(store, &self.marker(store, ".cli-grants")?, digest)
    }

    /// Keep a reviewed release available to a stored session.
    pub fn pin(&self, store: &Path, digest: &str) -> io::Result<()> {
        self.verify(store, digest)?;
        mark(store, &self.marker(store, ".pin")?, digest)
    }

    fn marker(&self, store: &Path, suffix: &str) -> io::Result<PathBuf> {
        let store = store.canonicalize()?;
        let id = &self.descriptor().id;
        let version = &self.descriptor().version;
        if self.root() != store.join(id).join(version) {
            return Err(bad("Keep the runtime release in its store."));
        }
        let digest = sha256_hex(format!("{id}/{version}").as_bytes());
        Ok(store.join(format!(".release-{digest}{suffix}")))
    }
}

fn mark(store: &Path, path: &Path, digest: &str) -> io::Result<()> {
    static NEXT: AtomicU64 = AtomicU64::new(0);
    match input(path) {
        Ok(file) => return check_marker(file, digest),
        Err(error) if error.kind() == io::ErrorKind::NotFound => (),
        Err(error) => return Err(error),
    }
    let next = NEXT.fetch_add(1, Ordering::Relaxed);
    let staging = store.join(format!(".review-{}-{next}.tmp", std::process::id()));
    let mut options = OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options.open(&staging)?;
    let result = (|| {
        file.write_all(digest.as_bytes())?;
        file.sync_all()?;
        drop(file);
        match fs::hard_link(&staging, path) {
            Err(error) if error.kind() != io::ErrorKind::AlreadyExists => Err(error),
            _ => check_marker(input(path)?, digest),
        }
    })();
    let _ = fs::remove_file(staging);
    result
}

fn check_marker(file: File, digest: &str) -> io::Result<()> {
    let mut bytes = Vec::new();
    file.take(65).read_to_end(&mut bytes)?;
    if bytes != digest.as_bytes() {
        return Err(bad("The reviewed runtime package has changed."));
    }
    Ok(())
}

fn tree_bytes(
    root: &Path,
    manifest: Option<&str>,
    update: &mut dyn FnMut(&[u8]),
) -> io::Result<()> {
    let mut pending = vec![root.to_owned()];
    let mut entries = Vec::new();
    while let Some(path) = pending.pop() {
        let metadata = checked(root, &path)?;
        if metadata.is_dir() {
            for entry in path.read_dir()? {
                if entries.len() + pending.len() + 1 >= MAX_ENTRIES {
                    return Err(bad("Remove extra entries from the runtime package."));
                }
                pending.push(entry?.path());
            }
        }
        let name = path
            .strip_prefix(root)
            .map_err(|_| bad("Keep each entry inside the runtime package."))?
            .to_str()
            .ok_or_else(|| bad("Use UTF-8 paths in the runtime package."))?;
        let name = if cfg!(windows) {
            name.replace('\\', "/")
        } else {
            name.into()
        };
        entries.push((name.encode_utf16().collect::<Vec<_>>(), path));
    }
    // Compare UTF-16 code units, not UTF-8 bytes.
    entries.sort_unstable_by(|a, b| a.0.cmp(&b.0));
    let mut total = 0;
    let mut buffer = vec![0; 65536];
    let mut expected_manifest = manifest;
    for (name, path) in entries {
        let metadata = checked(root, &path)?;
        let file = metadata.is_file();
        let bytes = if file { metadata.len() } else { 0 };
        total += bytes.min(MAX_BYTES + 1);
        if total > MAX_BYTES {
            return Err(bad("Reduce the runtime package to 8 GiB or less."));
        }
        hash_utf(update, name.into_iter())?;
        let mode = mode(&metadata);
        hash_utf(update, mode.encode_utf16())?;
        update(&[u8::from(file)]);
        update(&bytes.to_be_bytes());
        if let Some(expected) = expected_manifest
            && path.file_name().is_some_and(|name| name == NAME)
            && path.parent() == Some(root)
        {
            let bytes = manifest_bytes(&path)?;
            if sha256_hex(&bytes) != expected || bytes.len() as u64 != metadata.len() {
                return Err(changed_manifest());
            }
            update(&bytes);
            expected_manifest = None;
        } else if file {
            let mut reader = input(&path)?;
            let mut left = bytes;
            while left != 0 {
                let size = left.min(buffer.len() as u64) as usize;
                let chunk = buffer.get_mut(..size).unwrap_or_default();
                reader.read_exact(chunk)?;
                update(chunk);
                left -= size as u64;
            }
            if reader.read(&mut [0; 1])? != 0 {
                return Err(bad("Do not change a runtime package during review."));
            }
        }
    }
    if expected_manifest.is_some() {
        return Err(changed_manifest());
    }
    Ok(())
}

fn manifest_bytes(path: &Path) -> io::Result<Vec<u8>> {
    let mut bytes = Vec::new();
    input(path)?
        .take(MAX_DESCRIPTOR_BYTES as u64 + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() > MAX_DESCRIPTOR_BYTES {
        return Err(changed_manifest());
    }
    Ok(bytes)
}

fn changed_manifest() -> io::Error {
    bad("Install the original runtime descriptor bytes.")
}

fn checked(root: &Path, path: &Path) -> io::Result<Metadata> {
    let metadata = fs::symlink_metadata(path)?;
    if !matches_kind(&metadata)
        || path.canonicalize()? != path
        || (path == root && !metadata.is_dir())
    {
        return Err(bad(
            "Use regular files and directories without links in a runtime package.",
        ));
    }
    Ok(metadata)
}

fn matches_kind(metadata: &Metadata) -> bool {
    #[cfg(windows)]
    {
        use std::os::windows::fs::MetadataExt;
        if metadata.file_attributes() & 0x400 != 0 {
            return false;
        }
    }
    metadata.is_dir() || metadata.is_file()
}

fn input(path: &Path) -> io::Result<File> {
    let mut options = OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK);
    }
    #[cfg(windows)]
    {
        use std::os::windows::fs::OpenOptionsExt;
        options.custom_flags(0x0020_0000);
    }
    let file = options.open(path)?;
    let metadata = file.metadata()?;
    if !metadata.is_file() || !matches_kind(&metadata) {
        return Err(bad("Use regular files without links in the runtime store."));
    }
    Ok(file)
}

fn mode(metadata: &Metadata) -> String {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        metadata.mode().to_string()
    }
    #[cfg(not(unix))]
    metadata.permissions().readonly().to_string()
}

fn hash_utf(update: &mut dyn FnMut(&[u8]), units: impl Iterator<Item = u16>) -> io::Result<()> {
    let mut encoded = Vec::new();
    for x in units {
        let put = |bits| 0x80 | (bits & 0x3f) as u8;
        match x {
            1..=0x7f => encoded.push(x as u8),
            0..=0x7ff => encoded.extend_from_slice(&[0xc0 | (x >> 6) as u8, put(x)]),
            _ => encoded.extend_from_slice(&[0xe0 | (x >> 12) as u8, put(x >> 6), put(x)]),
        }
    }
    let len = u16::try_from(encoded.len()).map_err(|_| bad("Shorten the runtime package path."))?;
    update(&len.to_be_bytes());
    update(&encoded);
    Ok(())
}

fn bad(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::os::unix::fs::{PermissionsExt, symlink};

    #[test]
    fn complete_digest_includes_root_modes_and_modified_utf_paths() {
        let root = crate::native::process::PrivateDir::make(&std::env::temp_dir()).unwrap();
        let folder = root.path().canonicalize().unwrap();
        fs::set_permissions(&folder, fs::Permissions::from_mode(0o700)).unwrap();
        let entry = folder.join("x😀");
        fs::write(&entry, b"abc").unwrap();
        fs::set_permissions(&entry, fs::Permissions::from_mode(0o644)).unwrap();
        let mut bytes = b"\x00\x00\x00\x0516832\x00".to_vec();
        bytes.extend(0_u64.to_be_bytes());
        bytes.extend(b"\x00\x07x\xed\xa0\xbd\xed\xb8\x80\x00\x0533188\x01");
        bytes.extend(3_u64.to_be_bytes());
        bytes.extend(b"abc");
        assert_eq!(
            portable_sha256(PackageDigestInput(&folder, None)).unwrap(),
            sha256_hex(&bytes)
        );
        let alias = folder.join("alias");
        symlink(&entry, &alias).unwrap();
        assert!(portable_sha256(PackageDigestInput(&folder, None)).is_err());
        fs::remove_file(alias).unwrap();
        fs::remove_file(entry).unwrap();
    }

    #[test]
    fn review_marker_never_changes_under_same_path() {
        let root = crate::native::process::PrivateDir::make(&std::env::temp_dir()).unwrap();
        let marker = root.path().join("release");
        mark(root.path(), &marker, &"0".repeat(64)).unwrap();
        assert!(mark(root.path(), &marker, &"1".repeat(64)).is_err());
        assert_eq!(fs::read_to_string(&marker).unwrap(), "0".repeat(64));
        fs::remove_file(marker).unwrap();
    }
}
