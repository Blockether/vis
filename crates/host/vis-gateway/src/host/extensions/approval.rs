//! Check the installer receipt and reproduce the owner snapshot digest.

#[cfg(windows)]
use crate::compat::fs::{MetadataExt, OpenOptionsExt};
#[cfg(windows)]
use crate::compat::libc;
use crate::server::Canonical;
use serde_json::{Value, json};
#[cfg(unix)]
use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
use std::{
    collections::{BTreeMap, BTreeSet},
    env,
    fs::{self, File, Metadata, OpenOptions},
    io::{self, Read},
    path::{Path, PathBuf},
};
use vis_codec::{etag::Sha256Hex, wire::ordered_json_str};

pub(super) const SOURCE_LIMIT: (usize, u64) = (8190, 64 * 1024 * 1024);
pub(super) const ARTIFACT_LIMIT: (usize, u64) = (32768, 2 * 1024 * 1024 * 1024);
pub(super) const SNAPSHOT: (usize, u64) = (
    SOURCE_LIMIT.0 + ARTIFACT_LIMIT.0 + 4,
    SOURCE_LIMIT.1 + ARTIFACT_LIMIT.1 + 1024 * 1024,
);
const EXECUTABLE_LIMIT: u64 = 256 * 1024 * 1024;

fn invalid() -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        "The extension snapshot changed or exceeds its limits.",
    )
}

pub(super) fn open_regular(path: &Path) -> io::Result<File> {
    let file = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(path)?;
    if !file.metadata()?.is_file() {
        return Err(invalid());
    }
    Ok(file)
}

pub(super) fn document(path: &Path, limit: u64) -> io::Result<Value> {
    let mut bytes = Vec::new();
    open_regular(path)?
        .take(limit + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() as u64 > limit {
        return Err(invalid());
    }
    serde_json::from_slice(&bytes).map_err(|_| invalid())
}

pub(super) fn real_dir(path: &Path) -> io::Result<()> {
    if !fs::symlink_metadata(path)?.is_dir() || path.canonical()? != path {
        return Err(invalid());
    }
    Ok(())
}

fn same_file(a: &Metadata, b: &Metadata) -> bool {
    a.dev() == b.dev()
        && a.ino() == b.ino()
        && a.mode() == b.mode()
        && a.len() == b.len()
        && a.mtime() == b.mtime()
        && a.mtime_nsec() == b.mtime_nsec()
        && a.ctime() == b.ctime()
        && a.ctime_nsec() == b.ctime_nsec()
}

fn hash_file(hash: &mut Sha256Hex, path: &Path, meta: &Metadata, buf: &mut [u8]) -> io::Result<()> {
    let file = open_regular(path)?;
    if !same_file(meta, &file.metadata()?) {
        return Err(invalid());
    }
    let mut bytes = file.take(meta.len() + 1);
    let mut left = meta.len();
    loop {
        let n = bytes.read(buf)?;
        if n == 0 {
            break;
        }
        let read = u64::try_from(n).map_err(|_| invalid())?;
        left = left.checked_sub(read).ok_or_else(invalid)?;
        hash.update(buf.get(..n).ok_or_else(invalid)?);
    }
    if left != 0 || !same_file(meta, &fs::symlink_metadata(path)?) {
        return Err(invalid());
    }
    Ok(())
}

// DataOutputStream.writeUTF counts encoded bytes and encodes UTF-16 code units.
fn modified_utf(hash: &mut Sha256Hex, text: &str) -> io::Result<()> {
    let mut encoded = Vec::with_capacity(text.len());
    for unit in text.encode_utf16() {
        match unit {
            1..=0x7f => encoded.push(unit as u8),
            0..=0x7ff => encoded.extend([(0xc0 | (unit >> 6)) as u8, (0x80 | (unit & 63)) as u8]),
            _ => encoded.extend([
                (0xe0 | (unit >> 12)) as u8,
                (0x80 | ((unit >> 6) & 63)) as u8,
                (0x80 | (unit & 63)) as u8,
            ]),
        }
    }
    hash.update(
        &u16::try_from(encoded.len())
            .map_err(|_| invalid())?
            .to_be_bytes(),
    );
    hash.update(&encoded);
    Ok(())
}

pub(super) fn tree_digest(root: &Path) -> io::Result<String> {
    real_dir(root)?;
    let (entry_limit, mut remaining) = SNAPSHOT;
    let mut entries = vec![String::new()];
    let mut at = 0;
    while let Some(path) = entries.get(at).map(|entry| root.join(entry)) {
        if fs::symlink_metadata(&path)?.is_dir() {
            for entry in path.read_dir()? {
                let child = entry?.path();
                let relative = child.strip_prefix(root).map_err(|_| invalid())?;
                if entries.len() == entry_limit {
                    return Err(invalid());
                }
                entries.push(relative.to_str().ok_or_else(invalid)?.to_owned());
            }
        }
        at += 1;
    }
    entries.sort_unstable_by(|a, b| a.encode_utf16().cmp(b.encode_utf16()));
    let mut hash = Sha256Hex::default();
    let mut buffer = vec![0; 65536];
    for name in entries {
        let path = root.join(&name);
        let meta = fs::symlink_metadata(&path)?;
        if !(meta.is_dir() || meta.is_file()) || path.canonical()? != path {
            return Err(invalid());
        }
        let size = if meta.is_file() { meta.len() } else { 0 };
        remaining = remaining.checked_sub(size).ok_or_else(invalid)?;
        modified_utf(&mut hash, &name)?;
        hash.update(&[u8::from(meta.is_file()), u8::from(runnable(&path, &meta))]);
        hash.update(&size.to_be_bytes());
        if meta.is_file() {
            hash_file(&mut hash, &path, &meta, &mut buffer)?;
        }
    }
    Ok(hash.finish())
}

/// As Vis (`Files/isExecutable`): the current user may run or enter `path`. The
/// mode bits alone differ for a file with a group or other bit only.
#[cfg(unix)]
fn runnable(path: &Path, _meta: &Metadata) -> bool {
    use std::os::unix::ffi::OsStrExt;
    std::ffi::CString::new(path.as_os_str().as_bytes())
        // SAFETY: `access` reads the NUL-terminated path only.
        .is_ok_and(|c| unsafe { libc::access(c.as_ptr(), libc::X_OK) } == 0)
}

#[cfg(windows)]
fn runnable(_path: &Path, meta: &Metadata) -> bool {
    meta.mode() & 0o111 != 0
}

pub(super) fn identity(
    path: &Path,
    runtime: &str,
    version: &str,
    runtime_digest: &str,
) -> io::Result<Value> {
    Ok(
        json!({"path":path.to_str().ok_or_else(invalid)?,"runtime_id":runtime,
              "runtime_version":version,"runtime_digest":runtime_digest}),
    )
}

pub(super) fn receipt_path(dir: &Path, identity: &Value) -> PathBuf {
    let hash = vis_codec::etag::sha256_hex(ordered_json_str(identity).as_bytes());
    dir.join(format!("{hash}.json"))
}

pub(super) fn check_current(snapshot: &Path) -> io::Result<()> {
    let pointer = snapshot.parent().ok_or_else(invalid)?.join("current");
    let target = Path::new(snapshot.file_name().ok_or_else(invalid)?);
    if pointer.read_link()? != target {
        return Err(invalid());
    }
    Ok(())
}

pub(super) fn review_row(dir: &Path, identity: &Value) -> io::Result<Value> {
    checked_row(dir, &receipt_path(dir, identity), identity)
}

pub(super) fn retired_row(dir: &Path, identity: &Value, snapshot: &Path) -> io::Result<Value> {
    let row = checked_row(
        dir,
        &receipt_path(dir, identity).with_extension("json.prepared"),
        identity,
    )?;
    if row["snapshot_digest"] != tree_digest(snapshot)? {
        return Err(invalid());
    }
    Ok(row)
}

fn checked_row(dir: &Path, path: &Path, identity: &Value) -> io::Result<Value> {
    real_dir(dir)?;
    let row = document(path, 256 * 1024)?;
    let fields = identity.as_object().ok_or_else(invalid)?;
    if fields
        .iter()
        .any(|(key, value)| row.get(key) != Some(value))
        || row["trust"] != true
        || row["bind_grants"] != "reviewed_code"
        || row["approved_by"]
            .as_str()
            .is_none_or(|name| name.trim().is_empty())
    {
        return Err(invalid());
    }
    Ok(row)
}

pub(super) fn verify(dir: &Path, identity: &Value, snapshot: &Path) -> io::Result<Value> {
    check_current(snapshot)?;
    let row = review_row(dir, identity)?;
    if row["snapshot_digest"] != tree_digest(snapshot)? {
        return Err(invalid());
    }
    check_current(snapshot)?;
    Ok(row)
}

fn executable(path: &Path) -> io::Result<(PathBuf, String)> {
    if !path.is_absolute() {
        return Err(invalid());
    }
    let path = path.canonical()?;
    let meta = fs::symlink_metadata(&path)?;
    if !meta.is_file() || meta.len() > EXECUTABLE_LIMIT || meta.mode() & 0o111 == 0 {
        return Err(invalid());
    }
    let mut hash = Sha256Hex::default();
    hash_file(&mut hash, &path, &meta, &mut vec![0; 65536])?;
    if path.canonical()? != path {
        return Err(invalid());
    }
    Ok((path, hash.finish()))
}

fn requested(declaration: &Value) -> io::Result<BTreeMap<&str, &str>> {
    let mut names = BTreeMap::new();
    if let Some(value) = declaration.get("executables") {
        let rows = value
            .as_array()
            .filter(|rows| rows.len() <= 64)
            .ok_or_else(invalid)?;
        for row in rows {
            let name = row["name"]
                .as_str()
                .filter(|s| {
                    !s.is_empty()
                        && s.len() <= 100
                        && !matches!(*s, "." | "..")
                        && s.bytes()
                            .all(|b| b.is_ascii_alphanumeric() || b"_.-".contains(&b))
                })
                .ok_or_else(invalid)?;
            let reason = row["reason"]
                .as_str()
                .filter(|s| !s.trim().is_empty())
                .ok_or_else(invalid)?;
            if names.insert(name, reason).is_some() {
                return Err(invalid());
            }
        }
    }
    Ok(names)
}

pub(super) fn review_executables(declaration: &Value) -> io::Result<Vec<Value>> {
    review_programs(requested(declaration)?)
}

pub(super) fn review_programs(names: BTreeMap<&str, &str>) -> io::Result<Vec<Value>> {
    let path = env::var_os("PATH").unwrap_or_default();
    names.into_iter().map(|(name, reason)| {
        let (path, digest) = env::split_paths(&path).filter(|dir| dir.is_absolute())
            .find_map(|dir| executable(&dir.join(name)).ok()).ok_or_else(invalid)?;
        Ok(json!({"name":name, "reason":reason, "path":path.to_str().ok_or_else(invalid)?, "sha256":digest}))
    }).collect()
}

pub(super) fn verify_executables(
    declaration: &Value,
    receipt: &Value,
) -> io::Result<BTreeMap<String, PathBuf>> {
    verify_programs(requested(declaration)?, receipt)
}

pub(super) fn verify_programs(
    names: BTreeMap<&str, &str>,
    receipt: &Value,
) -> io::Result<BTreeMap<String, PathBuf>> {
    let empty = Vec::new();
    let rows = receipt["executables"].as_array().unwrap_or(&empty);
    if names.len() != rows.len() {
        return Err(invalid());
    }
    let mut seen = BTreeSet::new();
    let mut verified = BTreeMap::new();
    for row in rows {
        let name = row["name"].as_str().ok_or_else(invalid)?;
        if !names
            .get(name)
            .is_some_and(|reason| Some(*reason) == row["reason"].as_str())
            || !seen.insert(name)
        {
            return Err(invalid());
        }
        let path = Path::new(row["path"].as_str().ok_or_else(invalid)?);
        let (real, digest) = executable(path)?;
        if path != real || row["sha256"] != digest {
            return Err(invalid());
        }
        verified.insert(name.into(), real);
    }
    Ok(verified)
}

pub(super) fn copy_regular(source: &Path, target: &Path, before: &Metadata) -> io::Result<()> {
    let file = open_regular(source)?;
    if !same_file(before, &file.metadata()?) {
        return Err(invalid());
    }
    let mut output = OpenOptions::new()
        .write(true)
        .create_new(true)
        .mode(before.mode() & 0o777)
        .open(target)?;
    if io::copy(&mut file.take(before.len() + 1), &mut output)? != before.len()
        || !same_file(before, &fs::symlink_metadata(source)?)
    {
        return Err(invalid());
    }
    Ok(())
}

pub(super) fn retire(dir: &Path, runtime: &str, snapshot: &Path) -> io::Result<()> {
    if !dir.exists() {
        return Ok(());
    }
    real_dir(dir)?;
    let mut retired = Vec::new();
    for entry in dir.read_dir()? {
        let path = entry?.path();
        if path.extension().is_none_or(|p| p != "json") {
            continue;
        }
        let Ok(row) = document(&path, 256 * 1024) else {
            continue;
        };
        if row["runtime_id"] != runtime || row["path"].as_str().map(Path::new) != Some(snapshot) {
            continue;
        }
        let (Some(version), Some(digest)) = (
            row["runtime_version"].as_str(),
            row["runtime_digest"].as_str(),
        ) else {
            continue;
        };
        if path != receipt_path(dir, &identity(snapshot, runtime, version, digest)?) {
            continue;
        }
        let mut dest = path.clone().into_os_string();
        dest.push(".prepared");
        let dest = PathBuf::from(dest);
        if let Err(error) = fs::rename(&path, &dest) {
            for (dest, path) in retired.into_iter().rev() {
                let _ = fs::rename(dest, path);
            }
            return Err(error);
        }
        retired.push((dest, path));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn writes_modified_utf_code_units() {
        let mut hash = Sha256Hex::default();
        modified_utf(&mut hash, "a\0\u{1f642}").unwrap();
        assert_eq!(
            hash.finish(),
            vis_codec::etag::sha256_hex(&[
                0, 9, 0x61, 0xc0, 0x80, 0xed, 0xa0, 0xbd, 0xed, 0xb9, 0x82,
            ])
        );
    }

    #[cfg(unix)]
    #[test]
    fn cannot_replace_an_approved_executable_with_an_unknown_name() {
        let declaration = json!({"executables": [{"name": "true", "reason": "Check review."}]});
        let path = Path::new("/usr/bin/true");
        let (path, hash) = executable(path).unwrap();
        let mut receipt = json!({"executables": [{"name":"true", "reason":"Check review.",
            "path":path,"sha256":hash}]});
        assert!(verify_executables(&declaration, &receipt).is_ok());
        receipt["executables"][0]["sha256"] = "changed".into();
        assert!(verify_executables(&declaration, &receipt).is_err());
        receipt["executables"][0] = json!({"name":"false","path":path,"sha256":hash});
        assert!(verify_executables(&declaration, &receipt).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn the_digest_counts_only_files_that_the_user_can_run_as_vis_does() {
        use std::os::unix::fs::PermissionsExt;
        let dir = fs::canonicalize(std::env::temp_dir())
            .unwrap()
            .join(format!("vis-digest-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let file = dir.join("tool");
        fs::write(&file, "x").unwrap();
        fs::set_permissions(&file, fs::Permissions::from_mode(0o644)).unwrap();
        let plain = tree_digest(&dir).unwrap();
        // A group execute bit alone does not let the owner run the file.
        fs::set_permissions(&file, fs::Permissions::from_mode(0o654)).unwrap();
        let group = tree_digest(&dir).unwrap();
        fs::set_permissions(&file, fs::Permissions::from_mode(0o744)).unwrap();
        let owner = tree_digest(&dir).unwrap();
        // Root may run a file with any execute bit, as Files/isExecutable says.
        if unsafe { libc::geteuid() } != 0 {
            assert_eq!(plain, group);
        }
        assert_ne!(plain, owner);
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn declaration_matches_the_publication_schema() {
        let row: Value = serde_json::from_str(include_str!(
            "../../../../../../tools/e2e/fixtures/extension/vis-extension.json"
        ))
        .unwrap();
        vis_testkit::validate_schema("extension.json", "publication", &row).unwrap();
    }
}
