//! Check the installer receipt and reproduce the owner snapshot digest.

#[cfg(windows)]
use crate::compat::fs::{MetadataExt, OpenOptionsExt};
#[cfg(windows)]
use crate::compat::libc;
use crate::server::Canonical;
use serde::{Serialize, de::DeserializeOwned};
use serde_json::json;
#[cfg(unix)]
use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
use std::{
    collections::BTreeMap,
    env,
    fs::{self, File, Metadata, OpenOptions},
    io::{self, Read},
    path::{Path, PathBuf},
};
use vis_codec::{
    etag::Sha256Hex,
    wire::{ordered_json_str, utf16_cmp},
};

pub(super) const SOURCE_LIMIT: (usize, u64) = (8190, 64 * 1024 * 1024);
pub(super) const ARTIFACT_LIMIT: (usize, u64) = (32768, 2 * 1024 * 1024 * 1024);
pub(super) const SNAPSHOT: (usize, u64) = (
    SOURCE_LIMIT.0 + ARTIFACT_LIMIT.0 + 4,
    SOURCE_LIMIT.1 + ARTIFACT_LIMIT.1 + 1024 * 1024,
);
const EXECUTABLE_LIMIT: u64 = 256 * 1024 * 1024;
/// The size of an approval row.
pub(super) const ROW_LIMIT: u64 = 256 * 1024;

fn invalid() -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        "The extension snapshot changed or exceeds its limits.",
    )
}

pub(crate) fn open_regular(path: &Path) -> io::Result<File> {
    let file = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(path)?;
    if !file.metadata()?.is_file() {
        return Err(invalid());
    }
    Ok(file)
}

/// Name `path` in an error of the operating system, such as "No such file or
/// directory". The kind stays, so a caller can still test it.
pub(super) fn at(path: &Path) -> impl FnOnce(io::Error) -> io::Error + '_ {
    move |error| {
        if error.raw_os_error().is_some() {
            io::Error::new(error.kind(), format!("{}: {error}", path.display()))
        } else {
            error
        }
    }
}

/// Read a JSON file of Vis. A file of another shape reads as a changed snapshot.
pub(super) fn document<T: DeserializeOwned>(path: &Path, limit: u64) -> io::Result<T> {
    let mut bytes = Vec::new();
    open_regular(path)
        .map_err(at(path))?
        .take(limit + 1)
        .read_to_end(&mut bytes)
        .map_err(at(path))?;
    // Serde also fills a struct from an array.
    if bytes.len() as u64 > limit || !bytes.trim_ascii_start().starts_with(b"{") {
        return Err(invalid());
    }
    serde_json::from_slice(&bytes).map_err(|_| invalid())
}

/// Read the approval row at `path`. A row of another shape approves nothing.
pub(super) fn read_row<T: DeserializeOwned>(path: &Path) -> io::Result<T> {
    document(path, ROW_LIMIT).map_err(|error| {
        if error.kind() != io::ErrorKind::InvalidData {
            return error;
        }
        io::Error::new(
            io::ErrorKind::InvalidData,
            format!(
                "Vis cannot read the approval {}. Review the extension and install it again, or run `vis-agent extension sync --trust`.",
                path.display()
            ),
        )
    })
}

pub(super) fn real_dir(path: &Path) -> io::Result<()> {
    if !fs::symlink_metadata(path).map_err(at(path))?.is_dir()
        || path.canonical().map_err(at(path))? != path
    {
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
    entries.sort_unstable_by(|a, b| utf16_cmp(a, b));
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

pub(super) fn receipt_path(dir: &Path, identity: &impl Serialize) -> PathBuf {
    let hash = vis_codec::etag::sha256_hex(ordered_json_str(&json!(identity)).as_bytes());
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

/// The approval of `identity`. When the selected runtime version has none, an
/// approval of the same package files for another version of the same runtime
/// stays valid: the reviewed files, grants and programs did not change. The
/// returned row then names `identity`.
pub(super) fn review_row(dir: &Path, identity: &Identity) -> io::Result<Approval> {
    match checked_row(dir, &receipt_path(dir, identity), identity) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            carried_row(dir, identity)?.ok_or(error)
        }
        result => result,
    }
}

/// The approval that a runtime update carried to `identity`, when `identity`
/// has no row of its own. Install and sync prepare such a package again: a
/// new runtime version can need another package environment (an interpreter
/// ABI, for example).
pub(super) fn carried(dir: &Path, identity: &Identity) -> Option<Approval> {
    if has_row(dir, identity) {
        return None;
    }
    carried_row(dir, identity).ok().flatten()
}

/// Whether `identity` has an approval row of its own.
pub(super) fn has_row(dir: &Path, identity: &Identity) -> bool {
    receipt_path(dir, identity).symlink_metadata().is_ok()
}

/// The hidden-name suffix of an installed snapshot that a new preparation
/// replaces at the same version. A changed local source, and a rebuild for a
/// new runtime version with the reviewed files of the carried approval, can
/// replace it. Other changes need a new version.
pub(super) fn replaced_snapshot(
    is_local: bool,
    carried: Option<&Approval>,
    reviewed_digest: &str,
) -> io::Result<&'static str> {
    if is_local {
        return Ok("old-source");
    }
    if carried.and_then(|row| row.reviewed_digest.as_deref()) == Some(reviewed_digest) {
        return Ok("old-runtime");
    }
    Err(io::Error::new(
        io::ErrorKind::InvalidData,
        "The installed snapshot differs from the reviewed package. Install an approved new version.",
    ))
}

/// An approval of the package at `identity.path` for another runtime version,
/// with the same snapshot digest.
fn carried_row(dir: &Path, identity: &Identity) -> io::Result<Option<Approval>> {
    let mut digest = None;
    for entry in fs::read_dir(dir).map_err(at(dir))? {
        let path = entry.map_err(at(dir))?.path();
        if path.extension().is_none_or(|ext| ext != "json") {
            continue;
        }
        let Ok(mut row) = document::<Approval>(&path, ROW_LIMIT) else {
            continue;
        };
        let old = row.identity();
        if (&old.path, &old.runtime_id) != (&identity.path, &identity.runtime_id)
            || path != receipt_path(dir, &old)
            || real_dir(dir).is_err()
            || !row.permits(&old)
        {
            continue;
        }
        let digest = match &digest {
            Some(digest) => digest,
            None => digest.insert(tree_digest(Path::new(&identity.path))?),
        };
        if row.snapshot_digest != *digest {
            continue;
        }
        row.carry_to(identity);
        return Ok(Some(row));
    }
    Ok(None)
}

pub(super) fn retired_row(
    dir: &Path,
    identity: &Identity,
    snapshot: &Path,
) -> io::Result<Approval> {
    let row = checked_row(
        dir,
        &receipt_path(dir, identity).with_extension("json.prepared"),
        identity,
    )?;
    if row.snapshot_digest != tree_digest(snapshot)? {
        return Err(invalid());
    }
    Ok(row)
}

fn checked_row(dir: &Path, path: &Path, identity: &Identity) -> io::Result<Approval> {
    real_dir(dir)?;
    let row: Approval = read_row(path)?;
    row.permits(identity).then_some(row).ok_or_else(invalid)
}

pub(super) fn verify(dir: &Path, identity: &Identity, snapshot: &Path) -> io::Result<Approval> {
    check_current(snapshot)?;
    let row = review_row(dir, identity)?;
    if row.snapshot_digest != tree_digest(snapshot)? {
        return Err(invalid());
    }
    check_current(snapshot)?;
    Ok(row)
}

pub(super) fn executable(path: &Path) -> io::Result<(PathBuf, String)> {
    executable_pin(path).map(|(path, digest, _)| (path, digest))
}

pub(super) fn executable_pin(path: &Path) -> io::Result<(PathBuf, String, u64)> {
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
    Ok((path, hash.finish(), meta.len()))
}

/// The host programs with these names, as the gateway `PATH` finds them now.
pub(super) fn find_programs<'a>(
    names: impl Iterator<Item = &'a str>,
) -> io::Result<BTreeMap<String, PathBuf>> {
    let path = env::join_paths(crate::shell_profile::paths()).map_err(io::Error::other)?;
    names
        .map(|name| Ok((name.to_owned(), resolve_program(name, &path)?.0)))
        .collect()
}

pub(super) fn resolve_program(name: &str, path: &std::ffi::OsStr) -> io::Result<(PathBuf, String)> {
    env::split_paths(path)
        .filter(|dir| dir.is_absolute())
        .find_map(|dir| executable(&dir.join(name)).ok())
        .ok_or_else(|| missing_program(name, path))
}

mod programs;
mod row;
#[cfg(unix)]
pub(super) use programs::{HomeMode, allowed_host_env};
pub(super) use programs::{
    Program, Programs, review_executables, verify_executables, worker_programs,
};
use row::Owner;
pub(super) use row::{Approval, BindGrants, Identity};

/// The package asks for a program that no `PATH` folder of the gateway has. A
/// gateway that a service manager started can have a shorter `PATH` than a shell.
fn missing_program(name: &str, path: &std::ffi::OsStr) -> io::Error {
    io::Error::new(
        io::ErrorKind::NotFound,
        format!(
            "The package needs the program {name:?}, and no folder on the gateway PATH ({}) has it. Install it, or restart the gateway with its folder on PATH.",
            path.to_string_lossy()
        ),
    )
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

/// Delete every approval of `runtime` for the snapshot at `snapshot`, active
/// or retired. The snapshot itself is gone or about to go.
pub(super) fn forget(dir: &Path, runtime: &str, snapshot: &Path) -> io::Result<()> {
    if !dir.exists() {
        return Ok(());
    }
    real_dir(dir)?;
    for entry in dir.read_dir()? {
        let path = entry?.path();
        let name = path
            .file_name()
            .and_then(|n| n.to_str())
            .unwrap_or_default();
        if !(name.ends_with(".json") || name.ends_with(".json.prepared")) {
            continue;
        }
        if document::<Owner>(&path, ROW_LIMIT).is_ok_and(|row| row.is(runtime, snapshot)) {
            fs::remove_file(&path)?;
        }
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
        let Ok(row) = document::<Identity>(&path, ROW_LIMIT) else {
            continue;
        };
        if row.runtime_id != runtime
            || Path::new(&row.path) != snapshot
            || path != receipt_path(dir, &row)
        {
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
    use serde_json::Value;

    #[test]
    fn a_missing_program_error_names_the_program() {
        // User report: a gateway with a short PATH said only "The extension
        // snapshot changed or exceeds its limits." for `node`.
        let error = find_programs(["vis-no-such-program"].into_iter()).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
        assert!(
            error.to_string().contains("\"vis-no-such-program\""),
            "{error}"
        );
        assert!(error.to_string().contains("PATH"), "{error}");
    }

    #[test]
    fn a_missing_file_error_names_the_path() {
        // User report: sync said only "No such file or directory (os error 2)".
        let path = env::temp_dir().join("vis-no-such-approval.json");
        let error = document::<Value>(&path, 1024).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
        assert!(
            error.to_string().starts_with(&path.display().to_string()),
            "{error}"
        );
    }

    #[cfg(unix)]
    fn approved(identity: Identity, snapshot: &Path) -> Approval {
        Approval {
            path: identity.path,
            runtime_id: identity.runtime_id,
            runtime_version: identity.runtime_version,
            runtime_digest: identity.runtime_digest,
            trust: true,
            bind_grants: BindGrants::ReviewedCode,
            approved_by: "user".into(),
            revision: None,
            reviewed_digest: Some("files".into()),
            snapshot_digest: tree_digest(snapshot).unwrap(),
            grants: Vec::new(),
            executables: Vec::new(),
            prepared_artifact: None,
        }
    }

    #[cfg(unix)]
    #[test]
    fn an_approval_stays_valid_for_a_new_runtime_version() {
        // User report: each installed package stopped loading after the runtime pin moved
        // from 0.5.71 to 0.5.73.
        use crate::server::NativeRandom;
        use vis_gateway_core::ports::Random;
        let base = env::temp_dir()
            .canonical()
            .unwrap()
            .join(format!("vis-carry-{}", NativeRandom.uuid().unwrap()));
        let snapshot = base.join("store/hello/1.0.0");
        let catalog = base.join("approvals");
        fs::create_dir_all(&snapshot).unwrap();
        fs::create_dir_all(&catalog).unwrap();
        fs::write(snapshot.join("extension.py"), "x = 1\n").unwrap();
        let old = Identity::new(&snapshot, "rt-test", "0.5.71", "old").unwrap();
        let row = approved(old.clone(), &snapshot);
        fs::write(receipt_path(&catalog, &old), json!(row).to_string()).unwrap();
        let new = Identity::new(&snapshot, "rt-test", "0.5.73", "new").unwrap();
        let carried = review_row(&catalog, &new).unwrap();
        assert_eq!(carried.identity(), new);
        assert_eq!(carried.snapshot_digest, row.snapshot_digest);
        // Another runtime or changed files need a new review.
        let other = Identity::new(&snapshot, "rt-other", "0.5.73", "new").unwrap();
        let other = review_row(&catalog, &other).unwrap_err().kind();
        fs::write(snapshot.join("extension.py"), "x = 2\n").unwrap();
        let changed = review_row(&catalog, &new).unwrap_err().kind();
        fs::remove_dir_all(&base).unwrap();
        assert_eq!(other, io::ErrorKind::NotFound);
        assert_eq!(changed, io::ErrorKind::NotFound);
    }

    #[cfg(unix)]
    #[test]
    fn a_new_runtime_version_rebuilds_the_environment_and_keeps_the_approval() {
        // A runtime update can change the interpreter ABI. The package
        // environment is prepared again; the reviewed files did not change.
        use crate::server::NativeRandom;
        use vis_gateway_core::ports::Random;
        let base = env::temp_dir()
            .canonical()
            .unwrap()
            .join(format!("vis-rebuild-{}", NativeRandom.uuid().unwrap()));
        let snapshot = base.join("store/hello/1.0.0");
        let catalog = base.join("approvals");
        fs::create_dir_all(snapshot.join("deps")).unwrap();
        fs::create_dir_all(&catalog).unwrap();
        fs::write(snapshot.join("deps/native.abi-1"), "old\n").unwrap();
        let old = Identity::new(&snapshot, "rt-test", "1.0.0", "old").unwrap();
        let row = json!(approved(old.clone(), &snapshot)).to_string();
        fs::write(receipt_path(&catalog, &old), &row).unwrap();
        let new = Identity::new(&snapshot, "rt-test", "2.0.0", "new").unwrap();
        let carried = carried(&catalog, &new);
        // The reviewed files are the same: the rebuilt snapshot keeps the approval.
        let kept = replaced_snapshot(false, carried.as_ref(), "files").unwrap();
        // Changed files, or no carried approval, need a new version.
        let changed = replaced_snapshot(false, carried.as_ref(), "other").is_err();
        let unapproved = replaced_snapshot(false, None, "files").is_err();
        // Once the new runtime version has its own row, nothing is carried.
        fs::write(receipt_path(&catalog, &new), row).unwrap();
        let own = super::carried(&catalog, &new);
        fs::remove_dir_all(&base).unwrap();
        assert!(carried.is_some());
        assert_eq!(kept, "old-runtime");
        assert!(changed && unapproved);
        assert!(own.is_none());
        assert_eq!(replaced_snapshot(true, None, "x").unwrap(), "old-source");
    }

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
        let row: Value = serde_json::from_str(include_str!("approval/vis-extension.json")).unwrap();
        vis_testkit::validate_schema("extension.json", "publication", &row).unwrap();
    }
}
