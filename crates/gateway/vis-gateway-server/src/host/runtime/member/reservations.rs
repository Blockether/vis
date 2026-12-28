//! Deny-only directory records in the private parent, outside the reserved tree.
//! Keep records after removal: the old files are still private.
use super::{PRIVATE_DIRS, not_real};
use std::{
    ffi::OsStr,
    fs::File,
    io::{self, Read, Write},
    os::unix::{
        ffi::OsStrExt,
        fs::{MetadataExt, OpenOptionsExt},
    },
    path::Path,
};

fn directory(path: &Path) -> io::Result<(File, (u64, u64))> {
    if path.canonicalize()? != path {
        return Err(not_real());
    }
    let file = File::options()
        .read(true)
        .custom_flags(libc::O_DIRECTORY | libc::O_NOFOLLOW)
        .open(path)?;
    let meta = file.metadata()?;
    Ok((file, (meta.dev(), meta.ino())))
}

/// The first record pins the area itself. Replay the entire list before opening
/// the picker. Incomplete writes and moved directories stop startup.
pub(super) fn remember(area: &Path, path: &Path) -> io::Result<()> {
    let parent = area.parent().ok_or_else(not_real)?;
    let mut name = area.file_name().ok_or_else(not_real)?.to_owned();
    name.push(".reservations");
    let mut dirs = PRIVATE_DIRS.lock();
    let mut log = File::options()
        .read(true)
        .append(true)
        .create(area == path)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .mode(0o600)
        .open(parent.join(name))?;
    let meta = log.metadata()?;
    if !meta.is_file() || meta.nlink() != 1 || meta.mode() & 0o077 != 0 {
        return Err(not_real());
    }
    let relative = path
        .strip_prefix(area)
        .map_err(|_| not_real())?
        .as_os_str()
        .as_bytes();
    const MAX_BYTES: usize = 16 * 1024 * 1024;
    let size = usize::try_from(meta.len()).map_err(|_| not_real())?;
    if size > MAX_BYTES {
        return Err(not_real());
    }
    let mut bytes = vec![0; size];
    log.read_exact(&mut bytes)?;
    let mut rest = bytes.as_slice();
    let mut found = false;
    let mut first = true;
    while !rest.is_empty() {
        let (header, tail) = rest.split_at_checked(20).ok_or_else(not_real)?;
        let len = u32::from_be_bytes(header[..4].try_into().map_err(|_| not_real())?) as usize;
        let (entry, next) = tail.split_at_checked(len).ok_or_else(not_real)?;
        if entry.is_empty() != first {
            return Err(not_real());
        }
        if first || area == path || entry == relative {
            let root = area.join(OsStr::from_bytes(entry));
            if !root.starts_with(area) {
                return Err(not_real());
            }
            let (file, id) = directory(&root)?;
            if header[4..12] != id.0.to_be_bytes() || header[12..] != id.1.to_be_bytes() {
                return Err(not_real());
            }
            dirs.entry(id).or_insert(file);
            found |= entry == relative;
        }
        first = false;
        rest = next;
    }
    if found {
        return Ok(());
    }
    if first && path != area {
        return Err(not_real());
    }
    let (file, id) = directory(path)?;
    let len = u32::try_from(relative.len()).map_err(|_| not_real())?;
    let record = [
        len.to_be_bytes().as_slice(),
        &id.0.to_be_bytes(),
        &id.1.to_be_bytes(),
        relative,
    ]
    .concat();
    if record.len() > MAX_BYTES - size {
        return Err(not_real());
    }
    log.write_all(&record)?;
    log.sync_all()?;
    if first {
        File::open(parent)?.sync_all()?;
    }
    dirs.entry(id).or_insert(file);
    Ok(())
}
