//! Read APFS file attributes in batches. Other layouts use separate stat calls.

use super::Entry;
use libc::{
    ATTR_BIT_MAP_COUNT, ATTR_CMN_ACCESSMASK, ATTR_CMN_CHGTIME, ATTR_CMN_DEVID, ATTR_CMN_FILEID,
    ATTR_CMN_MODTIME, ATTR_CMN_NAME, ATTR_CMN_OBJTYPE, ATTR_CMN_RETURNED_ATTRS,
    ATTR_FILE_DATALENGTH, O_DIRECTORY, O_NOFOLLOW, S_IFDIR, S_IFMT, S_IFREG,
};
use std::{
    collections::BTreeMap,
    ffi::{OsStr, OsString},
    fs::OpenOptions,
    os::{
        fd::AsRawFd,
        unix::{ffi::OsStrExt, fs::OpenOptionsExt},
    },
    path::PathBuf,
};

// From sys/attr.h.
const ATTR_CMN_ERROR: u32 = 0x2000_0000;
const COMMON: u32 = ATTR_CMN_RETURNED_ATTRS
    | ATTR_CMN_ERROR
    | ATTR_CMN_NAME
    | ATTR_CMN_DEVID
    | ATTR_CMN_OBJTYPE
    | ATTR_CMN_MODTIME
    | ATTR_CMN_CHGTIME
    | ATTR_CMN_ACCESSMASK
    | ATTR_CMN_FILEID;
fn is_directory(stamp: &Entry) -> bool {
    stamp.mode & u32::from(S_IFMT) == u32::from(S_IFDIR)
}

// Opening a directory and walking the bulk cursor costs several stat calls.
const BULK_MIN_CHILDREN: usize = 8;

type Children = BTreeMap<OsString, Entry>;

#[derive(Debug, Eq, PartialEq)]
pub(super) struct Directories {
    dense: BTreeMap<PathBuf, (Entry, Children)>,
    sparse: Vec<usize>,
}

pub(super) fn group(entries: &[(PathBuf, Entry)]) -> Option<Directories> {
    let mut dense: BTreeMap<_, _> = entries
        .iter()
        .filter(|(_, stamp)| is_directory(stamp))
        .map(|(path, stamp)| (path.clone(), (stamp.clone(), Children::new())))
        .collect();
    for (path, stamp) in entries.iter().skip(1) {
        dense
            .get_mut(path.parent()?)?
            .1
            .insert(path.file_name()?.to_owned(), stamp.clone());
    }
    dense.retain(|_, (_, children)| children.len() >= BULK_MIN_CHILDREN);
    let sparse = entries
        .iter()
        .enumerate()
        .filter_map(|(i, (path, stamp))| {
            let parent = if is_directory(stamp) {
                Some(path.as_path())
            } else {
                path.parent()
            };
            (!parent.is_some_and(|path| dense.contains_key(path))).then_some(i)
        })
        .collect();
    Some(Directories { dense, sparse })
}

// The kernel aligns each record to eight bytes.
#[repr(align(8))]
struct Buffer([u8; 16 * 1024]);

pub(super) fn unchanged(directories: &Directories, entries: &[(PathBuf, Entry)]) -> Option<bool> {
    for i in &directories.sparse {
        let (path, stamp) = entries.get(*i)?;
        if Entry::from(&std::fs::symlink_metadata(path).ok()?) != *stamp {
            return Some(false);
        }
    }
    let mut buffer = Buffer([0; 16 * 1024]);
    for (path, (stamp, entries)) in &directories.dense {
        let dir = OpenOptions::new()
            .read(true)
            .custom_flags(O_NOFOLLOW | O_DIRECTORY)
            .open(path)
            .ok()?;
        // Bulk reads return the attributes of a mount point, not its mounted root.
        if Entry::from(&dir.metadata().ok()?) != *stamp {
            return Some(false);
        }
        // A directory can change while the kernel cursor is open. Do not accept
        // a scan with skipped or repeated names after a concurrent rename.
        if !matches(&dir, &mut buffer, entries)? || Entry::from(&dir.metadata().ok()?) != *stamp {
            return Some(false);
        }
    }
    Some(true)
}

fn matches(
    dir: &std::fs::File,
    buffer: &mut Buffer,
    entries: &BTreeMap<OsString, Entry>,
) -> Option<bool> {
    let mut attrs = libc::attrlist {
        bitmapcount: ATTR_BIT_MAP_COUNT,
        reserved: 0,
        commonattr: COMMON,
        volattr: 0,
        dirattr: 0,
        fileattr: ATTR_FILE_DATALENGTH,
        forkattr: 0,
    };
    let mut seen = 0_usize;
    loop {
        // SAFETY: The directory is open. The pointers refer to writable buffers of the given sizes.
        let count = unsafe {
            libc::getattrlistbulk(
                dir.as_raw_fd(),
                (&raw mut attrs).cast(),
                buffer.0.as_mut_ptr().cast(),
                buffer.0.len(),
                0,
            )
        };
        let count = usize::try_from(count).ok()?;
        if count == 0 {
            return Some(seen == entries.len());
        }
        let mut bytes = buffer.0.as_slice();
        for _ in 0..count {
            let len = usize::try_from(u32::from_ne_bytes(bytes.get(..4)?.try_into().ok()?)).ok()?;
            let (record, rest) = bytes.split_at_checked(len)?;
            bytes = rest;
            if !matches_entry(record, entries)? {
                return Some(false);
            }
            seen = seen.saturating_add(1);
            if seen > entries.len() {
                return Some(false);
            }
        }
    }
}

fn matches_entry(record: &[u8], entries: &BTreeMap<OsString, Entry>) -> Option<bool> {
    let mut bytes = record.get(4..)?;
    fn take<const N: usize>(bytes: &mut &[u8]) -> Option<[u8; N]> {
        let (prefix, rest) = bytes.split_first_chunk::<N>()?;
        *bytes = rest;
        Some(*prefix)
    }
    let common = u32::from_ne_bytes(take(&mut bytes)?);
    // ATTR_CMN_ERROR is returned only when the entry itself could not be read.
    if common & !ATTR_CMN_ERROR != COMMON & !ATTR_CMN_ERROR || common & ATTR_CMN_ERROR != 0 {
        return None;
    }
    let _volume = take::<4>(&mut bytes)?;
    let _directory = take::<4>(&mut bytes)?;
    let file = u32::from_ne_bytes(take(&mut bytes)?);
    let _fork = take::<4>(&mut bytes)?;
    let offset = i64::try_from(record.len().checked_sub(bytes.len())?).ok()?;
    let displacement = i64::from(i32::from_ne_bytes(take(&mut bytes)?));
    let offset = usize::try_from(offset.checked_add(displacement)?).ok()?;
    let length = usize::try_from(u32::from_ne_bytes(take(&mut bytes)?)).ok()?;
    let name = record
        .get(offset..offset.checked_add(length)?)?
        .strip_suffix(&[0])?;
    let Some(stamp) = entries.get(OsStr::from_bytes(name)) else {
        return Some(false);
    };
    let device = i64::from(i32::from_ne_bytes(take(&mut bytes)?));
    let device = u64::from_ne_bytes(device.to_ne_bytes());
    let kind = match u32::from_ne_bytes(take(&mut bytes)?) {
        1 => S_IFREG, // VREG
        2 => S_IFDIR, // VDIR
        _ => return Some(false),
    };
    let mtime = (
        i64::from_ne_bytes(take(&mut bytes)?),
        i64::from_ne_bytes(take(&mut bytes)?),
    );
    let ctime = (
        i64::from_ne_bytes(take(&mut bytes)?),
        i64::from_ne_bytes(take(&mut bytes)?),
    );
    let mode = (u32::from_ne_bytes(take(&mut bytes)?) & !u32::from(S_IFMT)) | u32::from(kind);
    let inode = u64::from_ne_bytes(take(&mut bytes)?);
    let size = if kind == S_IFDIR {
        // The open directory is checked with fstat before its entries are read.
        stamp.size
    } else {
        if file != ATTR_FILE_DATALENGTH {
            return None;
        }
        u64::try_from(i64::from_ne_bytes(take(&mut bytes)?)).ok()?
    };
    Some(
        *stamp
            == Entry {
                device,
                inode,
                mode,
                size,
                mtime,
                ctime,
            },
    )
}
