use super::{Access, Authority, CheckedFile, Error, FileDoor, Identity, real_or_missing};
use std::{
    ffi::OsString,
    fs::{File, Metadata, OpenOptions},
    io,
    mem::MaybeUninit,
    os::windows::{
        ffi::{OsStrExt, OsStringExt},
        fs::{MetadataExt, OpenOptionsExt},
        io::AsRawHandle,
    },
    path::{Component, Path, PathBuf, Prefix},
};
use windows_sys::Win32::Storage::FileSystem::{
    BY_HANDLE_FILE_INFORMATION, FILE_ATTRIBUTE_DIRECTORY, FILE_ATTRIBUTE_REPARSE_POINT,
    FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT, FILE_READ_ATTRIBUTES,
    FILE_SHARE_READ, FILE_TYPE_DISK, GetFileInformationByHandle, GetFileType,
};

pub(super) fn plain_disk_path(path: PathBuf) -> PathBuf {
    if matches!(path.components().next(), Some(Component::Prefix(p)) if matches!(p.kind(), Prefix::VerbatimDisk(_)))
    {
        let plain: Vec<_> = path.as_os_str().encode_wide().skip(4).collect();
        return OsString::from_wide(&plain).into();
    }
    path
}

pub(super) fn rooted_glob_ancestor<'a>(pattern: &'a str, ancestor: &'a str) -> &'a str {
    if matches!(Path::new(ancestor).components().next(), Some(Component::Prefix(p))
        if matches!(p.kind(), Prefix::Disk(_)) && p.as_os_str() == ancestor)
        && pattern.as_bytes().get(ancestor.len()) == Some(&b'/')
    {
        return pattern.get(..=ancestor.len()).unwrap_or(ancestor);
    }
    ancestor
}

fn reparse_error() -> io::Error {
    io::Error::new(
        io::ErrorKind::PermissionDenied,
        "Path contains a reparse point",
    )
}

fn metadata(path: &Path) -> io::Result<Metadata> {
    let meta = path.symlink_metadata()?;
    if meta.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
        return Err(reparse_error());
    }
    Ok(meta)
}

// Check each existing component before using it as a parent. Do not let Win32
// trim names or interpret a colon as an alternate data stream.
fn walk(path: &Path, mut visit: impl FnMut(&Path) -> io::Result<()>) -> io::Result<PathBuf> {
    let mut parts = path.components();
    let Some(Component::Prefix(prefix)) = parts.next() else {
        return Err(io::ErrorKind::InvalidInput.into());
    };
    if !matches!(
        prefix.kind(),
        Prefix::Disk(_) | Prefix::UNC(..) | Prefix::VerbatimUNC(..)
    ) || parts.next() != Some(Component::RootDir)
    {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let mut root = prefix.as_os_str().to_os_string();
    root.push(r"\");
    let root = PathBuf::from(root);
    let mut current = root.clone();
    visit(&current)?;
    for component in parts {
        match component {
            Component::Normal(name) => {
                let bytes = name.as_encoded_bytes();
                if bytes
                    .iter()
                    .any(|b| matches!(b, b'\0' | b':' | b'/' | b'\\'))
                    || matches!(bytes.last(), Some(b'.' | b' '))
                {
                    return Err(io::ErrorKind::InvalidInput.into());
                }
                current.push(name);
                visit(&current)?;
            }
            Component::ParentDir if current != root => {
                current.pop();
            }
            Component::ParentDir | Component::CurDir => (),
            _ => return Err(io::ErrorKind::InvalidInput.into()),
        }
    }
    Ok(current)
}

pub(super) fn checked_path(path: &Path) -> io::Result<PathBuf> {
    walk(&plain_disk_path(path.to_owned()), |prefix| {
        match metadata(prefix) {
            Ok(_) => Ok(()),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error),
        }
    })
}

fn file_info(file: &File) -> io::Result<(Identity, bool)> {
    // SAFETY: the File owns a live handle.
    if unsafe { GetFileType(file.as_raw_handle()) } != FILE_TYPE_DISK {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "Not a disk file",
        ));
    }
    let mut info = MaybeUninit::<BY_HANDLE_FILE_INFORMATION>::uninit();
    // SAFETY: the File owns a live handle and info points to writable storage.
    if unsafe { GetFileInformationByHandle(file.as_raw_handle(), info.as_mut_ptr()) } == 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: the successful call initialized all fields.
    let info = unsafe { info.assume_init() };
    if info.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
        return Err(reparse_error());
    }
    Ok((
        Identity {
            device: u64::from(info.dwVolumeSerialNumber),
            inode: (u64::from(info.nFileIndexHigh) << 32) | u64::from(info.nFileIndexLow),
        },
        info.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY != 0,
    ))
}

fn options(directory: bool) -> OpenOptions {
    let mut opts = OpenOptions::new();
    let flags = FILE_FLAG_OPEN_REPARSE_POINT
        | if directory {
            FILE_FLAG_BACKUP_SEMANTICS
        } else {
            0
        };
    opts.custom_flags(flags);
    opts
}

fn named_info(path: &Path) -> io::Result<(Identity, bool)> {
    let meta = metadata(path)?;
    if !meta.is_dir() && !meta.is_file() {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let file = options(meta.is_dir())
        .access_mode(FILE_READ_ATTRIBUTES)
        .open(path)?;
    file_info(&file)
}

pub(super) fn named_identity(path: &Path) -> io::Result<Identity> {
    named_info(path).map(|(identity, _)| identity)
}

fn pin_directories(parent: &Path) -> io::Result<Vec<File>> {
    let mut handles = Vec::new();
    walk(parent, |prefix| {
        if !metadata(prefix)?.is_dir() {
            return Err(io::ErrorKind::NotADirectory.into());
        }
        // Keep ancestors in place while the door is live. This share mode does
        // not block writes to their children.
        let handle = options(true)
            .access_mode(FILE_READ_ATTRIBUTES)
            .share_mode(FILE_SHARE_READ)
            .open(prefix)?;
        if !file_info(&handle)?.1 {
            return Err(io::ErrorKind::NotADirectory.into());
        }
        handles.push(handle);
        Ok(())
    })?;
    Ok(handles)
}

impl FileDoor<'_> {
    pub fn open<'a, A: Authority>(
        &self,
        authority: &'a A,
        requested: &Path,
        access: Access,
    ) -> Result<CheckedFile<'a, A>, Error>
    where
        Self: 'a,
    {
        let resolved = self.resolve(authority, requested, access)?;
        let target = &resolved.target;
        let (identity, is_dir) = named_info(target)?;
        if is_dir {
            return Err(io::Error::from(io::ErrorKind::IsADirectory).into());
        }
        let changed = || Error::Changed(resolved.requested.clone());
        let directories = pin_directories(target.parent().ok_or_else(changed)?)?;
        // Use the final identity for the held-file check, including hard links.
        self.authorize(authority, target, access, Some(identity))?;
        if access == Access::Write {
            self.authorize(authority, target, Access::Read, Some(identity))?;
        }
        if named_info(target).ok() != Some((identity, false)) {
            return Err(changed());
        }
        let file = match options(false)
            .read(true)
            .write(access == Access::Write)
            .open(target)
        {
            Ok(file) => file,
            Err(error) if named_info(target).ok() == Some((identity, false)) => {
                return Err(error.into());
            }
            Err(_) => return Err(changed()),
        };
        if file_info(&file).ok() != Some((identity, false)) {
            return Err(changed());
        }
        let checked = CheckedFile {
            door: *self,
            authority,
            resolved,
            _directories: directories,
            file,
            identity,
            access,
        };
        checked.verify()?;
        Ok(checked)
    }
}

impl<A: Authority> CheckedFile<'_, A> {
    pub(super) fn name_is_current(&self) -> bool {
        let target = &self.resolved.target;
        real_or_missing(&self.resolved.requested).is_ok_and(|p| p == *target)
            && named_info(target).ok() == Some((self.identity, false))
    }
}

#[cfg(all(test, windows))]
mod tests;
