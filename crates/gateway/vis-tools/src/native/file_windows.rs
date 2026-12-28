//! Path operations for the Windows adapters.

use crate::Error;
use std::{
    ffi::OsStr,
    fs::{self, File, Metadata, OpenOptions},
    io::{self, ErrorKind},
    os::windows::{
        fs::{MetadataExt, OpenOptionsExt},
        io::AsRawHandle,
    },
    path::{Component, Path, PathBuf, Prefix},
};
use vis_contract::runtime::FileErrorKind;
use windows_sys::Win32::Foundation::{
    ERROR_DIRECTORY, ERROR_FILENAME_EXCED_RANGE, ERROR_INVALID_NAME, ERROR_SHARING_VIOLATION,
};
use windows_sys::Win32::Storage::FileSystem::{
    BY_HANDLE_FILE_INFORMATION, FILE_ATTRIBUTE_DIRECTORY, FILE_ATTRIBUTE_REPARSE_POINT,
    FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT, FILE_SHARE_READ, FILE_SHARE_WRITE,
    FILE_TYPE_DISK, GetFileInformationByHandle, GetFileType,
};

pub(super) type Identity = (u64, u64);

pub(super) fn path_error(error: io::Error, shown: &str) -> Error {
    match kind(&error) {
        ErrorKind::NotFound => Error::file(
            FileErrorKind::FileNotFoundError,
            format!("[Errno 2] No such file or directory: '{shown}'"),
        ),
        ErrorKind::IsADirectory => Error::file(
            FileErrorKind::IsADirectoryError,
            format!("[Errno 21] Is a directory: '{shown}'"),
        ),
        ErrorKind::NotADirectory => Error::file(
            FileErrorKind::NotADirectoryError,
            format!("[Errno 20] Not a directory: '{shown}'"),
        ),
        ErrorKind::PermissionDenied => Error::file(
            FileErrorKind::PermissionError,
            format!("[Errno 13] Permission denied: '{shown}'"),
        ),
        ErrorKind::Unsupported => {
            Error::file(FileErrorKind::ValueError, "Give a regular file path.")
        }
        ErrorKind::InvalidInput => Error::file(
            FileErrorKind::ValueError,
            format!("Invalid path: '{shown}'"),
        ),
        ErrorKind::StaleNetworkFileHandle => Error::changed(shown),
        _ => Error::file(FileErrorKind::OSError, format!("{shown}: {error}")),
    }
}

pub(super) fn kind(error: &io::Error) -> ErrorKind {
    match error.raw_os_error().map(|code| code as u32) {
        Some(ERROR_DIRECTORY) => ErrorKind::NotADirectory,
        Some(ERROR_FILENAME_EXCED_RANGE | ERROR_INVALID_NAME) => ErrorKind::InvalidInput,
        Some(ERROR_SHARING_VIOLATION) => ErrorKind::PermissionDenied,
        _ => error.kind(),
    }
}

pub(super) fn options() -> OpenOptions {
    let mut options = OpenOptions::new();
    options.custom_flags(FILE_FLAG_OPEN_REPARSE_POINT);
    options
}

pub(super) fn reparse(meta: &Metadata) -> bool {
    meta.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0
}

pub(super) fn valid_name(name: &OsStr) -> bool {
    use std::os::windows::ffi::OsStrExt;

    let mut last = None;
    for c in name.encode_wide() {
        if c == u16::from(b':') {
            return false;
        }
        last = Some(c);
    }
    // Win32 can treat names with a trailing space or dot as aliases.
    last.is_some_and(|c| c != u16::from(b' ') && c != u16::from(b'.'))
}

fn info(file: &File, directory: bool) -> io::Result<BY_HANDLE_FILE_INFORMATION> {
    let handle = file.as_raw_handle();
    let mut info = BY_HANDLE_FILE_INFORMATION::default();
    // SAFETY: The file owns a live handle and info is writable for the call.
    unsafe {
        if GetFileType(handle) != FILE_TYPE_DISK {
            return Err(ErrorKind::Unsupported.into());
        }
        if GetFileInformationByHandle(handle, &mut info) == 0 {
            return Err(io::Error::last_os_error());
        }
    }
    if info.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
        return Err(ErrorKind::Unsupported.into());
    }
    match (
        directory,
        info.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY != 0,
    ) {
        (true, false) => Err(ErrorKind::NotADirectory.into()),
        (false, true) => Err(ErrorKind::IsADirectory.into()),
        _ => Ok(info),
    }
}

fn identity(info: BY_HANDLE_FILE_INFORMATION) -> Identity {
    (
        info.dwVolumeSerialNumber.into(),
        join_words(info.nFileIndexHigh, info.nFileIndexLow),
    )
}

fn join_words(high: u32, low: u32) -> u64 {
    (u64::from(high) << 32) | u64::from(low)
}

pub(super) struct Directory {
    // Hold each component without delete sharing while using its path. A rename
    // in the folder opens it for write, so write sharing stays on.
    _handles: Vec<File>,
    pub id: Identity,
}

pub(super) fn open_dir(path: &Path) -> io::Result<Directory> {
    let mut parts = path.components();
    let Some(Component::Prefix(prefix)) = parts.next() else {
        return Err(ErrorKind::InvalidInput.into());
    };
    if !matches!(
        prefix.kind(),
        Prefix::Disk(_) | Prefix::VerbatimDisk(_) | Prefix::UNC(..) | Prefix::VerbatimUNC(..)
    ) || parts.next() != Some(Component::RootDir)
    {
        return Err(ErrorKind::InvalidInput.into());
    }
    let mut current = PathBuf::from(prefix.as_os_str());
    current.as_mut_os_string().push("\\");
    let open = |path: &Path| -> io::Result<(File, Identity)> {
        let meta = path.symlink_metadata()?;
        if reparse(&meta) {
            return Err(ErrorKind::Unsupported.into());
        }
        if !meta.is_dir() {
            return Err(ErrorKind::NotADirectory.into());
        }
        let file = options()
            .read(true)
            .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE)
            .custom_flags(FILE_FLAG_OPEN_REPARSE_POINT | FILE_FLAG_BACKUP_SEMANTICS)
            .open(path)?;
        let id = identity(info(&file, true)?);
        Ok((file, id))
    };
    let (root, mut id) = open(&current)?;
    let mut handles = vec![root];
    for component in parts {
        let Component::Normal(name) = component else {
            return Err(ErrorKind::InvalidInput.into());
        };
        if !valid_name(name) {
            return Err(ErrorKind::InvalidInput.into());
        }
        current.push(name);
        let (file, next_id) = open(&current)?;
        handles.push(file);
        id = next_id;
    }
    Ok(Directory {
        _handles: handles,
        id,
    })
}

/// The caller holds the directory while opening this name.
pub(super) fn open_regular(path: &Path, write: bool) -> io::Result<(File, Identity, u64)> {
    if !path.file_name().is_some_and(valid_name) {
        return Err(ErrorKind::InvalidInput.into());
    }
    let meta = path.symlink_metadata()?;
    if reparse(&meta) || !(meta.is_dir() || meta.is_file()) {
        return Err(ErrorKind::Unsupported.into());
    }
    if meta.is_dir() {
        return Err(ErrorKind::IsADirectory.into());
    }
    let file = options().read(true).write(write).open(path)?;
    let info = info(&file, false)?;
    let size = join_words(info.nFileSizeHigh, info.nFileSizeLow);
    Ok((file, identity(info), size))
}

pub(super) fn read_regular(path: &Path) -> io::Result<File> {
    let parent = path.parent().ok_or(ErrorKind::InvalidInput)?;
    let _parent = open_dir(parent)?;
    open_regular(path, false).map(|(file, _, _)| file)
}

pub(super) struct Temp<'a> {
    path: &'a Path,
    id: Identity,
}

impl<'a> Temp<'a> {
    pub fn create(path: &'a Path) -> io::Result<(File, Self)> {
        let file = options().write(true).create_new(true).open(path)?;
        let id = identity(info(&file, false)?);
        Ok((file, Self { path, id }))
    }

    pub fn owned(&self) -> bool {
        open_regular(self.path, false).is_ok_and(|(_, id, _)| id == self.id)
    }
}

impl Drop for Temp<'_> {
    fn drop(&mut self) {
        if self.owned() {
            let _ = fs::remove_file(self.path);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        Access, Caller, Files, PathGrant, Policy,
        native::{NativeFiles, open_process_log},
        tests::{Ids, caller},
    };
    use std::{os::windows::fs::symlink_dir, time::SystemTime};
    use windows_sys::Win32::Foundation::ERROR_PRIVILEGE_NOT_HELD;

    struct Scratch(PathBuf);

    impl Scratch {
        fn new() -> Self {
            let root = std::env::temp_dir().canonicalize().unwrap().join(format!(
                "vis-tools-{}-{}",
                std::process::id(),
                SystemTime::UNIX_EPOCH.elapsed().unwrap().as_nanos()
            ));
            fs::create_dir(&root).unwrap();
            Self(root)
        }
    }

    impl Drop for Scratch {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    impl Policy for Scratch {
        fn tool(&self, _: &Caller, _: &str) -> Result<(), Error> {
            Ok(())
        }

        fn path(&self, _: &Caller, _: Access, requested: &str) -> Result<PathGrant, Error> {
            let full = self.0.join(requested);
            if !full.starts_with(&self.0) {
                return Err(Error::tool("Path is outside the test root."));
            }
            Ok(PathGrant {
                path: full.to_str().unwrap().into(),
                display: requested.into(),
            })
        }
    }

    #[test]
    fn edit_rejects_replaced_identity_and_renames_over_the_target() {
        let root = Scratch::new();
        let random = Ids::default();
        let files = NativeFiles::new(&root, &random);
        let client = caller("native");
        let grant = root.path(&client, Access::Write, "note.txt").unwrap();
        let name = Path::new(&grant.path);
        fs::write(name, b"before").unwrap();
        let edit = files.open_edit(&client, &grant, 128).unwrap();
        let retained = root.0.join("old.txt");
        fs::rename(name, &retained).unwrap();
        fs::write(name, b"before").unwrap();
        assert_eq!(
            edit.commit(&root, &client, &grant, b"after"),
            Err(Error::changed("note.txt"))
        );
        let edit = files.open_edit(&client, &grant, 128).unwrap();
        edit.commit(&root, &client, &grant, b"after").unwrap();
        assert_eq!(fs::read(name).unwrap(), b"after");
        assert_eq!(fs::read(retained).unwrap(), b"before");
        assert_eq!(root.0.read_dir().unwrap().count(), 2);
    }

    #[test]
    fn log_does_not_replace_an_existing_file() {
        let root = Scratch::new();
        let (log, file) = open_process_log(&root.0, &["logs", "shell"], "bash.log").unwrap();
        drop(file);
        assert_eq!(log, root.0.join("logs").join("shell").join("bash.log"));
        assert_eq!(
            open_process_log(&root.0, &["logs", "shell"], "bash.log")
                .unwrap_err()
                .kind(),
            ErrorKind::AlreadyExists
        );
        assert!(open_process_log(&root.0, &["logs", ".."], "lost.log").is_err());
    }

    #[test]
    fn reparse_point_parents_are_not_followed() {
        let root = Scratch::new();
        let shared = root.0.join("shared");
        fs::create_dir(&shared).unwrap();
        fs::write(shared.join("note.txt"), b"content").unwrap();
        let link = root.0.join("link");
        if let Err(error) = symlink_dir(&shared, &link) {
            if error.raw_os_error() == Some(ERROR_PRIVILEGE_NOT_HELD as i32) {
                eprintln!("This Windows account cannot create symbolic links.");
                return;
            }
            panic!("Could not create a test link: {error}");
        }
        let input = link.join("note.txt");
        assert_eq!(
            read_regular(&input).unwrap_err().kind(),
            ErrorKind::Unsupported
        );
        assert_eq!(
            open_process_log(&root.0, &["link"], "lost.log")
                .unwrap_err()
                .kind(),
            ErrorKind::Unsupported
        );
        assert!(!shared.join("lost.log").exists());
    }
}
