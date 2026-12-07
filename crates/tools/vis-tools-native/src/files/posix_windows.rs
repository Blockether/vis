//! The rustix subset of the file host, on Windows handles. A handle opens
//! without following a reparse point, and its final path must equal its parent's
//! final path and its name. A held directory has no delete share, so nobody
//! can rename it while the host uses it.

pub mod io {
    use std::io;

    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub struct Errno(i32);

    impl Errno {
        pub const PERM: Self = Self(1);
        pub const NOENT: Self = Self(2);
        pub const ACCESS: Self = Self(13);
        pub const EXIST: Self = Self(17);
        pub const NOTDIR: Self = Self(20);
        pub const INVAL: Self = Self(22);
        pub const LOOP: Self = Self(40);
        pub const IO: Self = Self(5);

        pub fn from_io_error(error: &io::Error) -> Option<Self> {
            const PATH_NOT_FOUND: i32 = 3;
            const INVALID_NAME: i32 = 123;
            const DIRECTORY: i32 = 267;
            const CANT_RESOLVE_FILENAME: i32 = 1921;
            Some(match (error.raw_os_error(), error.kind()) {
                (Some(PATH_NOT_FOUND), _) => Self::NOENT,
                (Some(INVALID_NAME), _) => Self::INVAL,
                (Some(DIRECTORY), _) => Self::NOTDIR,
                (Some(CANT_RESOLVE_FILENAME), _) => Self::LOOP,
                (_, io::ErrorKind::NotFound) => Self::NOENT,
                (_, io::ErrorKind::PermissionDenied) => Self::ACCESS,
                (_, io::ErrorKind::AlreadyExists) => Self::EXIST,
                (_, io::ErrorKind::NotADirectory) => Self::NOTDIR,
                (_, io::ErrorKind::InvalidInput) => Self::INVAL,
                _ => Self::IO,
            })
        }
    }

    pub(super) fn errno(error: io::Error) -> Errno {
        Errno::from_io_error(&error).unwrap_or(Errno::IO)
    }
}

pub mod fd {
    use std::{fs::File, path::PathBuf};

    /// An open handle and its verified final path.
    #[derive(Debug)]
    pub struct OwnedFd {
        pub(super) path: PathBuf,
        pub(super) file: File,
    }

    pub trait AsFd {
        fn as_fd(&self) -> &OwnedFd;
    }

    impl AsFd for OwnedFd {
        fn as_fd(&self) -> &OwnedFd {
            self
        }
    }

    impl<T: AsFd + ?Sized> AsFd for &T {
        fn as_fd(&self) -> &OwnedFd {
            (**self).as_fd()
        }
    }

    impl From<OwnedFd> for File {
        fn from(fd: OwnedFd) -> Self {
            fd.file
        }
    }
}

pub mod fs {
    use super::{
        fd::{AsFd, OwnedFd},
        io::{Errno, errno},
    };
    use std::{
        ffi::{OsStr, OsString},
        fs::{File, OpenOptions},
        io,
        os::windows::{ffi::OsStringExt, fs::OpenOptionsExt, io::AsRawHandle},
        path::{Path, PathBuf},
    };
    use windows_sys::Win32::Storage::FileSystem::{
        BY_HANDLE_FILE_INFORMATION, FILE_ATTRIBUTE_DIRECTORY, FILE_ATTRIBUTE_REPARSE_POINT,
        FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT, FILE_LIST_DIRECTORY,
        FILE_READ_ATTRIBUTES, FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE,
        GetFileInformationByHandle, GetFinalPathNameByHandleW, SYNCHRONIZE,
    };

    macro_rules! flags {
        ($name:ident { $($flag:ident = $bit:expr),* $(,)? }) => {
            #[derive(Clone, Copy, Debug, PartialEq, Eq)]
            pub struct $name(u32);
            impl $name {
                $(pub const $flag: Self = Self($bit);)*
                pub const fn empty() -> Self { Self(0) }
                pub const fn union(self, other: Self) -> Self { Self(self.0 | other.0) }
                #[allow(dead_code)]
                pub const fn contains(self, other: Self) -> bool { self.0 & other.0 == other.0 }
            }
            impl std::ops::BitOr for $name {
                type Output = Self;
                fn bitor(self, other: Self) -> Self { self.union(other) }
            }
        };
    }

    flags!(OFlags {
        RDONLY = 0,
        WRONLY = 1,
        APPEND = 2,
        CREATE = 4,
        EXCL = 8,
        DIRECTORY = 16,
        NOFOLLOW = 32,
        CLOEXEC = 64,
        NONBLOCK = 128,
    });
    flags!(AtFlags {
        SYMLINK_NOFOLLOW = 1,
        REMOVEDIR = 2,
    });
    flags!(Mode {});

    impl Mode {
        pub const fn from_bits_truncate(_: u32) -> Self {
            Self(0)
        }
    }

    const S_IFMT: u32 = 0o170_000;
    const S_IFDIR: u32 = 0o040_000;
    const S_IFREG: u32 = 0o100_000;
    const S_IFLNK: u32 = 0o120_000;

    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub enum FileType {
        RegularFile,
        Directory,
        Symlink,
        Unknown,
    }

    impl FileType {
        pub fn from_raw_mode(mode: u32) -> Self {
            match mode & S_IFMT {
                S_IFDIR => Self::Directory,
                S_IFREG => Self::RegularFile,
                S_IFLNK => Self::Symlink,
                _ => Self::Unknown,
            }
        }
    }

    /// The fields that the file host reads. A device is the volume serial
    /// number; an inode is the file index.
    #[derive(Clone, Copy, Debug)]
    pub struct Stat {
        pub st_dev: u64,
        pub st_ino: u64,
        pub st_mode: u32,
        pub st_size: i64,
        pub st_mtime: i64,
        pub st_mtime_nsec: i64,
    }

    fn information(file: &File) -> Result<Stat, Errno> {
        // SAFETY: the handle is open and the structure is a plain output buffer.
        let mut info: BY_HANDLE_FILE_INFORMATION = unsafe { std::mem::zeroed() };
        if unsafe { GetFileInformationByHandle(file.as_raw_handle(), &mut info) } == 0 {
            return Err(errno(io::Error::last_os_error()));
        }
        let mode = if info.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
            S_IFLNK
        } else if info.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY != 0 {
            S_IFDIR
        } else {
            S_IFREG
        };
        // 100 ns ticks from 1601 to 1970.
        let ticks = (u64::from(info.ftLastWriteTime.dwHighDateTime) << 32
            | u64::from(info.ftLastWriteTime.dwLowDateTime)) as i64
            - 116_444_736_000_000_000;
        Ok(Stat {
            st_dev: u64::from(info.dwVolumeSerialNumber),
            st_ino: u64::from(info.nFileIndexHigh) << 32 | u64::from(info.nFileIndexLow),
            st_mode: mode,
            st_size: (u64::from(info.nFileSizeHigh) << 32 | u64::from(info.nFileSizeLow)) as i64,
            st_mtime: ticks.div_euclid(10_000_000),
            st_mtime_nsec: ticks.rem_euclid(10_000_000) * 100,
        })
    }

    fn final_path(file: &File) -> Result<PathBuf, Errno> {
        let mut buffer = vec![0u16; 512];
        loop {
            // SAFETY: the buffer length is passed with the buffer.
            let n = unsafe {
                GetFinalPathNameByHandleW(
                    file.as_raw_handle(),
                    buffer.as_mut_ptr(),
                    buffer.len() as u32,
                    0,
                )
            } as usize;
            if n == 0 {
                return Err(errno(io::Error::last_os_error()));
            }
            if n < buffer.len() {
                buffer.truncate(n);
                return Ok(PathBuf::from(OsString::from_wide(&buffer)));
            }
            buffer.resize(n + 1, 0);
        }
    }

    fn same_path(a: &Path, b: &Path) -> bool {
        a.as_os_str().to_string_lossy().to_lowercase()
            == b.as_os_str().to_string_lossy().to_lowercase()
    }

    /// A name must be one plain component.
    fn child(dir: &OwnedFd, name: &OsStr) -> Result<PathBuf, Errno> {
        let text = name.to_string_lossy();
        if text.is_empty() || text == "." || text == ".." || text.contains(['\\', '/', ':', '\0']) {
            return Err(Errno::INVAL);
        }
        Ok(dir.path.join(name))
    }

    fn handle(path: &Path, flags: OFlags, metadata: bool) -> Result<File, Errno> {
        let mut options = OpenOptions::new();
        let directory = flags.contains(OFlags::DIRECTORY);
        let mut custom = FILE_FLAG_OPEN_REPARSE_POINT;
        if directory || metadata {
            custom |= FILE_FLAG_BACKUP_SEMANTICS;
        }
        options.custom_flags(custom);
        if metadata {
            options
                .access_mode(FILE_READ_ATTRIBUTES | SYNCHRONIZE)
                .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE);
        } else if directory {
            options
                .access_mode(FILE_LIST_DIRECTORY | FILE_READ_ATTRIBUTES | SYNCHRONIZE)
                .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE);
        } else {
            options.share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE);
            if flags.contains(OFlags::APPEND) {
                options.append(true);
            } else if flags.contains(OFlags::WRONLY) {
                options.write(true);
            } else {
                options.read(true);
            }
            if flags.contains(OFlags::CREATE) && flags.contains(OFlags::EXCL) {
                options.create_new(true);
            } else if flags.contains(OFlags::CREATE) {
                options.create(true);
            }
        }
        options.open(path).map_err(errno)
    }

    fn checked(path: PathBuf, flags: OFlags, expected: Option<&Path>) -> Result<OwnedFd, Errno> {
        let file = handle(&path, flags, false)?;
        let stat = information(&file)?;
        let kind = FileType::from_raw_mode(stat.st_mode);
        if kind == FileType::Symlink {
            return Err(Errno::LOOP);
        }
        if flags.contains(OFlags::DIRECTORY) && kind != FileType::Directory {
            return Err(Errno::NOTDIR);
        }
        let real = final_path(&file)?;
        if expected.is_some_and(|expected| !same_path(&real, expected)) {
            return Err(Errno::LOOP);
        }
        Ok(OwnedFd { path: real, file })
    }

    /// Open an absolute path. Only a volume root is opened this way.
    pub fn open(path: impl AsRef<Path>, flags: OFlags, _: Mode) -> Result<OwnedFd, Errno> {
        checked(path.as_ref().to_owned(), flags, None)
    }

    pub fn openat(
        dir: impl AsFd,
        name: impl AsRef<OsStr>,
        flags: OFlags,
        _: Mode,
    ) -> Result<OwnedFd, Errno> {
        let dir = dir.as_fd();
        let path = child(dir, name.as_ref())?;
        checked(path.clone(), flags, Some(&path))
    }

    pub fn stat(path: impl AsRef<Path>) -> Result<Stat, Errno> {
        information(&handle(path.as_ref(), OFlags::empty(), true)?)
    }

    pub fn statat(dir: impl AsFd, name: impl AsRef<OsStr>, _: AtFlags) -> Result<Stat, Errno> {
        let dir = dir.as_fd();
        let path = child(dir, name.as_ref())?;
        let file = handle(&path, OFlags::empty(), true)?;
        let stat = information(&file)?;
        if FileType::from_raw_mode(stat.st_mode) != FileType::Symlink
            && !same_path(&final_path(&file)?, &path)
        {
            return Err(Errno::LOOP);
        }
        Ok(stat)
    }

    pub fn fstat(fd: impl AsFd) -> Result<Stat, Errno> {
        information(&fd.as_fd().file)
    }

    pub fn mkdirat(dir: impl AsFd, name: impl AsRef<OsStr>, _: Mode) -> Result<(), Errno> {
        std::fs::create_dir(child(dir.as_fd(), name.as_ref())?).map_err(errno)
    }

    pub fn unlinkat(dir: impl AsFd, name: impl AsRef<OsStr>, flags: AtFlags) -> Result<(), Errno> {
        let path = child(dir.as_fd(), name.as_ref())?;
        if flags.contains(AtFlags::REMOVEDIR) {
            std::fs::remove_dir(path)
        } else {
            std::fs::remove_file(path)
        }
        .map_err(errno)
    }

    pub fn renameat(
        from: impl AsFd,
        name: impl AsRef<OsStr>,
        to: impl AsFd,
        target: impl AsRef<OsStr>,
    ) -> Result<(), Errno> {
        std::fs::rename(
            child(from.as_fd(), name.as_ref())?,
            child(to.as_fd(), target.as_ref())?,
        )
        .map_err(errno)
    }

    pub struct DirEntry(OsString);

    impl DirEntry {
        pub fn os_name(&self) -> OsString {
            self.0.clone()
        }
    }

    pub struct Dir(std::fs::ReadDir);

    impl Dir {
        pub fn read_from(fd: impl AsFd) -> Result<Self, Errno> {
            std::fs::read_dir(&fd.as_fd().path).map(Self).map_err(errno)
        }

        #[allow(clippy::should_implement_trait)]
        pub fn read(&mut self) -> Option<Result<DirEntry, Errno>> {
            self.0.next().map(|entry| {
                entry
                    .map(|entry| DirEntry(entry.file_name()))
                    .map_err(errno)
            })
        }
    }
}
