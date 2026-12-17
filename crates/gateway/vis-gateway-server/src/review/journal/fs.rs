//! Open workspace paths relative to pinned directories, never through links.

use std::{
    ffi::CString,
    fs::{File, Permissions},
    io::{self, Read, Write},
    os::{
        fd::{AsRawFd, FromRawFd},
        unix::{
            ffi::OsStrExt,
            fs::{MetadataExt, OpenOptionsExt, PermissionsExt},
        },
    },
    path::{Component, Path},
    time::Instant,
};
use vis_codec::etag::Sha256Hex;

use super::{Blob, MAX_BLOB};

const DIR: libc::c_int = libc::O_DIRECTORY | libc::O_RDONLY | libc::O_NOFOLLOW | libc::O_CLOEXEC;
const READ: libc::c_int = libc::O_RDONLY | libc::O_NOFOLLOW | libc::O_CLOEXEC | libc::O_NONBLOCK;

fn child(dir: &File, name: &CString, flags: libc::c_int, mode: libc::c_uint) -> io::Result<File> {
    // SAFETY: The descriptor and the NUL-terminated name remain live through openat.
    let fd = unsafe { libc::openat(dir.as_raw_fd(), name.as_ptr(), flags, mode) };
    if fd < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: openat returned a new descriptor that is owned by this File.
    Ok(unsafe { File::from_raw_fd(fd) })
}

fn io_result(result: libc::c_int) -> io::Result<()> {
    if result == 0 {
        Ok(())
    } else {
        Err(io::Error::last_os_error())
    }
}

fn mkdir(dir: &File, name: &CString, mode: libc::mode_t) -> io::Result<()> {
    // SAFETY: mkdirat receives a live directory handle and name.
    let result = io_result(unsafe { libc::mkdirat(dir.as_raw_fd(), name.as_ptr(), mode) });
    result.or_else(|error| {
        if error.kind() == io::ErrorKind::AlreadyExists {
            Ok(())
        } else {
            Err(error)
        }
    })
}

pub(super) fn root(path: &Path) -> io::Result<File> {
    let mut parts = path.components();
    if parts.next() != Some(Component::RootDir) {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let mut dir = std::fs::OpenOptions::new()
        .read(true)
        .custom_flags(DIR)
        .open("/")?;
    for component in parts {
        let Component::Normal(name) = component else {
            return Err(io::ErrorKind::InvalidInput.into());
        };
        dir = child(&dir, &CString::new(name.as_bytes())?, DIR, 0)?;
    }
    Ok(dir)
}

pub(super) fn dir(parent: &File, name: &str) -> io::Result<File> {
    let name = CString::new(name)?;
    mkdir(parent, &name, 0o700)?;
    child(parent, &name, DIR, 0)
}

pub(super) fn valid(path: &str) -> bool {
    !path.contains(['\\', ':', '\0'])
        && path
            .split('/')
            .all(|part| !matches!(part, "" | "." | "..") && !part.eq_ignore_ascii_case(".git"))
}

/// The last opened parent directory. A sorted scan reuses it for every file in that directory.
#[derive(Default)]
pub(super) struct LastDir(Option<(String, File)>);

impl LastDir {
    pub(super) fn parent(&mut self, root: &File, path: &str) -> io::Result<(&File, CString)> {
        let (folder, file) = path.rsplit_once('/').unwrap_or(("", path));
        if !valid(path) {
            return Err(io::ErrorKind::InvalidInput.into());
        }
        let name = CString::new(file)?;
        if self.0.as_ref().is_none_or(|(open, _)| open != folder) {
            self.0 = None;
            let mut dir = root.try_clone()?;
            for part in folder.split('/').filter(|part| !part.is_empty()) {
                dir = child(&dir, &CString::new(part)?, DIR, 0)?;
            }
            self.0 = Some((folder.to_owned(), dir));
        }
        let (_, dir) = self.0.as_ref().ok_or(io::ErrorKind::InvalidInput)?;
        Ok((dir, name))
    }
}

pub(super) fn parent(root: &File, path: &str, create: bool) -> io::Result<(File, CString)> {
    if !valid(path) {
        return Err(io::ErrorKind::InvalidInput.into());
    }
    let mut dir = root.try_clone()?;
    let mut parts = path.split('/').peekable();
    while let Some(part) = parts.next() {
        let name = CString::new(part)?;
        if parts.peek().is_none() {
            return Ok((dir, name));
        }
        dir = match child(&dir, &name, DIR, 0) {
            Err(error) if create && error.kind() == io::ErrorKind::NotFound => {
                mkdir(&dir, &name, 0o755)?;
                child(&dir, &name, DIR, 0)?
            }
            opened => opened?,
        };
    }
    Err(io::ErrorKind::InvalidInput.into())
}

pub(super) fn input(dir: &File, name: &CString) -> io::Result<File> {
    let file = child(dir, name, READ, 0)?;
    let metadata = file.metadata()?;
    if !metadata.is_file() || metadata.nlink() != 1 {
        return Err(io::ErrorKind::Unsupported.into());
    }
    Ok(file)
}

pub(super) fn read(
    dir: &File,
    name: &CString,
    cache: Option<&Blob>,
    deadline: Option<Instant>,
) -> io::Result<(Blob, Option<Vec<u8>>)> {
    // A scan sees every workspace file on each block. Check the cache with
    // fstatat first, so an unchanged file is never opened.
    if let Some(blob) = cache.filter(|blob| unchanged(dir, name, blob)) {
        return Ok((blob.clone(), None));
    }
    let mut file = input(dir, name)?;
    let metadata = file.metadata()?;
    let stamp = stamp(&metadata);
    if let Some(blob) = cache.filter(|blob| blob.stamp == stamp) {
        return Ok((blob.clone(), None));
    }
    let mut digest = Sha256Hex::default();
    let mut data = Some(Vec::new());
    let mut buffer = [0; 16 * 1024];
    loop {
        if let Some(deadline) = deadline {
            check_deadline(deadline)?;
        }
        let count = file.read(&mut buffer)?;
        if count == 0 {
            break;
        }
        let bytes = buffer
            .get(..count)
            .ok_or_else(|| io::Error::other("Invalid file read length."))?;
        digest.update(bytes);
        if let Some(kept) = &mut data {
            if kept.len().saturating_add(count) <= MAX_BLOB {
                kept.extend_from_slice(bytes);
            } else {
                data = None;
            }
        }
    }
    if stamp != self::stamp(&file.metadata()?) {
        return Err(io::Error::other("The file changed while Review read it."));
    }
    Ok((
        Blob {
            mode: metadata.mode() & 0o777,
            digest: digest.finish(),
            kept: data.is_some(),
            stamp,
        },
        data,
    ))
}

/// Whether `name` is still the regular, single-link file that `blob` saw, without following links.
fn unchanged(dir: &File, name: &CString, blob: &Blob) -> bool {
    let mut stat = std::mem::MaybeUninit::<libc::stat>::uninit();
    // SAFETY: The descriptor and the NUL-terminated name remain live, and fstatat
    // fills `stat` before it returns 0.
    let result = unsafe {
        libc::fstatat(
            dir.as_raw_fd(),
            name.as_ptr(),
            stat.as_mut_ptr(),
            libc::AT_SYMLINK_NOFOLLOW,
        )
    };
    if result != 0 {
        return false;
    }
    // SAFETY: fstatat returned 0, so it initialized `stat`.
    let stat = unsafe { stat.assume_init() };
    #[expect(
        clippy::useless_conversion,
        reason = "stat field widths differ between Unix targets"
    )]
    let (mode, links, stamp) = (
        u32::from(stat.st_mode),
        u64::from(stat.st_nlink),
        (
            u64::try_from(stat.st_dev).unwrap_or(u64::MAX),
            u64::from(stat.st_ino),
            u64::try_from(stat.st_size).unwrap_or(u64::MAX),
            i64::from(stat.st_ctime),
            i64::from(stat.st_ctime_nsec),
            i64::from(stat.st_mtime),
            i64::from(stat.st_mtime_nsec),
        ),
    );
    (stat.st_mode & libc::S_IFMT) == libc::S_IFREG
        && links == 1
        && mode & 0o777 == blob.mode
        && stamp == blob.stamp
}

pub(super) fn stamp(meta: &std::fs::Metadata) -> super::Stamp {
    (
        meta.dev(),
        meta.ino(),
        meta.len(),
        meta.ctime(),
        meta.ctime_nsec(),
        meta.mtime(),
        meta.mtime_nsec(),
    )
}

pub(super) fn remove(dir: &File, name: &CString) -> io::Result<()> {
    // SAFETY: unlinkat removes the directory entry, not its target.
    io_result(unsafe { libc::unlinkat(dir.as_raw_fd(), name.as_ptr(), 0) })
}

pub(super) fn write(
    dir: &File,
    name: &CString,
    mode: u32,
    bytes: &[u8],
    check: impl FnOnce() -> io::Result<()>,
) -> io::Result<()> {
    let mut nonce = [0; 16];
    getrandom::fill(&mut nonce).map_err(|error| io::Error::other(error.to_string()))?;
    let temporary = CString::new(format!(".review-{:032x}", u128::from_ne_bytes(nonce)))?;
    let mut file = child(
        dir,
        &temporary,
        libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL | libc::O_CLOEXEC,
        0o600,
    )?;
    let result = (|| {
        file.write_all(bytes)?;
        file.set_permissions(Permissions::from_mode(mode))?;
        file.sync_all()?;
        check()?;
        // SAFETY: Both entries are in the pinned directory. renameat follows neither.
        io_result(unsafe {
            libc::renameat(
                dir.as_raw_fd(),
                temporary.as_ptr(),
                dir.as_raw_fd(),
                name.as_ptr(),
            )
        })
    })();
    if result.is_err() {
        drop(remove(dir, &temporary));
    }
    result
}

pub(super) fn subdir(parent: &File, name: &CString) -> io::Result<File> {
    child(parent, name, DIR, 0)
}

pub(super) fn check_deadline(deadline: Instant) -> io::Result<()> {
    if Instant::now() >= deadline {
        return Err(io::Error::new(
            io::ErrorKind::TimedOut,
            "Review snapshot took too long. Use a narrower project folder.",
        ));
    }
    Ok(())
}

pub(super) fn names(dir: &File, deadline: Instant) -> io::Result<Vec<CString>> {
    use std::{ffi::CStr, os::fd::IntoRawFd};

    struct Stream(*mut libc::DIR);
    impl Drop for Stream {
        fn drop(&mut self) {
            // SAFETY: This stream owns its descriptor, and no entries borrow it.
            unsafe { libc::closedir(self.0) };
        }
    }

    let fd = child(dir, &CString::new(".")?, DIR, 0)?.into_raw_fd();
    // SAFETY: fdopendir takes ownership only on success.
    let stream = unsafe { libc::fdopendir(fd) };
    if stream.is_null() {
        let error = io::Error::last_os_error();
        // SAFETY: fdopendir failed, so the descriptor is still owned here.
        drop(unsafe { File::from_raw_fd(fd) });
        return Err(error);
    }
    let stream = Stream(stream);
    let mut names = Vec::new();
    loop {
        check_deadline(deadline)?;
        // SAFETY: The returned entry is valid until the next call; copy its name now.
        let entry = unsafe { libc::readdir(stream.0) };
        if entry.is_null() {
            break;
        }
        // SAFETY: readdir returned a non-null entry and the stream is still live.
        let name_ptr = unsafe { (*entry).d_name.as_ptr() };
        // SAFETY: readdir returns a NUL-terminated name valid until the next call.
        let name = unsafe { CStr::from_ptr(name_ptr) };
        if !matches!(name.to_bytes(), b"." | b"..") {
            names.push(name.to_owned());
        }
    }
    Ok(names)
}
