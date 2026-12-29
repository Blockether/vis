use super::{Invalid, MAX_BYTES};
use crate::identity_files::private;
use std::{
    ffi::{CStr, CString},
    fs::File,
    io::{self, Read},
    os::{
        fd::{AsRawFd, FromRawFd},
        unix::{ffi::OsStrExt, fs::MetadataExt},
    },
    path::{Component, Path},
};

pub(super) const NAME: &CStr = c"space-agents.json";

pub(super) fn read(path: &Path) -> Result<Option<Vec<u8>>, Invalid> {
    let root = root(path)?;
    let file = match open_at(root.as_raw_fd(), NAME, libc::O_RDONLY | libc::O_NOCTTY) {
        Ok(file) => file,
        Err(err) if err.kind() == io::ErrorKind::NotFound => return Ok(None),
        Err(_) => return Err(Invalid),
    };
    private(&file, false).map_err(|_| Invalid)?;
    let mut bytes = Vec::new();
    file.take((MAX_BYTES + 1) as u64)
        .read_to_end(&mut bytes)
        .map_err(|_| Invalid)?;
    if bytes.len() > MAX_BYTES {
        return Err(Invalid);
    }
    Ok(Some(bytes))
}

fn root(path: &Path) -> Result<File, Invalid> {
    let mut parts = path.components();
    if parts.next() != Some(Component::RootDir) || parts.as_path().as_os_str().is_empty() {
        return Err(Invalid);
    }
    let dir = libc::O_RDONLY | libc::O_DIRECTORY;
    let mut parent = open_at(libc::AT_FDCWD, c"/", dir).map_err(|_| Invalid)?;
    // SAFETY: geteuid has no preconditions.
    let uid = unsafe { libc::geteuid() };
    let mut parts = parts.peekable();
    while let Some(part) = parts.next() {
        let meta = parent.metadata().map_err(|_| Invalid)?;
        let owner = meta.uid();
        // A system sticky directory may host private roots but cannot replace
        // their owner-only entries on behalf of another unprivileged user.
        if (owner != 0 && owner != uid)
            || (meta.mode() & 0o022 != 0 && !(owner == 0 && meta.mode() & 0o1000 != 0))
        {
            return Err(Invalid);
        }
        #[cfg(target_os = "macos")]
        if !deny_only_acl(&parent) {
            return Err(Invalid);
        }
        let Component::Normal(name) = part else {
            return Err(Invalid);
        };
        let name = CString::new(name.as_bytes()).map_err(|_| Invalid)?;
        #[cfg(target_os = "linux")]
        let search = libc::O_PATH | libc::O_DIRECTORY;
        #[cfg(target_os = "macos")]
        let search = libc::O_SEARCH | libc::O_DIRECTORY;
        let flags = if parts.peek().is_some() { search } else { dir };
        parent = open_at(parent.as_raw_fd(), &name, flags).map_err(|_| Invalid)?;
    }
    private(&parent, true).map_err(|_| Invalid)?;
    Ok(parent)
}

fn open_at(dir: i32, name: &CStr, flags: i32) -> io::Result<File> {
    // SAFETY: the name is NUL-terminated, and these flags never create a file.
    let fd = unsafe {
        libc::openat(
            dir,
            name.as_ptr(),
            flags | libc::O_NOFOLLOW | libc::O_CLOEXEC | libc::O_NONBLOCK,
        )
    };
    if fd < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: successful openat returns a fresh descriptor.
    Ok(unsafe { File::from_raw_fd(fd) })
}

#[cfg(target_os = "macos")]
fn deny_only_acl(file: &File) -> bool {
    use libc::c_void;
    unsafe extern "C" {
        fn acl_get_fd_np(fd: libc::c_int, kind: libc::c_int) -> *mut c_void;
        fn acl_get_entry(acl: *mut c_void, index: i32, entry: *mut *mut c_void) -> i32;
        fn acl_get_tag_type(entry: *mut c_void, tag: *mut i32) -> i32;
        fn acl_free(obj: *mut c_void) -> libc::c_int;
    }
    const EXTENDED: i32 = 0x100;
    const DENY: i32 = 2;
    const FIRST: i32 = 0;
    const NEXT: i32 = -1;
    // SAFETY: the descriptor stays open; EXTENDED selects the macOS ACL.
    let acl = unsafe { acl_get_fd_np(file.as_raw_fd(), EXTENDED) };
    if acl.is_null() {
        return io::Error::last_os_error().raw_os_error() == Some(libc::ENOENT);
    }
    let mut index = FIRST;
    let safe = loop {
        let mut entry = std::ptr::null_mut();
        // SAFETY: the ACL is live and entry points to writable storage.
        if unsafe { acl_get_entry(acl, index, &mut entry) } != 0 {
            break index == NEXT && io::Error::last_os_error().raw_os_error() == Some(libc::EINVAL);
        }
        let mut tag = 0;
        // SAFETY: entry belongs to the live ACL and tag points to writable storage.
        if unsafe { acl_get_tag_type(entry, &mut tag) } != 0 || tag != DENY {
            break false;
        }
        index = NEXT;
    };
    // SAFETY: release the non-null ACL exactly once.
    unsafe { acl_free(acl) };
    safe
}
