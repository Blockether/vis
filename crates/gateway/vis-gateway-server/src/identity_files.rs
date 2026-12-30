//! One pre-provisioned private directory per custodian. The host chooses the
//! absolute physical path; never derive a person's root from the gateway home.
//! Framing is not authentication. Authenticate with `WrappingKey::unlock`.
#[cfg(feature = "identity-bootstrap")]
pub mod bootstrap;
#[cfg(all(test, feature = "identity-bootstrap"))]
mod ordinary;
pub mod protection;
#[cfg(all(
    feature = "identity-bootstrap",
    any(target_arch = "aarch64", target_arch = "x86_64")
))]
pub(crate) mod worker_state;
mod wrapping;
#[cfg(all(test, feature = "identity-bootstrap"))]
mod write_failures;
use StoreError::{Corrupt, Unreadable};
use std::{
    ffi::{CStr, CString},
    fs::File,
    io::{self, Read, Write},
    os::{
        fd::{AsRawFd, FromRawFd},
        unix::{ffi::OsStrExt, fs::MetadataExt},
    },
    path::{Component, Path},
};
use vis_gateway_core::ports::identity::{IdentityFiles, StoreError};
pub use wrapping::{Prepared, Unlocked, WrappingKey};

const MAX: usize = 1024 * 1024;
const FILE: &CStr = c"identity.sealed";
const READ: i32 = libc::O_RDONLY | libc::O_NONBLOCK;

#[derive(Clone, Copy, Debug)]
pub enum Custodian {
    Gateway,
    Human,
}

impl Custodian {
    fn tag(self) -> &'static [u8; 4] {
        match self {
            Self::Gateway => b"gate",
            Self::Human => b"user",
        }
    }
}

/// Untrusted input. Only freshly wrapped data can be published.
/// ```compile_fail,E0308
/// use vis_gateway_core::ports::identity::IdentityFiles;
/// use vis_gateway_server::identity_files::{LocalFiles, Sealed};
/// fn copy(store: &LocalFiles, record: &Sealed) { let _ = store.create(record); }
/// ```
pub struct Sealed(Vec<u8>);
impl Sealed {
    pub fn ciphertext(&self) -> &[u8] {
        &self.0
    }
}
impl std::fmt::Debug for Sealed {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Sealed(..)")
    }
}

/// An open private folder. Its holder may lock it.
///
/// A lock ends when the last copy of the open folder closes, and a child process has a copy
/// between fork and exec. So release the lock here: the next holder must not wait for a child.
#[derive(Debug)]
pub struct Folder(pub(crate) File);

impl std::ops::Deref for Folder {
    type Target = File;

    fn deref(&self) -> &File {
        &self.0
    }
}

impl Drop for Folder {
    fn drop(&mut self) {
        // Closing the folder is the fallback.
        self.0.unlock().ok();
    }
}

pub struct LocalFiles {
    dir: Folder,
    owner: Custodian,
}
impl std::fmt::Debug for LocalFiles {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("LocalFiles(..)")
    }
}

fn open_at(dir: i32, name: &CStr, flags: i32) -> io::Result<File> {
    // SAFETY: NUL-terminated name and promoted creation mode. A successful
    // open returns a fresh descriptor owned by the returned File.
    let fd = unsafe {
        libc::openat(
            dir,
            name.as_ptr(),
            flags | libc::O_CLOEXEC | libc::O_NOFOLLOW,
            0o600 as libc::c_int,
        )
    };
    if fd < 0 {
        return Err(io::Error::last_os_error());
    }
    // SAFETY: checked the fresh descriptor above.
    Ok(unsafe { File::from_raw_fd(fd) })
}

#[cfg(target_os = "macos")]
fn safe_acl(file: &File, ancestor: bool) -> bool {
    use libc::c_void;
    unsafe extern "C" {
        fn acl_get_fd_np(fd: libc::c_int, kind: libc::c_int) -> *mut c_void;
        fn acl_get_entry(acl: *mut c_void, index: i32, entry: *mut *mut c_void) -> i32;
        fn acl_get_tag_type(entry: *mut c_void, tag: *mut i32) -> i32;
        fn acl_free(obj: *mut c_void) -> libc::c_int;
    }
    // SAFETY: borrowed descriptor, ACL_TYPE_EXTENDED from sys/acl.h. Reject
    // any extended ACL, which can grant access beyond the POSIX mode bits.
    let acl = unsafe { acl_get_fd_np(file.as_raw_fd(), 0x100) };
    if acl.is_null() {
        return io::Error::last_os_error().raw_os_error() == Some(libc::ENOENT);
    }
    // A home directory normally has a deny-delete entry. Accept only
    // deny entries on ancestors, never an ACL on the private slot itself.
    let mut entry = std::ptr::null_mut();
    let mut index = 0; // ACL_FIRST_ENTRY
    let safe = loop {
        // SAFETY: the ACL remains live throughout iteration. Darwin signals
        // end of entries with EINVAL for ACL_NEXT_ENTRY.
        if unsafe { acl_get_entry(acl, index, &mut entry) } != 0 {
            break index == -1 && io::Error::last_os_error().raw_os_error() == Some(libc::EINVAL);
        }
        let mut tag = 0;
        // SAFETY: entry belongs to the live ACL. ACL_EXTENDED_DENY = 2.
        if !ancestor || unsafe { acl_get_tag_type(entry, &mut tag) } != 0 || tag != 2 {
            break false;
        }
        index = -1;
    };
    // SAFETY: free the non-null ACL returned by acl_get_fd_np exactly once.
    unsafe { acl_free(acl) };
    safe
}

pub(crate) fn private(file: &File, directory: bool) -> Result<(), StoreError> {
    let m = file.metadata().map_err(|_| Unreadable)?;
    let mode = if directory { 0o700 } else { 0o600 };
    // SAFETY: geteuid has no preconditions.
    if m.uid() != unsafe { libc::geteuid() }
        || m.mode() & 0o7777 != mode
        || if directory {
            !m.is_dir()
        } else {
            !m.is_file() || m.nlink() != 1
        }
    {
        return Err(Unreadable);
    }
    #[cfg(target_os = "macos")]
    if !safe_acl(file, false) {
        return Err(Unreadable);
    }
    Ok(())
}

impl LocalFiles {
    pub fn open(root: &Path, owner: Custodian) -> Result<Self, StoreError> {
        #[cfg(all(test, feature = "identity-bootstrap"))]
        ordinary::FILES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let mut parts = root.components();
        if parts.next() != Some(Component::RootDir) || parts.as_path().as_os_str().is_empty() {
            return Err(Unreadable);
        }
        let flags = READ | libc::O_DIRECTORY;
        let mut dir = open_at(libc::AT_FDCWD, c"/", flags).map_err(|_| Unreadable)?;
        let mut parts = parts.peekable();
        while let Some(part) = parts.next() {
            #[cfg(target_os = "macos")]
            if !safe_acl(&dir, true) {
                return Err(Unreadable);
            }
            let m = dir.metadata().map_err(|_| Unreadable)?;
            // SAFETY: geteuid has no preconditions. Permit root-owned sticky temp roots.
            if (m.uid() != 0 && m.uid() != unsafe { libc::geteuid() })
                || (m.mode() & 0o022 != 0 && !(m.uid() == 0 && m.mode() & 0o1000 != 0))
            {
                return Err(Unreadable);
            }
            #[cfg(target_os = "linux")]
            let search = libc::O_PATH | libc::O_DIRECTORY;
            #[cfg(target_os = "macos")]
            let search = libc::O_SEARCH;
            let flags = if parts.peek().is_some() {
                search
            } else {
                flags
            };
            let Component::Normal(name) = part else {
                return Err(Unreadable);
            };
            let name = CString::new(name.as_bytes()).map_err(|_| Unreadable)?;
            dir = open_at(dir.as_raw_fd(), &name, flags).map_err(|_| Unreadable)?;
        }
        private(&dir, true)?;
        Ok(Self {
            dir: Folder(dir),
            owner,
        })
    }

    /// Without it a new name can vanish after a power loss.
    fn sync_dir(&self) -> Result<(), StoreError> {
        #[cfg(all(test, feature = "identity-bootstrap"))]
        write_failures::check(write_failures::Point::Sync)?;
        self.dir.sync_all().map_err(|_| Unreadable)
    }

    fn publish(&self, temp: &CStr, destination: &CStr) -> Result<(), StoreError> {
        let fd = self.dir.as_raw_fd();
        // SAFETY: both names are live C strings relative to the pinned directory.
        let result = unsafe {
            #[cfg(target_os = "macos")]
            {
                libc::renameatx_np(
                    fd,
                    temp.as_ptr(),
                    fd,
                    destination.as_ptr(),
                    libc::RENAME_EXCL,
                )
            }
            #[cfg(target_os = "linux")]
            {
                libc::renameat2(
                    fd,
                    temp.as_ptr(),
                    fd,
                    destination.as_ptr(),
                    libc::RENAME_NOREPLACE,
                )
            }
        };
        if result == 0 {
            return self.sync_dir();
        }
        if io::Error::last_os_error().kind() == io::ErrorKind::AlreadyExists {
            return Err(StoreError::Conflict);
        }
        Err(Unreadable)
    }
}

impl LocalFiles {
    fn load_named(&self, name: &CStr) -> Result<Option<Sealed>, StoreError> {
        private(&self.dir, true)?;
        let file = match open_at(self.dir.as_raw_fd(), name, READ) {
            Ok(file) => file,
            Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(None),
            Err(_) => return Err(Unreadable),
        };
        private(&file, false)?;
        let mut bytes = Vec::new();
        file.take((MAX + 9) as u64)
            .read_to_end(&mut bytes)
            .map_err(|_| Unreadable)?;
        let body = bytes.strip_prefix(self.owner.tag()).ok_or(Corrupt)?;
        let (size, data) = body.split_at_checked(4).ok_or(Corrupt)?;
        if size
            != u32::try_from(data.len())
                .map_err(|_| Corrupt)?
                .to_be_bytes()
        {
            return Err(Corrupt);
        }
        Sealed::from_ciphertext(data.to_vec()).map(Some)
    }
}

impl IdentityFiles for LocalFiles {
    type Envelope = Sealed;
    type Prepared = Prepared;
    fn load(&self) -> Result<Option<Sealed>, StoreError> {
        self.load_named(FILE)
    }
    fn create(&self, envelope: &Prepared) -> Result<(), StoreError> {
        self.install_named(FILE, envelope)
    }
}

impl LocalFiles {
    fn install_named(&self, name: &CStr, envelope: &Prepared) -> Result<(), StoreError> {
        let data = envelope.for_owner(self.owner)?.ciphertext();
        let size = u32::try_from(data.len()).map_err(|_| Corrupt)?;
        self.install(name, &[self.owner.tag(), &size.to_be_bytes(), data])
    }
}

impl LocalFiles {
    fn install(&self, name: &CStr, parts: &[&[u8]]) -> Result<(), StoreError> {
        private(&self.dir, true)?;
        let fd = self.dir.as_raw_fd();
        let mut random = [0; 16];
        getrandom::fill(&mut random).map_err(|_| StoreError::EntropyUnavailable)?;
        let id = u128::from_ne_bytes(random);
        let temp = CString::new(format!(".identity-{id:032x}")).map_err(|_| Unreadable)?;
        let mut file = open_at(fd, &temp, libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL)
            .map_err(|_| Unreadable)?;
        let result = (|| {
            private(&file, false)?;
            #[cfg(all(test, feature = "identity-bootstrap"))]
            {
                if name == c"installation.pins" {
                    write_failures::publication();
                }
                write_failures::check(write_failures::Point::Write)?;
            }
            for part in parts {
                file.write_all(part).map_err(|_| Unreadable)?;
            }
            file.sync_all().map_err(|_| Unreadable)?;
            self.publish(&temp, name)
        })();
        if result.is_err() {
            // SAFETY: only remove our exclusive temporary name in the pinned directory.
            unsafe { libc::unlinkat(fd, temp.as_ptr(), 0) };
        }
        result
    }
}

/// Between fork and exec a child process holds a copy of each open file. On a busy gateway
/// another thread starts programs at any time.
#[test]
fn a_closed_folder_is_free_while_a_child_process_starts() {
    let (_, root) = crate::host::runtime::scratch::create("vis-folder-").unwrap();
    let root = root.canonicalize().unwrap();
    let open = || LocalFiles::open(&root, Custodian::Gateway).unwrap();
    let files = open();
    files.dir.try_lock().unwrap();
    let copy = files.dir.try_clone().unwrap();
    assert!(open().dir.try_lock().is_err());
    drop(files);
    let again = open().dir.try_lock();
    drop(copy);
    std::fs::remove_dir_all(root).unwrap();
    again.unwrap();
}
