//! Cache a verified package on Windows while a directory change watch stays quiet.
//!
//! Windows has no change time that each write sets, so there is no metadata
//! check. A watch on the package tree starts before the full digest. While
//! the watch reports nothing, an admission uses the digest again. Any event,
//! a lost event list or an error makes the next admission compute the digest.

use super::{Package, mark};
use std::{io, path::Path, sync::Mutex};

#[derive(Debug, Default)]
pub(crate) struct Cache(Mutex<Option<Verified>>);

#[derive(Debug)]
struct Verified {
    digest: String,
    manifest: String,
    watch: watch::Watch,
}

impl Cache {
    /// Review the package. Reuse the cached digest while its watch stays quiet.
    pub(super) fn review(&self, package: &Package, store: &Path) -> io::Result<String> {
        let cached = self
            .0
            .lock()
            .map_err(|_| io::Error::other("Runtime review failed."))?
            .as_ref()
            .filter(|verified| verified.manifest == package.manifest_sha256)
            .map(|verified| verified.digest.clone());
        if let Some(digest) = cached
            && self.verify(package, store, &digest).is_ok()
        {
            return Ok(digest);
        }
        // A change during the digest is an event of this watch.
        let watch = watch::Watch::arm(package.root());
        let digest = package.full_review(store)?;
        if let Some(watch) = watch.filter(|watch| watch.quiet(package.root())) {
            let mut cached = self
                .0
                .lock()
                .map_err(|_| io::Error::other("Runtime review failed."))?;
            *cached = Some(Verified {
                digest: digest.clone(),
                manifest: package.manifest_sha256.clone(),
                watch,
            });
        }
        Ok(digest)
    }

    pub(super) fn verify(&self, package: &Package, store: &Path, digest: &str) -> io::Result<()> {
        let mut cached = self
            .0
            .lock()
            .map_err(|_| io::Error::other("Runtime review failed."))?;
        if let Some(verified) = cached.as_ref()
            && verified.digest == digest
            && verified.manifest == package.manifest_sha256
            && verified.watch.quiet(package.root())
        {
            return mark(store, &package.marker(store, ".sha256")?, digest);
        }
        *cached = None;
        // A change during the digest is an event of this watch.
        let watch = watch::Watch::arm(package.root());
        package.verify(store, digest)?;
        if let Some(watch) = watch.filter(|watch| watch.quiet(package.root())) {
            *cached = Some(Verified {
                digest: digest.to_owned(),
                manifest: package.manifest_sha256.clone(),
                watch,
            });
        }
        Ok(())
    }
}

mod watch {
    use std::{
        ffi::OsStr,
        os::windows::ffi::OsStrExt,
        path::Path,
        ptr::{null, null_mut},
    };
    use windows_sys::Win32::{
        Foundation::{
            CloseHandle, ERROR_IO_INCOMPLETE, GetLastError, HANDLE, INVALID_HANDLE_VALUE,
        },
        Storage::FileSystem::{
            BY_HANDLE_FILE_INFORMATION, CreateFileW, FILE_FLAG_BACKUP_SEMANTICS,
            FILE_FLAG_OVERLAPPED, FILE_LIST_DIRECTORY, FILE_NOTIFY_CHANGE_ATTRIBUTES,
            FILE_NOTIFY_CHANGE_CREATION, FILE_NOTIFY_CHANGE_DIR_NAME, FILE_NOTIFY_CHANGE_FILE_NAME,
            FILE_NOTIFY_CHANGE_LAST_WRITE, FILE_NOTIFY_CHANGE_SECURITY, FILE_NOTIFY_CHANGE_SIZE,
            FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE, GetFileInformationByHandle,
            OPEN_EXISTING, ReadDirectoryChangesW,
        },
        System::{
            IO::{CancelIoEx, GetOverlappedResult, OVERLAPPED},
            Threading::CreateEventW,
        },
    };

    const EVENTS: u32 = FILE_NOTIFY_CHANGE_FILE_NAME
        | FILE_NOTIFY_CHANGE_DIR_NAME
        | FILE_NOTIFY_CHANGE_ATTRIBUTES
        | FILE_NOTIFY_CHANGE_SIZE
        | FILE_NOTIFY_CHANGE_LAST_WRITE
        | FILE_NOTIFY_CHANGE_CREATION
        | FILE_NOTIFY_CHANGE_SECURITY;
    /// The event list is not read. One completed request is a change.
    const BUFFER: usize = 1024;

    /// A pending `ReadDirectoryChangesW` request on the package root and its subtree.
    pub(super) struct Watch {
        directory: HANDLE,
        event: HANDLE,
        identity: (u32, u64),
        // The kernel writes these until the request completes or is cancelled.
        overlapped: Box<OVERLAPPED>,
        buffer: Box<[u32; BUFFER / 4]>,
    }

    impl std::fmt::Debug for Watch {
        fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            out.debug_struct("Watch").finish_non_exhaustive()
        }
    }

    #[expect(
        clippy::non_send_fields_in_send_ty,
        reason = "the raw handles and request state move with the watch and are not shared"
    )]
    // SAFETY: The handles and the boxed request state are used only through `&self`
    // under the cache lock, or in `Drop`.
    unsafe impl Send for Watch {}

    fn wide(path: &Path) -> Vec<u16> {
        OsStr::new(path).encode_wide().chain(Some(0)).collect()
    }

    fn open(path: &Path, flags: u32) -> Option<HANDLE> {
        let name = wide(path);
        // SAFETY: The name ends with a zero. The other pointers may be null.
        let handle = unsafe {
            CreateFileW(
                name.as_ptr(),
                FILE_LIST_DIRECTORY,
                FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                null(),
                OPEN_EXISTING,
                FILE_FLAG_BACKUP_SEMANTICS | flags,
                null_mut(),
            )
        };
        (handle != INVALID_HANDLE_VALUE).then_some(handle)
    }

    fn identity(handle: HANDLE) -> Option<(u32, u64)> {
        // SAFETY: An all-zero value is valid for this plain C structure.
        let mut info: BY_HANDLE_FILE_INFORMATION = unsafe { std::mem::zeroed() };
        // SAFETY: The handle is open and the pointer refers to writable memory.
        (unsafe { GetFileInformationByHandle(handle, &raw mut info) } != 0).then(|| {
            (
                info.dwVolumeSerialNumber,
                (u64::from(info.nFileIndexHigh) << 32) | u64::from(info.nFileIndexLow),
            )
        })
    }

    /// The directory that the path names now, as a volume and file index.
    fn current(path: &Path) -> Option<(u32, u64)> {
        let handle = open(path, 0)?;
        let found = identity(handle);
        // SAFETY: `open` returned this handle and nothing else closes it.
        unsafe { CloseHandle(handle) };
        found
    }

    impl Watch {
        pub(super) fn arm(root: &Path) -> Option<Self> {
            let directory = open(root, FILE_FLAG_OVERLAPPED)?;
            // SAFETY: A manual-reset event with no name and no security attributes.
            let event = unsafe { CreateEventW(null(), 1, 0, null()) };
            if event.is_null() {
                // SAFETY: `open` returned this handle.
                unsafe { CloseHandle(directory) };
                return None;
            }
            // SAFETY: An all-zero value is valid for this plain C structure.
            let mut overlapped: Box<OVERLAPPED> = Box::new(unsafe { std::mem::zeroed() });
            overlapped.hEvent = event;
            let mut watch = Self {
                directory,
                event,
                identity: (0, 0),
                overlapped,
                buffer: Box::new([0; BUFFER / 4]),
            };
            watch.identity = identity(directory)?;
            let length = u32::try_from(BUFFER).ok()?;
            // SAFETY: The buffer and the request state stay at fixed heap addresses
            // until `Drop` cancels the request and waits for it.
            let started = unsafe {
                ReadDirectoryChangesW(
                    watch.directory,
                    watch.buffer.as_mut_ptr().cast(),
                    length,
                    1,
                    EVENTS,
                    null_mut(),
                    &raw mut *watch.overlapped,
                    None,
                )
            };
            (started != 0).then_some(watch)
        }

        /// True if the request is still pending and the root path still names
        /// the watched directory. A rename of a parent directory sends no event.
        pub(super) fn quiet(&self, root: &Path) -> bool {
            let mut moved = 0;
            // SAFETY: The request state belongs to this watch. `bWait` is false.
            let done = unsafe {
                GetOverlappedResult(
                    self.directory,
                    &raw const *self.overlapped,
                    &raw mut moved,
                    0,
                )
            };
            if done != 0 {
                return false;
            }
            // SAFETY: GetLastError has no arguments.
            let error = unsafe { GetLastError() };
            error == ERROR_IO_INCOMPLETE && current(root) == Some(self.identity)
        }
    }

    impl Drop for Watch {
        fn drop(&mut self) {
            let mut moved = 0;
            // SAFETY: The handle and the request state belong to this watch.
            unsafe { CancelIoEx(self.directory, &raw const *self.overlapped) };
            // SAFETY: Wait until the kernel no longer uses the buffer of this request.
            unsafe {
                GetOverlappedResult(
                    self.directory,
                    &raw const *self.overlapped,
                    &raw mut moved,
                    1,
                )
            };
            // SAFETY: `arm` opened this handle and only `Drop` closes it.
            unsafe { CloseHandle(self.directory) };
            // SAFETY: `arm` created this event and only `Drop` closes it.
            unsafe { CloseHandle(self.event) };
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::native::{
        PackageDigestInput, Target, package::NAME, process::PrivateDir, review::portable_sha256,
    };
    use std::{
        fs::{self, FileTimes, OpenOptions},
        io,
        sync::atomic::{AtomicUsize, Ordering},
    };
    use vis_testkit::load_fixture;

    #[test]
    fn a_quiet_watch_reuses_the_digest_until_an_in_place_edit() {
        static HASHES: AtomicUsize = AtomicUsize::new(0);
        fn count(input: PackageDigestInput<'_>) -> io::Result<String> {
            HASHES.fetch_add(1, Ordering::Relaxed);
            portable_sha256(input)
        }
        let home = PrivateDir::make(&std::env::temp_dir()).unwrap();
        let store = home.path().canonicalize().unwrap().join("runtimes");
        let root = store.join("example/1.0.0");
        fs::create_dir_all(root.join("bin")).unwrap();
        let data = root.join("bin/example");
        fs::write(&data, b"original").unwrap();
        let descriptor = &load_fixture("runtime-package")["valid"]["An extension role with terminal grants"]
            ["value"];
        fs::write(root.join(NAME), serde_json::to_vec(descriptor).unwrap()).unwrap();
        let package = crate::native::Package::read_at(&root, Target::LinuxArm64)
            .unwrap()
            .with_sha256(count);
        let digest = package.review_and_pin(&store).unwrap();
        let admit = || package.verify_admission(&store, &digest);
        admit().unwrap();
        let after_first = HASHES.load(Ordering::Relaxed);
        for _ in 0..3 {
            admit().unwrap();
        }
        assert_eq!(
            HASHES.load(Ordering::Relaxed),
            after_first,
            "a quiet watch hashed again"
        );

        // Change the bytes in place and keep the old modification time.
        let mtime = fs::metadata(&data).unwrap().modified().unwrap();
        let mut file = OpenOptions::new().write(true).open(&data).unwrap();
        io::Write::write_all(&mut file, b"Original").unwrap();
        file.set_times(FileTimes::new().set_modified(mtime))
            .unwrap();
        drop(file);
        assert!(admit().is_err());
        fs::write(&data, b"original").unwrap();
        admit().unwrap();
    }
}
