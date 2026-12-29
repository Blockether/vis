//! Host-only path eligibility. Never hand a file descriptor to a request.
//! Attach checks a candidate root, not its subtree. Only for consumers that
//! enforce the same no-follow and mount boundaries on every child lookup.
//! In particular a nested Linux bind mount is outside the eligible tree.
use super::{Approved, Client, Grant, Invalid, Membership, Operator, Pending, Picker, Target};
use crate::client_proof::credentials::{Credential, Login};
use std::{
    fs::File,
    os::unix::fs::MetadataExt,
    path::{Path, PathBuf},
};
use vis_gateway_core::{DirectoryId, HostScope, PathAction};

#[path = "picker_host.rs"]
pub(crate) mod host;

fn id(file: &File) -> Result<DirectoryId, Invalid> {
    let meta = file.metadata().map_err(|_| Invalid)?;
    if !meta.is_dir() || meta.nlink() == 0 {
        return Err(Invalid);
    }
    Ok(DirectoryId {
        filesystem: meta.dev(),
        object: meta.ino().into(),
    })
}

// Resolve a single component from its pinned parent. Reopening cumulative
// prefixes could mix different ancestry chains across a concurrent rename.
fn open(root: &File, relative: &str) -> Result<File, Invalid> {
    use std::{
        ffi::CString,
        os::fd::{AsRawFd, FromRawFd},
    };
    let name = CString::new(relative).map_err(|_| Invalid)?;
    let flags = libc::O_RDONLY | libc::O_DIRECTORY | libc::O_CLOEXEC | libc::O_NONBLOCK;
    #[cfg(target_os = "macos")]
    // SAFETY: root is borrowed, name terminated, and flags exclude creation.
    let fd = unsafe {
        libc::openat(
            root.as_raw_fd(),
            name.as_ptr(),
            flags | libc::O_NOFOLLOW_ANY,
        )
    };
    #[cfg(target_os = "linux")]
    // SAFETY: zero is valid for open_how. All pointers live through the call.
    let fd = unsafe {
        let mut how: libc::open_how = std::mem::zeroed();
        how.flags = flags as u64;
        how.resolve = libc::RESOLVE_BENEATH | libc::RESOLVE_NO_XDEV | libc::RESOLVE_NO_SYMLINKS;
        libc::syscall(
            libc::SYS_openat2,
            root.as_raw_fd(),
            name.as_ptr(),
            &how,
            size_of::<libc::open_how>(),
        ) as i32
    };
    if fd < 0 {
        return Err(Invalid);
    }
    // SAFETY: successful open returns a new owned descriptor.
    Ok(unsafe { File::from_raw_fd(fd) })
}

pub(crate) struct Directory {
    path: PathBuf,
    chain: Vec<DirectoryId>,
    changes: Vec<(i64, i64)>,
    file: File,
}

impl Directory {
    pub(crate) fn pin(path: &Path) -> Result<Self, Invalid> {
        let root = File::open("/").map_err(|_| Invalid)?;
        let chain = vec![id(&root)?];
        let text = path
            .to_str()
            .ok_or(Invalid)?
            .strip_prefix('/')
            .ok_or(Invalid)?;
        Self::walk(&root, Path::new("/"), chain, text, &[])
    }

    fn walk(
        root: &File,
        base: &Path,
        chain: Vec<DirectoryId>,
        text: &str,
        protected: &[Self],
    ) -> Result<Self, Invalid> {
        Self::walk_with(root, base, chain, text, protected, open)
    }

    fn walk_with(
        root: &File,
        base: &Path,
        mut chain: Vec<DirectoryId>,
        text: &str,
        protected: &[Self],
        mut resolve: impl FnMut(&File, &str) -> Result<File, Invalid>,
    ) -> Result<Self, Invalid> {
        if text.len() > 4096 || text.chars().any(char::is_control) {
            return Err(Invalid);
        }
        let mut file = root.try_clone().map_err(|_| Invalid)?;
        let mut changes = Vec::new();
        if !text.is_empty() {
            for part in text.split('/') {
                if chain.len() >= 64
                    || matches!(part, "" | "." | "..")
                    || part.contains(['\\', ':'])
                    || part.eq_ignore_ascii_case(".vol")
                {
                    return Err(Invalid);
                }
                file = resolve(&file, part)?;
                let next = id(&file)?;
                if next.filesystem != chain[0].filesystem
                    || chain.contains(&next)
                    || protected.iter().any(|p| p.chain.last() == Some(&next))
                {
                    return Err(Invalid);
                }
                let metadata = file.metadata().map_err(|_| Invalid)?;
                changes.push((metadata.ctime(), metadata.ctime_nsec()));
                chain.push(next);
            }
        }
        Ok(Self {
            path: if text.is_empty() {
                base.to_owned()
            } else {
                base.join(text)
            },
            chain,
            changes,
            file,
        })
    }

    fn duplicate(&self) -> Result<Self, Invalid> {
        Ok(Self {
            path: self.path.clone(),
            chain: self.chain.clone(),
            changes: self.changes.clone(),
            file: self.file.try_clone().map_err(|_| Invalid)?,
        })
    }

    pub(crate) fn matches(&self, file: &File) -> Result<(), Invalid> {
        (id(file)? == id(&self.file)?).then_some(()).ok_or(Invalid)
    }

    pub(crate) fn verify(&self) -> Result<(), Invalid> {
        self.observation().map(drop)
    }

    pub(crate) fn prepare_personal(base: &Path, roots: &[String]) -> Result<(), Invalid> {
        use std::os::fd::AsRawFd;
        let private = |dir: &Self| {
            let meta = dir.file.metadata().map_err(|_| Invalid)?;
            // SAFETY: geteuid has no preconditions.
            (meta.mode() & 0o777 == 0o700 && meta.uid() == unsafe { libc::geteuid() })
                .then_some(())
                .ok_or(Invalid)
        };
        let parent = Self::pin(base)?;
        private(&parent)?;
        let mut existing = Vec::new();
        let mut missing = Vec::new();
        for path in roots {
            let path = match Path::new(path).canonicalize() {
                Ok(path) => path,
                Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                    missing.push(Path::new(path));
                    continue;
                }
                Err(_) => return Err(Invalid),
            };
            let other = Self::pin(&path)?;
            if parent.chain.starts_with(&other.chain) {
                return Err(Invalid);
            }
            existing.push(other);
        }
        parent.verify()?;
        // SAFETY: the parent stays pinned and the name is a single component.
        if unsafe { libc::mkdirat(parent.file.as_raw_fd(), c"Personal".as_ptr(), 0o700) } != 0
            && std::io::Error::last_os_error().kind() != std::io::ErrorKind::AlreadyExists
        {
            return Err(Invalid);
        }
        let child = Self::pin(&base.join("Personal"))?;
        private(&child)?;
        // Creating Personal may have made an old alias resolve.
        for path in missing {
            if path.starts_with(&child.path) || path.try_exists().map_err(|_| Invalid)? {
                return Err(Invalid);
            }
        }
        for other in existing {
            other.verify()?;
            if other.chain.starts_with(&child.chain) || child.chain.starts_with(&other.chain) {
                return Err(Invalid);
            }
        }
        parent.verify()?;
        child.verify()
    }

    fn observation(&self) -> Result<Vec<(i64, i64)>, Invalid> {
        let fresh = Self::pin(&self.path)?;
        if fresh.chain != self.chain || Some(&id(&self.file)?) != self.chain.last() {
            return Err(Invalid);
        }
        Ok(fresh.changes)
    }
}

#[test]
fn a_replaced_parent_cannot_supply_a_child_to_the_original_chain() {
    let (_, base) = crate::host::runtime::scratch::create("vis-walk-").unwrap();
    let base = base.canonicalize().unwrap();
    std::fs::create_dir(base.join("public")).unwrap();
    std::fs::create_dir_all(base.join("private/secret")).unwrap();
    let root = Directory::pin(&base).unwrap();
    let private = Directory::pin(&base.join("private")).unwrap();
    let result = Directory::walk_with(
        &root.file,
        &base,
        root.chain,
        "public/secret",
        &[private],
        |parent, name| {
            let child = open(parent, name)?;
            if name == "public" {
                std::fs::rename(base.join("public"), base.join("old")).unwrap();
                std::fs::rename(base.join("private"), base.join("public")).unwrap();
            }
            Ok(child)
        },
    );
    std::fs::remove_dir_all(base).unwrap();
    assert!(result.is_err());
}

// Keep every observed ancestor alive through both passes. Watch the objects,
// not user-controlled path spellings. ctime alone can miss rapid renames.
struct RenameWatch {
    queue: File,
    ancestors: Vec<File>,
}

impl RenameWatch {
    fn new() -> Result<Self, Invalid> {
        use std::os::fd::FromRawFd;
        #[cfg(target_os = "linux")]
        // SAFETY: no pointer arguments; the result is checked below.
        let fd = unsafe { libc::inotify_init1(libc::IN_NONBLOCK | libc::IN_CLOEXEC) };
        #[cfg(target_os = "macos")]
        // SAFETY: no arguments. A kqueue is not inherited across exec.
        let fd = unsafe { libc::kqueue() };
        if fd < 0 {
            return Err(Invalid);
        }
        // SAFETY: the successful call returned a fresh descriptor.
        let queue = unsafe { File::from_raw_fd(fd) };
        Ok(Self {
            queue,
            ancestors: Vec::new(),
        })
    }

    fn include(&mut self, directory: &Directory) -> Result<(), Invalid> {
        let root = File::open("/").map_err(|_| Invalid)?;
        let text = directory
            .path
            .to_str()
            .and_then(|p| p.strip_prefix('/'))
            .ok_or(Invalid)?;
        let fresh = Directory::walk_with(
            &root,
            Path::new("/"),
            vec![id(&root)?],
            text,
            &[],
            |parent, part| {
                let file = open(parent, part)?;
                let watched = file.try_clone().map_err(|_| Invalid)?;
                self.subscribe(&watched)?;
                self.ancestors.push(watched);
                Ok(file)
            },
        )?;
        if fresh.chain != directory.chain {
            return Err(Invalid);
        }
        Ok(())
    }

    #[cfg(target_os = "linux")]
    fn subscribe(&self, file: &File) -> Result<(), Invalid> {
        use std::os::fd::AsRawFd;
        let path = std::ffi::CString::new(format!("/proc/self/fd/{}", file.as_raw_fd()))
            .map_err(|_| Invalid)?;
        let mask = libc::IN_MOVE_SELF | libc::IN_DELETE_SELF | libc::IN_ONLYDIR;
        // SAFETY: both descriptors and the terminated path live through the call.
        let result =
            unsafe { libc::inotify_add_watch(self.queue.as_raw_fd(), path.as_ptr(), mask) };
        if result < 0 {
            return Err(Invalid);
        }
        Ok(())
    }

    #[cfg(target_os = "macos")]
    fn subscribe(&self, file: &File) -> Result<(), Invalid> {
        use std::os::fd::AsRawFd;
        let event = libc::kevent {
            ident: file.as_raw_fd() as _,
            filter: libc::EVFILT_VNODE,
            flags: libc::EV_ADD,
            fflags: libc::NOTE_RENAME | libc::NOTE_DELETE | libc::NOTE_REVOKE,
            data: 0,
            udata: std::ptr::null_mut(),
        };
        // SAFETY: one live change record, no output buffer or timeout.
        let result = unsafe {
            libc::kevent(
                self.queue.as_raw_fd(),
                &event,
                1,
                std::ptr::null_mut(),
                0,
                std::ptr::null(),
            )
        };
        if result != 0 {
            return Err(Invalid);
        }
        Ok(())
    }

    fn quiet(&self) -> Result<(), Invalid> {
        use std::os::fd::AsRawFd;
        let mut poll = libc::pollfd {
            fd: self.queue.as_raw_fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: one writable record. Any event, overflow or error denies.
        if unsafe { libc::poll(&mut poll, 1, 0) } != 0 {
            return Err(Invalid);
        }
        Ok(())
    }
}

/// How often to look for an interval without a write into an ancestor.
const LOOKS: usize = 5;

fn verify_set<'a>(
    directories: impl Iterator<Item = &'a Directory> + Clone,
    between: impl FnOnce(),
) -> Result<(), Invalid> {
    let observe = || {
        directories
            .clone()
            .map(Directory::observation)
            .collect::<Result<Vec<_>, _>>()
    };
    let mut between = Some(between);
    for _ in 0..LOOKS {
        // Bracket one common interval for the entire set, including ancestors.
        // Never combine a target from one pass with protected roots from another.
        let mut watch = RenameWatch::new()?;
        for directory in directories.clone() {
            watch.include(directory)?;
        }
        let before = observe()?;
        if let Some(between) = between.take() {
            between();
        }
        let after = observe()?;
        // A rename or another object denies at once.
        watch.quiet()?;
        if before == after {
            return Ok(());
        }
        // Another program wrote into an ancestor, such as a home or a temporary
        // folder. That changes its ctime too, so look at a new interval.
    }
    Err(Invalid)
}

#[cfg(target_os = "linux")]
#[test]
fn a_nested_mount_is_outside_the_selected_tree() {
    // The host needs procfs for descriptor watches. Crossing into it from
    // the approved root must fail just like any other mount transition.
    let root = Directory::pin(Path::new("/")).unwrap();
    assert!(File::open("/proc/self").is_ok());
    assert!(open(&root.file, "proc").is_err());
    assert!(Directory::pin(Path::new("/proc")).is_err());
}

#[test]
fn a_rename_and_restore_is_not_quiet() {
    let (_, base) = crate::host::runtime::scratch::create("vis-watch-").unwrap();
    let base = base.canonicalize().unwrap();
    let parent = base.join("parent");
    let moved = base.join("moved");
    let child = parent.join("child");
    std::fs::create_dir_all(&child).unwrap();
    let mut watch = RenameWatch::new().unwrap();
    watch.include(&Directory::pin(&child).unwrap()).unwrap();
    watch.quiet().unwrap();
    std::fs::rename(&parent, &moved).unwrap();
    std::fs::rename(&moved, &parent).unwrap();
    let result = watch.quiet();
    std::fs::remove_dir_all(base).unwrap();
    assert!(result.is_err());
}

/// Another program can write beside the target at any time, for example in a home folder.
#[test]
fn a_write_beside_the_target_is_no_rename() {
    let (_, base) = crate::host::runtime::scratch::create("vis-beside-").unwrap();
    let base = base.canonicalize().unwrap();
    let work = base.join("work");
    let moved = base.join("moved");
    std::fs::create_dir(&work).unwrap();
    let target = Directory::pin(&work).unwrap();
    let written = verify_set([&target].into_iter(), || {
        std::fs::write(base.join("history"), "x").unwrap();
    });
    let restored = verify_set([&target].into_iter(), || {
        std::fs::rename(&work, &moved).unwrap();
        std::fs::rename(&moved, &work).unwrap();
    });
    std::fs::remove_dir_all(base).unwrap();
    assert!(written.is_ok());
    assert!(restored.is_err());
}

#[test]
fn target_and_protection_must_be_current_together() {
    let (_, base) = crate::host::runtime::scratch::create("vis-race-").unwrap();
    let base = base.canonicalize().unwrap();
    let work = base.join("work");
    let private = base.join("private");
    let moved = base.join("moved");
    std::fs::create_dir(&work).unwrap();
    std::fs::create_dir(&private).unwrap();
    let target = Directory::pin(&work).unwrap();
    let protected = Directory::pin(&private).unwrap();
    std::fs::rename(&private, work.join("secret")).unwrap();
    let result = verify_set([&target, &protected].into_iter(), || {
        std::fs::rename(&work, &moved).unwrap();
        std::fs::rename(moved.join("secret"), &private).unwrap();
    });
    std::fs::remove_dir_all(base).unwrap();
    assert!(result.is_err());
}

impl<R: Approved, M: Membership> Operator<R, M> {
    /// Trusted startup supplies additional workspace and private roots. No replacement
    /// during the operator lifetime. Missing or stale policy denies all paths.
    pub(crate) fn protect(&mut self, roots: &[PathBuf]) -> Result<(), Invalid> {
        if self.protected.is_some() || roots.is_empty() || roots.len() > 64 {
            return Err(Invalid);
        }
        let mut protected = roots
            .iter()
            .map(|p| Directory::pin(p))
            .collect::<Result<Vec<_>, _>>()?;
        for required in self.membership.installation() {
            let pinned = Directory::pin(&required.path)?;
            if pinned.chain != required.chain {
                return Err(Invalid);
            }
            protected.push(pinned);
        }
        #[cfg(target_os = "macos")]
        let protected = {
            // APFS firmlinks expose user data both directly and under Data,
            // with identical device IDs but different ancestors. Only admit
            // policy roots in the direct tree and seal the alternate tree.
            let data = Directory::pin(Path::new("/System/Volumes/Data"))?;
            if protected
                .iter()
                .any(|p| p.chain.starts_with(&data.chain) || data.chain.starts_with(&p.chain))
            {
                return Err(Invalid);
            }
            protected.push(data);
            protected
        };
        self.protected = Some(protected);
        Ok(())
    }
}

pub(crate) struct Selection {
    pending: Pending,
    directory: Directory,
    action: PathAction,
}

impl<R: Approved, M: Membership> Picker<'_, R, M> {
    pub(crate) fn directory(
        &self,
        request: Client<'_, R>,
        relative: &str,
        action: PathAction,
    ) -> Result<Selection, Invalid> {
        self.select_directory(&request, relative, action)
    }

    pub(super) fn select_directory(
        &self,
        request: &Client<'_, R>,
        relative: &str,
        action: PathAction,
    ) -> Result<Selection, Invalid> {
        let pending = self.check(request, |grant, generation| {
            Ok(Pending {
                revision: grant.revision.clone(),
                generation,
            })
        })?;
        let scope = &self
            .0
            .grants
            .iter()
            .find(|g| g.target == request.target)
            .ok_or(Invalid)?
            .scope;
        let protected = self.0.protected.as_deref().ok_or(Invalid)?;
        for p in protected {
            p.verify()?;
        }
        let base;
        let root = match scope {
            Some(dir) => dir,
            None => {
                base = Directory::pin(Path::new("/"))?;
                &base
            }
        };
        if protected
            .iter()
            .any(|p| p.chain.last().is_none_or(|last| root.chain.contains(last)))
        {
            return Err(Invalid);
        }
        root.verify()?;
        let directory = Directory::walk(
            &root.file,
            &root.path,
            root.chain.clone(),
            relative,
            protected,
        )?;
        let selection = Selection {
            pending,
            directory,
            action,
        };
        self.validate_directory(request, &selection)?;
        Ok(selection)
    }

    /// Check only the directory decision. Not a project grant or a reusable
    /// permit. Browse entries need their own checks before disclosure.
    pub(crate) fn finish_directory(
        &self,
        request: Client<'_, R>,
        selection: Selection,
        action: PathAction,
    ) -> Result<(), Invalid> {
        if action != selection.action {
            return Err(Invalid);
        }
        self.check(&request, |grant, generation| {
            if generation != selection.pending.generation
                || !std::sync::Arc::ptr_eq(&selection.pending.revision, &grant.revision)
            {
                return Err(Invalid);
            }
            Ok(())
        })?;
        self.validate_directory(&request, &selection)
    }

    fn validate_directory(
        &self,
        request: &Client<'_, R>,
        selection: &Selection,
    ) -> Result<(), Invalid> {
        let protected = self.0.protected.as_deref().ok_or(Invalid)?;
        let chains: Vec<_> = protected.iter().map(|p| p.chain.as_slice()).collect();
        self.check(request, |grant, generation| {
            let roots;
            let policy = if let Some(scope) = &grant.scope {
                roots = [scope.chain.as_slice()];
                HostScope::Scoped(&roots)
            } else {
                HostScope::Full
            };
            if generation != selection.pending.generation
                || !std::sync::Arc::ptr_eq(&selection.pending.revision, &grant.revision)
                || !policy.permits(selection.action, &selection.directory.chain, &chains)
            {
                return Err(Invalid);
            }
            // Membership lookup may itself take time. Resolve the names again
            // after it, not before. This is not an atomic filesystem snapshot:
            // no handle or callback can carry this decision into a later bind.
            verify_set(
                std::iter::once(&selection.directory).chain(protected),
                || (),
            )
        })
    }
}

impl<R: Approved, M: Membership> Picker<'_, R, M> {
    pub(super) fn publish_folders(
        &self,
        request: Client<'_, R>,
        folders: &[(String, Selection)],
        publish: impl FnOnce(&Grant, &[Directory]) -> Result<(), Invalid>,
    ) -> Result<(), Invalid> {
        let protected = self.0.protected.as_deref().ok_or(Invalid)?;
        self.check(&request, |grant, generation| {
            // Each selection passed Attach for this exact immutable grant and
            // protection set. Revalidate every pinned chain together.
            if folders.is_empty()
                || folders.iter().any(|(_, selection)| {
                    selection.action != PathAction::Attach
                        || generation != selection.pending.generation
                        || !std::sync::Arc::ptr_eq(&selection.pending.revision, &grant.revision)
                })
            {
                return Err(Invalid);
            }
            verify_set(
                folders
                    .iter()
                    .map(|(_, selection)| &selection.directory)
                    .chain(protected),
                || (),
            )?;
            let proof = super::super::Interactive {
                target: request.target,
                credential: request.credential,
            };
            if !proof.current() {
                return Err(Invalid);
            }
            publish(grant, protected)
        })
    }
}

// Erase the host roster type while keeping its lock around the operation.
trait OwnerCheck: Send + Sync {
    fn current(&self, action: &mut dyn FnMut() -> Result<(), Invalid>) -> Result<(), Invalid>;
}

struct Owner<M> {
    membership: M,
    target: Target,
    epoch: u64,
}

impl<M: Membership + Send + Sync> OwnerCheck for Owner<M> {
    fn current(&self, action: &mut dyn FnMut() -> Result<(), Invalid>) -> Result<(), Invalid> {
        self.membership
            .current(self.target.gateway, self.target.human, |role, epoch| {
                if role != vis_gateway_core::membership::Role::Owner || epoch != self.epoch {
                    return Err(Invalid);
                }
                action()
            })
    }
}

/// In-memory identity pins only. The caller must separately authenticate
/// the current client and check live membership and project permissions.
pub(crate) struct BoundFolder {
    directory: Directory,
    scope: Option<Directory>,
    protected: Vec<Directory>,
    lease: std::sync::Weak<super::Lease>,
    owner: Box<dyn OwnerCheck>,
    target: Target,
    login: Login,
}

impl BoundFolder {
    pub(crate) fn identity_chain(&self) -> Vec<(u64, u128)> {
        self.directory
            .chain
            .iter()
            .map(|id| (id.filesystem, id.object))
            .collect()
    }

    pub(super) fn pin(
        grant: &Grant,
        protected: &[Directory],
        selection: &Selection,
        login: Login,
        membership: impl Membership + Send + Sync + 'static,
    ) -> Result<Self, Invalid> {
        Ok(Self {
            directory: selection.directory.duplicate()?,
            scope: grant.scope.as_ref().map(Directory::duplicate).transpose()?,
            protected: protected
                .iter()
                .map(Directory::duplicate)
                .collect::<Result<_, _>>()?,
            lease: std::sync::Arc::downgrade(&grant.lease),
            owner: Box::new(Owner {
                membership,
                target: grant.target,
                epoch: grant.epoch,
            }),
            target: grant.target,
            login,
        })
    }

    fn active(&self) -> bool {
        self.lease
            .upgrade()
            .is_some_and(|lease| lease.active.load(std::sync::atomic::Ordering::Acquire))
    }

    /// Call inside the authenticated project operation, never from bind.
    pub(crate) fn while_current<T>(&self, action: impl FnOnce() -> T) -> Result<T, Invalid> {
        let lease = self.lease.upgrade().ok_or(Invalid)?;
        let mut result = None;
        let mut action = Some(action);
        self.owner.current(&mut || {
            let _guard = lease.gate.lock().map_err(|_| Invalid)?;
            self.verify()?;
            let run = action.take().ok_or(Invalid)?;
            result = Some(run());
            Ok(())
        })?;
        result.ok_or(Invalid)
    }

    pub(crate) fn allows(&self, target: Target, credential: &Credential) -> bool {
        self.active() && target == self.target && self.login.matches(credential)
    }

    pub(crate) fn verify(&self) -> Result<(), Invalid> {
        let roots;
        let policy = if let Some(scope) = &self.scope {
            roots = [scope.chain.as_slice()];
            HostScope::Scoped(&roots)
        } else {
            HostScope::Full
        };
        let protected: Vec<_> = self.protected.iter().map(|p| p.chain.as_slice()).collect();
        if !self.active() || !policy.permits(PathAction::Attach, &self.directory.chain, &protected)
        {
            return Err(Invalid);
        }
        verify_set(
            std::iter::once(&self.directory)
                .chain(&self.scope)
                .chain(&self.protected),
            || (),
        )?;
        self.active().then_some(()).ok_or(Invalid)
    }

    pub(crate) fn matches(&self, file: &File) -> Result<(), Invalid> {
        self.directory.matches(file)?;
        self.verify()
    }
}
