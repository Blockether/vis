//! Access files relative to a host-pinned project directory. No host paths in errors.
use super::{
    Action, FolderOffer, FolderRecord, Pin, ProjectAdmin, Requests, StoreError, StoreResult,
};
use crate::client_proof::{
    authority::{
        Client,
        picker::{Folders, Membership, Picker},
    },
    credentials::{Approved, Login},
    enrollment::Target,
};
use std::{collections::hash_map::Entry, fs::File, os::unix::fs::MetadataExt};
use vis_store::{Error, Result};

#[derive(PartialEq)]
struct Snapshot {
    device: u64,
    inode: u64,
    bytes: u64,
    modified: (i64, i64),
    changed: (i64, i64),
}

// Resolve the entire relative path in one kernel lookup. Never fall back to following links.
#[cfg(any(target_os = "macos", target_os = "linux"))]
fn open_metadata(root: &File, name: &str) -> Result<File> {
    use std::{
        ffi::CString,
        os::fd::{AsRawFd, FromRawFd},
    };
    let name = CString::new(name).map_err(|_| Error::Closed)?;
    #[cfg(target_os = "macos")]
    // SAFETY: root is borrowed, name is terminated and no creation mode is needed.
    let fd = unsafe {
        libc::openat(
            root.as_raw_fd(),
            name.as_ptr(),
            libc::O_EVTONLY
                | libc::O_NOFOLLOW_ANY
                | libc::O_CLOEXEC
                | libc::O_NONBLOCK
                | libc::O_NOCTTY,
        )
    };
    #[cfg(target_os = "linux")]
    // SAFETY: open_how is a zero-initializable integer record. Both pointers
    // remain valid for the syscall; the size is that of the supplied record.
    let fd = unsafe {
        let mut how: libc::open_how = std::mem::zeroed();
        how.flags = (libc::O_CLOEXEC | libc::O_PATH) as u64;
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
        return Err(Error::Closed);
    }
    // SAFETY: a successful open returned an owned descriptor.
    Ok(unsafe { File::from_raw_fd(fd) })
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn open_metadata(_: &File, _: &str) -> Result<File> {
    Err(Error::Closed)
}

// Only reopen the pinned object for reading, never a mutable project path.
// A missing system namespace is a denial, not a reason to retry by name.
#[cfg(target_os = "macos")]
fn readable_pin(pin: &File) -> Result<File> {
    use std::os::unix::fs::OpenOptionsExt;
    let meta = pin.metadata().map_err(|_| Error::Closed)?;
    File::options()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW_ANY | libc::O_NONBLOCK | libc::O_NOCTTY)
        .open(format!("/.vol/{}/{}", meta.dev(), meta.ino()))
        .map_err(|_| Error::Closed)
}

#[cfg(target_os = "linux")]
fn readable_pin(pin: &File) -> Result<File> {
    use std::os::fd::AsRawFd;
    File::open(format!("/proc/self/fd/{}", pin.as_raw_fd())).map_err(|_| Error::Closed)
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
fn readable_pin(_: &File) -> Result<File> {
    Err(Error::Closed)
}

fn snapshot(root: &File, relative: &str) -> Result<(File, Snapshot)> {
    let file = open_metadata(root, relative)?;
    let observed = inspect_file(root, &file)?;
    Ok((file, observed))
}

fn inspect_file(root: &File, file: &File) -> Result<Snapshot> {
    let metadata = file.metadata().map_err(|_| Error::Closed)?;
    if !metadata.is_file()
        || metadata.nlink() != 1
        || metadata.dev() != root.metadata().map_err(|_| Error::Closed)?.dev()
    {
        return Err(Error::Closed);
    }
    Ok(Snapshot {
        device: metadata.dev(),
        inode: metadata.ino(),
        bytes: metadata.len(),
        modified: (metadata.mtime(), metadata.mtime_nsec()),
        changed: (metadata.ctime(), metadata.ctime_nsec()),
    })
}

pub(crate) struct FileSize {
    target: Target,
    login: Login,
    project: String,
    pin: Pin,
    relative: String,
    // Keep the original inode alive until publication to prevent ID reuse.
    file: File,
    observed: Snapshot,
}

fn object(dir: &File) -> Result<(u64, u64)> {
    let m = dir.metadata().map_err(|_| Error::Closed)?;
    if !m.is_dir() || m.nlink() == 0 {
        return Err(Error::Closed);
    }
    Ok((m.dev(), m.ino()))
}

// The operator protects Personal against moves and bind mounts. Compare the
// physical parent chain on each lookup, including following a project rename.
fn contains_dir(parent: &File, child: &File) -> Result<bool> {
    use std::os::fd::{AsRawFd, FromRawFd};
    let wanted = object(parent)?;
    let mut here = child.try_clone().map_err(|_| Error::Closed)?;
    for _ in 0..128 {
        let current = object(&here)?;
        if current == wanted {
            return Ok(true);
        }
        // SAFETY: the directory stays open and the name is a constant C string.
        let fd = unsafe {
            libc::openat(
                here.as_raw_fd(),
                c"..".as_ptr(),
                libc::O_RDONLY | libc::O_DIRECTORY | libc::O_CLOEXEC | libc::O_NOFOLLOW,
            )
        };
        if fd < 0 {
            return Err(Error::Closed);
        }
        // SAFETY: a successful open returns a new descriptor.
        let next = unsafe { File::from_raw_fd(fd) };
        if object(&next)? == current {
            return Ok(false);
        }
        here = next;
    }
    Err(Error::Closed)
}

pub(crate) fn separate(base: &File, external: &File) -> Result<()> {
    if contains_dir(base, external)? || contains_dir(external, base)? {
        return Err(Error::Closed);
    }
    Ok(())
}

impl ProjectAdmin {
    pub(crate) fn prepare_folder(
        &self,
        owner: vis_crypto::genesis::HumanId,
        directory: File,
    ) -> StoreResult<FolderOffer> {
        use vis_gateway_core::ports::Random;
        Ok(FolderOffer {
            live: self.live.clone(),
            owner,
            previous: None,
            directory,
            project: crate::server::NativeRandom
                .uuid()
                .ok_or(StoreError::Failed)?,
        })
    }

    /// Only the trusted supervisor can supply a prior selection. A fresh
    /// operator approval, choice and login are still required at bind time.
    pub(crate) fn reoffer_folder(
        &self,
        record: &FolderRecord,
        owner: vis_crypto::genesis::HumanId,
        directory: File,
    ) -> StoreResult<FolderOffer> {
        let (device, inode) = object(&directory).map_err(|_| StoreError::Failed)?;
        if record.owner != *owner.id().as_bytes()
            || !vis_codec::id::is_uuid(&record.project)
            || record.project.bytes().any(|b| b.is_ascii_uppercase())
            || record.chain.last() != Some(&(device, inode.into()))
        {
            return Err(StoreError::Failed);
        }
        Ok(FolderOffer {
            live: self.live.clone(),
            owner,
            directory,
            project: record.project.clone(),
            previous: Some(record.clone()),
        })
    }

    /// Reserve the whole dedicated Personal tree before admitting any external
    /// directory. A detach never releases this reservation.
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    pub(crate) async fn protect_personal(&mut self, base: File) -> StoreResult<()> {
        crate::identity_files::private(&base, true).map_err(|_| StoreError::Failed)?;
        self.store
            .call(move |worker| {
                let host = worker.hosted.as_mut().ok_or(Error::Closed)?;
                if host.personal_base.is_some() {
                    return Err(Error::Closed);
                }
                host.personal_base = Some(base);
                Ok(())
            })
            .await
    }

    /// Only the operator supplies a pre-approved directory handle, before any
    /// grants. Never attach a different directory to existing rights.
    pub(crate) async fn bind_root(&mut self, project: &str, directory: File) -> StoreResult<()> {
        self.bind_directory(project, directory, None).await
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    pub(crate) async fn bind_personal(
        &mut self,
        files: crate::identity_files::bootstrap::personal::Files,
    ) -> StoreResult<String> {
        let (project, gateway, human, directory, base) = files.into_parts();
        self.bind_directory(&project, directory, Some((gateway, human, base)))
            .await?;
        Ok(project)
    }

    async fn bind_directory(
        &mut self,
        project: &str,
        directory: File,
        owner: Option<(vis_crypto::IdentityId, vis_crypto::IdentityId, (u64, u64))>,
    ) -> StoreResult<()> {
        if !vis_codec::id::is_uuid(project)
            || project.bytes().any(|b| b.is_ascii_uppercase())
            || !directory.metadata().is_ok_and(|m| m.is_dir())
        {
            return Err(StoreError::Failed);
        }
        let project = project.to_owned();
        self.store
            .call(move |worker| {
                let hosted = worker.hosted.as_mut().ok_or(Error::Closed)?;
                let base = hosted.personal_base.as_ref().ok_or(Error::Closed)?;
                let personal = if let Some((gateway, human, origin)) = owner {
                    if gateway != hosted.gateway
                        || origin != object(base)?
                        || !contains_dir(base, &directory)?
                    {
                        return Err(Error::Closed);
                    }
                    Some(human)
                } else {
                    separate(base, &directory)?;
                    None
                };
                for other in hosted
                    .roots
                    .values()
                    .flatten()
                    .filter(|r| r.selected.is_some())
                {
                    separate(&other.directory, &directory)?;
                }
                let Entry::Vacant(slot) = hosted.roots.entry(project) else {
                    return Err(Error::Closed);
                };
                slot.insert(Some(super::Root {
                    directory,
                    personal,
                    selected: None,
                    detached: false,
                }));
                Ok(())
            })
            .await
    }

    /// Detach metadata access without changing independent session grants.
    pub(crate) async fn detach_root(&mut self, project: &str) -> StoreResult<()> {
        let project = project.to_ascii_lowercase();
        self.store
            .call(move |worker| {
                let hosted = worker.hosted.as_mut().ok_or(Error::Closed)?;
                let slot = hosted.roots.get_mut(&project).ok_or(Error::Closed)?;
                if let Some(root) = slot
                    .as_mut()
                    .filter(|r| r.personal.is_some() || r.selected.is_some())
                {
                    // Preserve the owner restriction after detaching the files.
                    root.detached = true;
                } else {
                    *slot = None;
                }
                Ok(())
            })
            .await
    }
}

impl super::Hosted {
    // An ordinary root can move into an approved folder without changing
    // either inode. Check both directions at lookup and publication.
    pub(super) fn check_overlap(&self, root: &super::Root) -> Result<()> {
        for other in self.roots.values().flatten() {
            if !std::ptr::eq(root, other) && (root.selected.is_some() || other.selected.is_some()) {
                separate(&root.directory, &other.directory)?;
            }
        }
        Ok(())
    }
}

impl Requests<'_> {
    pub(crate) fn bind_selected<R: Approved>(
        &mut self,
        offer: FolderOffer,
        folders: &Folders,
        picker: &Picker<'_, R, impl Membership + Clone + Send + Sync + 'static>,
        client: Client<'_, R>,
        body: &[u8],
    ) -> Result<(Pin, FolderRecord)> {
        use vis_crypto::jws::Invalid;
        let host = self.0.hosted.as_mut().ok_or(Error::Closed)?;
        if !std::sync::Arc::ptr_eq(&host.live, &offer.live)
            || host.gateway != client.target.gateway
            || offer.owner.id() != client.target.human
        {
            return Err(Error::Closed);
        }
        let target = client.target;
        let mut installed = None;
        let result = folders.bind(picker, client, body, |selected| {
            let live = host.live.read().map_err(|_| Invalid)?;
            if !*live {
                return Err(Invalid);
            }
            separate(
                host.personal_base.as_ref().ok_or(Invalid)?,
                &offer.directory,
            )
            .map_err(|_| Invalid)?;
            for root in host.roots.values().flatten() {
                separate(&root.directory, &offer.directory).map_err(|_| Invalid)?;
            }
            let Entry::Vacant(slot) = host.roots.entry(offer.project.clone()) else {
                return Err(Invalid);
            };
            selected.matches(&offer.directory)?;
            let record = FolderRecord {
                project: offer.project.clone(),
                gateway: *target.gateway.as_bytes(),
                owner: *target.human.as_bytes(),
                client: *target.client.as_bytes(),
                surface: match target.surface {
                    crate::client_proof::enrollment::Surface::Browser => "browser",
                    crate::client_proof::enrollment::Surface::Native => "native",
                    crate::client_proof::enrollment::Surface::Tui => "tui",
                }
                .into(),
                chain: selected.identity_chain(),
            };
            if offer
                .previous
                .as_ref()
                .is_some_and(|prior| prior != &record)
            {
                return Err(Invalid);
            }
            let pin = host
                .archive
                .replace_project(
                    offer.owner,
                    &offer.project,
                    &[(super::Right::Read, u64::MAX)],
                )
                .map_err(|_| Invalid)?;
            slot.insert(Some(super::Root {
                directory: offer.directory,
                selected: Some(selected),
                personal: None,
                detached: false,
            }));
            installed = Some((pin, record));
            Ok(())
        });
        // The credential can expire during the final check. No other request
        // can run on this worker until rollback is complete.
        if result.is_err() && installed.is_some() {
            host.roots.insert(offer.project.clone(), None);
            host.archive
                .replace_project(offer.owner, &offer.project, &[])?;
            return Err(Error::Closed);
        }
        installed.ok_or(Error::Closed)
    }

    #[cfg(test)]
    pub(crate) fn has_root(&self, project: &str) -> bool {
        self.root(project).is_ok()
    }

    pub(super) fn root(&self, project: &str) -> Result<&File> {
        Ok(&self.binding(project)?.directory)
    }

    pub(super) fn binding(&self, project: &str) -> Result<&super::Root> {
        let host = self.0.hosted.as_ref().ok_or(Error::Closed)?;
        let base = host.personal_base.as_ref().ok_or(Error::Closed)?;
        let root = host
            .roots
            .get(project)
            .and_then(Option::as_ref)
            .filter(|root| !root.detached)
            .ok_or(Error::Closed)?;
        if root.personal.is_some() {
            if !contains_dir(base, &root.directory)? {
                return Err(Error::Closed);
            }
        } else {
            separate(base, &root.directory)?;
        }
        if let Some(selected) = &root.selected {
            selected
                .matches(&root.directory)
                .map_err(|_| Error::Closed)?;
        }
        host.check_overlap(root)?;
        Ok(root)
    }

    pub(crate) fn file_size(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        relative: &str,
    ) -> Result<FileSize> {
        if relative.len() > 4096
            || relative.chars().any(char::is_control)
            || relative.contains(['\\', ':', '\0'])
            || relative
                .split('/')
                .any(|part| part.is_empty() || hidden(part))
        {
            return Err(Error::Closed);
        }
        let target = client.target;
        self.perform(&client, project, pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = self.root(project)?;
        let (file, observed) = exact(root, relative)?;
        Ok(FileSize {
            target,
            login: client.credential.login(),
            project: project.to_owned(),
            pin: pin.clone(),
            relative: relative.to_owned(),
            file,
            observed,
        })
    }
}

// Bound the scan and the number of descriptors held by an unpublished response.
// This private operation has no cursor. A reply with more matches must say so.
const SCAN_LIMIT: usize = 1024;
const MATCH_LIMIT: usize = 32;
const DEPTH_LIMIT: usize = 8;

#[derive(PartialEq)]
struct DirectoryStamp {
    inode: u64,
    device: u64,
    changed: (i64, i64),
}

impl DirectoryStamp {
    fn read(dir: &File) -> Result<Self> {
        let meta = dir.metadata().map_err(|_| Error::Closed)?;
        if !meta.is_dir() {
            return Err(Error::Closed);
        }
        Ok(Self {
            inode: meta.ino(),
            device: meta.dev(),
            changed: (meta.ctime(), meta.ctime_nsec()),
        })
    }

    fn verify(&self, root: &File, prefix: &str) -> Result<()> {
        if Self::read(&open_metadata(root, prefix)?)? != *self {
            return Err(Error::Closed);
        }
        Ok(())
    }
}

struct Scan {
    root_stamp: DirectoryStamp,
    directories: Vec<(String, DirectoryStamp)>,
    matches: Vec<Candidate>,
}

enum NameQuery {
    Search(String),
    Suggest(String),
}

impl NameQuery {
    // Never consult the host index or another user's access history.
    fn rank(&self, path: &str) -> Option<u8> {
        let query = match self {
            Self::Search(text) => return path.contains(text).then_some(0),
            Self::Suggest(query) => query,
        };
        if query.is_empty() {
            return Some(0);
        }
        let base = path.rsplit('/').next()?;
        if base.eq_ignore_ascii_case(query) {
            return Some(0);
        }
        if base
            .get(..query.len())
            .is_some_and(|s| s.eq_ignore_ascii_case(query))
        {
            return Some(1);
        }
        let matches = |text: &str| {
            let mut chars = text.chars();
            query
                .chars()
                .all(|q| chars.any(|c| c.eq_ignore_ascii_case(&q)))
        };
        if matches(base) {
            Some(2)
        } else {
            matches(path).then_some(3)
        }
    }
}

/// Require the exact names on disk. A volume can ignore case or some characters,
/// so another spelling could open a file whose real name is hidden.
fn listed(root: &File, relative: &str) -> Result<()> {
    use vis_tools::native::{DirectoryCandidate, directory_candidates};
    let mut prefix = String::new();
    for part in relative.split('/') {
        let mut remaining = SCAN_LIMIT;
        let entries = if prefix.is_empty() {
            directory_candidates(root, &mut remaining)
        } else {
            directory_candidates(&open_metadata(root, &prefix)?, &mut remaining)
        }
        .map_err(|_| Error::Closed)?;
        let is_listed = entries.iter().any(|entry| match entry {
            DirectoryCandidate::Directory(name)
            | DirectoryCandidate::Regular(name)
            | DirectoryCandidate::MultipleLinks(name) => name == part,
        });
        if !is_listed {
            return Err(Error::Closed);
        }
        if !prefix.is_empty() {
            prefix.push('/');
        }
        prefix.push_str(part);
    }
    Ok(())
}

/// Open a file by its exact names. Check them again after the open, because a folder
/// can get another name in between.
fn exact(root: &File, relative: &str) -> Result<(File, Snapshot)> {
    listed(root, relative)?;
    let opened = snapshot(root, relative)?;
    listed(root, relative)?;
    Ok(opened)
}

fn visible_component(name: &str) -> bool {
    !hidden(name) && !name.contains(['/', '\\', ':']) && !name.chars().any(char::is_control)
}

// `hold` keeps the matched files open, so their inodes cannot be used again.
fn scan_names(root: &File, query: &NameQuery, hold: bool) -> Result<Scan> {
    use vis_tools::native::{DirectoryCandidate, directory_candidates};
    let mut directories = Vec::new();
    let mut remaining = SCAN_LIMIT;
    let mut found = Vec::new();
    let mut pending = vec![(String::new(), 0)];
    let root_stamp = DirectoryStamp::read(root)?;
    while let Some((prefix, depth)) = pending.pop() {
        // Reopen from the pinned root, never from a previous scan's child handle.
        let entries = if prefix.is_empty() {
            directory_candidates(root, &mut remaining).map_err(|_| Error::Closed)?
        } else {
            let child = open_metadata(root, &prefix)?;
            let stamp = DirectoryStamp::read(&child)?;
            if stamp.device != root_stamp.device {
                return Err(Error::Closed);
            }
            let entries =
                directory_candidates(&child, &mut remaining).map_err(|_| Error::Closed)?;
            // Discard the whole batch before using any names if the folder moved.
            stamp.verify(root, &prefix)?;
            directories.push((prefix.clone(), stamp));
            entries
        };
        for entry in entries {
            let (name, directory) = match entry {
                DirectoryCandidate::Directory(_) if matches!(query, NameQuery::Search(text) if text.is_empty()) =>
                {
                    continue;
                }
                DirectoryCandidate::Directory(name) => (name, true),
                DirectoryCandidate::Regular(name) => (name, false),
                // An unreadable entry is absent for both search and completion.
                DirectoryCandidate::MultipleLinks(_) => continue,
            };
            if !visible_component(&name) {
                continue;
            }
            let name = if prefix.is_empty() {
                name
            } else {
                format!("{prefix}/{name}")
            };
            if directory {
                if depth == DEPTH_LIMIT {
                    return Err(Error::Closed);
                }
                pending.push((name, depth + 1));
            } else if let Some(rank) = query.rank(&name) {
                let depth = match query {
                    NameQuery::Suggest(text) if !text.is_empty() => depth,
                    _ => 0,
                };
                found.push((rank, depth, name));
            }
        }
    }
    // Sort all names first, so the page does not depend on the directory order.
    found.sort_unstable();
    // Keep one match past the page. It proves that more files match, and it gets
    // the same checks as the names in the page.
    found.truncate(MATCH_LIMIT + 1);
    let matches = found
        .into_iter()
        .map(|(_, _, name)| {
            let (file, observed) = snapshot(root, &name)?;
            Ok(Candidate {
                name,
                _file: hold.then_some(file),
                observed,
            })
        })
        .collect::<Result<_>>()?;
    if DirectoryStamp::read(root)? != root_stamp {
        return Err(Error::Closed);
    }
    Ok(Scan {
        root_stamp,
        directories,
        matches,
    })
}

struct Candidate {
    name: String,
    _file: Option<File>,
    observed: Snapshot,
}

fn bounded_query(text: &str) -> Result<String> {
    if text.len() > 4096 {
        return Err(Error::Closed);
    }
    Ok(text.to_owned())
}

pub(crate) struct FileNames {
    target: Target,
    login: Login,
    project: String,
    pin: Pin,
    query: NameQuery,
    scan: Scan,
    #[cfg(test)]
    pub(crate) after_rescan: Option<Box<dyn FnOnce() + Send>>,
}

impl Requests<'_> {
    pub(crate) fn file_suggestions(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        query: &str,
    ) -> Result<FileNames> {
        self.query_names(
            client,
            project,
            pin,
            NameQuery::Suggest(bounded_query(query)?),
        )
    }

    pub(crate) fn file_names(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        query: &str,
    ) -> Result<FileNames> {
        self.query_names(
            client,
            project,
            pin,
            NameQuery::Search(bounded_query(query)?),
        )
    }

    fn query_names(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        query: NameQuery,
    ) -> Result<FileNames> {
        self.perform(&client, project, pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let scan = scan_names(self.root(project)?, &query, true)?;
        Ok(FileNames {
            target: client.target,
            login: client.credential.login(),
            project: project.to_owned(),
            pin: pin.clone(),
            query,
            scan,
            #[cfg(test)]
            after_rescan: None,
        })
    }
}

impl FileNames {
    /// No reusable names or counts leave the worker before the final live check.
    /// `send` gets the first names and whether more files match.
    pub(crate) fn publish(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(Vec<String>, bool),
    ) -> Result<()> {
        if self.target != client.target || !self.login.matches(client.credential) {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = requests.root(&self.project)?;
        // An external hard link can disappear without changing a scanned directory.
        let current = scan_names(root, &self.query, false)?;
        #[cfg(test)]
        if let Some(change) = self.after_rescan {
            change();
        }
        if current.matches.len() != self.scan.matches.len() {
            return Err(Error::Closed);
        }
        for (row, fresh) in self.scan.matches.iter().zip(&current.matches) {
            if fresh.name != row.name
                || fresh.observed != row.observed
                || snapshot(root, &row.name)?.1 != row.observed
            {
                return Err(Error::Closed);
            }
        }
        // Recheck even directories with no hits after all file lookups.
        if DirectoryStamp::read(root)? != self.scan.root_stamp {
            return Err(Error::Closed);
        }
        for (prefix, stamp) in &self.scan.directories {
            stamp.verify(root, prefix)?;
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || {
                let more = self.scan.matches.len() > MATCH_LIMIT;
                let names = self.scan.matches.into_iter().map(|row| row.name);
                send(names.take(MATCH_LIMIT).collect(), more);
                Ok(())
            })
            .map_err(|_| Error::Closed)
    }
}

// Do not expose even a prefix until the selection and grant are checked again.
pub(crate) struct FileContent<T> {
    selection: FileSize,
    data: T,
}

impl FileContent<String> {
    pub(crate) fn review(
        &self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        show: impl FnOnce(&str),
    ) -> Result<()> {
        self.selection
            .publish(requests, client, |_| show(&self.data))
    }
}

impl<T: AsRef<[u8]>> FileContent<T> {
    pub(crate) fn publish(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(T),
    ) -> Result<()> {
        // Shared mappings can change bytes without changing either timestamp.
        let expected = self.data.as_ref();
        if self
            .selection
            .read(requests, &client, expected.len() as u64)?
            != expected
        {
            return Err(Error::Closed);
        }
        self.selection
            .publish(requests, client, |_| send(self.data))
    }
}

impl FileSize {
    pub(crate) fn preview(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
    ) -> Result<FileContent<String>> {
        let bytes = self.read(requests, &client, 2 * 1024 * 1024)?;
        if bytes.contains(&0) {
            return Err(Error::Closed);
        }
        let data = String::from_utf8(bytes).map_err(|_| Error::Closed)?;
        Ok(FileContent {
            selection: self,
            data,
        })
    }

    pub(crate) fn download(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
    ) -> Result<FileContent<Vec<u8>>> {
        let data = self.read(requests, &client, 16 * 1024 * 1024)?;
        Ok(FileContent {
            selection: self,
            data,
        })
    }

    fn read(
        &self,
        requests: &mut Requests<'_>,
        client: &Client<'_, impl Approved>,
        limit: u64,
    ) -> Result<Vec<u8>> {
        use std::io::Read;
        if self.target != client.target
            || !self.login.matches(client.credential)
            || self.observed.bytes > limit
        {
            return Err(Error::Closed);
        }
        requests
            .perform(client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = requests.root(&self.project)?;
        if snapshot(root, &self.relative)?.1 != self.observed {
            return Err(Error::Closed);
        }
        let file = readable_pin(&self.file)?;
        if inspect_file(root, &file)? != self.observed {
            return Err(Error::Closed);
        }
        let mut bytes = Vec::new();
        (&file)
            .take(self.observed.bytes + 1)
            .read_to_end(&mut bytes)
            .map_err(|_| Error::Closed)?;
        if bytes.len() as u64 != self.observed.bytes
            || inspect_file(root, &file)? != self.observed
            || exact(root, &self.relative)?.1 != self.observed
        {
            return Err(Error::Closed);
        }
        requests
            .perform(client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        Ok(bytes)
    }

    /// Recheck before local publication. Never hold the credential lock during I/O.
    pub(crate) fn publish(
        &self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(u64),
    ) -> Result<()> {
        if self.target != client.target || !self.login.matches(client.credential) {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        if exact(requests.root(&self.project)?, &self.relative)?.1 != self.observed {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || {
                send(self.observed.bytes);
                Ok(())
            })
            .map_err(|_| Error::Closed)
    }
}

// Dot files often hold secrets, such as `.env` and `.git`. No project read or search
// shows them. This also hides `.`, `..` and the `.vis-note-` file of a failed write.
fn hidden(name: &str) -> bool {
    name.starts_with('.')
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
impl Requests<'_> {
    /// Save a new text attachment in a private, host-managed files directory.
    /// No client path, replacement or implied read access. Only the single
    /// store worker writes this directory, which is never mounted in a guest.
    pub(crate) fn save_attachment(
        &mut self,
        format: super::picker::TextFormat,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        text: &str,
    ) -> Result<String> {
        use crate::identity_files::private;
        use std::{
            ffi::CString,
            io::Write,
            os::fd::{AsRawFd, FromRawFd},
        };

        if text.len() > 2 * 1024 * 1024 || text.contains('\0') {
            return Err(Error::Closed);
        }
        self.perform(&client, project, pin, Action::Write, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let binding = self.binding(project)?;
        if binding.personal != Some(client.target.human) {
            return Err(Error::Closed);
        }
        let root = binding.directory.try_clone().map_err(|_| Error::Closed)?;
        private(&root, true).map_err(|_| Error::Closed)?;
        let fd = root.as_raw_fd();
        let mut bytes = [0; 16];
        getrandom::fill(&mut bytes).map_err(|_| Error::Closed)?;
        let id = u128::from_be_bytes(bytes);
        let name = format!("note-{id:032x}.{}", format.extension());
        let target = CString::new(name.as_str()).map_err(|_| Error::Closed)?;
        let temp = CString::new(format!(".vis-note-{id:032x}")).map_err(|_| Error::Closed)?;
        // SAFETY: pinned directory and one NUL-terminated generated component.
        let raw = unsafe {
            libc::openat(
                fd,
                temp.as_ptr(),
                libc::O_WRONLY | libc::O_CREAT | libc::O_EXCL | libc::O_NOFOLLOW | libc::O_CLOEXEC,
                0o600 as libc::c_int,
            )
        };
        if raw < 0 {
            return Err(Error::Closed);
        }
        // SAFETY: the successful exclusive create returned a new descriptor.
        let mut file = unsafe { File::from_raw_fd(raw) };
        let result = (|| {
            private(&file, false).map_err(|_| Error::Closed)?;
            file.write_all(text.as_bytes())
                .and_then(|_| file.sync_all())
                .map_err(|_| Error::Closed)?;
            private(&root, true).map_err(|_| Error::Closed)?;
            let staged = inspect_file(&root, &file)?;
            if staged.bytes != text.len() as u64
                || snapshot(&root, temp.to_str().map_err(|_| Error::Closed)?)?.1 != staged
            {
                return Err(Error::Closed);
            }
            self.perform(&client, project, pin, Action::Write, || {
                // SAFETY: both single-component names and the descriptor stay live.
                let rc = unsafe {
                    #[cfg(target_os = "macos")]
                    {
                        libc::renameatx_np(
                            fd,
                            temp.as_ptr(),
                            fd,
                            target.as_ptr(),
                            libc::RENAME_EXCL,
                        )
                    }
                    #[cfg(target_os = "linux")]
                    {
                        libc::renameat2(
                            fd,
                            temp.as_ptr(),
                            fd,
                            target.as_ptr(),
                            libc::RENAME_NOREPLACE,
                        )
                    }
                };
                if rc == 0 { Ok(()) } else { Err(Error::Closed) }
            })
            .map_err(|_| Error::Closed)
        })();
        if result.is_err() {
            // SAFETY: only the worker owns this exclusive staging name.
            unsafe { libc::unlinkat(fd, temp.as_ptr(), 0) };
        }
        result?;
        root.sync_all().map_err(|_| Error::Closed)?;
        Ok(name)
    }
}

#[cfg(all(test, any(target_os = "linux", target_os = "macos")))]
mod selection_tests {
    use super::*;
    use crate::{
        client_proof::{
            authority::picker::{Directory, Operator, Scope},
            credentials::provision,
            enrollment::{Registration, Registry},
            tests::{enrollment::credentials::council::with_people, pair},
        },
        store::backend::Backend,
    };
    use std::{fs, os::unix::fs::DirBuilderExt, sync::Arc};
    use vis_crypto::{
        IdentityId,
        genesis::history::{Journal, Record},
        jws::{Context, Invalid, Purpose},
    };
    use vis_gateway_core::membership::Role;
    use vis_store_sqlite::credentials::{Anchor, Credentials, empty_seal};

    struct Approval(Registration);

    impl Journal for Approval {
        fn current(&self, id: IdentityId, head: [u8; 32]) -> bool {
            let target = self.0.target;
            [target.gateway, target.human, target.client].contains(&id) && *id.as_bytes() == head
        }

        fn append(&mut self, _: IdentityId, _: [u8; 32], _: [u8; 32], _: &Record) -> bool {
            false
        }
    }

    impl Registry for Approval {
        fn gateway(&self) -> IdentityId {
            self.0.target.gateway
        }

        fn registered(&self, id: IdentityId) -> std::result::Result<bool, Invalid> {
            Ok(self.0.target.client == id)
        }

        fn key_owner(&self, key: [u8; 32]) -> std::result::Result<Option<IdentityId>, Invalid> {
            Ok(self.0.components.get(&key).copied())
        }

        fn insert(&mut self, _: &Registration) -> std::result::Result<(), Invalid> {
            Err(Invalid)
        }
    }

    impl Approved for Approval {
        fn approved(&self, id: IdentityId) -> std::result::Result<Target, Invalid> {
            (self.0.target.client == id)
                .then_some(self.0.target)
                .ok_or(Invalid)
        }
    }

    struct Slot([u8; 32]);

    impl Anchor for Slot {
        fn current(&self, expected: [u8; 32]) -> bool {
            self.0 == expected
        }

        fn advance(&mut self, expected: [u8; 32], next: [u8; 32]) -> bool {
            if !self.current(expected) {
                return false;
            }
            self.0 = next;
            true
        }
    }

    #[derive(Clone)]
    struct Owner(Arc<Directory>);

    impl Membership for Owner {
        fn installation(&self) -> &[Directory] {
            std::slice::from_ref(self.0.as_ref())
        }

        fn current<T>(
            &self,
            _: IdentityId,
            _: IdentityId,
            use_role: impl FnOnce(Role, u64) -> std::result::Result<T, Invalid>,
        ) -> std::result::Result<T, Invalid> {
            use_role(Role::Owner, 1)
        }
    }

    #[tokio::test]
    async fn folder_record_pins_the_offered_directory() {
        let (_, base) = crate::host::runtime::scratch::create("vis-project-offer-").unwrap();
        let base = base.canonicalize().unwrap();
        let home = base.join("gateway");
        let personal = home.join("personal");
        let work = base.join("work");
        let selected = work.join("reports");
        let credentials = base.join("login");
        for path in [
            &home,
            &personal,
            &home.join("council"),
            &work,
            &selected,
            &credentials,
        ] {
            fs::DirBuilder::new().mode(0o700).create(path).unwrap();
        }
        let mut identity = None;
        with_people(|clients, people| {
            identity = Some((clients.client(0).target.gateway, people[0]))
        });
        let (gateway, owner) = identity.unwrap();
        let (store, mut admin, worker) =
            ProjectAdmin::fixture(Backend::SqliteMemory, home.clone(), gateway)
                .await
                .unwrap();
        admin
            .protect_personal(File::open(&personal).unwrap())
            .await
            .unwrap();
        let directory = File::open(&selected).unwrap();
        let (device, inode) = object(&directory).unwrap();
        let offer = admin
            .prepare_folder(owner, directory.try_clone().unwrap())
            .unwrap();
        let project = offer.project().to_owned();
        let record = store
            .call(move |mut requests| {
                let mut record = None;
                with_people(|clients, _| {
                    let Client {
                        target, parties, ..
                    } = clients.client(0);
                    let row = Registration {
                        target,
                        gateway_epoch: 0,
                        human_epoch: 0,
                        client_epoch: 0,
                        client_head: *target.client.as_bytes(),
                        components: [parties.gateway, parties.human, parties.client]
                            .into_iter()
                            .flat_map(|h| {
                                h.key_fingerprints()
                                    .into_iter()
                                    .map(move |key| (key, h.id()))
                            })
                            .collect(),
                    };
                    let mut db = Credentials::open(&credentials, Slot(empty_seal())).unwrap();
                    provision(&mut db, &row).unwrap();
                    let mut operator = Operator::new(
                        db,
                        Approval(row),
                        Owner(Arc::new(Directory::pin(&home).unwrap())),
                    );
                    operator.protect(&[personal]).unwrap();
                    operator.approve(target, Scope::Scoped(work)).unwrap();
                    let authority = operator.authority();
                    let exchange = authority.issue(target, parties, None).unwrap();
                    let proof = pair(5)
                        .sign(
                            Context {
                                signer: target.client,
                                epoch: 0,
                                purpose: Purpose::ClientProof,
                            },
                            exchange.document().unwrap(),
                        )
                        .unwrap();
                    let credential = authority.finish(exchange, target, parties, &proof).unwrap();
                    let client = || Client {
                        authority,
                        credential: &credential,
                        target,
                        parties,
                    };
                    let picker = operator.picker();
                    let folders = Folders::new(&picker, client(), &["reports"]).unwrap();
                    let (_, saved) = requests
                        .bind_selected(
                            offer,
                            &folders,
                            &picker,
                            client(),
                            br#"{"chooseFolder":"reports"}"#,
                        )
                        .unwrap();
                    assert!(requests.has_root(saved.project()));
                    record = Some(saved);
                });
                Ok(record.unwrap())
            })
            .await
            .unwrap();
        assert_eq!(record.project(), project);
        assert_eq!(record.chain.last(), Some(&(device, inode.into())));
        assert!(
            admin
                .reoffer_folder(&record, owner, File::open(base.join("work")).unwrap())
                .is_err()
        );
        let retry = admin.reoffer_folder(&record, owner, directory).unwrap();
        assert_eq!(retry.project(), project);
        drop((retry, store, admin));
        worker.join().unwrap();
        fs::remove_dir_all(base).unwrap();
    }
}

#[cfg(all(test, any(target_os = "linux", target_os = "macos")))]
#[tokio::test]
async fn cold_reopen_preserves_history_without_restoring_host_access() {
    use crate::{
        client_proof::tests::enrollment::credentials::council::{with_clients, with_people},
        store::{
            backend::Backend,
            project_admin::{Right, picker::Picker as ProjectPicker},
        },
    };
    use std::{env, fs, os::unix::fs::DirBuilderExt, process::Command};

    // Only the project and session IDs cross the process boundary. In particular
    // the parent has never held a descriptor for the project directory.
    const CHILD: &str = "VIS_TEST_CREATE_COLD_PROJECT";
    let setup = env::var_os(CHILD);
    let base = if let Some(path) = &setup {
        std::path::PathBuf::from(path)
    } else {
        let (_, base) = crate::host::runtime::scratch::create("vis-cold-project-").unwrap();
        let result = Command::new(env::current_exe().unwrap())
            .env(CHILD, &base)
            .args(["--exact", std::thread::current().name().unwrap()])
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        base
    };
    let home = base.join("gateway");
    let reports = base.join("Reports");
    let personal = home.join("personal");
    if setup.is_some() {
        for dir in [&home, &home.join("council"), &personal, &reports] {
            fs::DirBuilder::new().mode(0o700).create(dir).unwrap();
        }
        fs::write(reports.join("report.txt"), "42").unwrap();
    }
    let mut identity = None;
    with_people(|clients, people| identity = Some((clients.client(0).target.gateway, people[0])));
    let (gateway, owner) = identity.unwrap();
    let open = || {
        ProjectAdmin::fixture(
            Backend::Sqlite(home.join("sessions").to_str().unwrap().into()),
            home.clone(),
            gateway,
        )
    };
    let root = reports.to_str().unwrap().to_owned();
    let ids = base.join("ids.json");
    if setup.is_some() {
        let (store, mut admin, worker) = open().await.unwrap();
        admin
            .protect_personal(File::open(&personal).unwrap())
            .await
            .unwrap();
        let (project, session) = store
            .call(move |requests| {
                let db = &requests.0.db;
                let project = db.project_create(&vis_store::NewProject {
                    name: "Reports".into(),
                    root: Some(root.clone()),
                    ..Default::default()
                })?;
                let sid = db.session_create(&vis_store::NewSession {
                    root,
                    title: Some("Weekly review".into()),
                    ..Default::default()
                })?;
                db.session_set_project(&sid, Some(&project.id))?;
                Ok((project.id, sid))
            })
            .await
            .unwrap();
        admin
            .bind_root(&project, File::open(&reports).unwrap())
            .await
            .unwrap();
        let pin = admin
            .grant(owner, &project, vec![(Right::Read, u64::MAX)])
            .await
            .unwrap();
        let id = project.clone();
        store
            .call(move |mut requests| {
                with_clients(|clients| {
                    let mut text = None;
                    requests
                        .file_size(clients.client(0), &id, &pin, "report.txt")
                        .unwrap()
                        .preview(&mut requests, clients.client(0))
                        .unwrap()
                        .publish(&mut requests, clients.client(0), |v| text = Some(v))
                        .unwrap();
                    assert_eq!(text.as_deref(), Some("42"));
                });
                Ok(())
            })
            .await
            .unwrap();
        drop((store, admin));
        worker.join().unwrap();
        serde_json::to_writer(File::create_new(ids).unwrap(), &(project, session)).unwrap();
        return;
    }
    let original = base.join("Original");
    for replaced in [false, true] {
        if replaced {
            fs::rename(&reports, &original).unwrap();
            fs::create_dir(&reports).unwrap();
            fs::write(reports.join("report.txt"), "replacement").unwrap();
        }
        let (project, session): (String, String) =
            serde_json::from_slice(&fs::read(&ids).unwrap()).unwrap();
        let (store, mut admin, worker) = open().await.unwrap();
        admin
            .protect_personal(File::open(&personal).unwrap())
            .await
            .unwrap();
        let expected = root.clone();
        store
            .call(move |mut requests| {
                let saved = requests.0.db.project_get(&project)?.unwrap();
                assert_eq!(saved.root.as_deref(), Some(expected.as_str()));
                let history = requests.0.db.session_get(&session)?.unwrap();
                assert_eq!(history.project_id.as_deref(), Some(project.as_str()));
                assert_eq!(history.title.as_deref(), Some("Weekly review"));
                assert!(!requests.has_root(&project));
                with_clients(|clients| {
                    assert!(
                        ProjectPicker::default()
                            .select(&mut requests, clients.client(0), &project)
                            .is_err()
                    );
                });
                Ok(())
            })
            .await
            .unwrap();
        drop((store, admin));
        worker.join().unwrap();
    }
    assert_eq!(
        fs::read_to_string(original.join("report.txt")).unwrap(),
        "42"
    );
    assert_eq!(
        fs::read_to_string(reports.join("report.txt")).unwrap(),
        "replacement"
    );
    fs::remove_dir_all(base).unwrap();
}
