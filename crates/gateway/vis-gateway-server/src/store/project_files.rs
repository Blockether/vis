//! Read files relative to a host-pinned project directory. No host paths in errors.
use super::{Action, Pin, ProjectAdmin, Requests, StoreError, StoreResult};
use crate::client_proof::{authority::Client, credentials::Approved, enrollment::Target};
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
    project: String,
    pin: Pin,
    relative: String,
    // Keep the original inode alive until publication to prevent ID reuse.
    file: File,
    observed: Snapshot,
}

impl ProjectAdmin {
    /// Only the operator supplies a pre-approved directory handle, before any
    /// grants. Never attach a different directory to existing rights.
    pub(crate) async fn bind_root(&mut self, project: &str, directory: File) -> StoreResult<()> {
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
                let Entry::Vacant(slot) = hosted.roots.entry(project) else {
                    return Err(Error::Closed);
                };
                slot.insert(Some(directory));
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
                *hosted.roots.get_mut(&project).ok_or(Error::Closed)? = None;
                Ok(())
            })
            .await
    }
}

impl Requests<'_> {
    fn root(&self, project: &str) -> Result<&File> {
        self.0
            .hosted
            .as_ref()
            .and_then(|host| host.roots.get(project))
            .and_then(Option::as_ref)
            .ok_or(Error::Closed)
    }

    pub(crate) fn file_size(
        &mut self,
        client: Client<'_, impl Approved>,
        project: &str,
        pin: &Pin,
        relative: &str,
    ) -> Result<FileSize> {
        if relative.contains(['\\', ':', '\0'])
            || relative
                .split('/')
                .any(|part| matches!(part, "" | "." | ".."))
        {
            return Err(Error::Closed);
        }
        let target = client.target;
        self.perform(&client, project, pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let (file, observed) = snapshot(self.root(project)?, relative)?;
        Ok(FileSize {
            target,
            project: project.to_owned(),
            pin: pin.clone(),
            relative: relative.to_owned(),
            file,
            observed,
        })
    }
}

// Bound the scan and the number of descriptors held by an unpublished response.
// This private operation has no cursor: never present a partial page.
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

fn visible_component(name: &str, query: &NameQuery) -> bool {
    !name.contains(['/', '\\', ':'])
        && !name.chars().any(char::is_control)
        && !(matches!(query, NameQuery::Suggest(_)) && name.starts_with('.'))
}

fn scan_names(root: &File, query: &NameQuery) -> Result<Scan> {
    use vis_tools::native::{DirectoryCandidate, directory_candidates};
    let mut directories = Vec::new();
    let mut remaining = SCAN_LIMIT;
    let mut matches = Vec::new();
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
                // A link outside this tree can disappear without changing any
                // scanned directory. Do not prepare suggestions from that set.
                DirectoryCandidate::MultipleLinks(name) => {
                    if matches!(query, NameQuery::Suggest(_)) && visible_component(&name, query) {
                        return Err(Error::Closed);
                    }
                    continue;
                }
            };
            if !visible_component(&name, query) {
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
                if matches.len() == MATCH_LIMIT {
                    return Err(Error::Closed);
                }
                let (file, observed) = snapshot(root, &name)?;
                matches.push(Candidate {
                    rank: match query {
                        NameQuery::Suggest(text) if !text.is_empty() => (rank, depth),
                        _ => (rank, 0),
                    },
                    name,
                    _file: file,
                    observed,
                });
            }
        }
    }
    if DirectoryStamp::read(root)? != root_stamp {
        return Err(Error::Closed);
    }
    matches.sort_unstable_by(|a, b| (a.rank, &a.name).cmp(&(b.rank, &b.name)));
    Ok(Scan {
        root_stamp,
        directories,
        matches,
    })
}

struct Candidate {
    rank: (u8, usize),
    name: String,
    _file: File,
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
        let scan = scan_names(self.root(project)?, &query)?;
        Ok(FileNames {
            target: client.target,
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
    pub(crate) fn publish(
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(Vec<String>),
    ) -> Result<()> {
        if self.target != client.target {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        let root = requests.root(&self.project)?;
        // An external hard link can disappear without changing a scanned directory.
        let current = scan_names(root, &self.query)?;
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
                send(self.scan.matches.into_iter().map(|row| row.name).collect());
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
        if self.target != client.target || self.observed.bytes > limit {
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
            || snapshot(root, &self.relative)?.1 != self.observed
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
        self,
        requests: &mut Requests<'_>,
        client: Client<'_, impl Approved>,
        send: impl FnOnce(u64),
    ) -> Result<()> {
        if self.target != client.target {
            return Err(Error::Closed);
        }
        requests
            .perform(&client, &self.project, &self.pin, Action::Read, || Ok(()))
            .map_err(|_| Error::Closed)?;
        if snapshot(requests.root(&self.project)?, &self.relative)?.1 != self.observed {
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
