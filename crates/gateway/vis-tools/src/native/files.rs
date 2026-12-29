use crate::native::{Scope, file_image};
#[cfg(windows)]
#[path = "files/posix_windows.rs"]
mod posix;
use crate::jail::files::{Authority, Identity};
use crate::native::index;
use crate::shell::wide;
use posix::{
    fd::{AsFd, OwnedFd},
    fs::{self, AtFlags, Dir, FileType, Mode, OFlags, Stat},
    io::Errno,
};
#[cfg(unix)]
use rustix as posix;
#[cfg(unix)]
use std::os::unix::ffi::OsStrExt;
use std::{
    collections::BTreeSet,
    ffi::{OsStr, OsString},
    fs::File,
    io::{self, Read, Write},
    path::{Component, Path, PathBuf},
    sync::{
        Arc, Mutex,
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    task::{Poll, Waker},
    thread,
    time::{Duration, Instant},
};
use vis_contract::{
    PREVIEW_IMAGE_BYTES,
    base64::{base64_decode, base64_encode},
    files::{
        FileKind, FileOpened, FilePreview, FilePreviewImageMediaType, FileStat, FileStatus,
        FileSuggestion, FolderEntry, FolderEntryAccess, FolderListing,
    },
};
use vis_gateway_core::{
    ApiError, Header, Request, Response,
    services::{
        ApiFuture, FileAction, FileCall, FileContent, FileHost, FileReply, FileValue, MediaFile,
    },
};
use vis_policy::Access;

const MAX_READ: u64 = 16 * 1024 * 1024;
/// The bytes of a file that a preview reads.
const PREVIEW_BYTES: u64 = 2 * 1024 * 1024;
/// The most lines that one text preview sends, centered on the named line.
const PREVIEW_LINES: u64 = 10_000;
const NO_LINK: OFlags = OFlags::NOFOLLOW
    .union(OFlags::CLOEXEC)
    .union(OFlags::NONBLOCK);

/// The host selects these paths after authenticating the client. Never give
/// the picker a write grant to a root the client may not change.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct FileGrant {
    pub scope: Scope,
    pub live: Arc<dyn Authority + Send + Sync>,
}

/// `F` must verify the live named SDK lease for `FileCall::Sdk`, and deny a
/// caller without the selected session or the browser's picker grant.
#[expect(
    missing_debug_implementations,
    reason = "trait object fields have no Debug"
)]
pub struct NativeFilesHost<F>(pub F);
mod content;
mod openers;
mod picker;

impl<F> FileHost for NativeFilesHost<F>
where
    F: Fn(&Request, Option<&str>, &FileCall) -> Result<FileGrant, ApiError> + Send + Sync,
{
    fn check_reference<'a>(
        &'a self,
        request: &'a Request,
        session: String,
        path: String,
    ) -> ApiFuture<'a, ()> {
        let grant = (self.0)(request, Some(&session), &FileCall::Content);
        Box::pin(async move { grant?.check_reference(path).await })
    }

    fn content<'a>(
        &'a self,
        request: &'a Request,
        session: String,
        call: FileContent,
    ) -> ApiFuture<'a, Response> {
        let grant = (self.0)(request, Some(&session), &FileCall::Content);
        Box::pin(async move { grant?.content(request, call).await })
    }

    fn files<'a>(
        &'a self,
        request: &'a Request,
        session: Option<String>,
        call: FileCall,
    ) -> ApiFuture<'a, FileReply> {
        let grant = (self.0)(request, session.as_deref(), &call);
        Box::pin(async move { background(move || grant?.dispatch(call)).await })
    }
}

type FileResult = Result<FileReply, ApiError>;

async fn background<T: Send + 'static>(
    work: impl FnOnce() -> Result<T, ApiError> + Send + 'static,
) -> Result<T, ApiError> {
    let pending = Arc::new(Mutex::new((None, None::<Waker>)));
    let signal = Arc::clone(&pending);
    thread::Builder::new()
        .name("vis-gateway-files".into())
        .spawn(move || {
            let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(work))
                .unwrap_or_else(|_| Err(failed()));
            let waiter = {
                let mut slot = signal
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                slot.0 = Some(result);
                slot.1.take()
            };
            if let Some(waiter) = waiter {
                waiter.wake();
            }
        })
        .map_err(|_| failed())?;
    std::future::poll_fn(move |cx| {
        let mut slot = pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(result) = slot.0.take() {
            Poll::Ready(result)
        } else {
            slot.1 = Some(cx.waker().clone());
            Poll::Pending
        }
    })
    .await
}

impl FileGrant {
    /// Check a reference with the same grant as a content request.
    pub async fn check_reference(self, path: String) -> Result<(), ApiError> {
        background(move || {
            self.open_content(&path, false)?;
            if let Ok(resolved) = self.path(&path, Access::Read, false) {
                index::accessed(&resolved);
            }
            Ok(())
        })
        .await
    }

    /// Open a stream with this read grant and the client's range options.
    pub async fn content(self, request: &Request, call: FileContent) -> Result<Response, ApiError> {
        let range = request.headers.get(Header::Range).map(str::to_owned);
        let download = request.is_download()?;
        background(move || self.open_answer(call, range.as_deref(), download))
            .await
            .map(content::Answer::response)
    }

    /// Apply a session read grant, not an SDK write or picker grant.
    pub async fn read_action(self, call: FileCall) -> FileResult {
        background(move || match call {
            FileCall::Preview { .. }
            | FileCall::Open { .. }
            | FileCall::Openers
            | FileCall::Suggest { .. } => self.dispatch(call),
            _ => Err(denied()),
        })
        .await
    }

    /// Use the separate session root picker grant only for directory operations.
    pub async fn pick(self, call: FileCall) -> FileResult {
        background(move || match call {
            FileCall::Browse { .. } | FileCall::CreateFolder { .. } => self.dispatch(call),
            _ => Err(denied()),
        })
        .await
    }

    /// The caller verifies the named SDK lease before issuing this grant.
    pub async fn sdk_action(self, action: FileAction) -> FileResult {
        background(move || self.sdk(action)).await
    }

    fn path(&self, requested: &str, mode: Access, sdk: bool) -> Result<PathBuf, ApiError> {
        if requested.contains('\0') {
            return Err(invalid());
        }
        let path = Path::new(requested);
        let absolute = path.strip_prefix("~").map_or_else(
            |_| self.scope.root.join(path),
            |tail| self.scope.home.join(tail),
        );
        let normalized = real_folders(&lexical(&absolute));
        if sdk
            && (!normalized.starts_with(&self.scope.root)
                || mode == Access::Write && normalized == self.scope.root)
        {
            return Err(denied());
        }
        // Every subsequent directory and final open rejects symlinks, so the
        // policy judges the real folder the open will walk.
        self.authorize(&normalized, mode, None)?;
        Ok(normalized)
    }

    fn authorize(&self, path: &Path, mode: Access, stat: Option<&Stat>) -> Result<(), ApiError> {
        let identity = stat.map(|s| Identity {
            device: s.st_dev as _,
            inode: s.st_ino as _,
        });
        let held = self.live.held(path, identity);
        if self
            .live
            .policy()
            .file_refusal(self.scope.file_scope(), path, mode, held)
            .is_some()
        {
            return Err(denied());
        }
        self.live.gate(mode, path).map_err(|_| denied())
    }

    fn stat(&self, path: &Path, mode: Access) -> Result<Option<Stat>, ApiError> {
        let stat = if path.parent().is_none() {
            fs::stat(path)
        } else {
            match parent(path) {
                Ok((dir, name)) => fs::statat(dir, name, AtFlags::SYMLINK_NOFOLLOW),
                Err(Errno::NOENT) => return Ok(None),
                Err(e) => return Err(sys(e)),
            }
        };
        match stat {
            Ok(stat) => {
                if kind(&stat) == FileType::Symlink {
                    return Err(denied());
                }
                self.authorize(path, mode, Some(&stat))?;
                Ok(Some(stat))
            }
            Err(Errno::NOENT) => Ok(None),
            Err(e) => Err(sys(e)),
        }
    }

    fn read(&self, path: &Path) -> Result<(File, Stat), ApiError> {
        let (dir, name) = parent(path).map_err(sys)?;
        let named = checked_stat(&dir, name)?;
        if kind(&named) != FileType::RegularFile {
            return Err(not_file());
        }
        let fd = fs::openat(dir, name, OFlags::RDONLY | NO_LINK, Mode::empty()).map_err(sys)?;
        let stat = fs::fstat(&fd).map_err(sys)?;
        self.authorize(path, Access::Read, Some(&stat))?;
        if !same(&stat, &named) {
            return Err(failed());
        }
        Ok((File::from(fd), stat))
    }

    fn write(&self, path: &Path, bytes: &[u8], append: bool) -> Result<usize, ApiError> {
        let (dir, name) = parent(path).map_err(sys)?;
        let named = self.stat(path, Access::Write)?;
        if named
            .as_ref()
            .is_some_and(|s| kind(s) != FileType::RegularFile)
        {
            return Err(not_file());
        }
        let flags = NO_LINK
            | OFlags::WRONLY
            | if append {
                OFlags::APPEND
            } else {
                OFlags::empty()
            };
        let flags = if named.is_none() {
            flags | OFlags::CREATE | OFlags::EXCL
        } else {
            flags
        };
        let file = fs::openat(&dir, name, flags, Mode::from_bits_truncate(0o666)).map_err(sys)?;
        let stat = fs::fstat(&file).map_err(sys)?;
        self.authorize(path, Access::Write, Some(&stat))?;
        let current = checked_stat(&dir, name)?;
        if kind(&stat) != FileType::RegularFile
            || !same(&stat, &current)
            || named.as_ref().is_some_and(|s| !same(s, &stat))
        {
            return Err(failed());
        }
        let mut file = File::from(file);
        if !append {
            file.set_len(0).map_err(io_error)?;
        }
        file.write_all(bytes).map_err(io_error)?;
        Ok(bytes.len())
    }

    fn dirs(&self, path: &Path, begin: &Path) -> Result<bool, ApiError> {
        let mut dir = directory(begin).map_err(sys)?;
        let mut resolved = begin.to_owned();
        let mut created = false;
        for part in path.strip_prefix(begin).map_err(|_| denied())?.components() {
            let Component::Normal(name) = part else {
                return Err(denied());
            };
            resolved.push(name);
            dir = match dir_at(&dir, name) {
                Ok(child) => child,
                Err(Errno::NOENT) => {
                    self.authorize(&resolved, Access::Write, None)?;
                    fs::mkdirat(&dir, name, Mode::from_bits_truncate(0o777)).map_err(sys)?;
                    created = true;
                    dir_at(&dir, name).map_err(sys)?
                }
                Err(error) => return Err(sys(error)),
            };
        }
        Ok(created)
    }

    fn dispatch(&self, call: FileCall) -> FileResult {
        match call {
            FileCall::Browse { path } => self
                .browse(picker_path(path.as_deref().unwrap_or_default()))
                .map(FileReply::Listing),
            FileCall::CreateFolder { path, name } => {
                self.create_folder(&path, &name).map(FileReply::Folder)
            }
            FileCall::Preview { path, line } => self.preview(&path, line),
            FileCall::Open { path, editor, line } => self
                .open_editor(&path, editor.as_deref(), line)
                .map(FileReply::Opened),
            FileCall::Openers => Ok(FileReply::Openers(openers::list())),
            FileCall::Suggest {
                folder: Some(folder),
                hidden,
                limit,
                ..
            } => self
                .folder_rows(&folder, hidden, limit)
                .map(FileReply::Suggestions),
            FileCall::Suggest {
                folder: None,
                query,
                hidden,
                limit,
                now_ms,
            } => Ok(FileReply::Suggestions(
                self.suggest(&query, limit, now_ms, hidden),
            )),
            FileCall::Sdk(call) => self.sdk(call),
            FileCall::Content => Err(invalid()),
        }
    }

    /// Remove one file or empty folder. False when it does not exist.
    fn remove(&self, path: &Path) -> Result<bool, ApiError> {
        let Some(stat) = self.stat(path, Access::Write)? else {
            return Ok(false);
        };
        let (dir, name) = parent(path).map_err(sys)?;
        if !same(&stat, &checked_stat(&dir, name)?) {
            return Err(failed());
        }
        let flags = if kind(&stat) == FileType::Directory {
            AtFlags::REMOVEDIR
        } else {
            AtFlags::empty()
        };
        fs::unlinkat(dir, name, flags).map_err(sys)?;
        index::changed(&[path.to_owned()]);
        Ok(true)
    }

    fn rename(&self, from: &Path, to: &Path) -> Result<(), ApiError> {
        let src = self.stat(from, Access::Write)?.ok_or_else(missing)?;
        let dst = self.stat(to, Access::Write)?;
        let ((dir, name), (dest, target)) = (parent(from).map_err(sys)?, parent(to).map_err(sys)?);
        if !same(&src, &checked_stat(&dir, name)?) {
            return Err(failed());
        }
        match (dst, fs::statat(&dest, target, AtFlags::SYMLINK_NOFOLLOW)) {
            (Some(before), Ok(after)) if same(&before, &after) => (),
            (None, Err(Errno::NOENT)) => (),
            _ => return Err(failed()),
        }
        fs::renameat(dir, name, dest, target).map_err(sys)?;
        index::changed(&[from.to_owned(), to.to_owned()]);
        Ok(())
    }

    fn sdk(&self, call: FileAction) -> FileResult {
        let value = self.sdk_value(call)?;
        Ok(FileReply::Sdk { value })
    }

    fn sdk_value(&self, call: FileAction) -> Result<FileValue, ApiError> {
        let read = |p: &str| self.path(p, Access::Read, true);
        let write = |p: &str| self.path(p, Access::Write, true);
        Ok(match call {
            FileAction::Read { path, encoding } => {
                let (file, _) = self.read(&read(&path)?)?;
                let bytes = bounded(file, MAX_READ)?;
                FileValue::Text(match encoding.as_deref() {
                    None => base64_encode(&bytes),
                    Some(name) => decode(name, &bytes)?,
                })
            }
            FileAction::Write {
                path,
                data,
                base64,
                append,
            } => {
                let bytes = if base64 {
                    base64_decode(&data).ok_or_else(invalid)?
                } else {
                    data.into_bytes()
                };
                let path = write(&path)?;
                let written = self.write(&path, &bytes, append)?;
                index::changed(&[path]);
                FileValue::Count(wide(written))
            }
            FileAction::List(path) => {
                let path = read(&path)?;
                let dir = directory(&path).map_err(sys)?;
                self.authorize(&path, Access::Read, Some(&fs::fstat(&dir).map_err(sys)?))?;
                let names = entries(&dir)?;
                let names = names.iter().map(|name| name.to_string_lossy().into_owned());
                FileValue::Names(names.collect())
            }
            FileAction::Stat(path) => {
                let stat = self.stat(&read(&path)?, Access::Read)?;
                stat.map_or(FileValue::Nothing, |stat| FileValue::Stat(stat_row(&stat)))
            }
            FileAction::Exists(path) => {
                FileValue::Done(self.stat(&read(&path)?, Access::Read)?.is_some())
            }
            FileAction::Mkdir(path) => {
                let path = write(&path)?;
                let is_made = self.dirs(&path, &self.scope.root)?;
                index::changed(&[path]);
                FileValue::Done(is_made)
            }
            FileAction::Remove(path) => FileValue::Done(self.remove(&write(&path)?)?),
            FileAction::Copy { from, to } => {
                FileValue::Count(self.copy(&read(&from)?, &write(&to)?)?)
            }
            FileAction::Move { from, to } => {
                self.rename(&write(&from)?, &write(&to)?)?;
                FileValue::Nothing
            }
        })
    }

    /// Copy a file, and give its size. A copy to itself changes nothing.
    fn copy(&self, from: &Path, to: &Path) -> Result<u64, ApiError> {
        let (file, stat) = self.read(from)?;
        if self
            .stat(to, Access::Write)?
            .is_some_and(|s| same(&s, &stat))
        {
            return Ok(size(&stat));
        }
        let written = self.write(to, &bounded(file, MAX_READ)?, false)?;
        index::changed(&[to.to_owned()]);
        Ok(wide(written))
    }

    fn picker_spelling(&self, path: &str) -> Result<PathBuf, ApiError> {
        let path = picker_path(path);
        if path.contains('\0') {
            return Err(invalid());
        }
        let path = Path::new(path);
        Ok(if let Ok(tail) = path.strip_prefix("~") {
            self.scope.home.join(tail)
        } else {
            self.scope.root.join(path)
        })
    }

    fn picker_real(&self, path: &Path, mode: Access) -> Result<PathBuf, ApiError> {
        // Check the spelling and the real target. Opens below do not follow
        // links again, so a change to the alias cannot redirect an operation.
        self.authorize(&lexical(path), mode, None)?;
        let real = canonical(path).map_err(|error| {
            Errno::from_io_error(&error).map_or_else(failed, |e| browse_error(path, e))
        })?;
        if real != path {
            self.authorize(&real, mode, None)?;
        }
        Ok(real)
    }

    fn picker_dir(&self, path: &Path) -> Result<(OwnedFd, PathBuf), ApiError> {
        let real = self.picker_real(path, Access::Read)?;
        let dir = directory(&real).map_err(|e| browse_error(path, e))?;
        self.authorize(&real, Access::Read, Some(&fs::fstat(&dir).map_err(sys)?))?;
        Ok((dir, real))
    }

    fn create_folder(&self, path: &str, name: &str) -> Result<FolderEntry, ApiError> {
        let root = self.picker_spelling(path)?;
        let (dir, real) = self.picker_dir(&root)?;
        let spelling = root.join(name);
        let child = real.join(name);
        let named = lexical(&spelling);
        for access in [Access::Read, Access::Write] {
            self.authorize(&named, access, None)?;
            self.authorize(&child, access, None)?;
        }
        let failure = || {
            ApiError::new(400, "mkdir-failed", "could not create that folder")
                .public("could not create that folder")
                .detail(|error| error.path = Some(spelling.display().to_string()))
        };
        match fs::mkdirat(&dir, name, Mode::from_bits_truncate(0o777)) {
            Ok(()) | Err(Errno::EXIST) => {
                // Resolve from the checked parent, not the original alias. An
                // existing directory link is an idempotent picker result.
                let (fd, target) = self
                    .picker_dir(&child)
                    .map_err(|e| if e.status == 404 { failure() } else { e })?;
                self.authorize(&target, Access::Write, Some(&fs::fstat(&fd).map_err(sys)?))?;
                self.picker_entry(&spelling, &target, &fd)
            }
            Err(_) => Err(failure()),
        }
    }

    fn picker_entry(
        &self,
        path: &Path,
        real: &Path,
        dir: &OwnedFd,
    ) -> Result<FolderEntry, ApiError> {
        let branch = self
            .picker_real(&real.join(".git/HEAD"), Access::Read)
            .ok()
            .and_then(|path| self.read(&path).ok())
            .and_then(|(file, _)| bounded(file, 8192).ok())
            .and_then(|bytes| String::from_utf8(bytes).ok())
            .and_then(|line| {
                let line = line.trim();
                if line.is_empty() {
                    None
                } else {
                    Some(
                        line.strip_prefix("ref: refs/heads/")
                            .map_or_else(|| line.chars().take(7).collect(), str::to_owned),
                    )
                }
            });
        Ok(FolderEntry {
            entry_count: Some(wide(entries(dir)?.len())),
            is_repo: branch.is_some(),
            branch,
            access: None,
            ..pending(path)
        })
    }

    fn browse(&self, path: &str) -> Result<FolderListing, ApiError> {
        self.browse_within(path, BROWSE_WAIT, probe_entry)
    }

    /// List `path`. A child that does not answer within `wait` comes back as
    /// `access: "pending"`: macOS holds the open of a protected folder until a
    /// person answers its privacy prompt, and one such folder must not hold the list.
    fn browse_within(
        &self,
        path: &str,
        wait: Duration,
        probe: Probe,
    ) -> Result<FolderListing, ApiError> {
        let path = self.picker_spelling(path)?;
        let (dir, real) = self.picker_dir(&path)?;
        let mut names = entries(&dir)?;
        names.sort_by_key(|name| name.to_string_lossy().to_lowercase());
        let jobs: Vec<_> = names
            .into_iter()
            .filter(|name| is_pickable(name))
            .map(|name| (path.join(&name), real.join(name)))
            .filter(|(shown, _)| self.authorize(&lexical(shown), Access::Read, None).is_ok())
            .collect();
        let grant = Arc::new(FileGrant {
            scope: self.scope.clone(),
            live: Arc::clone(&self.live),
        });
        let mut entries: Vec<_> = probe_all(&grant, jobs, wait, probe)
            .into_iter()
            .flatten()
            .take(BROWSE_ROWS + 1)
            .collect();
        let is_truncated = entries.len() > BROWSE_ROWS;
        entries.truncate(BROWSE_ROWS);
        Ok(FolderListing {
            parent: path.parent().map(shown),
            home: shown(&self.scope.home),
            path: shown(&path),
            is_truncated,
            entries,
        })
    }

    fn preview(&self, path: &str, line: u64) -> FileResult {
        let path = self.path(path, Access::Read, false)?;
        let (file, stat) = self.read(&path)?;
        let mut data = Vec::new();
        file.take(PREVIEW_BYTES)
            .read_to_end(&mut data)
            .map_err(io_error)?;
        let size = size(&stat);
        if let Some(media_type) = file_image(&data).and_then(FilePreviewImageMediaType::from_wire) {
            if size > PREVIEW_IMAGE_BYTES {
                return Err(ApiError::new(
                    413,
                    "image-too-large",
                    "that picture is too large to preview",
                )
                .detail(|error| error.path = Some(path.display().to_string())));
            }
            // Reopen with the same authority and descriptor checks.
            let (file, next) = self.read(&path)?;
            if !same(&stat, &next) {
                return Err(failed());
            }
            let data = bounded(file, PREVIEW_IMAGE_BYTES)?;
            return Ok(FileReply::Preview(FilePreview::Image {
                path: shown(&path),
                media_type,
                size_bytes: wide(data.len()),
                data: base64_encode(&data),
            }));
        }
        if let Some(media_type) = content::media(data.get(..4096).unwrap_or(data.as_slice())) {
            return Ok(FileReply::Media(MediaFile {
                path: shown(&path),
                media_type: media_type.to_owned(),
                size_bytes: size,
            }));
        }
        if data.iter().take(4096).any(|byte| *byte == 0) {
            return Ok(FileReply::Preview(FilePreview::Binary {
                path: shown(&path),
                size_bytes: size,
            }));
        }
        let window = text_window(shown(&path), &data, line, size);
        Ok(FileReply::Preview(window))
    }
}

/// The lines around `line`. `data` is the start of a file of `size` bytes.
fn text_window(path: String, data: &[u8], line: u64, size: u64) -> FilePreview {
    let text = String::from_utf8_lossy(data);
    let text = text.replace("\r\n", "\n").replace('\r', "\n");
    let first = line.saturating_sub(PREVIEW_LINES / 2).max(1);
    let skip = usize::try_from(first - 1).unwrap_or(usize::MAX);
    let take = usize::try_from(PREVIEW_LINES).unwrap_or(usize::MAX);
    let mut rows = text.lines().skip(skip);
    let lines = rows.by_ref().take(take);
    let lines = lines.map(|row| row.chars().take(2000).collect()).collect();
    // Cut when lines lie before or after the window, or the byte cap stopped the read.
    let is_truncated = first > 1 || rows.next().is_some() || size > PREVIEW_BYTES;
    FilePreview::Text {
        path,
        line,
        first_line: first,
        lines,
        is_truncated,
        size_bytes: size,
    }
}

fn bounded(file: File, max: u64) -> Result<Vec<u8>, ApiError> {
    let mut bytes = Vec::new();
    file.take(max + 1)
        .read_to_end(&mut bytes)
        .map_err(io_error)?;
    if wide(bytes.len()) > max {
        return Err(ApiError::new(
            413,
            "payload-too-large",
            "The file is too large for this operation.",
        ));
    }
    Ok(bytes)
}
fn decode(name: &str, bytes: &[u8]) -> Result<String, ApiError> {
    let value = match name.to_ascii_lowercase().as_str() {
        "utf-8" | "utf8" => String::from_utf8_lossy(bytes).into_owned(),
        "iso-8859-1" | "latin1" => bytes.iter().map(|&b| char::from(b)).collect(),
        "ascii" | "us-ascii" => bytes
            .iter()
            .map(|&b| if b.is_ascii() { char::from(b) } else { '�' })
            .collect(),
        _ => return Err(invalid()),
    };
    Ok(value)
}
fn parent(path: &Path) -> Result<(OwnedFd, &OsStr), Errno> {
    Ok((
        directory(path.parent().ok_or(Errno::INVAL)?)?,
        path.file_name().ok_or(Errno::INVAL)?,
    ))
}
#[cfg(unix)]
fn canonical(path: &Path) -> io::Result<PathBuf> {
    path.canonicalize()
}
/// The policy and the client use plain drive paths, not verbatim paths.
#[cfg(windows)]
fn canonical(path: &Path) -> io::Result<PathBuf> {
    let real = path.canonicalize()?;
    let text = real.to_string_lossy();
    Ok(match text.strip_prefix(r"\\?\") {
        Some(rest) if rest.as_bytes().get(1) == Some(&b':') => PathBuf::from(rest),
        _ => real,
    })
}
#[cfg(unix)]
fn root(parts: &mut std::path::Components<'_>) -> Result<OwnedFd, Errno> {
    if parts.next() != Some(Component::RootDir) {
        return Err(Errno::INVAL);
    }
    fs::open(
        "/",
        OFlags::RDONLY | OFlags::DIRECTORY | NO_LINK,
        Mode::empty(),
    )
}
/// Open the root of a local drive. A network share has no file host.
#[cfg(windows)]
fn root(parts: &mut std::path::Components<'_>) -> Result<OwnedFd, Errno> {
    use std::path::Prefix;
    let (Some(Component::Prefix(prefix)), Some(Component::RootDir)) = (parts.next(), parts.next())
    else {
        return Err(Errno::INVAL);
    };
    if !matches!(prefix.kind(), Prefix::Disk(_) | Prefix::VerbatimDisk(_)) {
        return Err(Errno::INVAL);
    }
    fs::open(
        Path::new(prefix.as_os_str()).join(Component::RootDir),
        OFlags::RDONLY | OFlags::DIRECTORY | NO_LINK,
        Mode::empty(),
    )
}
#[cfg(unix)]
fn entry_name(entry: &fs::DirEntry) -> OsString {
    OsStr::from_bytes(entry.file_name().to_bytes()).to_owned()
}
#[cfg(windows)]
fn entry_name(entry: &fs::DirEntry) -> OsString {
    entry.os_name()
}
/// How long a listing waits for its slowest folder.
const BROWSE_WAIT: Duration = Duration::from_millis(1500);
/// The most folders of one listing.
const BROWSE_ROWS: usize = 400;
/// Folders read at once. A held folder blocks its reader, so the others go on.
const BROWSE_READERS: usize = 8;
/// Folders whose read still waits, so a new listing does not start a second read.
static PROBING: Mutex<BTreeSet<PathBuf>> = Mutex::new(BTreeSet::new());

type Probe = fn(&FileGrant, &Path, &Path) -> Option<FolderEntry>;

/// A folder whose read has not answered yet.
fn pending(path: &Path) -> FolderEntry {
    let name = path.file_name().unwrap_or_default();
    let name = name.to_string_lossy().into_owned();
    FolderEntry {
        access: Some(FolderEntryAccess::Pending),
        ..FolderEntry::new(name, shown(path), None, false)
    }
}

/// A path as clients get it.
fn shown(path: &Path) -> String {
    path.to_string_lossy().into_owned()
}

/// Whether the picker lists a child. A row holds its path as text.
fn is_pickable(name: &OsStr) -> bool {
    name.to_str().is_some_and(|name| !name.starts_with('.'))
}

/// One folder row, or `None` when the child is no folder the picker may show.
fn probe_entry(grant: &FileGrant, shown: &Path, real: &Path) -> Option<FolderEntry> {
    let (dir, target) = grant.picker_dir(real).ok()?;
    grant.picker_entry(shown, &target, &dir).ok()
}

/// A folder row as a reader answers it.
#[derive(Clone)]
enum Row {
    /// No answer yet, or an earlier listing still waits on this folder.
    Pending,
    /// The row, or `None` when the child is no folder the picker may show.
    Read(Option<FolderEntry>),
}

/// Read one folder, unless an earlier listing still waits on it.
fn read_folder(grant: &FileGrant, shown: &Path, real: &Path, probe: Probe) -> Row {
    let lock = || {
        PROBING
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    };
    if !lock().insert(real.to_owned()) {
        return Row::Pending;
    }
    let row = probe(grant, shown, real);
    lock().remove(real);
    Row::Read(row)
}

/// Take the next folder until none is left, and send each answer.
fn read_folders(
    grant: &FileGrant,
    jobs: &[(PathBuf, PathBuf)],
    next: &AtomicUsize,
    sender: &mpsc::Sender<(usize, Row)>,
    probe: Probe,
) {
    loop {
        let index = next.fetch_add(1, Ordering::Relaxed);
        let Some((shown, real)) = jobs.get(index) else {
            return;
        };
        if sender
            .send((index, read_folder(grant, shown, real, probe)))
            .is_err()
        {
            return;
        }
    }
}

/// Probe each `(shown, real)` pair on a few readers; rows keep their order.
fn probe_all(
    grant: &Arc<FileGrant>,
    jobs: Vec<(PathBuf, PathBuf)>,
    wait: Duration,
    probe: Probe,
) -> Vec<Option<FolderEntry>> {
    let now = Instant::now();
    let deadline = now.checked_add(wait).unwrap_or(now);
    let jobs = Arc::new(jobs);
    let next = Arc::new(AtomicUsize::new(0));
    let (sender, answers) = mpsc::channel::<(usize, Row)>();
    for _ in 0..BROWSE_READERS.min(jobs.len()) {
        let (grant, jobs, next, sender) = (
            Arc::clone(grant),
            Arc::clone(&jobs),
            Arc::clone(&next),
            sender.clone(),
        );
        let reader = thread::Builder::new()
            .name("vis-gateway-browse".into())
            .spawn(move || read_folders(&grant, &jobs, &next, &sender, probe));
        // A reader that cannot start leaves its folders to the others or pending.
        if reader.is_err() {
            break;
        }
    }
    drop(sender);
    let mut rows = vec![Row::Pending; jobs.len()];
    while let Some(left) = deadline.checked_duration_since(Instant::now()) {
        let Ok((index, answer)) = answers.recv_timeout(left) else {
            break;
        };
        if let Some(slot) = rows.get_mut(index) {
            *slot = answer;
        }
    }
    rows.into_iter()
        .zip(jobs.iter())
        .map(|(row, (shown, _))| match row {
            Row::Read(row) => row,
            Row::Pending => Some(pending(shown)),
        })
        .collect()
}

fn directory(path: &Path) -> Result<OwnedFd, Errno> {
    let mut parts = path.components();
    let mut dir = root(&mut parts)?;
    for component in parts {
        let Component::Normal(name) = component else {
            return Err(Errno::INVAL);
        };
        if fs::statat(&dir, name, AtFlags::SYMLINK_NOFOLLOW)
            .is_ok_and(|s| kind(&s) == FileType::Symlink)
        {
            return Err(Errno::LOOP);
        }
        dir = dir_at(dir, name)?;
    }
    Ok(dir)
}
fn dir_at(dir: impl AsFd, name: &OsStr) -> Result<OwnedFd, Errno> {
    fs::openat(
        dir,
        name,
        OFlags::RDONLY | OFlags::DIRECTORY | NO_LINK,
        Mode::empty(),
    )
}
#[cfg(unix)]
#[derive(Debug)]
pub enum DirectoryCandidate {
    Directory(String),
    Regular(String),
    MultipleLinks(String),
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
impl DirectoryCandidate {
    /// Stream possible directories, retaining only selections made by the caller.
    /// The caller must verify that each selection is a permitted directory.
    pub fn select_directories<T>(
        root: &File,
        limit: usize,
        mut select: impl FnMut(&str) -> Option<T>,
    ) -> io::Result<Vec<T>> {
        let mut selected = Vec::new();
        for entry in candidate_stream(root)? {
            let entry = entry?;
            if !matches!(entry.file_type(), FileType::Directory | FileType::Unknown) {
                continue;
            }
            let Ok(name) = entry.file_name().to_str() else {
                continue;
            };
            if name.starts_with('.') {
                continue;
            }
            let Some(value) = select(name) else {
                continue;
            };
            if selected.len() == limit {
                return Err(io::ErrorKind::InvalidData.into());
            }
            selected.push(value);
        }
        Ok(selected)
    }
}

#[cfg(unix)]
fn candidate_stream(root: &File) -> io::Result<Dir> {
    // Dir::read_from copies O_PATH on Linux. Get a readable stream for this
    // exact directory without resolving its name again.
    let stream = fs::openat(
        root,
        ".",
        OFlags::RDONLY | OFlags::DIRECTORY | OFlags::CLOEXEC,
        Mode::empty(),
    )?;
    Ok(Dir::new(stream)?)
}

/// Count every raw entry against the caller's shared scan budget.
/// Callers must still check confinement and authorization before disclosing names.
#[cfg(unix)]
pub fn directory_candidates(
    root: &File,
    remaining: &mut usize,
) -> io::Result<Vec<DirectoryCandidate>> {
    let mut names = Vec::new();
    for entry in candidate_stream(root)? {
        *remaining = remaining.checked_sub(1).ok_or(io::ErrorKind::InvalidData)?;
        let entry = entry?;
        let name = entry.file_name();
        let Ok(text) = name.to_str() else { continue };
        if matches!(text, "." | "..") {
            continue;
        }
        let stat = fs::statat(root, name, AtFlags::SYMLINK_NOFOLLOW)?;
        match kind(&stat) {
            FileType::Directory => names.push(DirectoryCandidate::Directory(text.to_owned())),
            FileType::RegularFile if stat.st_nlink == 1 => {
                names.push(DirectoryCandidate::Regular(text.to_owned()))
            }
            FileType::RegularFile => names.push(DirectoryCandidate::MultipleLinks(text.to_owned())),
            _ => (),
        }
    }
    Ok(names)
}

fn entries(dir: impl AsFd) -> Result<Vec<OsString>, ApiError> {
    let mut entries = Vec::new();
    let mut dir = Dir::read_from(dir).map_err(sys)?;
    while let Some(entry) = dir.read() {
        let name = entry_name(&entry.map_err(sys)?);
        if name != "." && name != ".." {
            entries.push(name);
        }
    }
    Ok(entries)
}
fn checked_stat(dir: impl AsFd, name: &OsStr) -> Result<Stat, ApiError> {
    let stat = fs::statat(dir, name, AtFlags::SYMLINK_NOFOLLOW).map_err(sys)?;
    if kind(&stat) == FileType::Symlink {
        return Err(denied());
    }
    Ok(stat)
}
fn same(a: &Stat, b: &Stat) -> bool {
    (a.st_dev, a.st_ino) == (b.st_dev, b.st_ino)
}
fn kind(s: &Stat) -> FileType {
    FileType::from_raw_mode(s.st_mode)
}
fn size(stat: &Stat) -> u64 {
    u64::try_from(stat.st_size).unwrap_or_default()
}
fn stat_row(stat: &Stat) -> FileStat {
    FileStat {
        kind: match kind(stat) {
            FileType::Directory => FileKind::Directory,
            FileType::RegularFile => FileKind::File,
            _ => FileKind::Other,
        },
        size: size(stat),
        mtime: stat.st_mtime as f64 + (stat.st_mtime_nsec / 1_000_000) as f64 / 1000.0,
    }
}
fn io_error(error: io::Error) -> ApiError {
    Errno::from_io_error(&error).map_or_else(failed, sys)
}
/// Resolve symlinked folders, such as macOS `/tmp`, but keep a final file name:
/// a symlinked file stays refused.
fn real_folders(path: &Path) -> PathBuf {
    if let Ok(real) = canonical(path)
        && real.is_dir()
    {
        return real;
    }
    match (path.parent(), path.file_name()) {
        (Some(dir), Some(name)) => {
            canonical(dir).map_or_else(|_| path.to_owned(), |dir| dir.join(name))
        }
        _ => path.to_owned(),
    }
}
fn lexical(path: &Path) -> PathBuf {
    let mut result = PathBuf::new();
    for component in path.components() {
        if component == Component::ParentDir {
            result.pop();
        } else {
            result.push(component.as_os_str());
        }
    }
    result
}

fn picker_path(path: &str) -> &str {
    match path.trim() {
        "" => "~",
        path => path,
    }
}

fn browse_error(path: &Path, error: Errno) -> ApiError {
    match error {
        Errno::NOENT | Errno::NOTDIR => ApiError::new(404, "not-a-directory", "no such directory"),
        Errno::ACCESS => ApiError::new(
            403,
            "directory-unreadable",
            "that directory is not readable",
        ),
        other => return sys(other),
    }
    .detail(|error| error.path = Some(path.display().to_string()))
}

fn sys(error: Errno) -> ApiError {
    match error {
        Errno::PERM | Errno::ACCESS | Errno::LOOP => denied(),
        Errno::NOENT => missing(),
        _ => failed(),
    }
}
pub(crate) fn denied() -> ApiError {
    let message = "The SDK caller does not have permission for this operation.";
    ApiError::new(403, "permission-denied", message).public(message)
}
fn missing() -> ApiError {
    ApiError::new(404, "file-not-found", "SDK request refused")
}
fn not_file() -> ApiError {
    ApiError::new(404, "not-a-file", "SDK request refused")
}
fn failed() -> ApiError {
    ApiError::new(409, "file-operation-failed", "SDK request refused")
}
fn invalid() -> ApiError {
    ApiError::new(400, "invalid-request", "Check the SDK request arguments.")
}

#[cfg(all(test, unix))]
mod preview_tests {
    use super::*;
    use serde_json::json;
    use vis_policy::Policy;

    struct Open;
    impl Authority for Open {
        fn policy(&self) -> Arc<Policy> {
            Arc::default()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
    }

    #[test]
    fn sdk_expands_home_before_checking_the_project_boundary() {
        let root = PathBuf::from("/home/user/repo");
        let grant = FileGrant {
            scope: Scope {
                session: "s".into(),
                namespace: vis_contract::worker::Namespace("s".into()),
                root: root.clone(),
                scratch: None,
                home: PathBuf::from("/home/user"),
            },
            live: Arc::new(Open),
        };
        let resolve = |path| grant.path(path, Access::Read, true);
        assert_eq!(resolve("~/repo/file").unwrap(), root.join("file"));
        assert_eq!(resolve("~name").unwrap(), root.join("~name"));
        assert!(resolve("~").is_err());
        assert!(resolve("~/repo/../other").is_err());
        assert!(grant.path("~/repo", Access::Write, true).is_err());
    }

    /// Allow only paths under one real folder, as a session rule for `/private/tmp` does.
    struct Only(PathBuf);
    impl Authority for Only {
        fn policy(&self) -> Arc<Policy> {
            Arc::default()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: Access, path: &Path) -> Result<(), String> {
            if path.starts_with(&self.0) {
                Ok(())
            } else {
                Err("outside".into())
            }
        }
    }

    // Regression: on macOS the file panel refused /tmp/x although the session
    // may read /private/tmp, because /tmp is a symlink.
    #[test]
    fn a_symlinked_folder_reads_under_its_real_rule() {
        let temp = std::env::temp_dir().join(format!("vis-alias-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&temp);
        std::fs::create_dir_all(temp.join("real")).unwrap();
        let temp = temp.canonicalize().unwrap();
        let real = temp.join("real");
        std::fs::write(real.join("file.py"), "print(1)\n").unwrap();
        std::os::unix::fs::symlink(&real, temp.join("alias")).unwrap();
        std::os::unix::fs::symlink(real.join("file.py"), real.join("link.py")).unwrap();
        let grant = FileGrant {
            scope: Scope {
                session: "s".into(),
                namespace: vis_contract::worker::Namespace("s".into()),
                root: temp.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Only(real.clone())),
        };
        let at = |name: &str| temp.join(name).to_string_lossy().into_owned();
        let preview = json!(grant.preview(&at("alias/file.py"), 1).unwrap());
        assert_eq!(preview["lines"][0], "print(1)");
        assert!(grant.open_content(&at("alias/file.py"), true).is_ok());
        assert!(grant.preview(&at("alias/link.py"), 1).is_err());
        std::fs::remove_dir_all(&temp).unwrap();
    }

    fn numbered(count: u64) -> String {
        (1..=count).map(|n| format!("line {n}\n")).collect()
    }

    // Regression: the preview sent 400 lines and said nothing about the rest.
    #[test]
    fn a_preview_holds_the_whole_file_and_marks_a_cut_window() {
        let temp = std::env::temp_dir().join(format!("vis-preview-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&temp);
        std::fs::create_dir_all(&temp).unwrap();
        let temp = temp.canonicalize().unwrap();
        std::fs::write(temp.join("short.rs"), numbered(1_000)).unwrap();
        std::fs::write(temp.join("long.rs"), numbered(PREVIEW_LINES + 10)).unwrap();
        let grant = FileGrant {
            scope: Scope {
                session: "s".into(),
                namespace: vis_contract::worker::Namespace("s".into()),
                root: temp.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Open),
        };
        let path = |name: &str| temp.join(name).to_string_lossy().into_owned();

        let preview = |name: &str, line| json!(grant.preview(&path(name), line).unwrap());
        let short = preview("short.rs", 1);
        assert_eq!(short["lines"].as_array().unwrap().len(), 1_000);
        assert_eq!(short["is_truncated"], false);

        let long = preview("long.rs", 1);
        assert_eq!(
            long["lines"].as_array().unwrap().len() as u64,
            PREVIEW_LINES
        );
        assert_eq!(long["is_truncated"], true);

        let end = preview("long.rs", PREVIEW_LINES + 10);
        assert_eq!(end["first_line"], PREVIEW_LINES / 2 + 10);
        assert_eq!(end["is_truncated"], true);
        std::fs::remove_dir_all(&temp).unwrap();
    }

    // The contract gave one limit for a picture and the code had a smaller one of its own.
    #[test]
    fn a_picture_previews_up_to_the_limit_of_the_contract() {
        let temp = std::env::temp_dir().join(format!("vis-picture-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&temp);
        std::fs::create_dir_all(&temp).unwrap();
        let temp = temp.canonicalize().unwrap();
        let grant = FileGrant {
            scope: Scope {
                session: "s".into(),
                namespace: vis_contract::worker::Namespace("s".into()),
                root: temp.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Open),
        };
        let path = temp.join("shot.png");
        let shown = path.to_string_lossy().into_owned();
        std::fs::write(&path, b"\x89PNG\r\n\x1a\n").unwrap();
        let sized = |bytes| {
            let file = File::options().write(true).open(&path).unwrap();
            file.set_len(bytes).unwrap();
            grant.preview(&shown, 1)
        };
        assert!(matches!(
            sized(PREVIEW_IMAGE_BYTES),
            Ok(FileReply::Preview(FilePreview::Image { size_bytes, .. })) if size_bytes == PREVIEW_IMAGE_BYTES
        ));
        assert_eq!(sized(PREVIEW_IMAGE_BYTES + 1).err().unwrap().status, 413);
        std::fs::remove_dir_all(&temp).unwrap();
    }

    // A row holds the path as text. A name that is not text stopped the whole listing.
    #[cfg(unix)]
    #[test]
    fn the_picker_skips_a_folder_name_that_is_not_text() {
        for (name, shown) in [(&b"src"[..], true), (b".git", false), (b"\xff", false)] {
            assert_eq!(is_pickable(OsStr::from_bytes(name)), shown, "{name:?}");
        }
    }

    fn held(grant: &FileGrant, shown: &Path, real: &Path) -> Option<FolderEntry> {
        if shown.ends_with("held") {
            thread::sleep(Duration::from_secs(3));
        }
        probe_entry(grant, shown, real)
    }

    // Regression: one folder that macOS held for a privacy prompt kept the
    // whole picker on "Reading folders..." until a person answered on the Mac.
    #[test]
    fn a_held_folder_is_pending_and_the_rest_list_at_once() {
        let temp = std::env::temp_dir().join(format!("vis-browse-{}", std::process::id()));
        std::fs::remove_dir_all(&temp).ok();
        for name in ["alpha", "held", "omega/inside"] {
            std::fs::create_dir_all(temp.join(name)).unwrap();
        }
        let temp = temp.canonicalize().unwrap();
        let grant = FileGrant {
            scope: Scope {
                session: "s".into(),
                namespace: vis_contract::worker::Namespace("s".into()),
                root: temp.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Open),
        };
        let at = temp.to_string_lossy().into_owned();
        for _ in 0..2 {
            // The second listing finds the first read still held and does not wait again.
            let started = Instant::now();
            let listing = grant
                .browse_within(&at, Duration::from_millis(300), held)
                .unwrap();
            assert!(started.elapsed() < Duration::from_secs(2));
            let rows = listing.entries;
            let names: Vec<_> = rows.iter().map(|row| row.name.as_str()).collect();
            assert_eq!(names, ["alpha", "held", "omega"]);
            assert_eq!(rows[1].access, Some(FolderEntryAccess::Pending));
            assert_eq!(rows[1].entry_count, None);
            assert_eq!(rows[2].entry_count, Some(1));
            assert_eq!(rows[2].access, None);
        }
        std::fs::remove_dir_all(&temp).unwrap();
    }
}
