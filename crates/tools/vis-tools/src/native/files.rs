use crate::native::{Scope, file_image};
use base64::{Engine as _, engine::general_purpose::STANDARD};
#[cfg(windows)]
#[path = "files/posix_windows.rs"]
mod posix;
use crate::native::index;
use posix::{
    fd::{AsFd, OwnedFd},
    fs::{self, AtFlags, Dir, FileType, Mode, OFlags, Stat},
    io::Errno,
};
#[cfg(unix)]
use rustix as posix;
use serde_json::{Value, json};
#[cfg(unix)]
use std::os::unix::ffi::OsStrExt;
use std::{
    ffi::{OsStr, OsString},
    fs::File,
    io::{self, Read, Write},
    path::{Component, Path, PathBuf},
    sync::{Arc, Mutex},
    task::{Poll, Waker},
    thread,
};
use vis_core::{
    ApiError, Request, Response,
    services::{ApiFuture, FileAction, FileCall, FileContent, FileHost},
};
use vis_guest::jail::files::{Authority, Identity};
use vis_policy::Access;

const MAX_READ: u64 = 16 * 1024 * 1024;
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
    F: Fn(&Request, Option<&str>, &FileCall) -> Result<FileGrant, ApiError>,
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
    ) -> ApiFuture<'a, Value> {
        let grant = (self.0)(request, session.as_deref(), &call);
        Box::pin(async move { background(move || grant?.dispatch(call)).await })
    }
}

type FileResult = Result<Value, ApiError>;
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
        let range = request.headers.get("range").map(str::to_owned);
        let download = request.query_raw("download").as_deref() == Some("1");
        background(move || self.open_answer(call, range.as_deref(), download))
            .await
            .map(content::Answer::response)
    }

    /// Apply a session read grant, not an SDK write or picker grant.
    pub async fn read_action(self, call: FileCall) -> FileResult {
        background(move || match call {
            FileCall::Preview { path, line } => self.preview(&path, line),
            FileCall::Open { path, editor, line } => {
                self.open_editor(&path, editor.as_deref(), line)
            }
            FileCall::Openers => Ok(openers::list()),
            FileCall::Suggest {
                query,
                limit,
                now_ms,
            } => Ok(self.suggest(&query, limit, now_ms)),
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
        let absolute = if sdk {
            self.scope.root.join(path)
        } else if let Ok(tail) = path.strip_prefix("~") {
            self.scope.home.join(tail)
        } else {
            self.scope.root.join(path)
        };
        let normalized = lexical(&absolute);
        if sdk
            && (!normalized.starts_with(&self.scope.root)
                || mode == Access::Write && normalized == self.scope.root)
        {
            return Err(denied());
        }
        // Every subsequent directory and final open rejects symlinks. Do not
        // replace a caller's name with a different canonical target here.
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
            FileCall::Browse { path } => {
                self.browse(picker_path(path.as_deref().unwrap_or_default()))
            }
            FileCall::CreateFolder { path, name } => self.create_folder(&path, &name),
            FileCall::Preview { path, line } => self.preview(&path, line),
            FileCall::Open { path, editor, line } => {
                self.open_editor(&path, editor.as_deref(), line)
            }
            FileCall::Openers => Ok(openers::list()),
            FileCall::Suggest {
                query,
                limit,
                now_ms,
            } => Ok(self.suggest(&query, limit, now_ms)),
            FileCall::Sdk(call) => self.sdk(call),
            FileCall::Content => Err(invalid()),
        }
    }

    /// Remove one file or empty folder. `None` when it does not exist.
    fn remove(&self, path: &Path) -> Result<Option<Value>, ApiError> {
        let Some(stat) = self.stat(path, Access::Write)? else {
            return Ok(None);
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
        Ok(Some(json!(true)))
    }

    fn rename(&self, from: &Path, to: &Path) -> Result<Value, ApiError> {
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
        Ok(Value::Null)
    }

    fn sdk(&self, call: FileAction) -> FileResult {
        let read = |p: &str| self.path(p, Access::Read, true);
        let write = |p: &str| self.path(p, Access::Write, true);
        let value = match call {
            FileAction::Read { path, encoding } => {
                let (file, _) = self.read(&read(&path)?)?;
                let bytes = bounded(file, MAX_READ)?;
                match encoding.as_deref() {
                    None => json!(STANDARD.encode(bytes)),
                    Some(name) => json!(decode(name, &bytes)?),
                }
            }
            FileAction::Write { path, data, base64, append } => {
                let bytes = if base64 { STANDARD.decode(data).map_err(|_| invalid())? }
                    else { data.into_bytes() };
                let path = write(&path)?;
                let written = json!(self.write(&path, &bytes, append)?);
                index::changed(&[path]);
                written
            }
            FileAction::List(path) => {
                let path = read(&path)?;
                let dir = directory(&path).map_err(sys)?;
                self.authorize(&path, Access::Read, Some(&fs::fstat(&dir).map_err(sys)?))?;
                json!(entries(&dir)?.iter().map(|name| name.to_string_lossy()).collect::<Vec<_>>())
            }
            FileAction::Stat(path) => self.stat(&read(&path)?, Access::Read)?.map_or(Value::Null, |s| {
                let kind = match kind(&s) { FileType::Directory => "directory", FileType::RegularFile => "file", _ => "other" };
                json!({"kind":kind,"size":s.st_size,"mtime":s.st_mtime as f64 + ((s.st_mtime_nsec / 1_000_000) as f64 / 1000.0)})
            }),
            FileAction::Exists(path) => json!(self.stat(&read(&path)?, Access::Read)?.is_some()),
            FileAction::Mkdir(path) => {
                let path = write(&path)?;
                let made = json!(self.dirs(&path, &self.scope.root)?);
                index::changed(&[path]);
                made
            }
            FileAction::Remove(path) => match self.remove(&write(&path)?)? {
                Some(value) => value,
                None => return Ok(json!({"value":false})),
            },
            FileAction::Copy { from, to } => {
                let (file, stat) = self.read(&read(&from)?)?;
                let to = write(&to)?;
                if self.stat(&to, Access::Write)?.is_some_and(|s| same(&s, &stat)) { json!(stat.st_size) }
                else {
                    let written = json!(self.write(&to, &bounded(file, MAX_READ)?, false)?);
                    index::changed(&[to]);
                    written
                }
            }
            FileAction::Move { from, to } => self.rename(&write(&from)?, &write(&to)?)?,
        };
        Ok(json!({"value":value}))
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

    fn create_folder(&self, path: &str, name: &str) -> FileResult {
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
                .extra("path", json!(spelling))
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

    fn picker_entry(&self, path: &Path, real: &Path, dir: &OwnedFd) -> FileResult {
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
        let mut value = json!({"name":path.file_name().unwrap_or_default().to_string_lossy(), "path":path, "entry_count":entries(dir)?.len(), "is_repo":branch.is_some()});
        if let Some(branch) = branch {
            value["branch"] = json!(branch);
        }
        Ok(value)
    }

    fn browse(&self, path: &str) -> FileResult {
        let path = self.picker_spelling(path)?;
        let (dir, real) = self.picker_dir(&path)?;
        let mut names = entries(&dir)?;
        names.sort_by_key(|name| name.to_string_lossy().to_lowercase());
        let items: Vec<_> = names
            .into_iter()
            .filter(|name| !name.to_string_lossy().starts_with('.'))
            .filter_map(|name| {
                let shown = path.join(&name);
                self.authorize(&lexical(&shown), Access::Read, None).ok()?;
                let (dir, target) = self.picker_dir(&real.join(name)).ok()?;
                self.picker_entry(&shown, &target, &dir).ok()
            })
            .take(401)
            .collect();
        Ok(
            json!({"path":path,"parent":path.parent(),"home":self.scope.home,"is_truncated":items.len()>400,"entries":items.get(..400).unwrap_or(items.as_slice())}),
        )
    }

    fn preview(&self, path: &str, line: u64) -> FileResult {
        let path = self.path(path, Access::Read, false)?;
        let (file, stat) = self.read(&path)?;
        let limit = 2 * 1024 * 1024;
        let mut data = Vec::new();
        file.take(limit).read_to_end(&mut data).map_err(io_error)?;
        let size = stat.st_size.max(0) as u64;
        let first = line.saturating_sub(PREVIEW_LINES / 2).max(1);
        if let Some(media_type) = file_image(&data) {
            let cap = 5 * 1024 * 1024;
            if size > cap {
                return Err(ApiError::new(
                    413,
                    "image-too-large",
                    "that picture is too large to preview",
                )
                .extra("path", json!(path)));
            }
            // Reopen with the same authority and descriptor checks.
            let (file, next) = self.read(&path)?;
            if !same(&stat, &next) {
                return Err(failed());
            }
            let data = bounded(file, cap)?;
            return Ok(
                json!({"path":path,"kind":"image","media_type":media_type,"size_bytes":data.len(),"data":STANDARD.encode(data)}),
            );
        }
        if let Some(media_type) = content::media(data.get(..4096).unwrap_or(data.as_slice())) {
            return Ok(
                json!({"path":path,"kind":"media","media_type":media_type,"size_bytes":size}),
            );
        }
        if data.iter().take(4096).any(|byte| *byte == 0) {
            return Ok(json!({"path":path,"kind":"binary","size_bytes":size}));
        }
        let text = String::from_utf8_lossy(&data);
        let text = text.replace("\r\n", "\n").replace('\r', "\n");
        let skip = usize::try_from(first - 1).unwrap_or(usize::MAX);
        let take = usize::try_from(PREVIEW_LINES).unwrap_or(usize::MAX);
        let mut rows = text.lines().skip(skip);
        let lines: Vec<String> = rows
            .by_ref()
            .take(take)
            .map(|row| row.chars().take(2000).collect())
            .collect();
        // Cut when lines lie before or after the window, or the byte cap stopped the read.
        let is_truncated = first > 1 || rows.next().is_some() || size > limit;
        Ok(
            json!({"path":path,"kind":"text","line":line,"first_line":first,"lines":lines,"is_truncated":is_truncated,"size_bytes":size}),
        )
    }
}

fn bounded(file: File, max: u64) -> Result<Vec<u8>, ApiError> {
    let mut bytes = Vec::new();
    file.take(max + 1)
        .read_to_end(&mut bytes)
        .map_err(io_error)?;
    if bytes.len() as u64 > max {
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
fn io_error(error: io::Error) -> ApiError {
    Errno::from_io_error(&error).map_or_else(failed, sys)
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
    .extra("path", json!(path))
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
    use vis_policy::Policy;

    struct Open;
    impl Authority for Open {
        fn policy(&self) -> Policy {
            Policy::default()
        }
        fn held(&self, _: &Path, _: Option<Identity>) -> bool {
            false
        }
        fn gate(&self, _: Access, _: &Path) -> Result<(), String> {
            Ok(())
        }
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
                namespace: vis_guest::Namespace("s".into()),
                root: temp.clone(),
                scratch: None,
                home: temp.clone(),
            },
            live: Arc::new(Open),
        };
        let path = |name: &str| temp.join(name).to_string_lossy().into_owned();

        let short = grant.preview(&path("short.rs"), 1).unwrap();
        assert_eq!(short["lines"].as_array().unwrap().len(), 1_000);
        assert_eq!(short["is_truncated"], false);

        let long = grant.preview(&path("long.rs"), 1).unwrap();
        assert_eq!(
            long["lines"].as_array().unwrap().len() as u64,
            PREVIEW_LINES
        );
        assert_eq!(long["is_truncated"], true);

        let end = grant.preview(&path("long.rs"), PREVIEW_LINES + 10).unwrap();
        assert_eq!(end["first_line"], PREVIEW_LINES / 2 + 10);
        assert_eq!(end["is_truncated"], true);
        std::fs::remove_dir_all(&temp).unwrap();
    }
}
