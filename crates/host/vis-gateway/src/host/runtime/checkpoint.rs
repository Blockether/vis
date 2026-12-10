//! Store verified worker checkpoints outside the guest jail.

mod history;
#[cfg(any(unix, windows))]
pub(super) mod ledger;
#[cfg(any(unix, windows))]
pub(crate) use ledger::{PendingCheckpoint, fork_peer_state, reap_startup};
pub(super) mod legacy;

pub(crate) use history::{ForkState, fork_state};

#[cfg(windows)]
use crate::compat::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
#[cfg(windows)]
use crate::compat::libc;
use crate::server::NativeRandom;
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
use std::{
    fs::{self, File, OpenOptions},
    io::{self, BufRead, BufReader, Read, Seek, Write},
    path::{Path, PathBuf},
};
use vis_codec::etag::Sha256Hex;
use vis_core::ports::Random;
use vis_guest::native::transfer;
use vis_guest::runtime::{
    CHUNKED_SESSION, Capabilities, FRAME_BYTES, Restore, RuntimeWorker, STATE_BYTES, StateFormat,
};

#[derive(Debug)]
pub(super) struct Unimported;

impl std::fmt::Display for Unimported {
    fn fmt(&self, out: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        out.write_str("Import the checkpoint of the earlier Vis version first.")
    }
}

impl std::error::Error for Unimported {}

impl Unimported {
    pub(super) fn from_io(error: &io::Error) -> Option<Self> {
        error.get_ref()?.is::<Self>().then_some(Self)
    }
}

struct Temp(PathBuf);
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.0);
    }
}

/// The session ID is a store-owned UUID. A checkpoint is not a guest path.
fn target(home: &Path, id: &str) -> io::Result<PathBuf> {
    if id.len() != 36 || !id.bytes().all(|b| b.is_ascii_hexdigit() || b == b'-') {
        return Err(io::Error::other("Invalid checkpoint session ID."));
    }
    let home = home.canonicalize()?;
    let dir = home.join("runtime-state");
    match fs::DirBuilder::new().mode(0o700).create(&dir) {
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        result => result?,
    }
    if !dir.is_dir() || dir.canonicalize()? != dir {
        return Err(io::Error::other("Use a regular checkpoint directory."));
    }
    Ok(dir.join(id))
}

pub(super) async fn lock(home: &Path, id: &str) -> io::Result<File> {
    let path = target(home, id)?.with_extension("migration.lock");
    let source = home.join("sandbox").join(id);
    crate::host::spawn_blocking(move || {
        let file = open_lock(&path)?;
        file.lock()?;
        reject_unimported_state(&source)?;
        Ok(file)
    })
    .await
    .map_err(io::Error::other)?
}

fn open_lock(path: &Path) -> io::Result<File> {
    let file = OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .mode(0o600)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(path)?;
    let info = file.metadata()?;
    if !info.is_file() || info.permissions().mode() & 0o077 != 0 {
        return Err(io::Error::other("Use a private checkpoint migration lock."));
    }
    Ok(file)
}

fn has_unimported_state(source: &Path) -> io::Result<bool> {
    for suffix in crate::store::LEGACY_STATE_SUFFIXES {
        match fs::symlink_metadata(source.with_extension(suffix)) {
            Err(error) if error.kind() == io::ErrorKind::NotFound => (),
            Err(error) => return Err(error),
            Ok(_) => return Ok(true),
        }
    }
    Ok(false)
}

fn reject_unimported_state(source: &Path) -> io::Result<()> {
    // Earlier Vis versions use a different checkpoint store. Do not treat it as empty.
    if has_unimported_state(source)? {
        return Err(io::Error::new(io::ErrorKind::Unsupported, Unimported));
    }
    Ok(())
}

fn temp(target: &Path) -> io::Result<(Temp, File)> {
    let id = NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot make a state file ID."))?;
    let file = target.with_file_name(format!(".state-{id}"));
    let result = OpenOptions::new()
        .create_new(true)
        .read(true)
        .write(true)
        .mode(0o600)
        .open(&file)?;
    Ok((Temp(file), result))
}

fn header(mut file: impl Write, format: &StateFormat, chunked: bool) -> io::Result<u64> {
    let mut bytes = serde_json::to_vec(&(format, chunked))?;
    bytes.push(b'\n');
    file.write_all(&bytes)?;
    Ok(bytes.len() as u64)
}

/// Flush a checkpoint file as the SQLite store flushes its files: `fsync`,
/// not the full device cache flush (`F_FULLFSYNC`) of `sync_all` on Apple
/// systems. The seal finds a torn file.
pub(super) fn flush(file: &File) -> io::Result<()> {
    #[cfg(target_vendor = "apple")]
    {
        use std::os::fd::AsRawFd;
        loop {
            // SAFETY: The descriptor stays open for the life of `file`.
            if unsafe { libc::fsync(file.as_raw_fd()) } == 0 {
                return Ok(());
            }
            let error = io::Error::last_os_error();
            if error.kind() != io::ErrorKind::Interrupted {
                return Err(error);
            }
        }
    }
    #[cfg(not(target_vendor = "apple"))]
    file.sync_all()
}

/// Hash the state bytes as they are written, so capture does not read them again.
struct Sealing<'a> {
    file: &'a mut File,
    hash: Sha256Hex,
    len: u64,
}

impl Write for Sealing<'_> {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let size = u64::try_from(bytes.len()).unwrap_or(u64::MAX);
        if size > u64::from(STATE_BYTES).saturating_sub(self.len) {
            return Err(io::Error::other("The stored checkpoint exceeds its limit."));
        }
        let n = self.file.write(bytes)?;
        let written = bytes.get(..n).unwrap_or_default();
        self.len = self
            .len
            .saturating_add(u64::try_from(n).unwrap_or(u64::MAX));
        self.hash.update(written);
        Ok(n)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.file.flush()
    }
}

fn hash(file: &mut File) -> io::Result<String> {
    let mut input = file.take(STATE_BYTES as u64 + 1);
    let mut hash = Sha256Hex::default();
    let mut buf = vec![0; 65536];
    loop {
        let n = input.read(&mut buf)?;
        if n == 0 {
            break;
        }
        hash.update(buf.get(..n).unwrap_or_default());
    }
    if input.limit() == 0 {
        return Err(io::Error::other("The stored checkpoint exceeds its limit."));
    }
    Ok(hash.finish())
}

async fn capture(
    target: &Path,
    format: &StateFormat,
    capabilities: &Capabilities,
    worker: &dyn RuntimeWorker,
) -> io::Result<Temp> {
    let (stage, mut file) = temp(target)?;
    let chunked = capabilities.supports(CHUNKED_SESSION);
    let offset = header(&mut file, format, chunked)?;
    file.write_all(&[0; 65])?;
    let mut sealing = Sealing {
        file: &mut file,
        hash: Sha256Hex::default(),
        len: 0,
    };
    if chunked {
        transfer::capture(worker, capabilities, &mut sealing)
            .await
            .map_err(|fault| io::Error::other(fault.message))?;
    } else {
        let captured = worker
            .capture()
            .await
            .map_err(|fault| io::Error::other(fault.message))?;
        serde_json::to_writer(
            &mut sealing,
            &Restore {
                source: captured.source,
                values: captured.values,
            },
        )?;
    }
    let digest = sealing.hash.finish();
    file.seek(io::SeekFrom::Start(offset))?;
    writeln!(file, "{digest}")?;
    flush(&file)?;
    Ok(stage)
}

pub(super) async fn save(
    store: &crate::store::NativeStore,
    home: &Path,
    id: &str,
    turn: Option<String>,
    format: &StateFormat,
    capabilities: &Capabilities,
    worker: &dyn RuntimeWorker,
) -> io::Result<()> {
    let target = target(home, id)?;
    let old_store = home.join("sandbox").join(id);
    let stage = capture(&target, format, capabilities, worker).await?;
    store
        .publish_checkpoint(id.to_owned(), move |recent| {
            history::publish(&target, &old_store, stage, turn, recent)
        })
        .await
        .map_err(|error| io::Error::other(format!("Cannot publish the checkpoint: {error:?}")))
}

type Sealed = (File, StateFormat, bool, u64);

fn sealed(path: &Path) -> io::Result<Sealed> {
    if !fs::symlink_metadata(path)?.is_file() {
        return Err(io::Error::other("Use a regular checkpoint file."));
    }
    let mut file = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(path)?;
    if !file.metadata()?.is_file() {
        return Err(io::Error::other("Use a regular checkpoint file."));
    }
    let mut reader = BufReader::new((&mut file).take(4096));
    let mut header = Vec::new();
    reader.read_until(b'\n', &mut header)?;
    let (saved, chunked): (StateFormat, bool) = serde_json::from_slice(&header)?;
    let mut digest = String::new();
    if reader.read_line(&mut digest)? != 65 || !digest.ends_with('\n') {
        return Err(io::Error::other("The checkpoint seal is not valid."));
    }
    let offset = header.len() as u64 + 65;
    file.seek(io::SeekFrom::Start(offset))?;
    if hash(&mut file)? != digest.trim_end() {
        return Err(io::Error::other(
            "The checkpoint bytes do not match the stored seal.",
        ));
    }
    file.seek(io::SeekFrom::Start(offset))?;
    Ok((file, saved, chunked, offset))
}

pub(super) async fn restore(
    home: &Path,
    id: &str,
    format: &StateFormat,
    capabilities: &Capabilities,
    worker: &dyn RuntimeWorker,
) -> io::Result<()> {
    let target = target(home, id)?;
    let Some((file, saved, chunked, offset)) = history::open_live(&target)? else {
        return legacy::restore(home, id, &target, format, capabilities, worker).await;
    };
    if saved.runtime_id != format.runtime_id {
        return Err(io::Error::other(
            "The checkpoint belongs to a different runtime.",
        ));
    }
    if !chunked {
        if &saved != format || file.metadata()?.len().saturating_sub(offset) > FRAME_BYTES as u64 {
            return Err(io::Error::other(
                "The inline checkpoint format is not supported.",
            ));
        }
        let state = serde_json::from_reader(BufReader::new(file))?;
        worker
            .restore(state)
            .await
            .map_err(|fault| io::Error::other(fault.message))?;
        return Ok(());
    }
    if &saved == format {
        transfer::restore(worker, capabilities, false, file)
            .await
            .map_err(|fault| io::Error::other(fault.message))
    } else {
        let (_stage, mut output) = temp(&target)?;
        transfer::migrate(worker, capabilities, saved, file, &mut output)
            .await
            .map_err(|fault| io::Error::other(fault.message))?;
        output.rewind()?;
        transfer::restore(worker, capabilities, true, output)
            .await
            .map_err(|fault| io::Error::other(fault.message))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;
    use vis_guest::runtime::{Operation, RuntimeFuture};

    #[derive(Default)]
    struct Inline(Cell<usize>);
    impl RuntimeWorker for Inline {
        fn abort(&self) {}
        fn request(&self, op: Operation) -> RuntimeFuture<'_, serde_json::Value> {
            Box::pin(async move {
                Ok(match op {
                    Operation::Capture {} => {
                        serde_json::json!({"source":"sample", "values":{"entry":"c2FtcGxl"},"inventory":{},"omissions":{}})
                    }
                    Operation::Restore(state) => {
                        assert_eq!(state.source.as_deref(), Some("sample"));
                        assert_eq!(state.values["entry"], "c2FtcGxl");
                        self.0.set(self.0.get() + 1);
                        serde_json::Value::Null
                    }
                    _ => panic!("Use inline checkpoint operations."),
                })
            })
        }
    }

    #[tokio::test]
    async fn restore_checks_inline_checkpoint_seal_before_sending_state() {
        struct Root(PathBuf);
        impl Drop for Root {
            fn drop(&mut self) {
                let _ = fs::remove_dir_all(&self.0);
            }
        }
        let id = NativeRandom.uuid().unwrap();
        let home = std::env::temp_dir().join(&id);
        fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
        let home = Root(home);
        let format = StateFormat {
            runtime_id: "sample".into(),
            format_id: "test".into(),
            format_version: std::num::NonZeroU64::MIN,
        };
        let cap = Capabilities {
            protocol_version: 1,
            capabilities: vec![],
        };
        let worker = Inline::default();
        let path = target(&home.0, &id).unwrap();
        let stage = capture(&path, &format, &cap, &worker).await.unwrap();
        fs::rename(&stage.0, path).unwrap();
        restore(&home.0, &id, &format, &cap, &worker).await.unwrap();
        let sandbox = home.0.join("sandbox");
        fs::create_dir(&sandbox).unwrap();
        let prior = sandbox.join(&id).with_extension("py.snapshot");
        fs::create_dir(&prior).unwrap();
        let error = lock(&home.0, &id).await.unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::Unsupported);
        assert!(Unimported::from_io(&error).is_some());
        fs::remove_dir(&prior).unwrap();
        assert!(lock(&home.0, &id).await.is_ok());
        let target = target(&home.0, &id).unwrap();
        OpenOptions::new()
            .append(true)
            .open(target)
            .unwrap()
            .write_all(b"!")
            .unwrap();
        assert!(restore(&home.0, &id, &format, &cap, &worker).await.is_err());
        assert_eq!(worker.0.get(), 1);
    }
}
