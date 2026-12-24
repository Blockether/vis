//! Durable session peer state. No file or database key comes from the peer.

use super::{ForkState, STATE_BYTES, Sealing, Temp, flush, hash, lock, open_lock, target, temp};
#[cfg(windows)]
use crate::compat::{
    fs::{DirBuilderExt, OpenOptionsExt},
    libc,
};
use crate::{host::spawn_blocking, server::NativeRandom, store::NativeStore};
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt};
use std::{
    fs::{self, File, OpenOptions},
    io::{self, Seek, Write},
    path::{Path, PathBuf},
    time::Duration,
};
use tokio::sync::Notify;
use vis_codec::id::is_uuid;
use vis_gateway_core::ports::Random;
use vis_store::{CheckpointCodec, CheckpointIdentity, CheckpointProvenance, RuntimeCheckpoint};

#[derive(Debug)]
pub(crate) struct Omission {
    pub name: String,
    pub reason: String,
}

/// Bulk must finish and acknowledge the request before returning this report.
#[derive(Debug)]
pub(crate) struct Report {
    pub bytes: u64,
    pub sha256: String,
    pub omissions: Vec<Omission>,
}

/// Cancellation can discard a stage, but cannot undo a publication already in flight.
pub(crate) struct CaptureInterrupt<'a> {
    pub signal: &'a Notify,
    pub abort: &'a (dyn Fn() + Sync),
}

impl CaptureInterrupt<'_> {
    async fn race<T>(self, stage: impl Future<Output = io::Result<T>>) -> io::Result<T> {
        tokio::pin!(stage);
        tokio::select! {
            biased;
            () = self.signal.notified() => (),
            done = &mut stage => return done,
        }
        // There is no capture interrupt on the wire. Let a responsive peer
        // finish the transfer, then drop its uncommitted stage either way.
        if tokio::time::timeout(Duration::from_millis(250), &mut stage)
            .await
            .is_err()
        {
            (self.abort)();
            // Wait for the blocking transfer to release the temp file and reap.
            drop(stage.await);
        }
        Err(io::Error::from(io::ErrorKind::Interrupted))
    }
}

/// Restore only data matching the selected runtime and its negotiated codec.
pub(crate) struct ApprovedCodec {
    pub runtime: String,
    pub codec: CheckpointCodec,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Phase {
    Fresh,
    Ready,
    Running,
    Settled,
    Retired,
}

/// Hold exclusive checkpoint ownership until the runtime generation is retired.
/// The SQL lease fences a delayed publication even if the caller drops this lock.
pub(crate) struct Generation {
    _lock: File,
    identity: CheckpointIdentity,
    generation: String,
    approved: ApprovedCodec,
    current: Option<RuntimeCheckpoint>,
    local_origin: bool,
    dir: PathBuf,
    phase: Phase,
}

impl Generation {
    pub(crate) async fn claim(
        store: &NativeStore,
        home: &Path,
        identity: CheckpointIdentity,
        approved: ApprovedCodec,
    ) -> io::Result<Self> {
        approve_codec(&identity, &approved)?;
        let lock = lock(home, &identity.session).await?;
        let base = home.to_path_buf();
        let session = identity.session.clone();
        let dir = spawn_blocking(move || artifact_dir(&base, &session))
            .await
            .map_err(io::Error::other)??;
        let generation = id()?;
        let head = store
            .claim_runtime_checkpoint(identity.clone(), generation.clone())
            .await
            .map_err(|error| io::Error::other(format!("Cannot claim checkpoint: {error:?}")))?
            .ok_or_else(|| io::Error::other("The session owner or runtime changed."))?;
        Ok(Self {
            _lock: lock,
            identity,
            generation,
            approved,
            current: head.current,
            local_origin: head.local_origin,
            dir,
            phase: Phase::Fresh,
        })
    }

    /// Use a fresh, already configured peer with reverse calls disabled.
    /// A failed attempt poisons this generation. Do not retry on the same peer.
    pub(crate) async fn restore(
        &mut self,
        expect_state: bool,
        restore: impl FnOnce(File, RuntimeCheckpoint) -> io::Result<()> + Send + 'static,
    ) -> io::Result<()> {
        self.transition(Phase::Fresh, Phase::Retired)?;
        if let Some(row) = self.current.clone() {
            if !self.local_origin && !matches!(row.provenance, CheckpointProvenance::LocalCapture) {
                return Err(io::Error::other(
                    "An imported session cannot restore converted state.",
                ));
            }
            if row.codec != self.approved.codec {
                return Err(io::Error::other(
                    "The saved state does not match the selected codec.",
                ));
            }
            let dir = self.dir.clone();
            spawn_blocking(move || restore(open_verified(&dir, &row)?, row))
                .await
                .map_err(io::Error::other)??;
        } else if expect_state {
            return Err(io::Error::other("The expected checkpoint is missing."));
        }
        self.phase = Phase::Ready;
        Ok(())
    }

    pub(crate) fn before_eval(&mut self) -> io::Result<()> {
        self.transition(Phase::Ready, Phase::Running)
    }

    /// Call only after the terminal/output/interrupt fence. False retires the peer.
    pub(crate) fn settled(&mut self, reusable: bool) -> io::Result<()> {
        self.transition(
            Phase::Running,
            if reusable {
                Phase::Settled
            } else {
                Phase::Retired
            },
        )
    }

    /// Run before reconfigure or the next eval. The synchronous peer bulk call
    /// runs on a blocking thread; a failed stage never changes the durable pair.
    pub(crate) async fn capture(
        &mut self,
        store: &NativeStore,
        turn: String,
        interrupt: Option<CaptureInterrupt<'_>>,
        capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report> + Send + 'static,
    ) -> io::Result<Vec<Omission>> {
        // An abandoned capture must not let another eval race the bulk transfer.
        self.transition(Phase::Settled, Phase::Retired)?;
        let result = self.capture_settled(store, turn, interrupt, capture).await;
        self.phase = Phase::Ready;
        result
    }

    async fn capture_settled(
        &mut self,
        store: &NativeStore,
        turn: String,
        interrupt: Option<CaptureInterrupt<'_>>,
        capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report> + Send + 'static,
    ) -> io::Result<Vec<Omission>> {
        let row = self.row(turn, CheckpointProvenance::LocalCapture)?;
        let dir = self.dir.clone();
        let current = self.current.clone();
        let staged = spawn_blocking(move || {
            let (row, omissions) = stage(&dir, row, current.as_ref(), capture)?;
            let pending = PendingCheckpoint {
                discard_on_drop: current.as_ref() != Some(&row),
                dir,
                row,
            };
            Ok((pending, omissions))
        });
        let staged = async { staged.await.map_err(io::Error::other)? };
        let (pending, omissions) = match interrupt {
            Some(interrupt) => interrupt.race(staged).await?,
            None => staged.await?,
        };
        self.publish(store, pending).await?;
        Ok(omissions)
    }

    fn row(&self, turn: String, provenance: CheckpointProvenance) -> io::Result<RuntimeCheckpoint> {
        Ok(RuntimeCheckpoint {
            identity: self.identity.clone(),
            turn,
            generation: self.generation.clone(),
            codec: self.approved.codec.clone(),
            bytes: 0,
            sha256: String::new(),
            artifact: id()?,
            provenance,
        })
    }

    async fn publish(&mut self, store: &NativeStore, pending: PendingCheckpoint) -> io::Result<()> {
        let expected = self.current.as_ref().map(|old| old.artifact.clone());
        let row = pending.row.clone();
        if !store
            .commit_runtime_checkpoint(expected, pending)
            .await
            .map_err(|error| io::Error::other(format!("Cannot publish checkpoint: {error:?}")))?
        {
            return Err(io::Error::other("Checkpoint publication lost ownership."));
        }
        self.current = Some(row);
        self.phase = Phase::Ready;
        Ok(())
    }

    fn transition(&mut self, from: Phase, to: Phase) -> io::Result<()> {
        if self.phase != from {
            return Err(io::Error::other("Checkpoint operation is out of order."));
        }
        self.phase = to;
        Ok(())
    }
}

fn approve_codec(key: &CheckpointIdentity, approved: &ApprovedCodec) -> io::Result<()> {
    let codec = &approved.codec;
    if key.runtime != approved.runtime
        || codec.id.is_empty()
        || codec.id.len() > 128
        || !(1..=9_007_199_254_740_991).contains(&codec.version)
    {
        return Err(io::Error::new(
            io::ErrorKind::Unsupported,
            "The session checkpoint codec is not approved for data-only restore.",
        ));
    }
    Ok(())
}

fn id() -> io::Result<String> {
    NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot make a state file ID."))
}

/// Only new artifacts belong to this publication. A repeated capture borrows
/// the live head even if the store rejects it or queued work is cancelled.
pub(crate) struct PendingCheckpoint {
    dir: PathBuf,
    row: RuntimeCheckpoint,
    discard_on_drop: bool,
}

impl PendingCheckpoint {
    /// Run on the store writer, with forks and other publications excluded.
    pub(crate) fn publish(
        mut self,
        store: &dyn vis_store::Store,
        expected: Option<&str>,
    ) -> vis_store::Result<bool> {
        let Some(pruned) = store.session_commit_checkpoint(expected, &self.row)? else {
            return Ok(false);
        };
        self.discard_on_drop = false;
        discard_artifacts(&self.dir, &self.row.identity.session, &pruned);
        Ok(true)
    }
}

impl Drop for PendingCheckpoint {
    fn drop(&mut self) {
        if self.discard_on_drop {
            discard_artifacts(&self.dir, &self.row.identity.session, [&self.row.artifact]);
        }
    }
}

fn discard_artifacts<'a>(
    dir: &Path,
    session: &str,
    artifacts: impl IntoIterator<Item = &'a String>,
) {
    for artifact in artifacts {
        if let Err(error) = artifact_path(dir, artifact).and_then(|path| discard(&path)) {
            glog!(session = session; "Cannot remove a session checkpoint: {error}");
        }
    }
}

/// The store writer excludes publication and GC while the fork is staged.
pub(crate) fn fork_peer_state(
    home: &Path,
    from: &str,
    to: &str,
    rows: &[(RuntimeCheckpoint, RuntimeCheckpoint)],
) -> io::Result<ForkState> {
    let source = target(home, from)?.with_extension("peer");
    check_private_dir(&source)?;
    let dest = target(home, to)?.with_extension("peer");
    fs::DirBuilder::new().mode(0o700).create(&dest)?;
    let staged = ForkState(Some(dest.clone()));
    for (old, new) in rows {
        let mut file = open_verified(&source, old)?;
        #[cfg(unix)]
        if fs::hard_link(
            artifact_path(&source, &old.artifact)?,
            artifact_path(&dest, &new.artifact)?,
        )
        .is_ok()
        {
            continue;
        }
        stage(&dest, new.clone(), None, |sink| {
            Ok(Report {
                bytes: io::copy(&mut file, sink)?,
                sha256: old.sha256.clone(),
                omissions: Vec::new(),
            })
        })?;
    }
    #[cfg(unix)]
    flush(&File::open(&dest)?)?;
    #[cfg(unix)]
    sync_parents(&dest)?;
    Ok(staged)
}

fn artifact_dir(home: &Path, session: &str) -> io::Result<PathBuf> {
    let dir = target(home, session)?.with_extension("peer");
    match fs::DirBuilder::new().mode(0o700).create(&dir) {
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        result => result?,
    }
    check_private_dir(&dir)?;
    #[cfg(unix)]
    sync_parents(&dir)?;
    Ok(dir)
}

// A committed row must survive a crash even when the directory was just made.
#[cfg(unix)]
fn sync_parents(dir: &Path) -> io::Result<()> {
    for parent in dir.ancestors().skip(1).take(2) {
        flush(&File::open(parent)?)?;
    }
    Ok(())
}

fn check_private_dir(dir: &Path) -> io::Result<()> {
    let info = fs::symlink_metadata(dir)?;
    if !info.is_dir() || !private_metadata(&info, 0o077) {
        return Err(io::Error::other("Use a private checkpoint directory."));
    }
    Ok(())
}

/// Reap peer files left by a crash. Never wait for a live session's lock.
pub(crate) fn reap_startup(home: &Path, store: &dyn vis_store::Store) -> io::Result<()> {
    let base = home.join("runtime-state");
    match check_private_dir(&base) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        result => result?,
    }
    for entry in fs::read_dir(base)? {
        let path = entry?.path();
        if let Some(session) = peer_directory_session(&path)
            && let Err(error) = reap_session(&path, session, store)
        {
            glog!(session = session; "Cannot clean orphaned session checkpoints: {error}");
        }
    }
    Ok(())
}

fn peer_directory_session(dir: &Path) -> Option<&str> {
    let session = dir.file_stem()?.to_str()?;
    (dir.extension()? == "peer" && is_uuid(session)).then_some(session)
}

fn reap_session(dir: &Path, session: &str, store: &dyn vis_store::Store) -> io::Result<()> {
    check_private_dir(dir)?;
    let lock = open_lock(&dir.with_extension("migration.lock"))?;
    match lock.try_lock() {
        Ok(()) => (),
        Err(fs::TryLockError::WouldBlock) => return Ok(()),
        Err(fs::TryLockError::Error(error)) => return Err(error),
    }
    // This home may also have checkpoints belonging to another store.
    if store
        .session_get(session)
        .map_err(io::Error::other)?
        .is_none()
    {
        return Ok(());
    }
    let keep = store
        .session_reap_checkpoints(session)
        .map_err(io::Error::other)?;
    sweep(dir, &keep)
}

fn sweep(dir: &Path, keep: &[String]) -> io::Result<()> {
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let name = entry.file_name();
        if let Some(name) = name.to_str()
            && !keep.iter().any(|artifact| artifact == name)
            && is_uuid(name.strip_prefix(".state-").unwrap_or(name))
        {
            discard(&entry.path())?;
        }
    }
    Ok(())
}

fn discard(path: &Path) -> io::Result<()> {
    match fs::remove_file(path) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
        result => result,
    }
}

fn artifact_path(dir: &Path, artifact: &str) -> io::Result<PathBuf> {
    if !is_uuid(artifact) {
        return Err(io::Error::other("Invalid checkpoint artifact ID."));
    }
    Ok(dir.join(artifact))
}

// Keep at most one small capture in memory. Spill larger ones as they arrive.
const BUFFER_BYTES: usize = 64 * 1024;

struct Stage<'a> {
    path: &'a Path,
    bytes: Vec<u8>,
    output: Option<(Temp, File)>,
}

impl Stage<'_> {
    fn create(&self) -> io::Result<(Temp, File)> {
        let (stage, mut file) = temp(self.path)?;
        file.write_all(&self.bytes)?;
        Ok((stage, file))
    }
}

impl Write for Stage<'_> {
    fn write(&mut self, data: &[u8]) -> io::Result<usize> {
        if let Some((_, file)) = &mut self.output {
            return file.write(data);
        }
        if data.len() <= BUFFER_BYTES.saturating_sub(self.bytes.len()) {
            self.bytes.extend_from_slice(data);
            return Ok(data.len());
        }
        let pair = self.create()?;
        self.output.insert(pair).1.write(data)
    }

    fn flush(&mut self) -> io::Result<()> {
        // The peer flushes the sink at the end of each transfer. Keep the
        // in-memory copy until we have compared its seal with the live head.
        if let Some((_, file)) = &mut self.output {
            file.flush()?;
        }
        Ok(())
    }
}

fn stage(
    dir: &Path,
    mut row: RuntimeCheckpoint,
    current: Option<&RuntimeCheckpoint>,
    capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report>,
) -> io::Result<(RuntimeCheckpoint, Vec<Omission>)> {
    let final_path = artifact_path(dir, &row.artifact)?;
    let mut buffer = Stage {
        path: &final_path,
        bytes: Vec::new(),
        output: None,
    };
    let mut sink = Sealing {
        file: &mut buffer,
        hash: Default::default(),
        len: 0,
    };
    let report = capture(&mut sink)?;
    row.bytes = sink.len;
    row.sha256 = sink.hash.finish();
    if row.bytes != report.bytes || row.sha256 != report.sha256 {
        return Err(io::Error::other(
            "The checkpoint transfer does not match its seal.",
        ));
    }
    validate_omissions(&report.omissions)?;
    // Recheck the file too. A missing or corrupt artifact needs a fresh copy.
    if let Some(head) = current
        && buffer.output.is_none()
        && head.identity == row.identity
        && head.generation == row.generation
        && head.turn == row.turn
        && head.codec == row.codec
        && head.provenance == row.provenance
        && head.bytes == row.bytes
        && head.sha256 == row.sha256
        && open_verified(dir, head).is_ok()
    {
        return Ok((head.clone(), report.omissions));
    }
    let (stage, file) = match buffer.output {
        Some(pair) => pair,
        None => buffer.create()?,
    };
    #[cfg(unix)]
    file.set_permissions(fs::Permissions::from_mode(0o400))?;
    flush(&file)?;
    drop(file);
    publish_artifact(stage, &final_path, dir)?;
    Ok((row, report.omissions))
}

// Publish without replacing a prior artifact, even if its ID collides.
#[cfg(unix)]
fn publish_artifact(stage: Temp, target: &Path, dir: &Path) -> io::Result<()> {
    fs::hard_link(&stage.0, target)?;
    drop(stage);
    let result = File::open(dir).and_then(|file| flush(&file));
    if result.is_err() {
        drop(discard(target));
    }
    result
}

#[cfg(windows)]
fn publish_artifact(stage: Temp, target: &Path, _: &Path) -> io::Result<()> {
    use std::os::windows::ffi::OsStrExt;
    use windows_sys::Win32::Storage::FileSystem::{MOVEFILE_WRITE_THROUGH, MoveFileExW};
    let source: Vec<_> = stage.0.as_os_str().encode_wide().chain([0]).collect();
    let target: Vec<_> = target.as_os_str().encode_wide().chain([0]).collect();
    // SAFETY: both owned paths are NUL-terminated; neither allows replacement.
    if unsafe { MoveFileExW(source.as_ptr(), target.as_ptr(), MOVEFILE_WRITE_THROUGH) } == 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(())
}

#[cfg(unix)]
fn private_metadata(info: &fs::Metadata, mode_mask: u32) -> bool {
    info.permissions().mode() & mode_mask == 0
}

#[cfg(windows)]
fn private_metadata(info: &fs::Metadata, _: u32) -> bool {
    use std::os::windows::fs::MetadataExt;
    use windows_sys::Win32::Storage::FileSystem::FILE_ATTRIBUTE_REPARSE_POINT;
    // The Vis home ACL takes the place of mode bits. Never use a reparse point.
    info.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT == 0
}

fn validate_omissions(omissions: &[Omission]) -> io::Result<()> {
    let mut budget = 64_usize * 1024;
    for omission in omissions {
        if omission.name.is_empty()
            || omission.name.len() > 1024
            || omission.reason.is_empty()
            || omission.reason.len() > 64 * 1024
        {
            return Err(io::Error::other("Invalid checkpoint omission."));
        }
        budget = budget
            .checked_sub(
                serde_json::to_vec(
                    &serde_json::json!({"name": omission.name, "reason": omission.reason}),
                )?
                .len()
                .saturating_add(1),
            )
            .ok_or_else(|| io::Error::other("Checkpoint omissions exceed their limit."))?;
    }
    Ok(())
}

fn open_verified(dir: &Path, row: &RuntimeCheckpoint) -> io::Result<File> {
    let mut file = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(artifact_path(dir, &row.artifact)?)?;
    let info = file.metadata()?;
    if !info.is_file()
        || !private_metadata(&info, 0o377)
        || info.len() != row.bytes
        || row.bytes > u64::from(STATE_BYTES)
        || hash(&mut file)? != row.sha256
    {
        return Err(io::Error::other(
            "The checkpoint artifact does not match its seal.",
        ));
    }
    file.rewind()?;
    Ok(file)
}

#[cfg(test)]
mod tests;
