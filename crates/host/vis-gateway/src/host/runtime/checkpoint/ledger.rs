//! Durable session peer state. No file or database key comes from the peer.

use super::{STATE_BYTES, Sealing, Temp, flush, hash, lock, open_lock, target, temp};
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
};
use vis_codec::id::is_uuid;
use vis_core::ports::Random;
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

/// Supplied only by host policy after approving the exact release for data-only restore.
/// A codec advertised by a package or peer does not constitute that approval.
pub(crate) struct ApprovedCodec {
    pub runtime: String,
    pub pin: String,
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
    pin: Option<String>,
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
        pin: Option<String>,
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
            .claim_runtime_checkpoint(identity.clone(), generation.clone(), pin.clone())
            .await
            .map_err(|error| io::Error::other(format!("Cannot claim checkpoint: {error:?}")))?
            .ok_or_else(|| io::Error::other("The session owner or pin changed."))?;
        Ok(Self {
            _lock: lock,
            identity,
            generation,
            pin,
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
        if self.pin.as_ref() != Some(&self.approved.pin) {
            return Err(io::Error::other(
                "Restore needs the saved and approved pins to match.",
            ));
        }
        if let Some(row) = self.current.clone() {
            if !self.local_origin && !matches!(row.provenance, CheckpointProvenance::LocalCapture) {
                return Err(io::Error::other(
                    "An imported session cannot restore converted state.",
                ));
            }
            if row.codec != self.approved.codec || row.pin != self.approved.pin {
                return Err(io::Error::other(
                    "The saved state does not match the reviewed codec and pin.",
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
    /// runs off the event loop; a failed stage never changes the durable pair.
    pub(crate) async fn capture(
        &mut self,
        store: &NativeStore,
        turn: String,
        capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report> + Send + 'static,
    ) -> io::Result<Vec<Omission>> {
        // An abandoned capture must not let another eval race the bulk transfer.
        self.transition(Phase::Settled, Phase::Retired)?;
        let result = self.capture_settled(store, turn, capture).await;
        self.phase = Phase::Ready;
        result
    }

    async fn capture_settled(
        &mut self,
        store: &NativeStore,
        turn: String,
        capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report> + Send + 'static,
    ) -> io::Result<Vec<Omission>> {
        let pin = self.approved.pin.clone();
        if self.pin.as_ref() != Some(&pin) {
            return Err(io::Error::other(
                "A session capture needs its approved pin.",
            ));
        }
        let row = self.row(turn, pin, CheckpointProvenance::LocalCapture)?;
        let dir = self.dir.clone();
        let (row, omissions) = spawn_blocking(move || stage(&dir, row, capture))
            .await
            .map_err(io::Error::other)??;
        self.publish(store, row).await?;
        Ok(omissions)
    }

    #[cfg(any(unix, test))]
    pub(crate) fn legacy_key(&self) -> io::Result<(&CheckpointIdentity, &str, &CheckpointCodec)> {
        if self.phase != Phase::Fresh || !self.local_origin || self.current.is_some() {
            return Err(io::Error::other(
                "Only a fresh, locally owned worker checkpoint can be converted.",
            ));
        }
        let pin = self
            .pin
            .as_deref()
            .ok_or_else(|| io::Error::other("The legacy pin is missing."))?;
        Ok((&self.identity, pin, &self.approved.codec))
    }

    #[cfg(any(unix, test))]
    pub(crate) async fn convert(
        &mut self,
        store: &NativeStore,
        turn: String,
        pin: String,
        transcode: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report> + Send + 'static,
        verify: impl FnOnce(File, RuntimeCheckpoint) -> io::Result<()> + Send + 'static,
    ) -> io::Result<Vec<Omission>> {
        let (_, old_pin, _) = self.legacy_key()?;
        if old_pin == pin || pin != self.approved.pin {
            return Err(io::Error::other(
                "Legacy conversion needs the original saved pin and no peer state.",
            ));
        }
        let provenance = CheckpointProvenance::LocalConversion {
            source_pin: old_pin.into(),
        };
        self.transition(Phase::Fresh, Phase::Retired)?;
        let row = self.row(turn, pin, provenance)?;
        let dir = self.dir.clone();
        let (row, omissions) = spawn_blocking(move || {
            let (row, omissions) = stage(&dir, row, transcode)?;
            verify(open_verified(&dir, &row)?, row.clone())?;
            Ok::<_, io::Error>((row, omissions))
        })
        .await
        .map_err(io::Error::other)??;
        self.publish(store, row).await?;
        Ok(omissions)
    }

    fn row(
        &self,
        turn: String,
        pin: String,
        provenance: CheckpointProvenance,
    ) -> io::Result<RuntimeCheckpoint> {
        Ok(RuntimeCheckpoint {
            identity: self.identity.clone(),
            turn,
            generation: self.generation.clone(),
            pin,
            codec: self.approved.codec.clone(),
            bytes: 0,
            sha256: String::new(),
            artifact: id()?,
            provenance,
        })
    }

    async fn publish(&mut self, store: &NativeStore, row: RuntimeCheckpoint) -> io::Result<()> {
        let expected = self.current.as_ref().map(|old| old.artifact.clone());
        if !store
            .commit_runtime_checkpoint(self.pin.clone(), expected, row.clone())
            .await
            .map_err(|error| io::Error::other(format!("Cannot publish checkpoint: {error:?}")))?
        {
            return Err(io::Error::other("Checkpoint publication lost ownership."));
        }
        self.pin = Some(row.pin.clone());
        let old = self.current.replace(row);
        self.phase = Phase::Ready;
        if let Some(old) = old {
            let dir = self.dir.clone();
            let cleanup = spawn_blocking(move || discard(&artifact_path(&dir, &old.artifact)?))
                .await
                .map_err(io::Error::other)
                .and_then(std::convert::identity);
            if let Err(error) = cleanup {
                glog!(session = self.identity.session; "Cannot remove the old session checkpoint: {error}");
            }
        }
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
        || approved.pin.is_empty()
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

fn artifact_dir(home: &Path, session: &str) -> io::Result<PathBuf> {
    let dir = target(home, session)?.with_extension("peer");
    match fs::DirBuilder::new().mode(0o700).create(&dir) {
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => (),
        result => result?,
    }
    check_private_dir(&dir)?;
    // A committed row must survive a crash even when the directory was just made.
    #[cfg(unix)]
    for parent in dir.ancestors().skip(1).take(2) {
        flush(&File::open(parent)?)?;
    }
    Ok(dir)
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
    sweep(dir, keep.as_deref())
}

fn sweep(dir: &Path, keep: Option<&str>) -> io::Result<()> {
    for entry in fs::read_dir(dir)? {
        let entry = entry?;
        let name = entry.file_name();
        if let Some(name) = name.to_str()
            && Some(name) != keep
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

fn stage(
    dir: &Path,
    mut row: RuntimeCheckpoint,
    capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Report>,
) -> io::Result<(RuntimeCheckpoint, Vec<Omission>)> {
    let final_path = artifact_path(dir, &row.artifact)?;
    let (stage, mut file) = temp(&final_path)?;
    let mut sink = Sealing {
        file: &mut file,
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
    flush(&File::open(dir)?)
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
