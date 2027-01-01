//! The saved variables of a session. No key of the store comes from the peer.

use super::lock;
use crate::{host::spawn_blocking, server::NativeRandom, store::NativeStore};
use std::{
    collections::HashMap,
    fs::File,
    io::{self, Write},
    path::Path,
    time::Duration,
};
use tokio::sync::Notify;
use vis_codec::{compression, etag::sha256};
use vis_contract::{session_peer::Omission, worker::STATE_BYTES};
use vis_gateway_core::ports::Random;
use vis_store::{
    CapturedLine, CheckpointCodec, CheckpointIdentity, LineId, NewCheckpoint, RuntimeCheckpoint,
};

/// Cancellation can discard a capture, but cannot undo a commit already in flight.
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
        // finish the transfer, then drop its lines either way.
        if tokio::time::timeout(Duration::from_millis(250), &mut stage)
            .await
            .is_err()
        {
            (self.abort)();
            // Wait for the blocking transfer to reap the peer.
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

type LineHash = [u8; 32];

const STATE_LIMIT: usize = STATE_BYTES as usize;

/// A longer line becomes more rows, so a value that grows at its end stores only its end.
const ROW_BYTES: usize = 128 * 1024;

/// The code of a session chooses its lines. A few megabytes of short ones can otherwise take
/// gigabytes of the gateway and seconds of the store.
const MAX_ROWS: usize = 65_536;

/// Hold exclusive checkpoint ownership until the runtime generation is retired.
/// The SQL lease fences a delayed commit even if the caller drops this lock.
pub(crate) struct Generation {
    _lock: File,
    identity: CheckpointIdentity,
    generation: String,
    approved: ApprovedCodec,
    current: Option<RuntimeCheckpoint>,
    /// The hash of each line of `current`, in the same order.
    hashes: Vec<LineHash>,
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
        let generation = NativeRandom
            .uuid()
            .ok_or_else(|| io::Error::other("Cannot make a checkpoint generation ID."))?;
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
            hashes: Vec::new(),
            phase: Phase::Fresh,
        })
    }

    /// Use a fresh, already configured peer with reverse calls disabled.
    /// A failed attempt poisons this generation. Do not retry on the same peer.
    pub(crate) async fn restore(
        &mut self,
        store: &NativeStore,
        restore: impl FnOnce(&[u8]) -> io::Result<()> + Send + 'static,
    ) -> io::Result<()> {
        self.transition(Phase::Fresh, Phase::Retired)?;
        if let Some(saved) = &self.current {
            if saved.codec != self.approved.codec {
                return Err(io::Error::other(
                    "The saved state does not match the selected codec.",
                ));
            }
            let frames = store
                .runtime_checkpoint_lines(self.identity.session.clone(), saved.id)
                .await
                .map_err(|error| io::Error::other(format!("Cannot read checkpoint: {error:?}")))?;
            self.hashes = spawn_blocking(move || {
                let (state, hashes) = unpack(frames)?;
                restore(&state)?;
                io::Result::Ok(hashes)
            })
            .await
            .map_err(io::Error::other)??;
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
    /// runs on a blocking thread; a failed capture never changes the saved state.
    pub(crate) async fn capture(
        &mut self,
        store: &NativeStore,
        turn: String,
        interrupt: Option<CaptureInterrupt<'_>>,
        capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Vec<Omission>> + Send + 'static,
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
        capture: impl FnOnce(&mut (dyn Write + Send)) -> io::Result<Vec<Omission>> + Send + 'static,
    ) -> io::Result<Vec<Omission>> {
        let saved = self.current.iter().flat_map(|saved| &saved.lines);
        let mut cutter = Cutter {
            saved: self.hashes.iter().copied().zip(saved.copied()).collect(),
            ..Cutter::default()
        };
        let captured = spawn_blocking(move || {
            let omissions = capture(&mut cutter)?;
            cutter
                .finish()
                .map(|(lines, hashes)| (lines, hashes, omissions))
        });
        let captured = async { captured.await.map_err(io::Error::other)? };
        let (lines, hashes, omissions) = match interrupt {
            Some(interrupt) => interrupt.race(captured).await?,
            None => captured.await?,
        };
        let new = NewCheckpoint {
            identity: self.identity.clone(),
            turn,
            generation: self.generation.clone(),
            codec: self.approved.codec.clone(),
            lines,
        };
        let saved = store
            .commit_runtime_checkpoint(self.current.as_ref().map(|saved| saved.id), new)
            .await
            .map_err(|error| io::Error::other(format!("Cannot save checkpoint: {error:?}")))?
            .ok_or_else(|| io::Error::other("The checkpoint writer lost its session."))?;
        self.current = Some(saved);
        self.hashes = hashes;
        Ok(omissions)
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

/// Cuts a state into rows as it arrives, and packs the rows that are not saved yet.
/// A row ends with its line, or at `ROW_BYTES`.
#[derive(Default)]
struct Cutter {
    saved: HashMap<LineHash, LineId>,
    line: Vec<u8>,
    bytes: usize,
    lines: Vec<CapturedLine>,
    hashes: Vec<LineHash>,
}

impl Cutter {
    fn cut(&mut self) -> io::Result<()> {
        if self.lines.len() == MAX_ROWS {
            return Err(io::Error::other("The saved state has too many lines."));
        }
        let hash = sha256(&self.line);
        self.lines.push(if let Some(id) = self.saved.get(&hash) {
            CapturedLine::Kept(*id)
        } else {
            let mut frame = compression::compress(&self.line).map_err(io::Error::other)?;
            frame.shrink_to_fit();
            CapturedLine::New(frame)
        });
        self.hashes.push(hash);
        self.line.clear();
        Ok(())
    }

    fn finish(mut self) -> io::Result<(Vec<CapturedLine>, Vec<LineHash>)> {
        if !self.line.is_empty() {
            self.cut()?;
        }
        Ok((self.lines, self.hashes))
    }
}

impl Write for Cutter {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let room = ROW_BYTES.saturating_sub(self.line.len());
        let fits = bytes.get(..room).unwrap_or(bytes);
        let piece = fits.split_inclusive(|byte| *byte == b'\n').next();
        let piece = piece.unwrap_or_default();
        self.bytes = grown(self.bytes, piece.len())?;
        self.line.extend_from_slice(piece);
        if self.line.len() == ROW_BYTES || piece.ends_with(b"\n") {
            self.cut()?;
        }
        Ok(piece.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// The size of a state after `more` bytes.
fn grown(bytes: usize, more: usize) -> io::Result<usize> {
    bytes
        .checked_add(more)
        .filter(|bytes| *bytes <= STATE_LIMIT)
        .ok_or_else(|| io::Error::other("The saved state exceeds its limit."))
}

/// The state that these lines make, and the hash of each line. Each frame goes after its use.
fn unpack(frames: Vec<Vec<u8>>) -> io::Result<(Vec<u8>, Vec<LineHash>)> {
    let mut state = Vec::new();
    let hashes = frames
        .into_iter()
        .map(|frame| {
            let line = compression::decompress(&frame, STATE_LIMIT.saturating_sub(state.len()))
                .map_err(io::Error::other)?;
            state.extend_from_slice(&line);
            Ok(sha256(&line))
        })
        .collect::<io::Result<_>>()?;
    Ok((state, hashes))
}

#[cfg(test)]
mod tests;
