//! Stream opaque state through the negotiated package worker protocol.

use std::io::{Read, Write};
use vis_codec::{
    etag::Sha256Hex,
    storage::{base64_decode, base64_encode},
};
use vis_guest::runtime::{
    Bounded, CHUNK_BYTES, CHUNKED_SESSION, Capabilities, ChunkData, Fault, MIGRATE_STATE,
    Operation, RuntimeWorker, STATE_BYTES, Seal, Sha256, SourceTransfer, StateChunk,
    StateChunkResult, StateFormat, StateSeal,
};

fn invalid() -> Fault {
    Fault {
        code: "invalid-transfer".into(),
        message: "The runtime state transfer is invalid.".into(),
        data: None,
    }
}

fn capability(hello: &Capabilities, name: &str) -> Result<(), Fault> {
    if hello.supports(name) {
        return Ok(());
    }
    Err(Fault {
        code: "unsupported".into(),
        message: format!("The runtime does not support {name}."),
        data: None,
    })
}

/// The caller owns an exclusive worker transfer until its seal is consumed.
/// Drop the worker after a failed upload; the protocol has no upload reset.
async fn upload<const MAX: u32>(
    worker: &dyn RuntimeWorker,
    mut input: impl Read,
) -> Result<Seal<MAX>, Fault> {
    let mut buffer = vec![0; CHUNK_BYTES as usize];
    let mut offset = 0;
    let mut hash = Sha256Hex::default();
    loop {
        let mut size = 0;
        while let Some(free) = buffer.get_mut(size..).filter(|free| !free.is_empty()) {
            match input.read(free) {
                Ok(0) => break,
                Ok(n) => size += n,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(_) => return Err(invalid()),
            }
        }
        if size == 0 {
            break;
        }
        let end = offset + size as u32;
        if end > MAX {
            return Err(invalid());
        }
        let bytes = buffer.get(..size).unwrap_or_default();
        hash.update(bytes);
        worker
            .request(Operation::StateChunk(StateChunk::Write {
                offset: Bounded::try_from(offset).map_err(|_| invalid())?,
                data: ChunkData::try_from(base64_encode(bytes)).map_err(|_| invalid())?,
            }))
            .await?;
        offset = end;
    }
    Ok(Seal {
        size: Bounded::try_from(offset).map_err(|_| invalid())?,
        digest: Sha256::try_from(hash.finish()).map_err(|_| invalid())?,
    })
}

async fn download<const MAX: u32>(
    worker: &dyn RuntimeWorker,
    seal: Seal<MAX>,
    mut staging: impl Write,
) -> Result<(), Fault> {
    let mut hash = Sha256Hex::default();
    let mut offset = 0;
    while offset < seal.size.get() {
        let size = CHUNK_BYTES.min(seal.size.get() - offset);
        let value = worker
            .request(Operation::StateChunk(StateChunk::Read {
                offset: Bounded::try_from(offset).map_err(|_| invalid())?,
                size: Bounded::try_from(size).map_err(|_| invalid())?,
            }))
            .await?;
        let part: StateChunkResult = serde_json::from_value(value).map_err(|_| invalid())?;
        if part.offset.get() != offset {
            return Err(invalid());
        }
        let bytes = base64_decode(part.data.as_str())
            .filter(|b| b.len() == size as usize)
            .ok_or_else(invalid)?;
        hash.update(&bytes);
        staging.write_all(&bytes).map_err(|_| invalid())?;
        offset += size;
    }
    if hash.finish() != seal.digest.as_str() {
        return Err(invalid());
    }
    Ok(())
}

pub async fn upload_source(
    worker: &dyn RuntimeWorker,
    hello: &Capabilities,
    source: &str,
) -> Result<SourceTransfer, Fault> {
    capability(hello, CHUNKED_SESSION)?;
    if source.is_empty() || source.len() > vis_guest::runtime::SOURCE_BYTES as usize {
        return Err(invalid());
    }
    upload(worker, source.as_bytes()).await
}

pub async fn read_source(
    worker: &dyn RuntimeWorker,
    hello: &Capabilities,
    seal: SourceTransfer,
) -> Result<String, Fault> {
    capability(hello, CHUNKED_SESSION)?;
    let mut source = Vec::new();
    download(worker, seal, &mut source).await?;
    String::from_utf8(source).map_err(|_| invalid())
}

/// Publish staging data only after the returned seal verifies.
pub async fn capture(
    worker: &dyn RuntimeWorker,
    hello: &Capabilities,
    staging: impl Write,
) -> Result<(), Fault> {
    capability(hello, CHUNKED_SESSION)?;
    let value = worker.request(Operation::CaptureState {}).await?;
    let seal: StateSeal = serde_json::from_value(value).map_err(|_| invalid())?;
    download(worker, seal, staging).await
}

/// Publish staging data only after the returned seal verifies.
pub async fn migrate(
    worker: &dyn RuntimeWorker,
    hello: &Capabilities,
    from: StateFormat,
    input: impl Read,
    staging: impl Write,
) -> Result<(), Fault> {
    capability(hello, MIGRATE_STATE)?;
    let seal = upload::<STATE_BYTES>(worker, input).await?;
    let value = worker
        .request(Operation::MigrateState { from, seal })
        .await?;
    let seal: StateSeal = serde_json::from_value(value).map_err(|_| invalid())?;
    download(worker, seal, staging).await
}

pub async fn restore(
    worker: &dyn RuntimeWorker,
    hello: &Capabilities,
    migrated: bool,
    input: impl Read,
) -> Result<(), Fault> {
    capability(
        hello,
        if migrated {
            MIGRATE_STATE
        } else {
            CHUNKED_SESSION
        },
    )?;
    let seal = upload(worker, input).await?;
    worker.request(Operation::RestoreState { seal }).await?;
    Ok(())
}
