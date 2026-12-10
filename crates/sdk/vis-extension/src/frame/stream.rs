use std::io;

use super::{CHUNK_BYTES, Frame, invalid};

/// Split one stream into bounded frames followed by an explicit empty frame.
/// Interleave ready control frames between chunks when writing to a pipe.
pub fn chunks(stream: u64, bytes: &[u8]) -> impl Iterator<Item = Frame> + '_ {
    bytes
        .chunks(CHUNK_BYTES)
        .chain(std::iter::once(&[][..]))
        .map(move |part| Frame::Chunk {
            stream,
            bytes: part.to_vec(),
        })
}

/// Validate chunks for a stream already opened by a control operation. This
/// doesn't retain payloads. The caller must enforce any operation-specific seal.
#[derive(Debug)]
pub struct ChunkStream {
    stream: u64,
    remaining: u64,
    ended: bool,
}

impl ChunkStream {
    /// `size` is the exact byte count from the opening control frame.
    pub fn new(stream: u64, size: u64) -> Self {
        Self {
            stream,
            remaining: size,
            ended: false,
        }
    }

    /// Skip control frames, validate a bulk frame and return its bytes.
    /// The empty slice is the terminator. Keep routing control frames separately.
    pub fn accept<'a>(&mut self, frame: &'a Frame) -> io::Result<Option<&'a [u8]>> {
        let Frame::Chunk { stream, bytes } = frame else {
            return Ok(None);
        };
        if *stream != self.stream || self.ended || bytes.len() > CHUNK_BYTES {
            return Err(invalid("Unexpected bulk chunk."));
        }
        if bytes.is_empty() {
            if self.remaining != 0 {
                return Err(invalid("Bulk stream ended before its declared size."));
            }
            self.ended = true;
        } else {
            let size =
                u64::try_from(bytes.len()).map_err(|_| invalid("Invalid bulk chunk length."))?;
            self.remaining = self
                .remaining
                .checked_sub(size)
                .ok_or_else(|| invalid("Bulk stream exceeded its declared size."))?;
        }
        Ok(Some(bytes))
    }

    /// Call on EOF or before consuming a sealed transfer.
    pub fn finish(self) -> io::Result<()> {
        if self.ended {
            Ok(())
        } else {
            Err(invalid("Bulk stream is missing its terminator."))
        }
    }
}
