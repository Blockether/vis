//! Binary frames on the same pipe as session control.

use super::wire::invalid;
use std::io::{self, IoSlice, Read, Write};
use vis_codec::etag::Sha256;
use vis_contract::{package, session_peer::Seal};

pub(super) const CHUNK_BYTES: usize = 65_536;

/// A chunk as the pipe has it behind the marker: whose it is, its size, and then its bytes.
#[derive(Clone, Copy, Debug)]
pub(super) struct Chunk {
    pub(super) id: u64,
    pub(super) size: usize,
}

impl Chunk {
    /// Read the head of a chunk.
    pub(super) fn read(input: &mut impl Read) -> io::Result<Self> {
        let mut id = [0; 8];
        let mut size = [0; 4];
        input
            .read_exact(&mut id)
            .and_then(|()| input.read_exact(&mut size))
            .map_err(incomplete)?;
        let size = usize::try_from(u32::from_be_bytes(size)).map_err(io::Error::other)?;
        if size > CHUNK_BYTES {
            return Err(invalid("bulk chunk exceeds bound"));
        }
        Ok(Self {
            id: u64::from_be_bytes(id),
            size,
        })
    }

    /// Put the bytes of the chunk behind the ones of `into`.
    pub(super) fn read_into(self, input: &mut impl Read, into: &mut Vec<u8>) -> io::Result<()> {
        into.reserve_exact(self.size);
        let size = u64::try_from(self.size).map_err(io::Error::other)?;
        if input.take(size).read_to_end(into)? == self.size {
            Ok(())
        } else {
            Err(invalid("incomplete bulk frame"))
        }
    }
}

fn incomplete(error: io::Error) -> io::Error {
    if error.kind() == io::ErrorKind::UnexpectedEof {
        invalid("incomplete bulk frame")
    } else {
        error
    }
}

/// Write a chunk with its marker and its head. The bytes go to the pipe without a copy.
pub(super) fn write_chunk(output: &mut impl Write, id: u64, bytes: &[u8]) -> io::Result<()> {
    if bytes.len() > CHUNK_BYTES {
        return Err(invalid("bulk chunk exceeds bound"));
    }
    let mut head = [0; 13];
    head[1..9].copy_from_slice(&id.to_be_bytes());
    let size = u32::try_from(bytes.len()).map_err(io::Error::other)?;
    head[9..].copy_from_slice(&size.to_be_bytes());
    let mut parts = [IoSlice::new(&head), IoSlice::new(bytes)];
    let mut left = &mut parts[..];
    while !left.is_empty() {
        match output.write_vectored(left) {
            Ok(0) => return Err(io::ErrorKind::WriteZero.into()),
            Ok(written) => IoSlice::advance_slices(&mut left, written),
            Err(error) if error.kind() == io::ErrorKind::Interrupted => {}
            Err(error) => return Err(error),
        }
    }
    Ok(())
}

pub(super) fn seal(bytes: &[u8]) -> Seal {
    Seal {
        bytes: u64::try_from(bytes.len()).expect("source length fits u64"),
        sha256: package::Sha256(Sha256::digest(bytes)),
    }
}
