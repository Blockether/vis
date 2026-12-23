//! Binary frames on the same pipe as session control.

use super::wire::invalid;
use serde::{Deserialize, Serialize};
use std::io::{self, Read, Write};
use vis_codec::etag::Sha256;

pub(super) const CHUNK_BYTES: usize = 65_536;

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Seal {
    pub bytes: u64,
    pub sha256: String,
}

pub(super) fn read_chunk(input: &mut impl Read) -> io::Result<(u64, Vec<u8>)> {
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
    let mut bytes = vec![0; size];
    input.read_exact(&mut bytes).map_err(incomplete)?;
    Ok((u64::from_be_bytes(id), bytes))
}

fn incomplete(error: io::Error) -> io::Error {
    if error.kind() == io::ErrorKind::UnexpectedEof {
        invalid("incomplete bulk frame")
    } else {
        error
    }
}

pub(super) fn write_chunk(output: &mut impl Write, id: u64, bytes: &[u8]) -> io::Result<()> {
    if bytes.len() > CHUNK_BYTES {
        return Err(invalid("bulk chunk exceeds bound"));
    }
    let mut header = [0; 13];
    header[1..9].copy_from_slice(&id.to_be_bytes());
    let size = u32::try_from(bytes.len()).map_err(io::Error::other)?;
    header[9..].copy_from_slice(&size.to_be_bytes());
    output.write_all(&header)?;
    output.write_all(bytes)
}

pub(super) fn hex(bytes: &[u8]) -> String {
    const HEX: &[u8] = b"0123456789abcdef";
    let mut out = String::with_capacity(bytes.len() * 2);
    for &byte in bytes {
        out.push(char::from(HEX[usize::from(byte >> 4)]));
        out.push(char::from(HEX[usize::from(byte & 15)]));
    }
    out
}

pub(super) fn seal(bytes: &[u8]) -> Seal {
    Seal {
        bytes: u64::try_from(bytes.len()).expect("source length fits u64"),
        sha256: hex(&Sha256::digest(bytes)),
    }
}
