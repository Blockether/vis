//! The inline attachment BLOB codecs. A row's decoded size is independent of its codec.

use crate::compression;
use std::{borrow::Cow, fmt};

pub const RAW: &str = "raw";
pub const ZSTD: &str = "zstd";
pub const MIN_BYTES: usize = 1024;
pub const MIN_SAVING_PERCENT: u64 = 10;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    UnknownCodec(String),
    Zstandard(compression::Error),
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnknownCodec(codec) => write!(out, "attachment/unknown-codec: {codec}"),
            Self::Zstandard(e) => e.fmt(out),
        }
    }
}
impl std::error::Error for Error {}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Packed<'a> {
    pub codec: &'static str,
    pub bytes: Cow<'a, [u8]>,
}

/// Use Zstandard only for data at least 1 KiB long when the verified round
/// trip saves at least 10 percent. Failure leaves the payload unchanged.
pub fn pack(data: &[u8]) -> Packed<'_> {
    if data.len() >= MIN_BYTES
        && let Ok(frame) = compression::compress(data)
        && (frame.len() as u64) * 100 <= (100 - MIN_SAVING_PERCENT) * (data.len() as u64)
        && compression::decompress(&frame, data.len()).is_ok_and(|decoded| decoded == data)
    {
        return Packed {
            codec: ZSTD,
            bytes: Cow::Owned(frame),
        };
    }
    Packed {
        codec: RAW,
        bytes: Cow::Borrowed(data),
    }
}

/// Missing bytes are an absent attachment, even with an unknown codec.
/// A missing codec with present bytes is an older raw row. The maximum size
/// bounds decompression only; raw data do not allocate.
pub fn unpack<'a>(
    stored: Option<&'a [u8]>,
    codec: Option<&str>,
    max_size: usize,
) -> Result<Option<Cow<'a, [u8]>>, Error> {
    let Some(stored) = stored else {
        return Ok(None);
    };
    match codec.unwrap_or(RAW) {
        RAW => Ok(Some(Cow::Borrowed(stored))),
        ZSTD => compression::decompress(stored, max_size)
            .map(Cow::Owned)
            .map(Some)
            .map_err(Error::Zstandard),
        codec => Err(Error::UnknownCodec(codec.into())),
    }
}
