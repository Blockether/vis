//! One content-sized Zstandard frame. The default encoder and the decoder are pure Rust.

use ruzstd::decoding::{BlockDecodingStrategy, FrameDecoder};
use std::fmt;

const MAGIC: [u8; 4] = [0x28, 0xb5, 0x2f, 0xfd];
pub const MAX_EXPANDED_BYTES: usize = i32::MAX as usize;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    InvalidFrame,
    MissingSize,
    TooLarge { size: u64, limit: usize },
    SizeMismatch,
    InvalidChecksum,
    TrailingBytes,
    Compress,
}

impl fmt::Display for Error {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidFrame => out.write_str("Invalid Zstandard frame"),
            Self::MissingSize => out.write_str("Zstandard frame has no content size"),
            Self::TooLarge { size, limit } => {
                write!(out, "Zstandard content size {size} exceeds {limit}")
            }
            Self::SizeMismatch => out.write_str("Zstandard content size does not match"),
            Self::InvalidChecksum => out.write_str("Invalid Zstandard checksum"),
            Self::TrailingBytes => out.write_str("Unexpected bytes after the Zstandard frame"),
            Self::Compress => out.write_str("Zstandard compression failed"),
        }
    }
}
impl std::error::Error for Error {}

pub fn compress(data: &[u8]) -> Result<Vec<u8>, Error> {
    if data.len() > MAX_EXPANDED_BYTES {
        return Err(Error::TooLarge {
            size: data.len() as u64,
            limit: MAX_EXPANDED_BYTES,
        });
    }
    #[cfg(all(feature = "zstd-c", not(target_arch = "wasm32")))]
    {
        zstd::bulk::compress(data, 3).map_err(|_| Error::Compress)
    }
    #[cfg(not(all(feature = "zstd-c", not(target_arch = "wasm32"))))]
    {
        compress_rust(data)
    }
}

#[cfg(any(test, not(all(feature = "zstd-c", not(target_arch = "wasm32")))))]
fn compress_rust(data: &[u8]) -> Result<Vec<u8>, Error> {
    use ruzstd::encoding::{CompressionLevel, compress_to_vec};
    let mut frame = compress_to_vec(data, CompressionLevel::Fastest);
    // The encoder writes a window descriptor but no size or dictionary id.
    // Install a sized frame header. The blocks and content checksum do not change.
    if frame.len() < 6 || !frame.starts_with(&MAGIC) || frame[4] & !4 != 0 {
        return Err(Error::Compress);
    }
    let n = data.len();
    let window = window_size(frame[5]);
    let single_segment = n as u64 <= window;
    if single_segment {
        frame[4] |= 0x20;
    }
    let size = match n {
        0..=255 => vec![n as u8],
        256..=65_791 => {
            frame[4] |= 0x40;
            ((n - 256) as u16).to_le_bytes().to_vec()
        }
        _ => {
            frame[4] |= 0x80;
            (n as u32).to_le_bytes().to_vec()
        }
    };
    let index = if single_segment { 5 } else { 6 };
    frame.splice(index..6, size);
    Ok(frame)
}

fn window_size(descriptor: u8) -> u64 {
    let base = 1u64 << (10 + (descriptor >> 3));
    base + (base / 8) * u64::from(descriptor & 7)
}

fn header(frame: &[u8]) -> Result<(u64, u64), Error> {
    if !frame.starts_with(&MAGIC) {
        return Err(Error::InvalidFrame);
    }
    let descriptor = *frame.get(4).ok_or(Error::InvalidFrame)?;
    if descriptor & 8 != 0 {
        return Err(Error::InvalidFrame);
    }
    let single_segment = descriptor & 0x20 != 0;
    let (offset, window) = if single_segment {
        (5, None)
    } else {
        (
            6,
            Some(window_size(*frame.get(5).ok_or(Error::InvalidFrame)?)),
        )
    };
    let offset = offset + [0, 1, 2, 4][usize::from(descriptor & 3)];
    let field_size = [usize::from(single_segment), 2, 4, 8][usize::from(descriptor >> 6)];
    if field_size == 0 {
        return Err(Error::MissingSize);
    }
    let field = frame
        .get(offset..offset + field_size)
        .ok_or(Error::InvalidFrame)?;
    let mut size_bytes = [0; 8];
    size_bytes[..field_size].copy_from_slice(field);
    let size = u64::from_le_bytes(size_bytes) + if field_size == 2 { 256 } else { 0 };
    Ok((size, window.unwrap_or(size)))
}

/// Expand exactly one frame. Check the content size and bound the decoder's
/// window before allocation. Do not copy more than the declared size.
pub fn decompress(frame: &[u8], max_size: usize) -> Result<Vec<u8>, Error> {
    let (size, window) = header(frame)?;
    let limit = max_size.min(MAX_EXPANDED_BYTES);
    if size > limit as u64 {
        return Err(Error::TooLarge { size, limit });
    }
    // A standard frame can have a window larger than its content, especially
    // for small payloads. Bound overhead independently of the output limit.
    let window_limit = (limit as u64).max(128 * 1024);
    if window > window_limit {
        return Err(Error::TooLarge {
            size: window,
            limit: window_limit as usize,
        });
    }
    let mut input = frame;
    let mut reader = FrameDecoder::new();
    reader.set_max_window_size(window_limit);
    reader.init(&mut input).map_err(|_| Error::InvalidFrame)?;
    let mut out = Vec::with_capacity((size as usize).min(128 * 1024));
    while !reader.is_finished() {
        reader
            .decode_blocks(&mut input, BlockDecodingStrategy::UptoBlocks(1))
            .map_err(|_| Error::InvalidFrame)?;
        if reader.can_collect() as u64 > size - out.len() as u64 {
            return Err(Error::SizeMismatch);
        }
        reader
            .collect_to_writer(&mut out)
            .map_err(|_| Error::InvalidFrame)?;
    }
    if out.len() as u64 != size {
        return Err(Error::SizeMismatch);
    }
    if !input.is_empty() {
        return Err(Error::TrailingBytes);
    }
    if let Some(checksum) = reader.get_checksum_from_data()
        && Some(checksum) != reader.get_calculated_checksum()
    {
        return Err(Error::InvalidChecksum);
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn content_size_boundaries_and_empty_frame() {
        for n in [0, 1, 255, 256, 65_791, 65_792, 131_072, 1_048_576] {
            let data = vec![b'x'; n];
            let frame = compress_rust(&data).unwrap();
            assert_eq!(header(&frame).unwrap().0, n as u64);
            assert_eq!(decompress(&frame, n).unwrap(), data);
            let frame = compress(&data).unwrap();
            assert_eq!(decompress(&frame, n).unwrap(), data);
        }
    }

    #[test]
    fn rejects_bad_missing_and_wrong_content_sizes() {
        let data = b"example";
        let mut frame = compress_rust(data).unwrap();
        assert_eq!(
            decompress(&frame, 6),
            Err(Error::TooLarge { size: 7, limit: 6 })
        );
        frame[5] = 4;
        assert!(matches!(
            decompress(&frame, 7),
            Err(Error::SizeMismatch | Error::InvalidFrame)
        ));
        frame[5] = 8;
        assert_eq!(decompress(&frame, 8), Err(Error::SizeMismatch));
        let without_size = ruzstd::encoding::compress_to_vec(
            data.as_slice(),
            ruzstd::encoding::CompressionLevel::Fastest,
        );
        assert_eq!(decompress(&without_size, 8), Err(Error::MissingSize));
    }

    #[test]
    fn refuses_bad_checksum_and_more_than_one_frame() {
        let mut frame = compress_rust(b"data").unwrap();
        let last = frame.last_mut().unwrap();
        *last ^= 1;
        assert_eq!(decompress(&frame, 4), Err(Error::InvalidChecksum));
        frame.pop();
        assert_eq!(decompress(&frame, 4), Err(Error::InvalidFrame));
        let frame = compress_rust(b"data").unwrap();
        assert_eq!(
            decompress(&[frame.clone(), frame].concat(), 8),
            Err(Error::TrailingBytes)
        );
    }
}
