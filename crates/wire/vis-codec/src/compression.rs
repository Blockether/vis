//! One content-sized Zstandard frame. The default encoder and the decoder are pure Rust.

mod blocks;

use blocks::{BLOCK, Blocks};
use ruzstd::{
    decoding::{BlockDecodingStrategy, FrameDecoder, StreamingDecoder},
    encoding::{CompressionLevel, FrameCompressor},
};
use std::{
    cell::Cell,
    fmt,
    io::{self, Cursor, Read, Write},
};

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
    compress_rust(data)
}

type Encoder = FrameCompressor<Cursor<Vec<u8>>, Vec<u8>, Blocks>;

/// A thread keeps the copy of its last payload up to this size.
const KEPT_BYTES: usize = 256 * 1024;

thread_local! {
    // The encoder and the decoder make hundreds of tables. Each thread makes them once.
    static ENCODER: Cell<Option<Box<Encoder>>> = const { Cell::new(None) };
    static DECODER: Cell<Option<Box<FrameDecoder>>> = const { Cell::new(None) };
}

fn compress_rust(data: &[u8]) -> Result<Vec<u8>, Error> {
    let mut encoder = ENCODER.take().unwrap_or_else(|| {
        let blocks = Blocks::default();
        Box::new(Encoder::new_with_matcher(blocks, CompressionLevel::Fastest))
    });
    let mut blocks = encoder.replace_matcher(Blocks::default());
    blocks.start(data.len());
    encoder.replace_matcher(blocks);
    let mut source = encoder.take_source().unwrap_or_default().into_inner();
    source.clear();
    source.extend_from_slice(data);
    encoder.set_source(Cursor::new(source));
    // Room for the larger header, and for the usual size of a frame of JSON.
    encoder.set_drain(Vec::with_capacity((data.len() / 3).saturating_add(64)));
    encoder.compress();
    let frame = encoder.take_drain().unwrap_or_default();
    if data.len() > KEPT_BYTES {
        encoder.take_source();
    }
    ENCODER.set(Some(encoder));
    with_size(frame, data.len())
}

/// The encoder writes a window descriptor but no size or dictionary id.
/// Install a sized frame header. The blocks and content checksum do not change.
fn with_size(mut frame: Vec<u8>, n: usize) -> Result<Vec<u8>, Error> {
    if frame.len() < 6 || !frame.starts_with(&MAGIC) || frame[4] & !4 != 0 {
        return Err(Error::Compress);
    }
    let window = window_size(frame[5]);
    let single_segment = n as u64 <= window;
    if single_segment {
        frame[4] |= 0x20;
    }
    let (size, width) = match n {
        0..=255 => (n, 1),
        256..=65_791 => {
            frame[4] |= 0x40;
            (n - 256, 2)
        }
        _ => {
            frame[4] |= 0x80;
            (n, 4)
        }
    };
    let index = if single_segment { 5 } else { 6 };
    frame.splice(index..6, size.to_le_bytes().into_iter().take(width));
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

/// The size of the content that the header of a frame tells.
pub fn content_size(frame: &[u8]) -> Result<u64, Error> {
    header(frame).map(|(size, _)| size)
}

/// Expand exactly one frame. Check the content size and bound the decoder's
/// window before allocation. Do not copy more than the declared size.
pub fn decompress(frame: &[u8], max_size: usize) -> Result<Vec<u8>, Error> {
    let bounds = Bounds::read(frame, max_size)?;
    // A few bytes can declare any size, so the first request follows the bytes that are there.
    let likely = BLOCK.max(frame.len().saturating_mul(32));
    let mut out = Vec::with_capacity(likely.min(bounds.size as usize));
    expand(frame, &bounds, &mut out)?;
    Ok(out)
}

/// Whether `frame` is one frame that expands to exactly `data`.
pub fn is_frame_of(frame: &[u8], data: &[u8]) -> bool {
    let mut rest = Rest(data);
    Bounds::read(frame, data.len()).is_ok_and(|bounds| expand(frame, &bounds, &mut rest).is_ok())
        && rest.0.is_empty()
}

/// Compares what is written to it with the bytes that must come.
struct Rest<'a>(&'a [u8]);

impl Write for Rest<'_> {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.0 = self
            .0
            .strip_prefix(bytes)
            .ok_or(io::ErrorKind::InvalidData)?;
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// What a frame declares, inside the limits of the caller.
struct Bounds {
    size: u64,
    window: u64,
    max_window: u64,
}

impl Bounds {
    fn read(frame: &[u8], max_size: usize) -> Result<Self, Error> {
        let (size, window) = header(frame)?;
        let limit = max_size.min(MAX_EXPANDED_BYTES);
        if size > limit as u64 {
            return Err(Error::TooLarge { size, limit });
        }
        // A standard frame can have a window larger than its content, especially
        // for small payloads. Bound overhead independently of the output limit.
        let limit = limit.max(BLOCK);
        let max_window = limit as u64;
        if window > max_window {
            return Err(Error::TooLarge {
                size: window,
                limit,
            });
        }
        Ok(Self {
            size,
            window,
            max_window,
        })
    }
}

fn expand(frame: &[u8], bounds: &Bounds, out: &mut impl Write) -> Result<(), Error> {
    let mut reader = DECODER.take().unwrap_or_default();
    reader.set_max_window_size(bounds.max_window);
    read_blocks(&mut reader, frame, bounds.size, out)?;
    // A thread does not keep a large window, nor a decoder that stopped in a frame.
    if bounds.window <= BLOCK as u64 {
        DECODER.set(Some(reader));
    }
    Ok(())
}

fn read_blocks(
    reader: &mut FrameDecoder,
    mut input: &[u8],
    size: u64,
    out: &mut impl Write,
) -> Result<(), Error> {
    reader.init(&mut input).map_err(|_| Error::InvalidFrame)?;
    let mut left = size;
    while !reader.is_finished() {
        reader
            .decode_blocks(&mut input, BlockDecodingStrategy::UptoBlocks(1))
            .map_err(|_| Error::InvalidFrame)?;
        left = left
            .checked_sub(reader.can_collect() as u64)
            .ok_or(Error::SizeMismatch)?;
        reader
            .collect_to_writer(&mut *out)
            .map_err(|_| Error::InvalidFrame)?;
    }
    if left != 0 {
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
    Ok(())
}

/// The decoder of a stream keeps this many of the last bytes at most.
const MAX_STREAM_WINDOW: u64 = 64 * 1024 * 1024;

/// Expand one frame while it is read, for a file that does not fit in memory. The caller limits the bytes.
pub fn reader<R: Read>(input: R) -> io::Result<impl Read> {
    StreamingDecoder::new_with_max_window_size(input, MAX_STREAM_WINDOW)
        .map(Expanded)
        .map_err(io::Error::other)
}

/// The content of a frame. Its last read checks the checksum.
struct Expanded<R: Read>(StreamingDecoder<R, FrameDecoder>);

impl<R: Read> Read for Expanded<R> {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        let count = self.0.read(out)?;
        let frame = &self.0.decoder;
        if count == 0
            && !out.is_empty()
            && let Some(checksum) = frame.get_checksum_from_data()
            && Some(checksum) != frame.get_calculated_checksum()
        {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                Error::InvalidChecksum,
            ));
        }
        Ok(count)
    }
}

/// Expand a small asset packed by vis-gen.
#[expect(
    clippy::expect_used,
    reason = "vis-gen checks the embedded frame against its source"
)]
pub fn embedded(frame: &'static [u8]) -> Vec<u8> {
    decompress(frame, 128 * 1024).expect("valid generated asset")
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_testkit::heap::{Counting, used};

    #[global_allocator]
    static HEAP: Counting = Counting;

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
    fn a_stream_gives_the_content_and_refuses_a_bad_checksum() {
        let data = mixed(3 * BLOCK + 17);
        let mut frame = compress(&data).unwrap();
        let read = |frame: &[u8]| {
            let mut out = Vec::new();
            reader(frame)?.read_to_end(&mut out).map(|_| out)
        };
        assert_eq!(read(&frame).unwrap(), data);
        assert!(read(&frame[..frame.len() / 2]).is_err());
        *frame.last_mut().unwrap() ^= 1;
        assert!(read(&frame).is_err());
        assert!(read(b"no frame").is_err());
    }

    /// Bytes with repeats of many lengths, noise and long runs.
    fn mixed(n: usize) -> Vec<u8> {
        let mut state = 0x9E37_79B9_u32;
        let mut out = Vec::with_capacity(n + 64);
        while out.len() < n {
            state = state.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
            match state >> 30 {
                0 => out.extend_from_slice(&state.to_le_bytes()),
                1 => out.extend_from_slice(format!("{{\"id\":{},\"at\":", state >> 20).as_bytes()),
                2 => out.extend(std::iter::repeat_n(b' ', (state >> 24) as usize & 31)),
                _ => {
                    let from = (state >> 8) as usize % (out.len() + 1);
                    let to = out.len().min(from + (state >> 26) as usize);
                    out.extend_from_within(from..to);
                }
            }
        }
        out.truncate(n);
        out
    }

    /// Stored frames and embedded assets are compared as bytes, so the blocks are the ones of `ruzstd`.
    #[test]
    fn a_used_encoder_writes_the_same_blocks_as_a_new_one() {
        let around = |n: usize| [n - 1, n, n + 1];
        let mut sizes: Vec<_> = (0..64).chain((64..12_000).step_by(397)).collect();
        sizes.extend([BLOCK, 2 * BLOCK, 3 * BLOCK].into_iter().flat_map(around));
        sizes.extend([2 * BLOCK + 9_000, 700_001, 30]);
        for n in sizes {
            let mut one_byte = mixed(n);
            let last = n.saturating_sub(BLOCK);
            one_byte[last..].fill(7);
            for data in [mixed(n), one_byte] {
                let theirs =
                    ruzstd::encoding::compress_to_vec(&data[..], CompressionLevel::Fastest);
                assert_eq!(
                    compress(&data).unwrap(),
                    with_size(theirs, n).unwrap(),
                    "{n}"
                );
            }
        }
    }

    #[test]
    fn a_frame_belongs_to_its_bytes_only() {
        let data = mixed(300_000);
        let frame = compress(&data).unwrap();
        assert!(is_frame_of(&frame, &data));
        assert!(!is_frame_of(&frame, &data[1..]));
        assert!(!is_frame_of(&frame, &data[..data.len() - 1]));
        for at in [0, 131_072, 299_999] {
            let mut other = data.clone();
            other[at] ^= 1;
            assert!(!is_frame_of(&frame, &other), "{at}");
        }
        assert!(is_frame_of(&frame, &data), "a failure leaves no trace");
    }

    /// The gateway packs each step and each request, most of them smaller than 10 KiB.
    #[test]
    fn a_thread_uses_its_tables_again() {
        let data = mixed(10_000);
        let frame = compress(&data).unwrap();
        assert_eq!(decompress(&frame, data.len()).unwrap(), data);
        let (_, write) = used(|| compress(&data));
        // `ruzstd` asks for 130 KiB for each frame.
        assert!(write.bytes <= 270_000 && write.requests <= 200, "{write:?}");
        let (_, read) = used(|| decompress(&frame, data.len()));
        assert_eq!((read.requests, read.bytes), (1, data.len()));
        let (_, check) = used(|| is_frame_of(&frame, &data));
        assert_eq!(check.requests, 0);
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
