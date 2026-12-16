//! Bound media before native decoders allocate pixels or resample audio.
const MAX_SIDE: u32 = 8192;
const MAX_PIXELS: u32 = 4096 * 4096;
const MAX_SECONDS: u32 = 60;
const MAX_FRAMES: u32 = 48000 * MAX_SECONDS;

pub(super) fn images(images: &[Vec<u8>]) -> Option<()> {
    let mut remaining = MAX_PIXELS;
    for image in images {
        // inference_media has already checked the signature against the MIME type.
        let (width, height) = if image.starts_with(b"\x89PNG") {
            let header = image.get(8..33)?;
            if !header.starts_with(b"\0\0\0\rIHDR") {
                return None;
            }
            (
                u32::from_be_bytes(header.get(8..12)?.try_into().ok()?),
                u32::from_be_bytes(header.get(12..16)?.try_into().ok()?),
            )
        } else {
            jpeg_dimensions(image.get(2..)?)?
        };
        if !(1..=MAX_SIDE).contains(&width) || !(1..=MAX_SIDE).contains(&height) {
            return None;
        }
        remaining = remaining.checked_sub(width.checked_mul(height)?)?;
    }
    Some(())
}

fn jpeg_dimensions(mut bytes: &[u8]) -> Option<(u32, u32)> {
    loop {
        bytes = bytes.strip_prefix(&[0xff])?;
        while let Some(rest) = bytes.strip_prefix(&[0xff]) {
            bytes = rest;
        }
        let (&marker, rest) = bytes.split_first()?;
        let len = usize::from(u16::from_be_bytes(rest.get(..2)?.try_into().ok()?));
        let (segment, next) = rest.split_at_checked(len)?;
        let payload = segment.get(2..)?;
        match marker {
            0xc0..=0xc2 => {
                let &[8, h, hh, w, ww, channels, ref components @ ..] = payload else {
                    return None;
                };
                if !(1..=4).contains(&channels)
                    || components.len() != usize::from(channels).checked_mul(3)?
                {
                    return None;
                }
                return Some((
                    u16::from_be_bytes([w, ww]).into(),
                    u16::from_be_bytes([h, hh]).into(),
                ));
            }
            0xc4 | 0xdb | 0xdd | 0xe0..=0xef | 0xfe => bytes = next,
            _ => return None,
        }
    }
}

fn word(bytes: &[u8]) -> Option<u32> {
    Some(u32::from_le_bytes(bytes.get(..4)?.try_into().ok()?))
}

pub(super) fn wav(bytes: &[u8]) -> Option<()> {
    if usize::try_from(word(bytes.get(4..)?)?).ok()? != bytes.len().checked_sub(8)? {
        return None;
    }
    let mut chunks = bytes.get(12..)?;
    let mut format = None;
    let mut data = None;
    let mut fact = None;
    while !chunks.is_empty() {
        let (header, rest) = chunks.split_at_checked(8)?;
        let (kind, length) = header.split_at_checked(4)?;
        let size = word(length)?;
        let (chunk, tail) = rest.split_at_checked(usize::try_from(size).ok()?)?;
        match kind {
            b"fmt " if format.is_none() => format = Some(chunk),
            b"data" if data.is_none() && format.is_some() => data = Some(size),
            b"fact" if fact.is_none() => fact = Some(word(chunk)?),
            b"fmt " | b"data" | b"fact" => return None,
            _ => {}
        }
        chunks = if size % 2 == 1 { tail.get(1..)? } else { tail };
    }
    check_format(format?, data?, fact)
}

fn short(bytes: &[u8]) -> Option<u16> {
    Some(u16::from_le_bytes(bytes.get(..2)?.try_into().ok()?))
}

fn check_format(fmt: &[u8], size: u32, fact: Option<u32>) -> Option<()> {
    let channels = short(fmt.get(2..)?)?;
    let rate = word(fmt.get(4..)?)?;
    let bits = short(fmt.get(14..)?)?;
    if !matches!((short(fmt)?, bits), (1, 8 | 16 | 24 | 32) | (3, 32))
        || !(1..=2).contains(&channels)
        || !(8000..=192000).contains(&rate)
    {
        return None;
    }
    let align = channels.checked_mul(bits / 8)?;
    let frames = size.checked_div(u32::from(align))?;
    (short(fmt.get(12..)?)? == align
        && word(fmt.get(8..)?)? == rate.checked_mul(u32::from(align))?
        && size.is_multiple_of(u32::from(align))
        && fact.is_none_or(|count| count == frames)
        && (1..=MAX_FRAMES.min(rate.checked_mul(MAX_SECONDS)?)).contains(&frames))
    .then_some(())
}
