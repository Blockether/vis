//! Local vision estimate, not a billing rate. Only read bounded image headers.
use vis_llm_providers::canonical::{Content, Message, Part};

const HEADER_BYTES: usize = 64 * 1024;
pub const LOW_DETAIL_TOKENS: u64 = 85;
pub const UNKNOWN_TOKENS: u64 = 765;
pub const MAX_TOKENS: u64 = 8 * 170 + LOW_DETAIL_TOKENS;

pub fn part(part: &Part) -> u64 {
    if let Content::Image { url, detail } = &part.content {
        url_tokens(url, detail.as_deref())
    } else {
        0
    }
}

pub fn message(message: &Message) -> u64 {
    message.parts.iter().map(part).sum()
}

fn url_tokens(url: &str, detail: Option<&str>) -> u64 {
    if detail == Some("low") {
        return LOW_DETAIL_TOKENS;
    }
    dimensions(url).map_or(UNKNOWN_TOKENS, |(w, h)| tile_tokens(w, h))
}

fn dimensions(url: &str) -> Option<(u32, u32)> {
    let payload = url.strip_prefix("data:")?.split_once(";base64,")?.1;
    // Whole groups only. A JPEG can have metadata before the frame header.
    let end = payload.len().min(HEADER_BYTES / 3 * 4) & !3;
    let header = vis_codec::base64::base64_decode(payload.get(..end)?)?;
    header_dimensions(&header)
}

/// Scale down to a long side of 2048 and a short side of 768. Keep the
/// ratio exact until rounding up to tiles, including at a tile boundary.
fn tile_tokens(width: u32, height: u32) -> u64 {
    let long = u64::from(width.max(height));
    let short = u64::from(width.min(height));
    let tiles = |side: u64| {
        side.div_ceil(512)
            .min(side.saturating_mul(4).div_ceil(long.max(1)))
            .min(
                side.saturating_mul(3)
                    .div_ceil(short.saturating_mul(2).max(1)),
            )
    };
    let count = tiles(long).saturating_mul(tiles(short));
    LOW_DETAIL_TOKENS
        .saturating_add(count.saturating_mul(170))
        .min(MAX_TOKENS)
}

fn take<const N: usize>(bytes: &[u8], at: usize) -> Option<[u8; N]> {
    Some(*bytes.get(at..)?.first_chunk()?)
}

fn header_dimensions(bytes: &[u8]) -> Option<(u32, u32)> {
    let le16 = |at| Some(u32::from(u16::from_le_bytes(take(bytes, at)?)));
    if bytes.starts_with(b"\x89PNG\r\n") && bytes.get(12..)?.starts_with(b"IHDR") {
        return Some((
            u32::from_be_bytes(take(bytes, 16)?),
            u32::from_be_bytes(take(bytes, 20)?),
        ));
    }
    if let Some(frame) = bytes.strip_prefix(b"\xff\xd8") {
        return jpeg_dimensions(frame);
    }
    if bytes.starts_with(b"GIF8") {
        return Some((le16(6)?, le16(8)?));
    }
    if bytes.starts_with(b"BM") {
        return Some((
            i32::from_le_bytes(take(bytes, 18)?).unsigned_abs(),
            i32::from_le_bytes(take(bytes, 22)?).unsigned_abs(),
        ));
    }
    if !bytes.starts_with(b"RIFF") || !bytes.get(8..)?.starts_with(b"WEBP") {
        return None;
    }
    match &take::<4>(bytes, 12)? {
        b"VP8 " => Some((le16(26)? & 0x3fff, le16(28)? & 0x3fff)),
        b"VP8L" => {
            let bits = u32::from_le_bytes(take(bytes, 21)?);
            Some((
                (bits & 0x3fff).saturating_add(1),
                ((bits >> 14) & 0x3fff).saturating_add(1),
            ))
        }
        b"VP8X" => {
            let side = |at| {
                let [a, b, c] = take(bytes, at)?;
                Some(u32::from_le_bytes([a, b, c, 0]).saturating_add(1))
            };
            Some((side(24)?, side(27)?))
        }
        _ => None,
    }
}

fn jpeg_dimensions(mut bytes: &[u8]) -> Option<(u32, u32)> {
    loop {
        let (_, tail) = bytes.split_at_checked(bytes.iter().position(|b| *b == 0xff)?)?;
        let [_, marker, rest @ ..] = tail else {
            return None;
        };
        match *marker {
            0xff => bytes = tail.get(1..)?,
            0x01 | 0xd0..=0xd8 => bytes = rest,
            0xd9 | 0xda => return None,
            0xc0..=0xc3 | 0xc5..=0xc7 | 0xc9..=0xcb | 0xcd..=0xcf => {
                let side = |at| Some(u32::from(u16::from_be_bytes(take(rest, at)?)));
                return Some((side(5)?, side(3)?));
            }
            _ => {
                let len = usize::from(u16::from_be_bytes(take(rest, 0)?));
                if len < 2 {
                    return None;
                }
                bytes = rest.get(len..)?;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use vis_llm_providers::canonical::Role;

    fn url(bytes: &[u8]) -> String {
        format!(
            "data:image/png;base64,{}",
            vis_codec::base64::base64_encode(bytes)
        )
    }

    fn png(width: u32, height: u32) -> Vec<u8> {
        let mut bytes = b"\x89PNG\r\n\x1a\n".to_vec();
        bytes.extend_from_slice(&13u32.to_be_bytes());
        bytes.extend_from_slice(b"IHDR");
        bytes.extend_from_slice(&width.to_be_bytes());
        bytes.extend_from_slice(&height.to_be_bytes());
        bytes.extend_from_slice(&[8, 6, 0, 0, 0]);
        bytes.extend_from_slice(&0u32.to_be_bytes());
        bytes
    }

    fn jpeg(width: u16, height: u16) -> Vec<u8> {
        let mut bytes = vec![0xff, 0xd8, 0xff, 0xe0, 0x00, 0x04, 0x00, 0x00];
        bytes.extend_from_slice(&[0xff, 0xc0, 0x00, 0x11, 0x08]);
        bytes.extend_from_slice(&height.to_be_bytes());
        bytes.extend_from_slice(&width.to_be_bytes());
        bytes.extend_from_slice(&[3, 1, 0x22, 0, 2, 0x11, 1, 3, 0x11, 1]);
        bytes
    }

    fn gif(width: u16, height: u16) -> Vec<u8> {
        let mut bytes = b"GIF89a".to_vec();
        bytes.extend_from_slice(&width.to_le_bytes());
        bytes.extend_from_slice(&height.to_le_bytes());
        bytes.extend_from_slice(&[0; 8]);
        bytes
    }

    /// A WebP whose canvas size sits in the VP8X chunk, minus one per field.
    fn webp(width: u32, height: u32) -> Vec<u8> {
        let mut bytes = b"RIFF".to_vec();
        bytes.extend_from_slice(&22u32.to_le_bytes());
        bytes.extend_from_slice(b"WEBP");
        bytes.extend_from_slice(b"VP8X");
        bytes.extend_from_slice(&10u32.to_le_bytes());
        bytes.extend_from_slice(&[0; 4]);
        for size in [width, height] {
            bytes.extend_from_slice(&(size - 1).to_le_bytes()[..3]);
        }
        bytes
    }

    #[test]
    fn low_detail_is_one_tile() {
        assert_eq!(url_tokens("data:image/png;base64,", Some("low")), 85);
        assert_eq!(url_tokens("https://example.com/a.png", Some("low")), 85);
    }

    #[test]
    fn png_size_sets_the_charge() {
        // One tile: 170 + 85.
        assert_eq!(url_tokens(&url(&png(1, 1)), None), 255);
        // A 1000 px square is scaled to the 768 px short side: 4 tiles.
        assert_eq!(url_tokens(&url(&png(1000, 1000)), None), 765);
        assert_eq!(url_tokens(&url(&png(2048, 768)), None), MAX_TOKENS);
        assert_eq!(url_tokens(&url(&png(3000, 1500)), None), 6 * 170 + 85);
    }

    #[test]
    fn format_headers_are_read() {
        assert_eq!(url_tokens(&url(&jpeg(1024, 768)), None), 765);
        assert_eq!(url_tokens(&url(&gif(512, 512)), None), 255);
        assert_eq!(url_tokens(&url(&webp(2000, 1000)), None), 6 * 170 + 85);
    }

    #[test]
    fn unknown_sizes_keep_a_nonzero_charge() {
        for unknown in [
            "https://example.com/a.png",
            "http://example.com/a.png",
            "/tmp/clip.png",
            "",
            "data:image/png;base64,!!!!",
            "data:image/png,notbase64",
            "data:image/png;base64,",
        ] {
            assert_eq!(url_tokens(unknown, None), UNKNOWN_TOKENS, "{unknown}");
        }
        // The fallback sits above the low-detail floor and under the ceiling.
        const { assert!(UNKNOWN_TOKENS > LOW_DETAIL_TOKENS && UNKNOWN_TOKENS <= MAX_TOKENS) };
    }

    #[test]
    fn crafted_sizes_stay_in_bounds() {
        let max = u32::MAX;
        for (width, height) in [
            (max, 1),
            (1, max),
            (max, max),
            (0, 0),
            (0, 4096),
            (2048, 768),
        ] {
            let tokens = tile_tokens(width, height);
            assert!(
                (LOW_DETAIL_TOKENS..=MAX_TOKENS).contains(&tokens),
                "{width}x{height} priced {tokens}"
            );
        }
        assert_eq!(tile_tokens(max, max), 765);
        assert_eq!(tile_tokens(max, 1), 765);
        assert_eq!(tile_tokens(0, 4096), LOW_DETAIL_TOKENS);
    }

    #[test]
    fn base64_is_never_charged_as_text() {
        let mut small = png(640, 480);
        let priced = url_tokens(&url(&small), None);
        small.extend_from_slice(&vec![0u8; 2 * 1024 * 1024]);
        assert_eq!(url_tokens(&url(&small), None), priced);
        assert!(priced < MAX_TOKENS);
    }

    #[test]
    fn a_header_past_the_bound_reads_as_unknown() {
        let mut late = vec![0u8; HEADER_BYTES + 4];
        late.extend_from_slice(&png(320, 200));
        assert_eq!(url_tokens(&url(&late), None), UNKNOWN_TOKENS);
    }

    #[test]
    fn only_an_image_part_is_priced() {
        let text = Part::from(Content::Text {
            text: "look at this".into(),
        });
        assert_eq!(part(&text), 0);
        let image = Part::from(Content::Image {
            url: String::new(),
            detail: None,
        });
        assert_eq!(part(&image), UNKNOWN_TOKENS);
        let message = Message::new(Role::User, vec![text, image]);
        assert_eq!(super::message(&message), UNKNOWN_TOKENS);
    }
}
