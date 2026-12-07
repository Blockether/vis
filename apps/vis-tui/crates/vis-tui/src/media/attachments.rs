//! Identify stored media, independent of a claimed filename or extension.
use std::{fs::File, io::Read, path::Path};

use serde_json::Value;

pub const PNG: &[u8] = b"\x89PNG\r\n\x1a\n";
const AUDIO_BRANDS: &[&[u8]] = &[
    b"m4a ", b"m4b ", b"m4p ", b"m4r ", b"f4a ", b"f4b ", b"aac ",
];
const HEVC: &[&[u8]] = &[b"heic", b"heix", b"heim", b"heis", b"hevc", b"hevx"];
const AVIF: &[&[u8]] = &[b"avif", b"avis"];
const HEIF: &[&[u8]] = &[b"mif1", b"msf1", b"avci", b"avcs", b"jpeg", b"unif"];

pub fn magic_at(data: &[u8], offset: usize, magic: &[u8]) -> bool {
    data.get(offset..)
        .is_some_and(|tail| tail.starts_with(magic))
}

fn u32be(data: &[u8], offset: usize) -> Option<u32> {
    Some(u32::from_be_bytes(
        data.get(offset..offset + 4)?.try_into().ok()?,
    ))
}

fn bmp(data: &[u8]) -> Option<()> {
    let read = |i| Some(u32::from_le_bytes(data.get(i..i + 4)?.try_into().ok()?));
    let size = read(2)?;
    let pixels = read(10)?;
    let dib = read(14)?;
    let offset = match dib {
        12 => 22,
        40..=124 => 26,
        _ => return None,
    };
    let planes = u16::from_le_bytes(data.get(offset..offset + 2)?.try_into().ok()?);
    let depth = u16::from_le_bytes(data.get(offset + 2..offset + 4)?.try_into().ok()?);
    (data.len() >= 30
        && (size == 0 || (size >= 26 && pixels < size))
        && pixels >= 14 + dib
        && planes == 1
        && matches!(depth, 1 | 4 | 8 | 16 | 24 | 32))
    .then_some(())
}

fn brand(data: &[u8]) -> Option<[u8; 4]> {
    magic_at(data, 4, b"ftyp").then_some(())?;
    let mut name: [u8; 4] = data.get(8..12)?.try_into().ok()?;
    name.make_ascii_lowercase();
    Some(name)
}

fn heif(data: &[u8]) -> Option<&'static str> {
    let major = brand(data)?;
    let end = (u32be(data, 0)? as usize).max(16).min(data.len());
    let tail = data.get(16..end)?;
    if HEVC.contains(&major.as_slice()) {
        return Some("image/heic");
    }
    let mut compatible = std::iter::once(major).chain(tail.as_chunks::<4>().0.iter().map(|&p| {
        let mut p = p;
        p.make_ascii_lowercase();
        p
    }));
    let mut other = false;
    for p in &mut compatible {
        if AVIF.contains(&p.as_slice()) {
            return Some("image/avif");
        }
        other |= HEIF.contains(&p.as_slice()) || HEVC.contains(&p.as_slice());
    }
    other.then_some("image/heif")
}

pub fn detect_image(data: &[u8]) -> Option<&'static str> {
    if data.starts_with(b"\xff\xd8\xff") {
        return (!magic_at(data, 3, b"\xf7")).then_some("image/jpeg");
    }
    if data.starts_with(PNG) {
        if u32be(data, 8)? != 13 || !magic_at(data, 12, b"IHDR") {
            return None;
        }
        let mut offset = 8;
        while let Some(n) = u32be(data, offset) {
            if magic_at(data, offset + 4, b"acTL") {
                return None;
            }
            if magic_at(data, offset + 4, b"IDAT") {
                break;
            }
            let Some(next) = offset
                .checked_add(n as usize)
                .and_then(|i| i.checked_add(12))
                .filter(|&i| i <= data.len())
            else {
                break;
            };
            offset = next;
        }
        return Some("image/png");
    }
    if data.starts_with(b"GIF8") {
        return Some("image/gif");
    }
    if data.starts_with(b"RIFF") && magic_at(data, 8, b"WEBP") {
        return Some("image/webp");
    }
    if data.starts_with(b"BM") && bmp(data).is_some() {
        return Some("image/bmp");
    }
    if let Some(mime) = heif(data) {
        return Some(mime);
    }
    let head = text_head(data);
    (head.trim_start().starts_with('<') && head.contains("<svg")).then_some("image/svg+xml")
}

pub fn detect_video(data: &[u8]) -> Option<&'static str> {
    let name = brand(data)?;
    let name = name.as_slice();
    if HEVC.contains(&name)
        || AVIF.contains(&name)
        || matches!(name, b"mif1" | b"msf1")
        || AUDIO_BRANDS.contains(&name)
    {
        return None;
    }
    Some(if name == b"qt  " {
        "video/quicktime"
    } else {
        "video/mp4"
    })
}

pub fn detect_audio(data: &[u8]) -> Option<&'static str> {
    let frame = data.first() == Some(&0xff);
    let second = data.get(1).copied().unwrap_or(0);
    Some(if data.starts_with(b"ID3") {
        "audio/mpeg"
    } else if frame && second & 0xf6 == 0xf0 {
        "audio/aac"
    } else if frame && second & 0xe0 == 0xe0 {
        "audio/mpeg"
    } else if data.starts_with(b"RIFF") && magic_at(data, 8, b"WAVE") {
        "audio/wav"
    } else if data.starts_with(b"FORM")
        && (magic_at(data, 8, b"AIFF") || magic_at(data, 8, b"AIFC"))
    {
        "audio/aiff"
    } else if data.starts_with(b"caff") {
        "audio/x-caf"
    } else if data.starts_with(b"#!AMR") {
        "audio/amr"
    } else if data.starts_with(b"OggS") {
        "audio/ogg"
    } else if data.starts_with(b"fLaC") {
        "audio/flac"
    } else if brand(data).is_some_and(|b| AUDIO_BRANDS.contains(&b.as_slice())) {
        "audio/mp4"
    } else {
        return None;
    })
}

fn text_head(data: &[u8]) -> String {
    String::from_utf8_lossy(&data[..data.len().min(4096)])
        .replace('\u{feff}', "")
        .to_ascii_lowercase()
}

fn starts_html(s: &str) -> bool {
    s.strip_prefix("<html")
        .and_then(|s| s.chars().next())
        .is_some_and(|c| c == '>' || c.is_ascii_whitespace())
}

pub fn detect_document(data: &[u8]) -> Option<&'static str> {
    if data.starts_with(b"%PDF-") {
        return Some("application/pdf");
    }
    let head = text_head(data);
    let s = head.trim_start();
    let xml = s
        .strip_prefix("<?xml")
        .and_then(|s| s.split_once('>'))
        .map(|(_, tail)| tail.trim_start())
        .unwrap_or(s);
    if starts_html(xml) && s.contains("http://www.w3.org/1999/xhtml") {
        return Some("application/xhtml+xml");
    }
    let html = s
        .strip_prefix("<!doctype")
        .map(str::trim_start)
        .filter(|s| s.starts_with("html"))
        .and_then(|s| s.split_once('>'))
        .map(|(_, tail)| tail.trim_start())
        .unwrap_or(s);
    if starts_html(html) {
        return Some("text/html");
    }
    let head = String::from_utf8_lossy(&data[..data.len().min(4096)]);
    let line = head
        .split_once('\n')?
        .0
        .trim_start_matches('\u{feff}')
        .trim();
    serde_json::from_str::<Value>(line)
        .ok()?
        .is_object()
        .then_some("application/x-ndjson")
}

pub fn detect_media(data: &[u8]) -> Option<&'static str> {
    detect_image(data)
        .or_else(|| detect_video(data))
        .or_else(|| detect_audio(data))
        .or_else(|| detect_document(data))
        .or_else(|| data.starts_with(b"\x1f\x8b").then_some("application/gzip"))
        .or_else(|| {
            (data.starts_with(b"PK\x03\x04") || data.starts_with(b"PK\x05\x06"))
                .then_some("application/zip")
        })
}

pub fn sniff_file(path: &Path) -> std::io::Result<Option<&'static str>> {
    let mut head = Vec::new();
    File::open(path)?.take(65_536).read_to_end(&mut head)?;
    Ok(detect_media(&head))
}

pub fn file_manager_artifact(mime: &str, filename: &str) -> bool {
    let mime = mime
        .split(';')
        .next()
        .unwrap_or("")
        .trim()
        .to_ascii_lowercase();
    matches!(
        mime.as_str(),
        "application/zip"
            | "application/x-zip-compressed"
            | "application/x-zip"
            | "application/gzip"
            | "application/x-gzip"
            | "application/x-tar"
            | "application/x-7z-compressed"
            | "application/vnd.rar"
            | "application/x-rar-compressed"
            | "application/x-bzip2"
            | "application/x-xz"
            | "application/zstd"
            | "application/octet-stream"
    ) || filename.rsplit_once('.').is_some_and(|(_, ext)| {
        matches!(
            ext.to_ascii_lowercase().as_str(),
            "zip" | "gz" | "tgz" | "tar" | "7z" | "rar" | "bz2" | "tbz2" | "xz" | "txz" | "zst"
        )
    })
}

pub fn format_bytes(n: u64) -> String {
    for (unit, threshold) in [("GB", 1 << 30), ("MB", 1 << 20), ("KB", 1 << 10)] {
        if n >= threshold {
            let amount = n as f64 / threshold as f64;
            if amount < 10.0 {
                return format!("{:.1}{unit}", (amount * 10.0).round() / 10.0);
            }
            return format!("{}{unit}", amount.round());
        }
    }
    format!("{n}B")
}

/// Display paths as short file names without changing the saved input.
pub fn inline_chips(text: &str) -> std::borrow::Cow<'_, str> {
    use std::{borrow::Cow, sync::LazyLock};
    const EXT: &str = "png|jpe?g|gif|webp|bmp|heic|heif|hif|avif|mp4|m4v|mov|mp3|m4a|m4b|wav|ogg|oga|opus|flac|aac|aif|aiff|aifc|caf|amr";
    static TOKEN: LazyLock<regex::Regex> = LazyLock::new(|| {
        regex::Regex::new(&format!(
            r#"(?i)(?:"[^"]*\.(?:{EXT})"|'[^']*\.(?:{EXT})'|\S+\.(?:{EXT}))"#
        ))
        .expect("media path pattern")
    });
    static QUALIFY: LazyLock<regex::Regex> = LazyLock::new(|| {
        regex::Regex::new(&format!(r"(?i)\.(?:{EXT}|svg)")).expect("media extension pattern")
    });
    if !QUALIFY.is_match(text) {
        return Cow::Borrowed(text);
    }
    TOKEN.replace_all(text, |m: &regex::Captures<'_>| {
        let token = m[0]
            .trim_start_matches(['"', '\'', '(', '[', '{', '<'])
            .trim_end_matches(['"', '\'', ')', ']', '}', '>', '.', ',', ';', ':', '!', '?']);
        let mut cleaned = String::new();
        let mut chars = token.chars();
        while let Some(c) = chars.next() {
            cleaned.push(if c == '\\' {
                chars.next().unwrap_or(c)
            } else {
                c
            });
        }
        if cleaned.starts_with("file://") {
            cleaned = super::external_opener::file_url_path(&cleaned)
                .unwrap_or_else(|| cleaned[7..].to_owned());
        }
        cleaned
            .rsplit(['/', '\\'])
            .next()
            .filter(|s| !s.trim().is_empty())
            .unwrap_or(&cleaned)
            .to_owned()
    })
}

pub fn chip_preview(text: &str) -> Option<String> {
    let preview = inline_chips(text)
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ");
    (!preview.is_empty()).then_some(preview)
}
