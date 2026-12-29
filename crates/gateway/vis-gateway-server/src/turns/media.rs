//! Image, video and audio paths in a request, found for the queued-row chips.
//! Only a small head of each file is read.

use std::{
    io::Read as _,
    path::{Path, PathBuf},
};
use vis_contract::turns::AttachmentPreview;

/// The extensions that Vis stats. The byte sniff decides the type.
const EXTENSIONS: [&str; 28] = [
    "png", "jpg", "jpeg", "gif", "webp", "bmp", "heic", "heif", "hif", "avif", "svg", "mp4", "m4v",
    "mov", "mp3", "m4a", "m4b", "wav", "ogg", "oga", "opus", "flac", "aac", "aif", "aiff", "aifc",
    "caf", "amr",
];
/// The head that the sniff reads.
const SNIFF_BYTES: u64 = 4100;

/// The chips of the media files that `request` names: file name, sniffed
/// media type, size, size label and absolute path. Relative paths resolve
/// against `root`, or else the current folder.
pub(super) fn path_previews(request: &str, root: Option<&str>) -> Vec<AttachmentPreview> {
    let lower = request.to_ascii_lowercase();
    let mut endings = lower.split('.').skip(1);
    if !endings.any(|rest| EXTENSIONS.iter().any(|ext| rest.starts_with(ext))) {
        return Vec::new();
    }
    let mut seen = Vec::new();
    let mut previews = Vec::new();
    for candidate in candidates(request) {
        let Some(file) = resolve(&candidate, root) else {
            continue;
        };
        let Ok(canonical) = file.canonicalize() else {
            continue;
        };
        if seen.contains(&canonical) {
            continue;
        }
        seen.push(canonical);
        if let Some(preview) = describe(&file) {
            previews.push(preview);
        }
    }
    previews
}

fn describe(file: &Path) -> Option<AttachmentPreview> {
    let size = file.metadata().ok()?.len();
    let mut head = Vec::new();
    std::fs::File::open(file)
        .ok()?
        .take(SNIFF_BYTES)
        .read_to_end(&mut head)
        .ok()?;
    let media = sniff(&head)?;
    let absolute = std::path::absolute(file).ok()?;
    let name = file.file_name()?.to_string_lossy().into_owned();
    Some(AttachmentPreview {
        path: Some(absolute.to_string_lossy().into_owned()),
        ..AttachmentPreview::new(
            name,
            media.into(),
            size,
            vis_engine::queue::format_bytes(size),
        )
    })
}

/// Path candidates: quoted spans first, then the tokens between white
/// space with backslash escapes. A token with edge punctuation also gives its
/// trimmed form.
fn candidates(text: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut rest = text;
    while let Some(at) = rest.find(['\'', '"']) {
        let quote = rest.get(at..).and_then(|s| s.chars().next());
        let after = rest.get(at.saturating_add(1)..).unwrap_or("");
        match quote.and_then(|q| after.find(q).map(|end| (q, end))) {
            Some((q, end)) if end > 0 => {
                out.extend(after.get(..end).map(str::to_owned));
                rest = after.get(end.saturating_add(q.len_utf8())..).unwrap_or("");
            }
            _ => rest = after,
        }
    }
    let mut token = String::new();
    let mut chars = text.chars();
    loop {
        let next = chars.next();
        match next {
            Some('\\') => {
                if let Some(escaped) = chars.next() {
                    token.push('\\');
                    token.push(escaped);
                }
            }
            Some(c) if !regex_space(c) => token.push(c),
            _ => {
                if !token.is_empty() {
                    let plain = unescape(&token);
                    let trimmed = strip_edge_punct(&plain);
                    if trimmed == plain {
                        out.push(plain);
                    } else {
                        let trimmed = trimmed.to_owned();
                        out.push(plain);
                        out.push(trimmed);
                    }
                    token.clear();
                }
                if next.is_none() {
                    break;
                }
            }
        }
    }
    out
}

/// ASCII white space only, as `\s` matches it.
fn regex_space(c: char) -> bool {
    matches!(c, ' ' | '\t' | '\n' | '\u{b}' | '\u{c}' | '\r')
}

fn unescape(token: &str) -> String {
    let mut out = String::with_capacity(token.len());
    let mut chars = token.chars();
    while let Some(c) = chars.next() {
        if c == '\\'
            && let Some(escaped) = chars.next()
        {
            out.push(escaped);
        } else {
            out.push(c);
        }
    }
    out
}

fn strip_edge_punct(s: &str) -> &str {
    s.trim_start_matches(['(', '[', '{', '<', '\'', '"'])
        .trim_end_matches(['.', ',', ';', ':', '!', '?', ')', ']', '}', '>', '\'', '"'])
}

/// `file://` URLs become percent-decoded plain paths.
fn strip_file_url(s: &str) -> String {
    let Some(rest) = s.strip_prefix("file://") else {
        return s.to_owned();
    };
    let path = rest.find('/').and_then(|i| rest.get(i..)).unwrap_or(rest);
    let bytes = path.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0_usize;
    while let Some(&b) = bytes.get(i) {
        let hex = bytes
            .get(i.saturating_add(1)..i.saturating_add(3))
            .and_then(|h| std::str::from_utf8(h).ok())
            .and_then(|h| u8::from_str_radix(h, 16).ok());
        if let (b'%', Some(value)) = (b, hex) {
            out.push(value);
            i = i.saturating_add(3);
        } else {
            out.push(b);
            i = i.saturating_add(1);
        }
    }
    String::from_utf8(out).unwrap_or_else(|_| rest.to_owned())
}

fn expand_home(s: String) -> String {
    let home = || {
        vis_contract::env::home()?
            .into_os_string()
            .into_string()
            .ok()
    };
    if s == "~" {
        return home().unwrap_or(s);
    }
    match (s.strip_prefix("~/"), home()) {
        (Some(rest), Some(home)) => format!("{home}/{rest}"),
        _ => s,
    }
}

/// A readable regular file with a media extension.
fn resolve(candidate: &str, root: Option<&str>) -> Option<PathBuf> {
    let s = expand_home(strip_file_url(candidate.trim()));
    let ext = Path::new(&s).extension()?.to_str()?.to_ascii_lowercase();
    if s.is_empty() || !EXTENSIONS.contains(&ext.as_str()) {
        return None;
    }
    let path = PathBuf::from(&s);
    let path = if path.is_absolute() {
        path
    } else {
        root.map_or_else(|| std::env::current_dir().ok(), |r| Some(PathBuf::from(r)))?
            .join(path)
    };
    (path.is_file() && std::fs::File::open(&path).is_ok()).then_some(path)
}

fn ascii_at(b: &[u8], offset: usize, s: &str) -> bool {
    b.get(offset..offset.saturating_add(s.len())) == Some(s.as_bytes())
}

fn u32_be(b: &[u8], i: usize) -> Option<u32> {
    Some(u32::from_be_bytes(
        b.get(i..i.checked_add(4)?)?.try_into().ok()?,
    ))
}

fn u32_le(b: &[u8], i: usize) -> Option<u32> {
    Some(u32::from_le_bytes(
        b.get(i..i.checked_add(4)?)?.try_into().ok()?,
    ))
}

fn u16_le(b: &[u8], i: usize) -> Option<u16> {
    Some(u16::from_le_bytes(
        b.get(i..i.checked_add(2)?)?.try_into().ok()?,
    ))
}

const PNG: &[u8] = b"\x89PNG\r\n\x1a\n";

fn png(b: &[u8]) -> bool {
    b.len() >= 16 && u32_be(b, 8) == Some(13) && ascii_at(b, 12, "IHDR")
}

/// An `acTL` chunk before the first `IDAT`: an animated PNG.
fn animated_png(b: &[u8]) -> bool {
    let mut offset = PNG.len();
    loop {
        let Some(length) = u32_be(b, offset) else {
            return false;
        };
        let kind = offset.saturating_add(4);
        if ascii_at(b, kind, "acTL") {
            return true;
        }
        if ascii_at(b, kind, "IDAT") {
            return false;
        }
        let Some(next) = usize::try_from(length)
            .ok()
            .and_then(|l| offset.checked_add(12)?.checked_add(l))
        else {
            return false;
        };
        if next <= offset || next > b.len() {
            return false;
        }
        offset = next;
    }
}

fn bmp(b: &[u8]) -> Option<bool> {
    if b.len() < 30 {
        return Some(false);
    }
    let declared = u64::from(u32_le(b, 2)?);
    let pixels = u64::from(u32_le(b, 10)?);
    let dib = u64::from(u32_le(b, 14)?);
    let (planes, bpp) = if dib == 12 {
        (u16_le(b, 22)?, u16_le(b, 24)?)
    } else if (40..=124).contains(&dib) {
        (u16_le(b, 26)?, u16_le(b, 28)?)
    } else {
        return Some(false);
    };
    Some(
        (declared == 0 || declared >= 26)
            && pixels >= dib.saturating_add(14)
            && (declared == 0 || pixels < declared)
            && planes == 1
            && [1, 4, 8, 16, 24, 32].contains(&bpp),
    )
}

/// Skip one `<?…?>`, `<!--…-->` or `<!doctype svg …>` item of a prolog.
fn skip_prolog_item(s: &str) -> Option<&str> {
    if let Some(rest) = s.strip_prefix("<?") {
        return rest.split_once("?>").map(|(_, after)| after);
    }
    if let Some(rest) = s.strip_prefix("<!--") {
        return rest.split_once("-->").map(|(_, after)| after);
    }
    let rest = s.strip_prefix("<!doctype")?;
    let rest = rest
        .strip_prefix(regex_space)?
        .trim_start_matches(regex_space);
    let rest = rest.strip_prefix("svg")?;
    let close = rest.find('>')?;
    match rest.find('[') {
        Some(open) if open < close => {
            let after = rest.get(open..)?.split_once(']')?.1;
            after.trim_start_matches(regex_space).strip_prefix('>')
        }
        _ => rest.get(close.saturating_add(1)..),
    }
}

/// The root element of the head is `<svg`, after a byte-order mark and a prolog.
fn svg(b: &[u8]) -> bool {
    let head = String::from_utf8_lossy(b.get(..b.len().min(4096)).unwrap_or(b))
        .to_lowercase()
        .replace('\u{feff}', "");
    let mut rest = head.trim_start();
    loop {
        if let Some(after) = rest.strip_prefix("<svg") {
            return after
                .chars()
                .next()
                .is_none_or(|c| regex_space(c) || matches!(c, '/' | '>' | ':'));
        }
        match skip_prolog_item(rest) {
            Some(after) => rest = after.trim_start_matches(regex_space),
            None => return false,
        }
    }
}

fn brand(b: &[u8], offset: usize) -> Option<String> {
    let raw = b.get(offset..offset.checked_add(4)?)?;
    Some(String::from_utf8_lossy(raw).to_lowercase())
}

const HEIF: [&str; 14] = [
    "heic", "heix", "heim", "heis", "hevc", "hevx", "mif1", "msf1", "avif", "avis", "avci", "avcs",
    "jpeg", "unif",
];
const HEVC: [&str; 6] = ["heic", "heix", "heim", "heis", "hevc", "hevx"];
const STILL: [&str; 10] = [
    "heic", "heix", "heim", "heis", "hevc", "hevx", "mif1", "msf1", "avif", "avis",
];
const AUDIO: [&str; 7] = ["m4a ", "m4b ", "m4p ", "m4r ", "f4a ", "f4b ", "aac "];

fn heif(b: &[u8]) -> Option<&'static str> {
    if b.len() < 16 || !ascii_at(b, 4, "ftyp") {
        return None;
    }
    let major = brand(b, 8)?;
    let size = usize::try_from(u32_be(b, 0)?).ok()?;
    let end = b.len().min(size.max(16));
    let mut brands = vec![major.clone()];
    let mut at = 16_usize;
    while at.saturating_add(3) < end {
        brands.extend(brand(b, at));
        at = at.saturating_add(4);
    }
    if !brands.iter().any(|x| HEIF.contains(&x.as_str())) {
        return None;
    }
    Some(if HEVC.contains(&major.as_str()) {
        "image/heic"
    } else if brands.iter().any(|x| x == "avif" || x == "avis") {
        "image/avif"
    } else {
        "image/heif"
    })
}

/// The image media type from the file head.
fn image(b: &[u8]) -> Option<&'static str> {
    if b.starts_with(b"\xff\xd8\xff") {
        return (b.get(3) != Some(&0xf7)).then_some("image/jpeg");
    }
    if b.starts_with(PNG) {
        return (png(b) && !animated_png(b)).then_some("image/png");
    }
    if b.starts_with(b"GIF8") {
        return Some("image/gif");
    }
    if b.starts_with(b"RIFF") && ascii_at(b, 8, "WEBP") {
        return Some("image/webp");
    }
    if b.starts_with(b"BM") && bmp(b) == Some(true) {
        return Some("image/bmp");
    }
    heif(b).or_else(|| svg(b).then_some("image/svg+xml"))
}

/// The video media type from the file head.
fn video(b: &[u8]) -> Option<&'static str> {
    if b.len() < 12 || !ascii_at(b, 4, "ftyp") {
        return None;
    }
    let brand = brand(b, 8)?;
    if STILL.contains(&brand.as_str()) || AUDIO.contains(&brand.as_str()) {
        return None;
    }
    Some(if brand == "qt  " {
        "video/quicktime"
    } else {
        "video/mp4"
    })
}

fn mpeg_frame(b: &[u8]) -> bool {
    let (Some(&b0), Some(&b1), Some(&b2), Some(_)) = (b.first(), b.get(1), b.get(2), b.get(3))
    else {
        return false;
    };
    b0 == 0xff
        && b1 & 0xe0 == 0xe0
        && b1 & 0x18 != 0x08
        && matches!(b1 & 0x06, 0x02 | 0x04)
        && b2 & 0xf0 != 0xf0
        && b2 & 0x0c != 0x0c
}

/// The audio media type from the file head.
fn audio(b: &[u8]) -> Option<&'static str> {
    let adts = b.first() == Some(&0xff) && b.get(1).is_some_and(|x| x & 0xf6 == 0xf0);
    Some(if b.starts_with(b"ID3") {
        "audio/mpeg"
    } else if adts {
        "audio/aac"
    } else if mpeg_frame(b) {
        "audio/mpeg"
    } else if b.starts_with(b"RIFF") && ascii_at(b, 8, "WAVE") {
        "audio/wav"
    } else if b.starts_with(b"FORM") && (ascii_at(b, 8, "AIFF") || ascii_at(b, 8, "AIFC")) {
        "audio/aiff"
    } else if b.starts_with(b"caff") {
        "audio/x-caf"
    } else if b.starts_with(b"#!AMR") {
        "audio/amr"
    } else if b.starts_with(b"OggS") {
        "audio/ogg"
    } else if b.starts_with(b"fLaC") {
        "audio/flac"
    } else if ascii_at(b, 4, "ftyp") && brand(b, 8).is_some_and(|x| AUDIO.contains(&x.as_str())) {
        "audio/mp4"
    } else {
        return None;
    })
}

/// The sniffed media type of a file head: a still image first, then audio,
/// then video.
fn sniff(head: &[u8]) -> Option<&'static str> {
    image(head).or_else(|| audio(head)).or_else(|| video(head))
}

#[cfg(test)]
mod tests;
