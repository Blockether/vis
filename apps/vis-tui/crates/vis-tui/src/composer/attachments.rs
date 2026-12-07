use base64::{
    Engine as _,
    engine::general_purpose::{STANDARD, URL_SAFE_NO_PAD},
};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use std::{
    collections::BTreeSet,
    fs::File,
    hash::{BuildHasher as _, RandomState},
    io::{self, Cursor, Read, Seek, SeekFrom},
    path::{Path, PathBuf},
};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Attachment {
    pub id: String,
    pub path: Option<PathBuf>,
    pub filename: String,
    pub media_type: String,
    pub size: u64,
    pub dimensions: Option<(u64, u64)>,
    pub image_number: Option<u64>,
    pub transcription: String,
    pub transcription_status: String,
    pub restored_base64: Option<String>,
}

impl Attachment {
    /// Archives belong in the file manager, which does not unpack them on open.
    pub fn reveal_in_file_manager(&self) -> bool {
        let media = self
            .media_type
            .split(';')
            .next()
            .unwrap_or_default()
            .trim()
            .to_ascii_lowercase();
        let filename = self.filename.to_ascii_lowercase();
        matches!(
            media.as_str(),
            "application/octet-stream"
                | "application/zip"
                | "application/x-zip"
                | "application/x-zip-compressed"
                | "application/gzip"
                | "application/x-gzip"
                | "application/x-tar"
                | "application/x-7z-compressed"
                | "application/vnd.rar"
                | "application/x-rar-compressed"
                | "application/x-bzip2"
                | "application/x-xz"
                | "application/zstd"
        ) || [
            ".zip", ".gz", ".tgz", ".tar", ".7z", ".rar", ".bz2", ".tbz2", ".xz", ".txz", ".zst",
        ]
        .iter()
        .any(|extension| filename.ends_with(extension))
    }

    pub fn from_wire(v: &Value) -> Self {
        let string = |k| v[k].as_str().unwrap_or_default().to_owned();
        let encoded = v["base64"]
            .as_str()
            .map(|s| {
                if s.starts_with("data:") {
                    s.split_once(',').map_or(s, |(_, p)| p)
                } else {
                    s
                }
            })
            .filter(|s| !s.is_empty());
        let decoded = encoded.and_then(|s| STANDARD.decode(s).ok());
        Self {
            id: v["id"]
                .as_str()
                .map(str::to_owned)
                .or_else(|| decoded.as_ref().map(|b| digest_id(Sha256::digest(b))))
                .unwrap_or_default(),
            filename: string("filename"),
            media_type: string("media_type"),
            size: v["size"]
                .as_u64()
                .or_else(|| decoded.as_ref().map(|b| b.len() as u64))
                .unwrap_or_default(),
            dimensions: v["width"]
                .as_u64()
                .zip(v["height"].as_u64())
                .or_else(|| decoded.as_ref().and_then(|b| dimensions(b))),
            image_number: v["reference"].as_str().and_then(super::paste::image_number),
            transcription: string("transcription"),
            transcription_status: string("transcription_status"),
            restored_base64: decoded.and(encoded).map(str::to_owned),
            path: None,
        }
    }

    fn snapshot(&mut self) -> io::Result<()> {
        let path = self.path.as_deref().ok_or(io::ErrorKind::NotFound)?;
        let mut bytes = Vec::new();
        File::open(path)?
            .take(self.size.saturating_add(1))
            .read_to_end(&mut bytes)?;
        if bytes.len() as u64 != self.size || digest_id(Sha256::digest(&bytes)) != self.id {
            return Err(io::Error::other("The file changed during intake"));
        }
        if self.media_type.starts_with("video/") {
            self.dimensions = crate::media::video::probe(&bytes)
                .map(|video| (u64::from(video.size.width), u64::from(video.size.height)));
        }
        self.restored_base64 = Some(STANDARD.encode(bytes));
        self.path = None;
        Ok(())
    }

    pub fn staged_bytes(&self) -> io::Result<Vec<u8>> {
        if let Some(encoded) = &self.restored_base64 {
            STANDARD.decode(encoded).map_err(io::Error::other)
        } else if let Some(path) = &self.path {
            std::fs::read(path)
        } else {
            Err(io::Error::new(
                io::ErrorKind::NotFound,
                "Attachment has no bytes",
            ))
        }
    }

    pub fn inline_payload(&self) -> io::Result<Value> {
        let bytes = if let Some(b64) = &self.restored_base64 {
            b64.clone()
        } else if let Some(path) = &self.path {
            STANDARD.encode(std::fs::read(path)?)
        } else {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                "Attachment has no bytes",
            ));
        };
        let mut wire =
            json!({"filename":self.filename,"media_type":self.media_type,"base64":bytes});
        if let Some(n) = self.image_number {
            wire["reference"] = json!(super::paste::image_reference(n));
        }
        if !self.transcription.is_empty() {
            wire["transcription"] = json!(self.transcription);
        }
        Ok(wire)
    }

    pub fn label(&self) -> String {
        let kind = self.image_number.map_or_else(
            || kind(&self.media_type).to_owned(),
            |id| format!("IMAGE #{id}"),
        );
        let name = if self.filename.is_empty() {
            "unnamed attachment"
        } else {
            &self.filename
        };
        let dim = self
            .dimensions
            .map_or_else(String::new, |(w, h)| format!("{w}x{h}  ·  "));
        let note = match self.transcription_status.as_str() {
            "pending" => "  ·  transcribing…",
            "unavailable" => "  ·  no transcript",
            "silent" => "  ·  no speech",
            _ if !self.transcription.is_empty() => "  ·  transcript ready",
            _ => "",
        };
        format!(
            "{kind}  {name}  ·  {dim}{}{note}",
            byte_label(self.size, " ")
        )
    }
}

fn kind(media: &str) -> &'static str {
    match media.to_ascii_lowercase().as_str() {
        m if m.starts_with("image/") => "IMAGE",
        m if m.starts_with("video/") => "VIDEO",
        m if m.starts_with("audio/") => "AUDIO",
        m if m.starts_with("text/") => "TEXT",
        "application/pdf" => "PDF",
        DOCX => "DOCX",
        "application/zip" | "application/x-zip-compressed" | "application/x-zip" => "ZIP",
        _ => "FILE",
    }
}

pub(super) fn byte_label(n: u64, sep: &str) -> String {
    for (size, unit) in [(1 << 30, "GB"), (1 << 20, "MB"), (1 << 10, "KB")] {
        if n >= size {
            let units = n as f64 / size as f64;
            return if units < 10.0 {
                format!("{units:.1}{sep}{unit}")
            } else {
                format!("{units:.0}{sep}{unit}")
            };
        }
    }
    format!("{n}{sep}B")
}

#[derive(Clone, Debug)]
pub struct Capability {
    pub max_files: usize,
    pub media_types: BTreeSet<String>,
    max_file_bytes: u64,
    max_audio_bytes: Option<u64>,
    max_video_bytes: Option<u64>,
}

impl Capability {
    pub fn from_wire(value: &Value) -> Option<Self> {
        let features = value.get("features").unwrap_or(value);
        let raw = features.get("attachments").unwrap_or(features);
        let positive = |k| raw[k].as_u64().filter(|&n| n > 0);
        let types = raw["media_types"].as_array().filter(|v| !v.is_empty())?;
        if raw["enabled"] == false {
            return None;
        }
        let mut contract = Self {
            max_files: positive("max_files")?.try_into().ok()?,
            max_file_bytes: positive("max_file_bytes")?,
            max_audio_bytes: positive("max_audio_bytes"),
            max_video_bytes: positive("max_video_bytes"),
            media_types: BTreeSet::new(),
        };
        contract.media_types = types
            .iter()
            .filter_map(Value::as_str)
            .filter(|m| contract.limit(m).is_some())
            .map(str::to_owned)
            .collect();
        Some(contract)
    }

    fn limit(&self, media: &str) -> Option<u64> {
        if media.starts_with("audio/") {
            self.max_audio_bytes
        } else if media.starts_with("video/") {
            self.max_video_bytes
        } else {
            Some(self.max_file_bytes)
        }
    }

    fn stage(&self, path: &Path) -> Result<Attachment, String> {
        if !path.is_file() {
            return Err("file does not exist".to_owned());
        }
        let (mut file, head, size) = head(path).map_err(|_| "file is not readable".to_owned())?;
        let media = sniff_path(&mut file, &head).ok_or("unsupported file format")?;
        let limit = self
            .limit(media)
            .filter(|_| self.media_types.contains(media))
            .ok_or_else(|| format!("gateway does not accept {media}"))?;
        if size > limit {
            return Err(format!(
                "{} is larger than the gateway limit of {}",
                byte_label(size, ""),
                byte_label(limit, "")
            ));
        }
        let mut digest = Sha256::new();
        digest.update(&head);
        let mut reader = file.take(size.saturating_sub(head.len() as u64));
        let mut block = [0; 16384];
        loop {
            let n = reader.read(&mut block).map_err(|e| e.to_string())?;
            if n == 0 {
                break;
            }
            digest.update(&block[..n]);
        }
        let filename = name(path);
        let path = path.canonicalize().map_err(|e| e.to_string())?;
        Ok(Attachment {
            id: digest_id(digest.finalize()),
            filename,
            media_type: media.to_owned(),
            size,
            dimensions: dimensions(&head),
            path: Some(path),
            ..Attachment::default()
        })
    }
}

const DOCX: &str = "application/vnd.openxmlformats-officedocument.wordprocessingml.document";
const HEAD: u64 = 65_536;
const DOCX_CONTENT: &str =
    "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml";
fn is_docx<R: Read + Seek>(reader: R) -> bool {
    let body = || -> Option<Vec<u8>> {
        let mut zip = zip::ZipArchive::new(reader).ok()?;
        let entry = zip.by_name("[Content_Types].xml").ok()?;
        let mut body = Vec::new();
        entry.take(65_536).read_to_end(&mut body).ok()?;
        Some(body)
    };
    body().is_some_and(|body| String::from_utf8_lossy(&body).contains(DOCX_CONTENT))
}
fn sniff_path(file: &mut File, bytes: &[u8]) -> Option<&'static str> {
    if bytes.starts_with(b"PK\x03\x04") {
        let docx = is_docx(&mut *file);
        file.seek(SeekFrom::Start(bytes.len() as u64)).ok()?;
        if docx {
            return Some(DOCX);
        }
        return Some("application/zip");
    }
    sniff(bytes)
}
fn head(path: &Path) -> io::Result<(File, Vec<u8>, u64)> {
    let mut file = File::open(path)?;
    let size = file.metadata()?.len();
    let mut head = Vec::new();
    file.by_ref().take(HEAD).read_to_end(&mut head)?;
    Ok((file, head, size))
}
fn digest_id(bytes: impl AsRef<[u8]>) -> String {
    format!("sha256:{}", URL_SAFE_NO_PAD.encode(bytes))
}
fn name(path: &Path) -> String {
    path.file_name()
        .unwrap_or_default()
        .to_string_lossy()
        .into_owned()
}
fn dimensions(head: &[u8]) -> Option<(u64, u64)> {
    let be = |i| {
        head.get(i..i + 4)
            .and_then(|b: &[u8]| b.try_into().ok())
            .map(u32::from_be_bytes)
            .map(u64::from)
    };
    let le = |i| {
        head.get(i..i + 2)
            .and_then(|b: &[u8]| b.try_into().ok())
            .map(u16::from_le_bytes)
            .map(u64::from)
    };
    match sniff(head)? {
        "image/png" => be(16).zip(be(20)),
        "image/gif" => le(6).zip(le(8)),
        _ => None,
    }
}

pub fn sniff(head: &[u8]) -> Option<&'static str> {
    let at = |i: usize, pat: &[u8]| head.get(i..).is_some_and(|b| b.starts_with(pat));
    let has = |pat: &[u8]| head.windows(pat.len()).any(|b| b == pat);
    let ftyp = at(4, b"ftyp");
    let major = head.get(8..12).unwrap_or_default().to_ascii_lowercase();
    let riff = at(0, b"RIFF");
    let result = if at(0, b"\xff\xd8\xff") && !at(3, b"\xf7") {
        "image/jpeg"
    } else if at(0, b"\x89PNG\r\n\x1a\n") {
        if !at(8, b"\0\0\0\x0dIHDR") {
            return None;
        }
        let mut pos = 8;
        while let Some(block) = head.get(pos..pos + 8) {
            if &block[4..] == b"acTL" {
                return None;
            }
            if &block[4..] == b"IDAT" {
                break;
            }
            let n = u32::from_be_bytes(block[..4].try_into().expect("Four length bytes"));
            pos = pos.checked_add(n as usize + 12)?;
        }
        "image/png"
    } else if at(0, b"GIF8") {
        "image/gif"
    } else if riff && at(8, b"WEBP") {
        "image/webp"
    } else if at(0, b"BM") && head.len() >= 30 && matches!(head[14], 12 | 40..=124) {
        "image/bmp"
    } else if at(0, b"%PDF-") {
        "application/pdf"
    } else if at(0, b"PK\x03\x04") || at(0, b"PK\x05\x06") || at(0, b"PK\x07\x08") {
        // A Word file is a ZIP, but extension is not proof of its package type.
        if is_docx(Cursor::new(head)) {
            DOCX
        } else {
            "application/zip"
        }
    } else if at(0, b"\x1f\x8b\x08") {
        "application/gzip"
    } else if at(0, b"ID3") {
        "audio/mpeg"
    } else if at(0, b"\xff") && head.get(1).is_some_and(|b| b & 0xf6 == 0xf0) {
        "audio/aac"
    } else if at(0, b"\xff") && head.get(1).is_some_and(|b| b & 0xe0 == 0xe0) {
        "audio/mpeg"
    } else if riff && at(8, b"WAVE") {
        "audio/wav"
    } else if at(0, b"FORM") && (at(8, b"AIFF") || at(8, b"AIFC")) {
        "audio/aiff"
    } else if at(0, b"caff") {
        "audio/x-caf"
    } else if at(0, b"#!AMR") {
        "audio/amr"
    } else if at(0, b"OggS") {
        "audio/ogg"
    } else if at(0, b"fLaC") {
        "audio/flac"
    } else if ftyp {
        match major.as_slice() {
            b"heic" | b"heix" | b"heim" | b"heis" | b"hevc" | b"hevx" => "image/heic",
            b"avif" | b"avis" => "image/avif",
            b"mif1" | b"msf1" | b"avci" | b"avcs" | b"jpeg" | b"unif" => {
                if has(b"avif") || has(b"avis") {
                    "image/avif"
                } else {
                    "image/heif"
                }
            }
            b"m4a " | b"m4b " | b"m4p " | b"m4r " | b"f4a " | b"f4b " | b"aac " => "audio/mp4",
            b"qt  " => "video/quicktime",
            _ => "video/mp4",
        }
    } else {
        let text = std::str::from_utf8(head)
            .ok()?
            .trim_start_matches('\u{feff}')
            .trim();
        if text.starts_with('<') && text.to_ascii_lowercase().contains("<svg") {
            "image/svg+xml"
        } else if head
            .get(..head.len().min(4096))
            .and_then(|b| b.iter().position(|&x| x == b'\n').map(|n| &b[..n]))
            .and_then(|line| std::str::from_utf8(line).ok())
            .is_some_and(|line| {
                serde_json::from_str::<Value>(line.trim_start_matches('\u{feff}').trim())
                    .is_ok_and(|v| v.is_object())
            })
        {
            "application/x-ndjson"
        } else {
            return None;
        }
    };
    Some(result)
}

#[derive(Clone, Debug, Default)]
pub struct Admission {
    pub added: Vec<Attachment>,
    pub rejected: Vec<String>,
}

pub fn admit(
    contract: Option<&Capability>,
    current: &[Attachment],
    candidates: &[PathBuf],
) -> Admission {
    let mut result = Admission::default();
    let Some(contract) = contract else {
        result.rejected.push("Attachments are unavailable because the gateway did not advertise a complete attachment contract.".to_owned());
        return result;
    };
    let mut ids: BTreeSet<_> = current.iter().map(|a| a.id.clone()).collect();
    for path in candidates {
        let result_for_file = if current.len() + result.added.len() >= contract.max_files {
            Err(format!(
                "limit of {} attachments reached",
                contract.max_files
            ))
        } else {
            contract.stage(path).and_then(|a| {
                if ids.insert(a.id.clone()) {
                    Ok(a)
                } else {
                    Err("already attached".to_owned())
                }
            })
        };
        match result_for_file {
            Ok(a) => result.added.push(a),
            Err(e) => result.rejected.push(format!("{}: {e}", name(path))),
        }
    }
    result
}

pub fn drop_tokens(text: &str) -> Option<Vec<String>> {
    let mut quote = None;
    let mut out = Vec::new();
    let mut word = String::new();
    let mut chars = text.chars();
    while let Some(ch) = chars.next() {
        match (quote, ch) {
            (_, '\\') => word.push(chars.next()?),
            (Some(q), c) if q == c => quote = None,
            (None, '\'' | '"') => quote = Some(ch),
            (None, c) if c.is_whitespace() => {
                if !word.is_empty() {
                    out.push(std::mem::take(&mut word));
                }
            }
            _ => word.push(ch),
        }
    }
    if quote.is_some() {
        return None;
    }
    if !word.is_empty() {
        out.push(word);
    }
    (!out.is_empty()).then_some(out)
}

fn percent_decode(text: &str) -> Option<String> {
    let mut decoded = Vec::new();
    let mut chars = text.bytes();
    while let Some(ch) = chars.next() {
        if ch == b'%' {
            decoded.push(
                (chars.next()? as char).to_digit(16)? as u8 * 16
                    + (chars.next()? as char).to_digit(16)? as u8,
            );
        } else {
            decoded.push(ch);
        }
    }
    String::from_utf8(decoded).ok()
}

pub fn resolve_file(token: &str, workspace: &Path, home: &Path) -> Option<PathBuf> {
    let path = if let Some(uri) = token.strip_prefix("file://") {
        let path = uri.strip_prefix("localhost").unwrap_or(uri);
        if !path.starts_with('/') {
            return None;
        }
        PathBuf::from(percent_decode(path)?)
    } else if let Some(path) = token.strip_prefix("~/") {
        home.join(path)
    } else {
        workspace.join(token)
    };
    if !path.is_file() || File::open(&path).is_err() {
        return None;
    }
    path.canonicalize().ok()
}

pub fn dropped_files(text: &str, workspace: &Path, home: &Path) -> Option<Vec<PathBuf>> {
    drop_tokens(text)?
        .iter()
        .map(|token| resolve_file(token, workspace, home))
        .collect()
}

/// A PNG pasted as Base64 text. iTerm2 3.6 asks how to paste a clipboard image, and its
/// "Paste Base64-Encoded Contents" choice sends the image this way.
pub fn pasted_png(text: &str) -> Option<Vec<u8>> {
    let text = text.trim();
    let text = text.strip_prefix("data:image/png;base64,").unwrap_or(text);
    // The Base64 of the PNG signature. Other text does not start with it.
    if !text.starts_with("iVBORw0KGgo") {
        return None;
    }
    let compact: String = text.chars().filter(|c| !c.is_ascii_whitespace()).collect();
    STANDARD
        .decode(compact)
        .ok()
        .filter(|bytes| bytes.starts_with(b"\x89PNG\r\n\x1a\n"))
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PickerItem {
    pub id: PathBuf,
    pub label: String,
    pub hint: String,
}

pub fn picker_items<'a>(
    cap: Option<&Capability>,
    paths: impl IntoIterator<Item = &'a str>,
    workspace: &Path,
    home: &Path,
) -> Vec<PickerItem> {
    let Some(cap) = cap else {
        return Vec::new();
    };
    let base = workspace.canonicalize().ok();
    let mut seen = BTreeSet::new();
    paths
        .into_iter()
        .filter_map(|path| {
            let id = resolve_file(path, workspace, home)?;
            if !seen.insert(id.clone()) {
                return None;
            }
            let (mut file, head, size) = head(&id).ok()?;
            let media = sniff_path(&mut file, &head).filter(|m| cap.media_types.contains(*m))?;
            let ext = id
                .extension()
                .and_then(|s| s.to_str())
                .filter(|s| s.len() <= 8 && s.chars().all(|c| c.is_ascii_alphanumeric()))
                .or_else(|| media.split_once('/').map(|(_, m)| m))
                .unwrap_or("file");
            let label = if let Some(p) = base.as_deref().and_then(|base| id.strip_prefix(base).ok())
            {
                p.to_string_lossy().into_owned()
            } else if let Ok(p) = id.strip_prefix(home) {
                format!("~/{}", p.display())
            } else {
                id.to_string_lossy().into_owned()
            };
            Some(PickerItem {
                hint: format!("{} · {}", ext.to_ascii_uppercase(), byte_label(size, "")),
                id,
                label,
            })
        })
        .collect()
}

pub fn typed_path_items(
    cap: Option<&Capability>,
    query: &str,
    workspace: &Path,
    home: &Path,
) -> Vec<PickerItem> {
    let q = query.trim();
    if ["/", "~", "./", "../", "file://"]
        .iter()
        .any(|prefix| q.starts_with(prefix))
    {
        picker_items(cap, [q], workspace, home)
    } else {
        Vec::new()
    }
}

/// Keep attachment bytes in the tab draft, not in a local path sent to the gateway.
pub fn snapshot_files(mut admission: Admission) -> Admission {
    admission.added.retain_mut(|item| match item.snapshot() {
        Ok(()) => true,
        Err(error) => {
            admission
                .rejected
                .push(format!("{}: {error}", item.filename));
            false
        }
    });
    admission
}

pub fn admit_png(contract: Option<&Capability>, current: &[Attachment], bytes: &[u8]) -> Admission {
    let mut result = Admission::default();
    let id = digest_id(Sha256::digest(bytes));
    let number = RandomState::new().hash_one(());
    let filename = format!("vis-clip-{number}.png");
    let status = match contract {
        None => Err("Attachments are unavailable because the gateway did not advertise a complete attachment contract.".into()),
        Some(cap) if current.len() >= cap.max_files => Err(format!("{filename}: limit of {} attachments reached", cap.max_files)),
        Some(cap) if !cap.media_types.contains("image/png") => Err(format!("{filename}: gateway does not accept image/png")),
        Some(cap) if bytes.len() as u64 > cap.max_file_bytes => Err(format!("{filename}: {} is larger than the gateway limit of {}", byte_label(bytes.len() as u64, ""), byte_label(cap.max_file_bytes, ""))),
        Some(_) if current.iter().any(|a| a.id == id) => Err(format!("{filename}: already attached")),
        Some(_) if !bytes.starts_with(b"\x89PNG\r\n\x1a\n") => Err(format!("{filename}: unsupported file format")),
        Some(_) => Ok(Attachment {
            id, filename, media_type: "image/png".into(), size: bytes.len() as u64,
            dimensions: dimensions(bytes), restored_base64: Some(STANDARD.encode(bytes)),
            ..Attachment::default()
        }),
    };
    match status {
        Ok(item) => result.added.push(item),
        Err(error) => result.rejected.push(error),
    }
    result
}

pub enum Intake {
    Text(String),
    Files(Admission),
    Unhandled,
}

/// Test the entire paste for a file drop before inserting any prompt text.
/// A clipboard image is considered only when the terminal supplies no text.
pub fn bracketed_paste(
    text: String,
    workspace: &Path,
    home: &Path,
    clipboard_image: Option<&Path>,
    contract: Option<&Capability>,
    current: &[Attachment],
) -> Intake {
    if text.is_empty() {
        return clipboard_image.map_or(Intake::Unhandled, |path| {
            Intake::Files(admit(contract, current, &[path.to_owned()]))
        });
    }
    match dropped_files(&text, workspace, home) {
        Some(paths) => Intake::Files(admit(contract, current, &paths)),
        None => Intake::Text(text),
    }
}

pub fn picker_selection(
    paths: Option<&[PathBuf]>,
    contract: Option<&Capability>,
    current: &[Attachment],
) -> Intake {
    paths.map_or(Intake::Unhandled, |paths| {
        Intake::Files(admit(contract, current, paths))
    })
}
