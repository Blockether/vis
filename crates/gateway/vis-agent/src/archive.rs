//! Read release archives: a tar of Zstandard or gzip, or a ZIP for Windows.
//! Only regular files and folders with safe relative names are accepted.
use miniz_oxide::{
    DataFormat, MZError, MZFlush, MZStatus,
    inflate::stream::{InflateState, inflate},
};
use std::{
    fs,
    io::{self, Read, Seek, SeekFrom, Write},
    path::{Path, PathBuf},
};

const MAX_FILES: usize = 200_000;
const MAX_BYTES: u64 = 16 * 1024 * 1024 * 1024;

/// How an archive is packed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Packing {
    /// The smallest one. `vis-agent` downloads it.
    TarZstd,
    TarGzip,
    Zip,
}

impl Packing {
    /// The packing for the install script of `target`. The `tar` of macOS cannot read Zstandard, and
    /// PowerShell reads only ZIP.
    pub(crate) fn of_script(target: &str) -> Self {
        if target.contains("-windows-") {
            Self::Zip
        } else {
            Self::TarGzip
        }
    }

    /// The end of the file name.
    pub(crate) fn extension(self) -> &'static str {
        match self {
            Self::TarZstd => ".tar.zst",
            Self::TarGzip => ".tar.gz",
            Self::Zip => ".zip",
        }
    }
}

fn invalid(message: impl Into<String>) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message.into())
}

/// CRC-32 as gzip and ZIP use it.
#[derive(Clone, Debug)]
pub(crate) struct Crc(crc32fast::Hasher);

impl Crc {
    pub(crate) fn new() -> Self {
        Self(crc32fast::Hasher::new())
    }

    pub(crate) fn update(&mut self, bytes: &[u8]) {
        self.0.update(bytes);
    }

    pub(crate) fn value(&self) -> u32 {
        self.0.clone().finalize()
    }
}

/// A streaming raw DEFLATE decoder.
struct Inflate<R> {
    inner: R,
    state: Box<InflateState>,
    buffer: Vec<u8>,
    start: usize,
    end: usize,
    eof: bool,
    done: bool,
}

impl<R: Read> Inflate<R> {
    fn new(inner: R) -> Self {
        Self {
            inner,
            state: InflateState::new_boxed(DataFormat::Raw),
            buffer: vec![0; 64 * 1024],
            start: 0,
            end: 0,
            eof: false,
            done: false,
        }
    }

    /// The bytes after the end of the DEFLATE stream that were already read.
    fn rest(&self) -> &[u8] {
        self.buffer.get(self.start..self.end).unwrap_or_default()
    }
}

impl<R: Read> Read for Inflate<R> {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        if out.is_empty() {
            return Ok(0);
        }
        loop {
            if self.done {
                return Ok(0);
            }
            if self.start >= self.end && !self.eof {
                let read = self.inner.read(&mut self.buffer)?;
                self.start = 0;
                self.end = read;
                self.eof = read == 0;
            }
            let input = self.buffer.get(self.start..self.end).unwrap_or_default();
            let flush = if self.eof {
                MZFlush::Finish
            } else {
                MZFlush::None
            };
            let result = inflate(&mut self.state, input, out, flush);
            self.start = self.start.saturating_add(result.bytes_consumed);
            let stuck = self.eof && result.bytes_written == 0 && result.bytes_consumed == 0;
            match result.status {
                Ok(MZStatus::StreamEnd) => self.done = true,
                Ok(_) | Err(MZError::Buf) if stuck => {
                    return Err(invalid("The compressed data ends too early."));
                }
                Ok(_) | Err(MZError::Buf) => {}
                Err(_) => return Err(invalid("The compressed data is damaged.")),
            }
            if result.bytes_written > 0 {
                return Ok(result.bytes_written);
            }
        }
    }
}

/// Skip a zero-terminated gzip header field (name or comment).
fn skip_text(inner: &mut impl Read) -> io::Result<()> {
    let mut byte = [0u8; 1];
    while {
        inner.read_exact(&mut byte)?;
        byte != [0]
    } {}
    Ok(())
}

/// A gzip member. The CRC and the size are checked at the end.
struct Gzip<R> {
    inflate: Inflate<R>,
    crc: Crc,
    size: u32,
    checked: bool,
}

impl<R: Read> Gzip<R> {
    fn new(mut inner: R) -> io::Result<Self> {
        let mut head = [0u8; 10];
        inner.read_exact(&mut head)?;
        let [id1, id2, method, flags, ..] = head;
        if id1 != 0x1f || id2 != 0x8b || method != 8 || flags & 0xE0 != 0 {
            return Err(invalid("The archive is not gzip data."));
        }
        if flags & 0x04 != 0 {
            let mut length = [0u8; 2];
            inner.read_exact(&mut length)?;
            io::copy(
                &mut (&mut inner).take(u64::from(u16::from_le_bytes(length))),
                &mut io::sink(),
            )?;
        }
        for flag in [0x08, 0x10] {
            if flags & flag != 0 {
                skip_text(&mut inner)?;
            }
        }
        if flags & 0x02 != 0 {
            inner.read_exact(&mut [0u8; 2])?;
        }
        Ok(Self {
            inflate: Inflate::new(inner),
            crc: Crc::new(),
            size: 0,
            checked: false,
        })
    }

    fn check_trailer(&mut self) -> io::Result<()> {
        let mut trailer = self.inflate.rest().to_vec();
        if trailer.len() < 8 {
            let mut more = Vec::new();
            (&mut self.inflate.inner)
                .take(u64::try_from(8usize.saturating_sub(trailer.len())).unwrap_or(8))
                .read_to_end(&mut more)?;
            trailer.extend(more);
        }
        let (Some(crc), Some(size)) = (trailer.get(0..4), trailer.get(4..8)) else {
            return Err(invalid("The gzip trailer is missing."));
        };
        let crc = u32::from_le_bytes(crc.try_into().map_err(|_| invalid("Bad gzip trailer."))?);
        let size = u32::from_le_bytes(size.try_into().map_err(|_| invalid("Bad gzip trailer."))?);
        if crc != self.crc.value() || size != self.size {
            return Err(invalid("The gzip checksum does not match."));
        }
        self.checked = true;
        Ok(())
    }
}

impl<R: Read> Read for Gzip<R> {
    fn read(&mut self, out: &mut [u8]) -> io::Result<usize> {
        let read = self.inflate.read(out)?;
        if read == 0 && !out.is_empty() {
            if !self.checked {
                self.check_trailer()?;
            }
            return Ok(0);
        }
        let data = out.get(..read).unwrap_or_default();
        self.crc.update(data);
        // The gzip size field is the length modulo 2^32.
        self.size = self
            .size
            .wrapping_add(u32::try_from(read).unwrap_or(u32::MAX));
        Ok(read)
    }
}

/// A safe relative path: no root, no `..`, no backslash, no drive letter.
pub(crate) fn safe_relative(name: &str) -> Option<PathBuf> {
    let name = name.strip_suffix('/').unwrap_or(name);
    if name.is_empty()
        || name.starts_with('/')
        || name.contains(['\\', ':', '\0'])
        || name
            .split('/')
            .any(|part| part.is_empty() || part == "." || part == "..")
    {
        return None;
    }
    Some(name.split('/').collect())
}

/// The relative names of the files that an extraction wrote.
#[derive(Debug, Default)]
pub(crate) struct Extracted {
    pub(crate) files: Vec<String>,
}

struct Writer<'a> {
    dest: &'a Path,
    out: Extracted,
    bytes: u64,
    strict: bool,
    entries: usize,
    paths: std::collections::BTreeMap<String, String>,
}

impl Writer<'_> {
    fn relative(&mut self, name: &str) -> io::Result<PathBuf> {
        let rel = safe_relative(name)
            .ok_or_else(|| invalid(format!("Invalid archive path: {name:?}")))?;
        if self.strict {
            self.entries = self.entries.saturating_add(1);
            let name = name.trim_end_matches('/');
            if self.entries > 65_536
                || name.len() > 1024
                || name.split('/').count() > 32
                || !name.split('/').all(portable_component)
            {
                return Err(invalid("The archive path or entry count is not portable."));
            }
            self.record_paths(name)?;
        }
        Ok(rel)
    }

    fn record_paths(&mut self, name: &str) -> io::Result<()> {
        // Include implicit directories: Bin/tool and bin/other alias on some hosts.
        for prefix in name
            .match_indices('/')
            .filter_map(|(end, _)| name.get(..end))
            .chain([name])
        {
            let folded = prefix.to_ascii_lowercase();
            let spelling = self
                .paths
                .entry(folded)
                .or_insert_with(|| prefix.to_owned());
            if spelling != prefix {
                return Err(invalid("Archive paths differ only in case."));
            }
            if self.paths.len() > 65_536 {
                return Err(invalid("Too many paths in the runtime archive."));
            }
        }
        Ok(())
    }

    fn directory(&mut self, name: &str) -> io::Result<()> {
        let rel = self.relative(name)?;
        fs::create_dir_all(self.dest.join(rel))
    }

    fn file(
        &mut self,
        name: &str,
        executable: bool,
        size: u64,
        data: &mut impl Read,
    ) -> io::Result<Crc> {
        let rel = self.relative(name)?;
        if self.out.files.len() >= MAX_FILES {
            return Err(invalid("The archive has too many files."));
        }
        self.bytes = self.bytes.saturating_add(size);
        if self.bytes > MAX_BYTES {
            return Err(invalid("The archive is too large."));
        }
        let path = self.dest.join(&rel);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)?;
        }
        let mut file = fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&path)
            .map_err(|error| {
                if error.kind() == io::ErrorKind::AlreadyExists {
                    invalid(format!("The archive names a file twice: {name}"))
                } else {
                    error
                }
            })?;
        let mut crc = Crc::new();
        let mut buffer = vec![0; 64 * 1024];
        let mut left = size;
        while left > 0 {
            let want = usize::try_from(left.min(64 * 1024)).unwrap_or(64 * 1024);
            let chunk = buffer
                .get_mut(..want)
                .ok_or_else(|| invalid("Bad read size."))?;
            let read = data.read(chunk)?;
            if read == 0 {
                return Err(invalid(format!("The archive ends inside {name}")));
            }
            let part = chunk.get(..read).unwrap_or_default();
            crc.update(part);
            file.write_all(part)?;
            left = left.saturating_sub(u64::try_from(read).unwrap_or(u64::MAX));
        }
        file.sync_all()?;
        drop(file);
        set_mode(&path, executable)?;
        self.out.files.push(name.to_owned());
        Ok(crc)
    }
}

fn portable_component(part: &str) -> bool {
    if part.len() > 255
        || part.ends_with(['.', ' '])
        || !part.is_ascii()
        || part.bytes().any(|b| {
            b.is_ascii_control() || matches!(b, b'<' | b'>' | b'"' | b'|' | b'?' | b'*' | b'~')
        })
    {
        return false;
    }
    let device = part
        .split('.')
        .next()
        .unwrap_or_default()
        .trim_end()
        .to_ascii_uppercase();
    !matches!(
        device.as_str(),
        "CON" | "PRN" | "AUX" | "NUL" | "CONIN$" | "CONOUT$"
    ) && !((device.starts_with("COM") || device.starts_with("LPT"))
        && device.len() == 4
        && device.as_bytes().last().is_some_and(u8::is_ascii_digit))
}

#[cfg(unix)]
fn set_mode(path: &Path, executable: bool) -> io::Result<()> {
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(
        path,
        fs::Permissions::from_mode(if executable { 0o755 } else { 0o644 }),
    )
}

#[cfg(not(unix))]
#[expect(
    clippy::unnecessary_wraps,
    reason = "The Unix version can fail; both versions have one signature."
)]
fn set_mode(_path: &Path, _executable: bool) -> io::Result<()> {
    Ok(())
}

/// Extract `archive` into the empty folder `dest`.
pub(crate) fn extract(archive: &Path, packing: Packing, dest: &Path) -> io::Result<Extracted> {
    extract_with(archive, packing, dest, false)
}

/// Extract a verified package archive, with portable path and expanded stream bounds.
pub(crate) fn extract_package(archive: &Path, dest: &Path, zip: bool) -> io::Result<Extracted> {
    let packing = if zip { Packing::Zip } else { Packing::TarGzip };
    extract_with(archive, packing, dest, true)
}

fn extract_with(
    archive: &Path,
    packing: Packing,
    dest: &Path,
    strict: bool,
) -> io::Result<Extracted> {
    fs::create_dir_all(dest)?;
    let mut writer = Writer {
        dest,
        out: Extracted::default(),
        bytes: 0,
        strict,
        entries: 0,
        paths: Default::default(),
    };
    let file = fs::File::open(archive)?;
    match packing {
        Packing::Zip => unzip(file, &mut writer)?,
        Packing::TarGzip => untar_within(Gzip::new(io::BufReader::new(file))?, &mut writer)?,
        Packing::TarZstd => {
            let tar = vis_codec::compression::reader(io::BufReader::new(file))
                .map_err(|error| invalid(format!("The archive is not Zstandard data: {error}")))?;
            untar_within(tar, &mut writer)?;
        }
    }
    Ok(writer.out)
}

/// Unpack a tar stream that cannot grow without an end.
fn untar_within(tar: impl Read, writer: &mut Writer<'_>) -> io::Result<()> {
    let mut reader = tar.take(MAX_BYTES + 512 * 1024 * 1024);
    untar(&mut reader, writer)?;
    if reader.limit() == 0 {
        return Err(invalid("The expanded tar stream is too large."));
    }
    Ok(())
}

fn octal(field: &[u8]) -> io::Result<u64> {
    // GNU tar writes large sizes in base 256 with the high bit set.
    if let Some((first, rest)) = field.split_first()
        && first & 0x80 != 0
    {
        return rest
            .iter()
            .try_fold(u64::from(first & 0x7f), |value, byte| {
                value
                    .checked_mul(256)
                    .and_then(|value| value.checked_add(u64::from(*byte)))
                    .ok_or_else(|| invalid("A tar number is too large."))
            });
    }
    let text = field
        .iter()
        .take_while(|byte| **byte != 0)
        .map(|byte| char::from(*byte))
        .collect::<String>();
    let text = text.trim();
    if text.is_empty() {
        return Ok(0);
    }
    u64::from_str_radix(text, 8).map_err(|_| invalid("A tar number is not octal."))
}

fn text(field: &[u8]) -> io::Result<String> {
    let end = field
        .iter()
        .position(|byte| *byte == 0)
        .unwrap_or(field.len());
    String::from_utf8(field.get(..end).unwrap_or_default().to_vec())
        .map_err(|_| invalid("A tar name is not UTF-8."))
}

fn skip(reader: &mut impl Read, count: u64) -> io::Result<()> {
    let copied = io::copy(&mut reader.take(count), &mut io::sink())?;
    if copied != count {
        return Err(invalid("The tar archive ends too early."));
    }
    Ok(())
}

fn padding(size: u64) -> u64 {
    size.div_ceil(512).saturating_mul(512).saturating_sub(size)
}

fn read_small(reader: &mut impl Read, size: u64) -> io::Result<Vec<u8>> {
    if size > 1024 * 1024 {
        return Err(invalid("A tar extension header is too large."));
    }
    let mut data = Vec::new();
    reader.take(size).read_to_end(&mut data)?;
    if u64::try_from(data.len()).unwrap_or(u64::MAX) != size {
        return Err(invalid("The tar archive ends too early."));
    }
    skip(reader, padding(size))?;
    Ok(data)
}

/// PAX records: `<length> <key>=<value>\n`. Only the path and size matter here.
fn pax(data: &[u8]) -> io::Result<(Option<String>, Option<u64>)> {
    // Values can be binary (extended attributes), so split the records as bytes.
    let bad = || invalid("Bad PAX record.");
    let (mut path, mut size) = (None, None);
    let mut rest = data;
    while !rest.is_empty() {
        let space = rest.iter().position(|byte| *byte == b' ').ok_or_else(bad)?;
        let length: usize = std::str::from_utf8(rest.get(..space).ok_or_else(bad)?)
            .ok()
            .and_then(|text| text.parse().ok())
            .ok_or_else(bad)?;
        let record = rest.get(..length).ok_or_else(bad)?;
        rest = rest.get(length..).unwrap_or_default();
        let body = record.get(space.saturating_add(1)..).ok_or_else(bad)?;
        let body = body.strip_suffix(b"\n").unwrap_or(body);
        let Some(equals) = body.iter().position(|byte| *byte == b'=') else {
            continue;
        };
        let (key, value) = (
            body.get(..equals).unwrap_or_default(),
            body.get(equals.saturating_add(1)..).unwrap_or_default(),
        );
        let text =
            || String::from_utf8(value.to_vec()).map_err(|_| invalid("A PAX path is not UTF-8."));
        match key {
            b"path" => path = Some(text()?),
            b"size" => size = Some(text()?.parse().map_err(|_| invalid("Bad PAX size."))?),
            _ => {}
        }
    }
    Ok((path, size))
}

/// The fields of one tar header that the reader uses.
struct TarHeader {
    name: String,
    size: u64,
    executable: bool,
    kind: u8,
}

fn tar_checksum(header: &[u8; 512]) -> u64 {
    header
        .iter()
        .enumerate()
        .map(|(at, byte)| {
            if (148..156).contains(&at) {
                32
            } else {
                u64::from(*byte)
            }
        })
        .fold(0u64, u64::saturating_add)
}

fn tar_header(header: &[u8; 512], pax_size: Option<u64>) -> io::Result<TarHeader> {
    let field = |range: std::ops::Range<usize>| header.get(range).unwrap_or_default();
    if tar_checksum(header) != octal(field(148..156))? {
        return Err(invalid("A tar header checksum does not match."));
    }
    let size = pax_size.map_or_else(|| octal(field(124..136)), Ok)?;
    let mut name = text(field(0..100))?;
    if field(257..262) == b"ustar" {
        let prefix = text(field(345..500))?;
        if !prefix.is_empty() {
            name = format!("{prefix}/{name}");
        }
    }
    Ok(TarHeader {
        name,
        size,
        executable: octal(field(100..108))? & 0o111 != 0,
        kind: field(156..157).first().copied().unwrap_or(0),
    })
}

fn untar(mut reader: impl Read, writer: &mut Writer<'_>) -> io::Result<()> {
    let mut long_name: Option<String> = None;
    let mut pax_path: Option<String> = None;
    let mut pax_size: Option<u64> = None;
    let mut header = [0u8; 512];
    let mut headers = 0usize;
    loop {
        headers = headers.saturating_add(1);
        if writer.strict && headers > MAX_FILES * 2 {
            return Err(invalid("Too many tar headers."));
        }
        reader.read_exact(&mut header)?;
        if header.iter().all(|byte| *byte == 0) {
            // The end: drain the rest so that the checksum is checked.
            io::copy(&mut reader, &mut io::sink())?;
            return Ok(());
        }
        let TarHeader {
            name,
            size,
            executable,
            kind,
        } = tar_header(&header, pax_size.take())?;
        let name = pax_path.take().or_else(|| long_name.take()).unwrap_or(name);
        let name = name.strip_prefix("./").unwrap_or(&name).to_owned();
        match kind {
            b'x' => (pax_path, pax_size) = pax(&read_small(&mut reader, size)?)?,
            b'g' => drop(read_small(&mut reader, size)?),
            b'L' => long_name = Some(text(&read_small(&mut reader, size)?)?),
            b'0' | 0 => {
                writer.file(&name, executable, size, &mut reader)?;
                skip(&mut reader, padding(size))?;
            }
            b'5' => {
                if !name.is_empty() && name != "." {
                    writer.directory(&name)?;
                }
                skip(&mut reader, size.saturating_add(padding(size)))?;
            }
            _ => {
                return Err(invalid(format!(
                    "Only regular files are allowed in a release archive: {name}"
                )));
            }
        }
    }
}

fn le16(bytes: &[u8], at: usize) -> io::Result<u16> {
    let slice = bytes
        .get(at..at.saturating_add(2))
        .ok_or_else(|| invalid("A ZIP record is too short."))?;
    Ok(u16::from_le_bytes(
        slice.try_into().map_err(|_| invalid("Bad ZIP record."))?,
    ))
}

fn le32(bytes: &[u8], at: usize) -> io::Result<u32> {
    let slice = bytes
        .get(at..at.saturating_add(4))
        .ok_or_else(|| invalid("A ZIP record is too short."))?;
    Ok(u32::from_le_bytes(
        slice.try_into().map_err(|_| invalid("Bad ZIP record."))?,
    ))
}

struct ZipEntry {
    name: String,
    method: u16,
    crc: u32,
    compressed: u64,
    size: u64,
    offset: u64,
    executable: bool,
}

/// One central directory record at `at`, and the offset of the next one.
fn zip_entry(directory: &[u8], at: usize) -> io::Result<(ZipEntry, usize)> {
    if le32(directory, at)? != 0x0201_4b50 {
        return Err(invalid("Bad ZIP central directory."));
    }
    let flags = le16(directory, at.saturating_add(8))?;
    let compressed = le32(directory, at.saturating_add(20))?;
    let size = le32(directory, at.saturating_add(24))?;
    let name_length = usize::from(le16(directory, at.saturating_add(28))?);
    let extra_length = usize::from(le16(directory, at.saturating_add(30))?);
    let comment_length = usize::from(le16(directory, at.saturating_add(32))?);
    let offset = le32(directory, at.saturating_add(42))?;
    let name_start = at.saturating_add(46);
    let name = directory
        .get(name_start..name_start.saturating_add(name_length))
        .ok_or_else(|| invalid("Bad ZIP name."))?;
    let name = String::from_utf8(name.to_vec()).map_err(|_| invalid("A ZIP name is not UTF-8."))?;
    if flags & 0x01 != 0 {
        return Err(invalid("Encrypted ZIP entries are not supported."));
    }
    if [compressed, size, offset].contains(&u32::MAX) {
        return Err(invalid("ZIP64 archives are not supported."));
    }
    let unix_mode = le32(directory, at.saturating_add(38))?.wrapping_shr(16);
    let kind = unix_mode & 0o170_000;
    if !matches!(kind, 0 | 0o100_000 | 0o040_000) || (kind == 0o040_000 && !name.ends_with('/')) {
        return Err(invalid(format!(
            "Only regular files are allowed in a release archive: {name}"
        )));
    }
    let entry = ZipEntry {
        name,
        method: le16(directory, at.saturating_add(10))?,
        crc: le32(directory, at.saturating_add(16))?,
        compressed: u64::from(compressed),
        size: u64::from(size),
        offset: u64::from(offset),
        executable: unix_mode & 0o111 != 0,
    };
    let next = name_start
        .saturating_add(name_length)
        .saturating_add(extra_length)
        .saturating_add(comment_length);
    Ok((entry, next))
}

fn zip_entries(file: &mut fs::File) -> io::Result<Vec<ZipEntry>> {
    let length = file.seek(SeekFrom::End(0))?;
    let tail_length = length.min(65_536 + 22);
    file.seek(SeekFrom::Start(length.saturating_sub(tail_length)))?;
    let mut tail = Vec::new();
    file.take(tail_length).read_to_end(&mut tail)?;
    let end = (0..tail.len().saturating_sub(21))
        .rev()
        .find(|at| tail.get(*at..at.saturating_add(4)) == Some(&[0x50, 0x4b, 0x05, 0x06][..]))
        .ok_or_else(|| invalid("The ZIP archive has no central directory."))?;
    let count = le16(&tail, end.saturating_add(10))?;
    let directory_size = le32(&tail, end.saturating_add(12))?;
    let directory_offset = le32(&tail, end.saturating_add(16))?;
    if count == u16::MAX || directory_offset == u32::MAX {
        return Err(invalid("ZIP64 archives are not supported."));
    }
    file.seek(SeekFrom::Start(u64::from(directory_offset)))?;
    let mut directory = Vec::new();
    file.take(u64::from(directory_size))
        .read_to_end(&mut directory)?;
    let mut entries = Vec::new();
    let mut at = 0usize;
    for _ in 0..count {
        let (entry, next) = zip_entry(&directory, at)?;
        entries.push(entry);
        at = next;
    }
    Ok(entries)
}

fn unzip(mut file: fs::File, writer: &mut Writer<'_>) -> io::Result<()> {
    for entry in zip_entries(&mut file)? {
        if entry.name.ends_with('/') {
            writer.directory(&entry.name)?;
            continue;
        }
        file.seek(SeekFrom::Start(entry.offset))?;
        let mut local = [0u8; 30];
        file.read_exact(&mut local)?;
        if le32(&local, 0)? != 0x0403_4b50 {
            return Err(invalid("Bad ZIP local header."));
        }
        let skip_length = u64::from(le16(&local, 26)?).saturating_add(u64::from(le16(&local, 28)?));
        file.seek(SeekFrom::Current(i64::try_from(skip_length).unwrap_or(0)))?;
        let data = (&mut file).take(entry.compressed);
        let crc = match entry.method {
            0 => writer.file(&entry.name, entry.executable, entry.size, &mut { data })?,
            8 => writer.file(
                &entry.name,
                entry.executable,
                entry.size,
                &mut Inflate::new(data),
            )?,
            _ => {
                return Err(invalid(format!(
                    "Unsupported ZIP compression for {}",
                    entry.name
                )));
            }
        };
        if crc.value() != entry.crc {
            return Err(invalid(format!(
                "The ZIP checksum does not match for {}",
                entry.name
            )));
        }
    }
    Ok(())
}

/// Writers for test archives: gzip with stored DEFLATE blocks, and stored ZIP.
#[cfg(test)]
pub(crate) mod write {
    use super::Crc;

    pub(crate) struct Entry<'a> {
        pub(crate) name: &'a str,
        pub(crate) data: &'a [u8],
        pub(crate) executable: bool,
    }

    fn tar_header(name: &str, size: usize, mode: u32, kind: u8) -> [u8; 512] {
        let mut header = [0u8; 512];
        header[..name.len()].copy_from_slice(name.as_bytes());
        header[100..107].copy_from_slice(format!("{mode:07o}").as_bytes());
        header[108..115].copy_from_slice(b"0000000");
        header[116..123].copy_from_slice(b"0000000");
        header[124..135].copy_from_slice(format!("{size:011o}").as_bytes());
        header[136..147].copy_from_slice(b"00000000000");
        header[156] = kind;
        header[257..263].copy_from_slice(b"ustar\0");
        header[263..265].copy_from_slice(b"00");
        header[148..156].copy_from_slice(b"        ");
        let sum: u32 = header.iter().map(|b| u32::from(*b)).sum();
        header[148..155].copy_from_slice(format!("{sum:06o}\0").as_bytes());
        header
    }

    pub(crate) fn tar(entries: &[Entry<'_>]) -> Vec<u8> {
        let mut out = Vec::new();
        for entry in entries {
            let mut name = entry.name.to_owned();
            if name.len() > 99 {
                let record = format!("path={name}\n");
                let mut length = record.len() + 3;
                while format!("{length} {record}").len() != length {
                    length += 1;
                }
                let pax = format!("{length} {record}");
                out.extend(tar_header("PaxHeader", pax.len(), 0o644, b'x'));
                out.extend(pax.as_bytes());
                out.resize(out.len().div_ceil(512) * 512, 0);
                name = "long".to_owned();
            }
            let mode = if entry.executable { 0o755 } else { 0o644 };
            out.extend(tar_header(&name, entry.data.len(), mode, b'0'));
            out.extend(entry.data);
            out.resize(out.len().div_ceil(512) * 512, 0);
        }
        out.extend([0u8; 1024]);
        out
    }

    fn stored_deflate(data: &[u8]) -> Vec<u8> {
        let mut out = Vec::new();
        let chunks: Vec<&[u8]> = if data.is_empty() {
            vec![&[]]
        } else {
            data.chunks(65_535).collect()
        };
        for (index, chunk) in chunks.iter().enumerate() {
            out.push(u8::from(index + 1 == chunks.len()));
            let length = u16::try_from(chunk.len()).unwrap();
            out.extend(length.to_le_bytes());
            out.extend((!length).to_le_bytes());
            out.extend(*chunk);
        }
        out
    }

    pub(crate) fn zstd(data: &[u8]) -> Vec<u8> {
        vis_codec::compression::compress(data).unwrap()
    }

    pub(crate) fn gzip(data: &[u8]) -> Vec<u8> {
        let mut out = vec![0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 255];
        out.extend(stored_deflate(data));
        let mut crc = Crc::new();
        crc.update(data);
        out.extend(crc.value().to_le_bytes());
        out.extend(u32::try_from(data.len()).unwrap().to_le_bytes());
        out
    }

    pub(crate) fn zip(entries: &[Entry<'_>], deflate: bool) -> Vec<u8> {
        let mut out = Vec::new();
        let mut central = Vec::new();
        for entry in entries {
            let mut crc = Crc::new();
            crc.update(entry.data);
            let body = if deflate {
                stored_deflate(entry.data)
            } else {
                entry.data.to_vec()
            };
            let method: u16 = if deflate { 8 } else { 0 };
            let offset = u32::try_from(out.len()).unwrap();
            let name = entry.name.as_bytes();
            let mut local = Vec::new();
            local.extend(0x0403_4b50u32.to_le_bytes());
            local.extend(20u16.to_le_bytes());
            local.extend(0u16.to_le_bytes());
            local.extend(method.to_le_bytes());
            local.extend([0u8; 4]);
            local.extend(crc.value().to_le_bytes());
            local.extend(u32::try_from(body.len()).unwrap().to_le_bytes());
            local.extend(u32::try_from(entry.data.len()).unwrap().to_le_bytes());
            local.extend(u16::try_from(name.len()).unwrap().to_le_bytes());
            local.extend(0u16.to_le_bytes());
            local.extend(name);
            out.extend(&local);
            out.extend(&body);
            let mode: u32 = if entry.executable {
                0o100_755
            } else {
                0o100_644
            };
            central.extend(0x0201_4b50u32.to_le_bytes());
            central.extend((0x0300u16 | 20).to_le_bytes());
            central.extend(20u16.to_le_bytes());
            central.extend(0u16.to_le_bytes());
            central.extend(method.to_le_bytes());
            central.extend([0u8; 4]);
            central.extend(crc.value().to_le_bytes());
            central.extend(u32::try_from(body.len()).unwrap().to_le_bytes());
            central.extend(u32::try_from(entry.data.len()).unwrap().to_le_bytes());
            central.extend(u16::try_from(name.len()).unwrap().to_le_bytes());
            central.extend([0u8; 8]);
            central.extend((mode << 16).to_le_bytes());
            central.extend(offset.to_le_bytes());
            central.extend(name);
        }
        let start = u32::try_from(out.len()).unwrap();
        out.extend(&central);
        out.extend(0x0605_4b50u32.to_le_bytes());
        out.extend([0u8; 4]);
        let count = u16::try_from(entries.len()).unwrap();
        out.extend(count.to_le_bytes());
        out.extend(count.to_le_bytes());
        out.extend(u32::try_from(central.len()).unwrap().to_le_bytes());
        out.extend(start.to_le_bytes());
        out.extend(0u16.to_le_bytes());
        out
    }
}

#[cfg(test)]
mod tests {
    use super::{write::*, *};

    fn temp(name: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("vis-agent-archive-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        dir
    }

    fn entries(long: &str) -> Vec<Entry<'_>> {
        vec![
            Entry {
                name: "bin",
                data: b"#!engine",
                executable: true,
            },
            Entry {
                name: "data/readme.txt",
                data: b"hello",
                executable: false,
            },
            Entry {
                name: long,
                data: &[7u8; 70_000],
                executable: false,
            },
        ]
    }

    #[test]
    fn tar_round_trip_with_a_long_name() {
        for (packing, pack) in [
            (Packing::TarGzip, gzip as fn(&[u8]) -> Vec<u8>),
            (Packing::TarZstd, zstd),
        ] {
            tar_round_trip(packing, pack);
        }
    }

    fn tar_round_trip(packing: Packing, pack: fn(&[u8]) -> Vec<u8>) {
        let dir = temp(packing.extension());
        let long = format!("runtimes/{}/file.py", "x".repeat(120));
        let archive = dir.join("archive");
        fs::write(&archive, pack(&tar(&entries(&long)))).unwrap();
        let out = extract(&archive, packing, &dir.join("out")).unwrap();
        assert_eq!(
            out.files,
            vec!["bin".to_owned(), "data/readme.txt".to_owned(), long.clone()]
        );
        assert_eq!(fs::read(dir.join("out/data/readme.txt")).unwrap(), b"hello");
        assert_eq!(fs::read(dir.join("out").join(&long)).unwrap().len(), 70_000);
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = fs::metadata(dir.join("out/bin"))
                .unwrap()
                .permissions()
                .mode();
            assert_eq!(mode & 0o777, 0o755);
        }
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn zip_round_trip_stored_and_deflated() {
        for deflate in [false, true] {
            let dir = temp(if deflate { "zip8" } else { "zip0" });
            let archive = dir.join("a.zip");
            fs::write(&archive, zip(&entries("x/y.bin"), deflate)).unwrap();
            let out = extract(&archive, Packing::Zip, &dir.join("out")).unwrap();
            assert_eq!(out.files.len(), 3);
            assert_eq!(fs::read(dir.join("out/bin")).unwrap(), b"#!engine");
            fs::remove_dir_all(dir).unwrap();
        }
    }

    #[test]
    fn real_deflate_data_inflates() {
        let data: Vec<u8> = (0..200_000u32)
            .map(|n| u8::try_from(n % 251).unwrap())
            .collect();
        let compressed = miniz_oxide::deflate::compress_to_vec(&data, 6);
        let mut out = Vec::new();
        Inflate::new(&compressed[..]).read_to_end(&mut out).unwrap();
        assert_eq!(out, data);
    }

    #[test]
    fn damaged_archives_are_refused() {
        let dir = temp("bad");
        let mut bad_crc = gzip(&tar(&[Entry {
            name: "z",
            data: b"x",
            executable: false,
        }]));
        let last = bad_crc.len() - 5;
        bad_crc[last] ^= 1;
        let parent_path = gzip(&tar(&[Entry {
            name: "../x",
            data: b"",
            executable: false,
        }]));
        let drive_path = zip(
            &[Entry {
                name: "C:/x",
                data: b"",
                executable: false,
            }],
            false,
        );
        let whole = zstd(&tar(&entries("x")));
        let half = whole[..whole.len() / 2].to_vec();
        for (name, packing, data) in [
            ("bad-crc", Packing::TarGzip, bad_crc),
            ("parent-path", Packing::TarGzip, parent_path),
            ("drive-path", Packing::Zip, drive_path),
            ("half", Packing::TarZstd, half),
            ("gzip-as-zstd", Packing::TarZstd, gzip(b"x")),
        ] {
            let archive = dir.join(name);
            fs::write(&archive, data).unwrap();
            let out = dir.join(format!("out-{name}"));
            assert!(extract(&archive, packing, &out).is_err(), "{name}");
        }
        fs::remove_dir_all(dir).unwrap();
    }

    #[test]
    fn safe_names() {
        assert!(safe_relative("a/b.txt").is_some());
        assert!(safe_relative("dir/").is_some());
        for bad in ["", "/a", "a/../b", "a//b", "a\\b", "c:x", "./a"] {
            assert!(safe_relative(bad).is_none(), "{bad}");
        }
    }
}
