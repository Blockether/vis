//! Read a committed revision from an offline copy of the state of an earlier Vis version.

use super::*;
#[cfg(windows)]
use crate::compat::libc;
use serde_json::Value;
use vis_codec::base64::base64_encode;

const METADATA_BYTES: u64 = 4 * 1024 * 1024;

#[cfg(unix)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum Encoding {
    Inline,
    Zip,
}

/// The exact local v1 envelope, with its outer host seal already verified.
/// ZIP decoders still have to bound expansion and check inner seals.
#[cfg(unix)]
#[cfg_attr(
    not(test),
    expect(
        dead_code,
        reason = "legacy converter selection remains gated until interpreter qualification"
    )
)]
pub(crate) struct Input {
    pub format: StateFormat,
    pub encoding: Encoding,
    pub bytes: io::Take<File>,
}

#[cfg(unix)]
pub(crate) fn conversion_input(home: &Path, id: &str, expected: &StateFormat) -> io::Result<Input> {
    let target = target(home, id)?;
    reject_unimported_state(&home.join("sandbox").join(id))?;
    let (mut file, format, chunked, offset) = history::open_live(&target)?.ok_or_else(invalid)?;
    if format != *expected {
        return Err(invalid());
    }
    let bytes = file
        .metadata()?
        .len()
        .checked_sub(offset)
        .ok_or_else(invalid)?;
    let encoding = if chunked {
        zip_envelope(&mut file, offset, bytes)?;
        Encoding::Zip
    } else {
        if bytes > u64::try_from(FRAME_BYTES).unwrap_or(u64::MAX) {
            return Err(invalid());
        }
        Encoding::Inline
    };
    Ok(Input {
        format,
        encoding,
        bytes: file.take(bytes),
    })
}

/// Bound the ZIP trailer and directory before passing it to a confined decoder.
#[cfg(unix)]
fn zip_envelope(file: &mut File, offset: u64, bytes: u64) -> io::Result<()> {
    const TRAILER: u64 = 22;
    let end = bytes.checked_sub(TRAILER).ok_or_else(invalid)?;
    file.seek(io::SeekFrom::Start(
        offset.checked_add(end).ok_or_else(invalid)?,
    ))?;
    let mut trailer = [0; 22];
    file.read_exact(&mut trailer)?;
    let (signature, fields) = trailer.split_at(8);
    if signature != b"PK\x05\x06\0\0\0\0" {
        return Err(invalid());
    }
    let [
        on_disk_lo,
        on_disk_hi,
        count_lo,
        count_hi,
        d0,
        d1,
        d2,
        d3,
        s0,
        s1,
        s2,
        s3,
        0,
        0,
    ] = *fields
    else {
        return Err(invalid());
    };
    let count = u16::from_le_bytes([count_lo, count_hi]);
    let directory = u64::from(u32::from_le_bytes([d0, d1, d2, d3]));
    let start = u64::from(u32::from_le_bytes([s0, s1, s2, s3]));
    if [on_disk_lo, on_disk_hi] != [count_lo, count_hi]
        || !(2..=1026).contains(&count)
        || directory > 1024 * 1024
        || directory < u64::from(count).saturating_mul(46)
        || start.checked_add(directory) != Some(end)
    {
        return Err(invalid());
    }
    file.seek(io::SeekFrom::Start(
        offset.checked_add(start).ok_or_else(invalid)?,
    ))?;
    zip_directory((&mut *file).take(directory), count)?;
    file.seek(io::SeekFrom::Start(offset))?;
    Ok(())
}

/// Refuse declared expansion above the v1 envelope limits without decompressing.
/// The isolated decoder must also enforce the actual output lengths and digests.
#[cfg(unix)]
fn zip_directory(mut input: io::Take<&mut File>, count: u16) -> io::Result<()> {
    let mut values = 0_u64;
    for index in 0..count {
        let mut header = [0; 46];
        input.read_exact(&mut header)?;
        let (size, variable) = zip_entry(&header)?;
        let limit = if index < 2 {
            METADATA_BYTES
        } else {
            16 * 1024 * 1024
        };
        if size > limit || u64::from(variable) > input.limit() {
            return Err(invalid());
        }
        if index >= 2 {
            values = values.saturating_add(size);
        }
        io::copy(&mut (&mut input).take(u64::from(variable)), &mut io::sink())?;
    }
    if input.limit() != 0 || values > 128 * 1024 * 1024 {
        return Err(invalid());
    }
    Ok(())
}

#[cfg(unix)]
fn zip_entry(header: &[u8; 46]) -> io::Result<(u64, u32)> {
    let (prefix, sizes) = header.split_at(24);
    let [0x50, 0x4b, 0x01, 0x02, _, _, _, _, flags, _, 0 | 8, 0, ..] = *prefix else {
        return Err(invalid());
    };
    if flags & 1 != 0 {
        return Err(invalid());
    }
    let [a, b, c, d, n0, n1, e0, e1, c0, c1, 0, 0, ..] = *sizes else {
        return Err(invalid());
    };
    let fields = [[n0, n1], [e0, e1], [c0, c1]];
    let variable: u32 = fields
        .into_iter()
        .map(|n| u32::from(u16::from_le_bytes(n)))
        .sum();
    Ok((u64::from(u32::from_le_bytes([a, b, c, d])), variable))
}

fn invalid() -> io::Error {
    io::Error::other(
        "The checkpoint of the earlier Vis version is not supported or its seal is invalid.",
    )
}

fn lower_hex(byte: u8) -> bool {
    byte.is_ascii_digit() || matches!(byte, b'a'..=b'f')
}

fn directory(path: PathBuf) -> io::Result<PathBuf> {
    if !fs::symlink_metadata(&path)?.is_dir() || path.canonicalize()? != path {
        return Err(invalid());
    }
    Ok(path)
}

fn file(path: &Path) -> io::Result<File> {
    let input = OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK)
        .open(path)?;
    if !input.metadata()?.is_file() {
        return Err(invalid());
    }
    Ok(input)
}

fn metadata(path: PathBuf) -> io::Result<Value> {
    let mut bytes = Vec::new();
    file(&path)?
        .take(METADATA_BYTES + 1)
        .read_to_end(&mut bytes)?;
    if bytes.len() as u64 > METADATA_BYTES {
        return Err(invalid());
    }
    serde_json::from_slice(&bytes).map_err(|_| invalid())
}

fn sealed(
    dir: &Path,
    entry: &Value,
    name: Option<&str>,
    limit: u64,
    mut output: impl Write,
) -> io::Result<u64> {
    let digest = entry["digest"]
        .as_str()
        .filter(|s| s.len() == 64 && s.bytes().all(lower_hex))
        .ok_or_else(invalid)?;
    let size = entry["size"]
        .as_u64()
        .filter(|n| *n <= limit)
        .ok_or_else(invalid)?;
    let path = name.map_or_else(|| dir.join(format!("{digest}.bin")), |name| dir.join(name));
    let mut file = file(&path)?.take(size + 1);
    let mut sha = Sha256Hex::default();
    let mut buf = vec![0_u8; 65536];
    let mut total = 0;
    loop {
        let count = file.read(&mut buf)?;
        if count == 0 {
            break;
        }
        total += count as u64;
        let chunk = buf.get(..count).unwrap_or_default();
        sha.update(chunk);
        output.write_all(chunk)?;
    }
    if total != size || sha.finish() != digest {
        return Err(invalid());
    }
    Ok(size)
}

pub(super) async fn restore(
    home: &Path,
    id: &str,
    target: &Path,
    format: &StateFormat,
    capabilities: &Capabilities,
    worker: &dyn RuntimeWorker,
) -> io::Result<()> {
    let base = home.canonicalize()?.join("sandbox").join(id);
    let root = match directory(base.with_extension("py.snapshot")) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => {
            return reject_unimported_state(&base);
        }
        result => result?,
    };
    let catalog = metadata(root.join("catalog.json"))?;
    if catalog["schema"].as_u64() != Some(1) || catalog["deleted"] == true {
        return Err(invalid());
    }
    let rev = catalog["live"]
        .as_str()
        .filter(|s| s.len() == 36 && s.bytes().all(|b| lower_hex(b) || b == b'-'))
        .ok_or_else(invalid)?;
    let dir = directory(root.join("revisions").join(rev))?;
    let manifest = metadata(dir.join("manifest.json"))?;
    if manifest["revision"] != rev
        || manifest["runtime_id"] != format.runtime_id
        || manifest["format_id"] != format.format_id
        || manifest["format_version"].as_u64() != Some(format.format_version.get())
    {
        return Err(invalid());
    }
    if !manifest["transfer"].is_null() {
        let (_stage, mut output) = temp(target)?;
        sealed(
            &dir,
            &manifest["transfer"],
            None,
            STATE_BYTES.into(),
            &mut output,
        )?;
        output.rewind()?;
        return transfer::restore(worker, capabilities, false, output)
            .await
            .map_err(|fault| io::Error::other(fault.message));
    }
    let entry = &manifest["source"];
    let name = entry["path"]
        .as_str()
        .filter(|name| {
            name.strip_prefix("helpers.").is_some_and(|ext| {
                !ext.is_empty()
                    && ext.len() <= 16
                    && ext
                        .bytes()
                        .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
            })
        })
        .ok_or_else(invalid)?;
    if entry["encoding"] != "utf-8" {
        return Err(invalid());
    }
    let mut source = Vec::new();
    let size = sealed(&dir, entry, Some(name), METADATA_BYTES, &mut source)?;
    let source = Some(String::from_utf8(source).map_err(|_| invalid())?);
    let mut remaining = FRAME_BYTES as u64 - size;
    let mut values = vis_guest::runtime::CheckpointValues::new();
    for (name, entry) in manifest["values"].as_object().ok_or_else(invalid)? {
        let mut bytes = Vec::new();
        sealed(
            &dir,
            entry,
            None,
            (remaining / 4 * 3).min(16 * 1024 * 1024),
            &mut bytes,
        )?;
        let encoded = base64_encode(&bytes);
        remaining = remaining
            .checked_sub((name.len() + encoded.len() + 8) as u64)
            .ok_or_else(invalid)?;
        values.insert(name.clone(), encoded);
    }
    let state = Restore { source, values };
    if serde_json::to_vec(&state)?.len() > FRAME_BYTES - 1024 {
        return Err(invalid());
    }
    worker
        .restore(state)
        .await
        .map(|_| ())
        .map_err(|fault| io::Error::other(fault.message))
}

#[cfg(all(test, unix))]
#[test]
fn conversion_reads_only_sealed_inline_and_bounded_zip() {
    let id = NativeRandom.uuid().unwrap();
    let home = std::env::temp_dir().join(&id);
    let _cleanup = super::super::ScratchDir(home.clone());
    fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
    let path = target(&home, &id).unwrap();
    let format = StateFormat {
        runtime_id: "toy".into(),
        format_id: "legacy".into(),
        format_version: std::num::NonZeroU64::MIN,
    };
    let archive = vis_codec::base64::base64_decode("UEsDBBQAAAAIAOJMil1Dv6ajBAAAAAIAAAANAAAAbWFuaWZlc3QuanNvbquuBQBQSwMEFAAAAAgA4kyKXbhAhdQRAAAADwAAAAoAAABoZWxwZXJzLnB5U1bIzEstKlFIy6woKS1KBQBQSwECFAMUAAAACADiTIpdQ7+mowQAAAACAAAADQAAAAAAAAAAAAAAgAEAAAAAbWFuaWZlc3QuanNvblBLAQIUAxQAAAAIAOJMil24QIXUEQAAAA8AAAAKAAAAAAAAAAAAAACAAS8AAABoZWxwZXJzLnB5UEsFBgAAAAACAAIAcwAAAGgAAAAAAA==").unwrap();
    let write = |bytes: &[u8], chunked| {
        let mut file = File::create(&path).unwrap();
        header(&mut file, &format, chunked).unwrap();
        writeln!(file, "{}", vis_codec::etag::sha256_hex(bytes)).unwrap();
        file.write_all(bytes).unwrap();
    };
    for (bytes, chunked, encoding) in [
        (b"{}".as_slice(), false, Encoding::Inline),
        (&archive, true, Encoding::Zip),
    ] {
        write(bytes, chunked);
        let mut input = conversion_input(&home, &id, &format).unwrap();
        assert_eq!(input.format, format);
        assert_eq!(input.encoding, encoding);
        let mut out = vec![];
        input.bytes.read_to_end(&mut out).unwrap();
        assert_eq!(out, bytes);
        OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap()
            .write_all(b"tamper")
            .unwrap();
        assert!(conversion_input(&home, &id, &format).is_err());
    }
    let mut oversized = archive;
    let central = oversized
        .windows(4)
        .position(|part| part == b"PK\x01\x02")
        .unwrap();
    oversized[central + 24..central + 28].copy_from_slice(&u32::MAX.to_le_bytes());
    write(&oversized, true);
    assert!(conversion_input(&home, &id, &format).is_err());
}
