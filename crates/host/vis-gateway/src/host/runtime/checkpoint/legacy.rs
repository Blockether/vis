//! Read a committed revision from an offline copy of the state of an earlier Vis version.

use super::*;
#[cfg(windows)]
use crate::compat::libc;
use serde_json::Value;
use vis_codec::storage::base64_encode;

const METADATA_BYTES: u64 = 4 * 1024 * 1024;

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
