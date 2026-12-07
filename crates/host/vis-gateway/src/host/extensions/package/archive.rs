//! Open only a reviewed, bounded ustar archive of regular files and directories.

use super::*;
#[cfg(windows)]
use crate::compat::fs::OpenOptionsExt;
use crate::server::Canonical;
use std::io::{Read, Write};
#[cfg(unix)]
use std::os::unix::fs::OpenOptionsExt;

const BLOCK: usize = 512;
const MAX_ARCHIVE: u64 = SOURCE_LIMIT.1 + (SOURCE_LIMIT.0 as u64 * 2 + 20) * BLOCK as u64;

pub(super) struct Source<'a> {
    _scratch: Scratch,
    pub root: PathBuf,
    pub location: String,
    pub folder: &'a str,
    pub digest: &'a str,
}

impl<'a> Source<'a> {
    pub fn open(
        input: &str,
        folder: Option<&'a str>,
        user: &Path,
        digest: &'a str,
    ) -> io::Result<Self> {
        let path = expand(Path::new(input), user).canonical()?;
        let file = approval::open_regular(&path)?;
        if file.metadata()?.len() > MAX_ARCHIVE {
            return Err(bad(
                "Use a regular uncompressed ustar archive within the package limits.",
            ));
        }
        let mut bytes = Vec::new();
        file.take(MAX_ARCHIVE + 1).read_to_end(&mut bytes)?;
        Self::unpack(text(&path)?.into(), folder, digest, &bytes)
    }

    pub async fn download(
        input: &str,
        folder: Option<&'a str>,
        digest: &'a str,
    ) -> io::Result<Self> {
        let authority = input
            .strip_prefix("https://")
            .and_then(|url| url.split('/').next());
        if authority.is_none_or(|a| a.is_empty() || a.contains(['@', '%']))
            || input.contains(['?', '#', '\\'])
        {
            return Err(bad(
                "Use an HTTPS archive URL without credentials, query or fragment.",
            ));
        }
        let fetch = super::remote::Download {
            accept: "application/x-tar",
            limit: MAX_ARCHIVE as usize,
            unavailable: "Could not download the extension archive over HTTPS.",
            not_found: "The extension archive was not found.",
            too_large: "Use an uncompressed ustar archive within the package limits.",
        };
        let bytes = fetch
            .read(&vis_providers_native::NativeHttp::from_env()?, input.into())
            .await?;
        Self::unpack(input.into(), folder, digest, &bytes)
    }

    fn unpack(
        location: String,
        folder: Option<&'a str>,
        digest: &'a str,
        bytes: &[u8],
    ) -> io::Result<Self> {
        if bytes.len() as u64 > MAX_ARCHIVE || vis_codec::etag::sha256_hex(bytes) != digest {
            return Err(bad(
                "The archive does not match the reviewed SHA-256 digest.",
            ));
        }
        let id = crate::server::NativeRandom
            .uuid()
            .ok_or_else(|| bad("Cannot generate an archive directory ID."))?;
        let temp = env::temp_dir()
            .canonical()?
            .join(format!("vis-extension-archive-{id}"));
        fs::DirBuilder::new().mode(0o700).create(&temp)?;
        let scratch = Scratch(temp);
        unpack(&scratch.0, bytes)?;
        let folder = folder.unwrap_or_default();
        let root = if folder.is_empty() {
            scratch.0.clone()
        } else {
            confined(&scratch.0, folder, SOURCE_PRIVATE)?
        };
        real_dir(&root)?;
        Ok(Self {
            _scratch: scratch,
            root,
            location,
            folder,
            digest,
        })
    }
}

pub(super) fn hex(value: &str) -> bool {
    value.len() == 64
        && value
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn invalid() -> io::Error {
    bad("Use a valid ustar archive with unique, relative files and directories, without links.")
}

fn string(field: &[u8]) -> io::Result<&str> {
    let end = field.iter().position(|b| *b == 0).unwrap_or(field.len());
    let (text, padding) = field.split_at_checked(end).ok_or_else(invalid)?;
    if padding.iter().any(|b| *b != 0) {
        return Err(invalid());
    }
    std::str::from_utf8(text).map_err(|_| invalid())
}

fn octal(field: &[u8]) -> io::Result<usize> {
    let field = std::str::from_utf8(field).map_err(|_| invalid())?;
    usize::from_str_radix(field.trim_matches([' ', '\0']), 8).map_err(|_| invalid())
}

fn unpack(root: &Path, mut bytes: &[u8]) -> io::Result<()> {
    use std::collections::{BTreeMap, BTreeSet};
    let mut paths = BTreeMap::<String, String>::new();
    let mut entries = BTreeSet::new();
    let mut budget = CopyBudget::new(SOURCE_LIMIT);
    loop {
        let (header, rest) = bytes.split_first_chunk::<BLOCK>().ok_or_else(invalid)?;
        bytes = rest;
        if header.iter().all(|b| *b == 0) {
            return if bytes.len() >= BLOCK
                && bytes.len().is_multiple_of(BLOCK)
                && bytes.iter().all(|b| *b == 0)
            {
                Ok(())
            } else {
                Err(invalid())
            };
        }
        if &header[257..265] != b"ustar\x0000" || header[157..257].iter().any(|b| *b != 0) {
            return Err(invalid());
        }
        let checksum = header[..148]
            .iter()
            .chain(&header[156..])
            .map(|b| usize::from(*b))
            .sum::<usize>()
            + 8 * 32;
        if octal(&header[148..156])? != checksum {
            return Err(invalid());
        }
        let directory = match header[156] {
            0 | b'0' => false,
            b'5' => true,
            _ => return Err(invalid()),
        };
        let name = string(&header[..100])?;
        let name = if directory {
            name.strip_suffix('/').unwrap_or(name)
        } else {
            name
        };
        let prefix = string(&header[345..500])?;
        // Both components come from UTF-8 header fields. Keep them in the
        // private tree and reject aliases on case-insensitive hosts.
        let name = if prefix.is_empty() {
            name.to_owned()
        } else {
            format!("{prefix}/{name}")
        };
        if name.split('/').any(|p| {
            matches!(p, "" | "." | "..")
                || p.contains(['\\', ':'])
                || p.chars().any(char::is_control)
        }) || SOURCE_PRIVATE.iter().any(|p| {
            name.split('/')
                .next()
                .is_some_and(|first| first.eq_ignore_ascii_case(p))
        }) || !entries.insert(name.clone())
        {
            return Err(invalid());
        }
        let path = Path::new(&name);
        for entry in path.ancestors().take_while(|p| !p.as_os_str().is_empty()) {
            let key = text(entry)?;
            if let Some(old) = paths.insert(key.to_lowercase(), key.to_owned()) {
                if old != key {
                    return Err(invalid());
                }
            } else {
                budget.entry()?;
            }
        }
        let accepted = root.join(path);
        let size = octal(&header[124..136])?;
        if directory {
            if size != 0 {
                return Err(invalid());
            }
            create_dir(&accepted)?;
        } else {
            let padded = size.checked_add(BLOCK - 1).ok_or_else(invalid)? / BLOCK * BLOCK;
            let (data, rest) = bytes.split_at_checked(padded).ok_or_else(invalid)?;
            let (data, padding) = data.split_at_checked(size).ok_or_else(invalid)?;
            if padding.iter().any(|b| *b != 0) {
                return Err(invalid());
            }
            bytes = rest;
            budget.file(size as u64)?;
            create_dir(accepted.parent().ok_or_else(invalid)?)?;
            let mode = if octal(&header[100..108])? & 0o111 != 0 {
                0o700
            } else {
                0o600
            };
            fs::OpenOptions::new()
                .write(true)
                .create_new(true)
                .mode(mode)
                .open(&accepted)?
                .write_all(data)?;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn archive(name: &str, kind: u8, data: &[u8]) -> Vec<u8> {
        let mut header = vec![0; BLOCK];
        header[..name.len()].copy_from_slice(name.as_bytes());
        header[100..108].copy_from_slice(b"0000644\0");
        header[124..136].copy_from_slice(format!("{:011o}\0", data.len()).as_bytes());
        header[148..156].fill(b' ');
        header[156] = kind;
        header[257..265].copy_from_slice(b"ustar\x0000");
        let checksum = header.iter().map(|b| usize::from(*b)).sum::<usize>();
        header[148..156].copy_from_slice(format!("{checksum:06o}\0 ").as_bytes());
        header.extend(data);
        header.resize(header.len().div_ceil(BLOCK) * BLOCK + 2 * BLOCK, 0);
        header
    }

    #[test]
    fn archive_checks_the_digest_and_has_no_links_or_traversal() {
        let temp = env::temp_dir().canonical().unwrap();
        let id = crate::server::NativeRandom.uuid().unwrap();
        let temp = Scratch(create_dir(&temp.join(id)).unwrap());
        let path = temp.0.join("extension.tar");
        let input = text(&path).unwrap();
        for (name, kind, good) in [
            ("src/extension.py", b'0', true),
            ("../escape", b'0', false),
            ("/escape", b'0', false),
            ("deps/entry", b'0', false),
            ("src/link", b'2', false),
        ] {
            let bytes = archive(name, kind, b"fixture");
            fs::write(&path, &bytes).unwrap();
            let digest = vis_codec::etag::sha256_hex(&bytes);
            let result = Source::open(input, None, &temp.0, &digest);
            if good {
                let root = result.unwrap();
                assert_eq!(fs::read(root.root.join(name)).unwrap(), b"fixture");
            } else {
                assert!(result.is_err());
            }
        }
        let wrong_digest = "0".repeat(64);
        let result = Source::open(input, None, &temp.0, &wrong_digest);
        assert_eq!(
            result.err().unwrap().to_string(),
            "The archive does not match the reviewed SHA-256 digest."
        );
    }
}
