//! Fetch, verify and stage archives without running package code.
mod source;
use ring::{
    digest::{Context, SHA256},
    rand::{SecureRandom, SystemRandom},
};
use serde::Deserialize;
pub(crate) use source::{Location, MANIFEST_BYTES, Source};
use std::{
    collections::BTreeSet,
    fs,
    io::{self, IsTerminal, Read, Write},
    path::{Path, PathBuf},
};
use vis_contract::package::Target;

pub(crate) const MAX_ARCHIVE: u64 = 2 * 1024 * 1024 * 1024;
fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Protocol {
    pub(crate) min: u8,
    pub(crate) max: u8,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Asset {
    pub(crate) target: String,
    pub(crate) url: String,
    pub(crate) format: Format,
    pub(crate) sha256: String,
    pub(crate) size: u64,
}

#[derive(Clone, Copy, PartialEq, Eq, Deserialize)]
pub(crate) enum Format {
    #[serde(rename = "tar.gz")]
    TarGzip,
    #[serde(rename = "zip")]
    Zip,
}

pub(crate) struct Download {
    pub(crate) size: u64,
    pub(crate) hash: String,
    pub(crate) format: Option<Format>,
}

pub(crate) fn check_download(
    download: &Download,
    expected: &str,
    manifest: Option<(u64, Format)>,
) -> io::Result<()> {
    if let Some((size, format)) = manifest {
        if download.size != size {
            return Err(invalid("Package archive size does not match the manifest."));
        }
        if download.format != Some(format) {
            return Err(invalid(
                "Package archive format does not match the manifest.",
            ));
        }
    }
    if download.hash == expected {
        Ok(())
    } else {
        Err(invalid("Package archive SHA-256 does not match."))
    }
}

pub(crate) fn fetch(
    location: Location,
    path: &Path,
    allow_http: bool,
    cap: u64,
    sniff: bool,
) -> io::Result<(Location, Download)> {
    let mut sink = Bounded::new(fs::File::create(path)?, cap, sniff);
    let location = location.fetch(allow_http, &mut sink)?;
    Ok((location, finish(path, sink)?))
}

pub(crate) enum Direct {
    Document(Vec<u8>),
    Archive(Download),
}

/// Compressed archives may be large. Hash and stage them as they arrive.
pub(crate) fn direct(
    link: &str,
    args: &vis_gateway_server::vis_cli::Arguments,
    path: &Path,
) -> io::Result<Direct> {
    let mut sink = Bounded::new(fs::File::create(path)?, MAX_ARCHIVE, false);
    let document = vis_gateway_server::native_extension::read_plugin(link, args, Some(&mut sink))?;
    document.map_or_else(
        || finish(path, sink).map(Direct::Archive),
        |bytes| Ok(Direct::Document(bytes)),
    )
}

fn finish(path: &Path, sink: Bounded<fs::File>) -> io::Result<Download> {
    sink.out.sync_all()?;
    let mut prefix = [0; 4];
    let len = usize::try_from(sink.size.min(4)).unwrap_or(4);
    let format = if let Some(prefix) = prefix.get_mut(..len) {
        fs::File::open(path)?.read_exact(prefix)?;
        archive_format(prefix)
    } else {
        None
    };
    Ok(Download {
        size: sink.size,
        hash: hex(sink.hash.finish().as_ref()),
        format,
    })
}

fn archive_format(prefix: &[u8]) -> Option<Format> {
    match prefix {
        [0x1f, 0x8b, 8, _] => Some(Format::TarGzip),
        [b'P', b'K', 3, 4] => Some(Format::Zip),
        _ => None,
    }
}

struct Bounded<W> {
    out: W,
    size: u64,
    limit: u64,
    prefix: Option<[u8; 4]>,
    hash: Context,
}

impl<W> Bounded<W> {
    fn new(out: W, limit: u64, sniff: bool) -> Self {
        Self {
            out,
            limit,
            prefix: sniff.then_some([0; 4]),
            size: 0,
            hash: Context::new(&SHA256),
        }
    }

    fn sniff(&mut self, data: &[u8]) {
        let Some(prefix) = self.prefix.as_mut() else {
            return;
        };
        let start = usize::try_from(self.size.min(4)).unwrap_or(4);
        let remaining = prefix.get_mut(start..).unwrap_or_default();
        for (slot, byte) in remaining.iter_mut().zip(data) {
            *slot = *byte;
        }
        if start.saturating_add(data.len()) >= 4 {
            if archive_format(prefix).is_none() {
                self.limit = self.limit.min(MANIFEST_BYTES);
            }
            self.prefix = None;
        }
    }
}

impl<W: Write> Write for Bounded<W> {
    fn write(&mut self, data: &[u8]) -> io::Result<usize> {
        self.sniff(data);
        if self
            .size
            .saturating_add(u64::try_from(data.len()).unwrap_or(u64::MAX))
            > self.limit
        {
            return Err(invalid("Runtime source exceeds its byte limit."));
        }
        let n = self.out.write(data)?;
        self.hash.update(data.get(..n).unwrap_or_default());
        self.size = self
            .size
            .saturating_add(u64::try_from(n).unwrap_or(u64::MAX));
        Ok(n)
    }
    fn flush(&mut self) -> io::Result<()> {
        self.out.flush()
    }
}

pub(crate) fn valid_hash(value: &str) -> bool {
    value.len() == 64
        && value
            .bytes()
            .all(|b| b.is_ascii_digit() || matches!(b, b'a'..=b'f'))
}

pub(crate) fn hex(bytes: &[u8]) -> String {
    bytes
        .iter()
        .flat_map(|byte| [byte >> 4, byte & 15])
        .map(|nibble| char::from_digit(u32::from(nibble), 16).unwrap_or_default())
        .collect()
}

pub(crate) struct Stage(pub(crate) PathBuf);
impl Stage {
    pub(crate) fn new(home: &Path) -> io::Result<Self> {
        fs::create_dir_all(home)?;
        let mut id = [0; 16];
        SystemRandom::new()
            .fill(&mut id)
            .map_err(|_| invalid("Cannot make a package staging name."))?;
        let path = home.join(format!(".package-install-{}", hex(&id)));
        let builder = &mut fs::DirBuilder::new();
        #[cfg(unix)]
        {
            use std::os::unix::fs::DirBuilderExt;
            builder.mode(0o700);
        }
        builder.create(&path)?;
        Ok(Self(path))
    }
}

impl Drop for Stage {
    fn drop(&mut self) {
        let _cleanup = fs::remove_dir_all(&self.0);
    }
}

pub(crate) fn confirm(question: &str, declined: &str) -> io::Result<()> {
    if !io::stdin().is_terminal() || !io::stderr().is_terminal() {
        return Err(invalid("This operation needs interactive confirmation."));
    }
    write!(io::stderr(), "{question} [y/N] ")?;
    io::stderr().flush()?;
    let mut answer = String::new();
    io::stdin().read_line(&mut answer)?;
    if matches!(answer.trim(), "y" | "Y" | "yes" | "YES") {
        Ok(())
    } else {
        Err(invalid(declined))
    }
}

/// Check the whole matrix before selecting this platform's archive.
pub(crate) fn select_asset<'a>(
    packages: &'a [Asset],
    target: Target,
    hash: Option<&str>,
) -> io::Result<&'a Asset> {
    let mut seen = BTreeSet::new();
    if packages.is_empty()
        || packages.iter().any(|a| {
            Target::from_wire(&a.target).is_none()
                || !seen.insert(&a.target)
                || !valid_hash(&a.sha256)
                || !(1..=MAX_ARCHIVE).contains(&a.size)
                || a.url.is_empty()
                || a.url.len() > 8192
                || a.url.chars().any(char::is_control)
        })
    {
        return Err(invalid("Invalid package target matrix."));
    }
    let asset = packages
        .iter()
        .find(|a| a.target == target.wire())
        .ok_or_else(|| invalid("The manifest has no archive for this platform."))?;
    if hash.is_some_and(|hash| hash != asset.sha256) {
        return Err(invalid("--sha256 does not match the release manifest."));
    }
    Ok(asset)
}
