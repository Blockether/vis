//! Manage user-approved releases in the local runtime store of the selected engine.
mod source;
#[cfg(test)]
mod tests;

use crate::{
    archive,
    ui::{self, Ctx},
};
use ring::{
    digest::{Context, SHA256},
    rand::{SecureRandom, SystemRandom},
};
use serde::Deserialize;
use source::{Location, MANIFEST_BYTES, Source};
use std::{
    collections::BTreeSet,
    fs,
    io::{self, IsTerminal, Read, Write},
    path::{Path, PathBuf},
};
use vis_gateway::{
    runtime_store::{self, Receipt},
    vis_cli::{self, Command, LocalCommand},
};
use vis_guest::{
    native::{Package, Target},
    runtime::{Descriptor, Role, package::valid_id},
};

const MAX_ARCHIVE: u64 = 2 * 1024 * 1024 * 1024;
const INSTALL: &str = "vis-agent runtime install LINK [--sha256 DIGEST] [--trust] [--allow-http]";
const UPDATE: &str =
    "vis-agent runtime update ID [LINK] [--sha256 DIGEST] [--trust] [--allow-http]";
const REMOVE: &str = "vis-agent runtime remove ID VERSION";
const LIST: &str = "vis-agent runtime list [--json]";

/// Only intercept runtime management in the selected engine, after forwarding.
pub(crate) fn command(ctx: &Ctx, args: &[String]) -> Option<io::Result<()>> {
    let (_, Command::Local(LocalCommand::Domain(&["runtime"]), args)) =
        vis_cli::parse(args.iter().cloned())
    else {
        return None;
    };
    let (verb, rest) = args.raw.split_first()?;
    let (usage, run): (&str, Action) = match verb.as_str() {
        "install" => (INSTALL, |ctx, rest| install(ctx, rest, false)),
        "update" => (UPDATE, |ctx, rest| install(ctx, rest, true)),
        "remove" => (REMOVE, remove),
        "list" => (LIST, list),
        _ => return None,
    };
    if matches!(rest, [flag] if flag == "--help" || flag == "-h") {
        ctx.print(&format!("Usage: {usage}\n"));
        return Some(Ok(()));
    }
    Some(run(ctx, rest))
}

type Action = fn(&Ctx, &[String]) -> io::Result<()>;

#[derive(Default)]
struct Options<'a> {
    words: Vec<&'a str>,
    hash: Option<&'a str>,
    trust: bool,
    allow_http: bool,
}

impl<'a> Options<'a> {
    fn parse(args: &'a [String]) -> io::Result<Self> {
        let mut options = Self::default();
        let mut words = args.iter().map(String::as_str);
        while let Some(word) = words.next() {
            match word {
                "--trust" if !options.trust => options.trust = true,
                "--allow-http" if !options.allow_http => options.allow_http = true,
                "--sha256" if options.hash.is_none() => {
                    options.hash = Some(
                        words
                            .next()
                            .filter(|hash| valid_hash(hash))
                            .ok_or_else(|| invalid("--sha256 needs a lowercase SHA-256 digest."))?,
                    );
                }
                _ if !word.starts_with('-') => options.words.push(word),
                _ => return Err(invalid("Unknown or repeated runtime install option.")),
            }
        }
        Ok(options)
    }

    fn precheck(&self) -> io::Result<()> {
        if self.trust && self.hash.is_some()
            || !self.trust && io::stdin().is_terminal() && io::stderr().is_terminal()
        {
            Ok(())
        } else {
            Err(invalid(
                "Unattended runtime installs need --trust --sha256 DIGEST.",
            ))
        }
    }
}

fn install(ctx: &Ctx, args: &[String], update: bool) -> io::Result<()> {
    let options = Options::parse(args)?;
    let home = &ctx.layout.home;
    let previous = match (update, options.words.as_slice()) {
        (true, [id] | [id, _]) => Some((
            *id,
            runtime_store::current(home, id)?
                .ok_or_else(|| invalid("Install and select this runtime before updating it."))?,
        )),
        (false, [_]) => None,
        _ => return Err(invalid(if update { UPDATE } else { INSTALL })),
    };
    options.precheck()?;
    let word = if let Some((_, (_, receipt))) = &previous {
        options
            .words
            .get(1)
            .copied()
            .or_else(|| (!receipt.source_redacted).then_some(receipt.source.as_str()))
            .ok_or_else(|| invalid("Supply a fresh URL to update this runtime."))?
    } else {
        options
            .words
            .first()
            .copied()
            .ok_or_else(|| invalid(INSTALL))?
    };
    let check = previous
        .as_ref()
        .map(|(id, (version, _))| (*id, version.as_str()));
    let stage = Stage::for_store(home)?;
    let (package, receipt, insecure) = prepare(word, &options, &stage, target()?, check)?;
    if !options.trust {
        approve(&package, &receipt, insecure)?;
    }
    let exe = std::env::current_exe()?;
    let changed = runtime_store::publish(
        home,
        exe.parent(),
        &package,
        receipt,
        check.map(|(_, version)| version),
    )?;
    let d = package.descriptor();
    let status = if changed {
        "Installed"
    } else {
        "Already installed"
    };
    ctx.say(&format!(
        "{status} {}/{}. Restart the gateway to pick up runtime changes.",
        d.id, d.version
    ));
    Ok(())
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Manifest {
    id: String,
    version: String,
    protocol: Protocol,
    packages: Vec<Asset>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Protocol {
    min: u8,
    max: u8,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Asset {
    target: String,
    url: String,
    format: Format,
    sha256: String,
    size: u64,
}

#[derive(Clone, Copy, PartialEq, Eq, Deserialize)]
enum Format {
    #[serde(rename = "tar.gz")]
    TarGzip,
    #[serde(rename = "zip")]
    Zip,
}

impl Manifest {
    fn select(&self, target: Target, hash: Option<&str>) -> io::Result<&Asset> {
        const TARGETS: &[&str] = &[
            "darwin-arm64",
            "darwin-x64",
            "linux-arm64",
            "linux-x64",
            "windows-arm64",
            "windows-x64",
        ];
        let mut seen = BTreeSet::new();
        if !valid_id(&self.id)
            || !runtime_store::valid_version(&self.version)
            || self.packages.is_empty()
            || self.packages.iter().any(|a| {
                !TARGETS.contains(&a.target.as_str())
                    || !seen.insert(&a.target)
                    || !valid_hash(&a.sha256)
                    || !(1..=MAX_ARCHIVE).contains(&a.size)
                    || a.url.is_empty()
                    || a.url.len() > 8192
                    || a.url.chars().any(char::is_control)
            })
        {
            return Err(invalid("Invalid runtime release manifest."));
        }
        if !runtime_store::supports_protocol_range(self.protocol.min, self.protocol.max) {
            return Err(invalid(
                "This engine's runtime protocol is outside the release range.",
            ));
        }
        let asset = self
            .packages
            .iter()
            .find(|a| a.target == target.tag())
            .ok_or_else(|| invalid("The manifest has no archive for this platform."))?;
        if hash.is_some_and(|hash| hash != asset.sha256) {
            return Err(invalid(
                "--sha256 does not match the runtime release manifest.",
            ));
        }
        Ok(asset)
    }

    fn check_descriptor(&self, d: &Descriptor) -> io::Result<()> {
        if self.id != d.id || self.version != d.version {
            return Err(invalid(
                "The runtime descriptor does not match the manifest ID and version.",
            ));
        }
        if d.protocol_for(Role::Session)
            .or_else(|| d.protocol_for(Role::Extension))
            .is_some_and(|protocol| !(self.protocol.min..=self.protocol.max).contains(&protocol))
        {
            return Err(invalid(
                "The runtime descriptor protocol is outside the release range.",
            ));
        }
        Ok(())
    }
}

fn prepare(
    word: &str,
    options: &Options<'_>,
    stage: &Stage,
    target: Target,
    update: Option<(&str, &str)>,
) -> io::Result<(Package, Receipt, bool)> {
    let Source {
        location,
        label,
        redacted,
        release,
    } = Source::resolve(word, options.allow_http)?;
    let input = stage.0.join("source");
    let initial_insecure = location.insecure();
    let (location, initial) = fetch(location, &input, options.allow_http, MAX_ARCHIVE, true)?;
    let mut insecure = initial_insecure || location.insecure();
    let (archive_path, download, manifest) = match initial.format {
        Some(_) if release.is_some() => {
            return Err(invalid("A forge release asset must be a runtime manifest."));
        }
        Some(_) => {
            let expected = options
                .hash
                .ok_or_else(|| invalid("A bare runtime archive needs --sha256 DIGEST."))?;
            check_download(&initial, expected, None)?;
            (input, initial, None)
        }
        None => {
            let file = fs::File::open(&input)?;
            if initial.size > MANIFEST_BYTES {
                return Err(invalid("The runtime manifest is too large."));
            }
            let manifest: Manifest = serde_json::from_reader(file).map_err(|_| {
                invalid("Invalid runtime release manifest; signature is not supported.")
            })?;
            check_update(&manifest.id, &manifest.version, update)?;
            let asset = manifest.select(target, options.hash)?;
            let url = location.relative(&asset.url, options.allow_http)?;
            insecure |= url.insecure();
            let path = stage.0.join("archive");
            let (_, download) = fetch(url, &path, options.allow_http, asset.size, false)?;
            check_download(&download, &asset.sha256, Some((asset.size, asset.format)))?;
            (path, download, Some(manifest))
        }
    };
    let root = stage.0.join("package");
    archive::extract_runtime(&archive_path, &root, download.format == Some(Format::Zip))?;
    let package = Package::read_at(&root, target)?;
    runtime_store::check_package(&package)?;
    let d = package.descriptor();
    if let Some(manifest) = manifest {
        manifest.check_descriptor(d)?;
    }
    check_update(&d.id, &d.version, update)?;
    let receipt = Receipt {
        source: label,
        source_redacted: redacted,
        release,
        target: target.tag().to_owned(),
        size: download.size,
        archive_sha256: download.hash,
        tree_sha256: runtime_store::tree_sha256(&package)?,
    };
    Ok((package, receipt, insecure))
}

fn check_update(id: &str, version: &str, update: Option<(&str, &str)>) -> io::Result<()> {
    if let Some((expected, old)) = update {
        let version = semver::Version::parse(version)
            .map_err(|_| invalid("Runtime updates need semantic versions."))?;
        let old = semver::Version::parse(old)
            .map_err(|_| invalid("Runtime updates need semantic versions."))?;
        if id != expected || !version.cmp_precedence(&old).is_gt() {
            return Err(invalid(
                "An update must have the same ID and a newer version.",
            ));
        }
    }
    Ok(())
}

struct Download {
    size: u64,
    hash: String,
    format: Option<Format>,
}

fn check_download(
    download: &Download,
    expected: &str,
    manifest: Option<(u64, Format)>,
) -> io::Result<()> {
    if let Some((size, format)) = manifest {
        if download.size != size {
            return Err(invalid("Runtime archive size does not match the manifest."));
        }
        if download.format != Some(format) {
            return Err(invalid(
                "Runtime archive format does not match the manifest.",
            ));
        }
    }
    if download.hash == expected {
        Ok(())
    } else {
        Err(invalid("Runtime archive SHA-256 does not match."))
    }
}

fn fetch(
    location: Location,
    path: &Path,
    allow_http: bool,
    cap: u64,
    sniff: bool,
) -> io::Result<(Location, Download)> {
    let mut sink = Bounded::new(fs::File::create(path)?, cap, sniff);
    let location = location.fetch(allow_http, &mut sink)?;
    sink.out.sync_all()?;
    let mut prefix = [0; 4];
    let len = usize::try_from(sink.size.min(4)).unwrap_or(4);
    let format = if let Some(prefix) = prefix.get_mut(..len) {
        fs::File::open(path)?.read_exact(prefix)?;
        archive_format(prefix)
    } else {
        None
    };
    Ok((
        location,
        Download {
            size: sink.size,
            hash: hex(sink.hash.finish().as_ref()),
            format,
        },
    ))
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

fn valid_hash(value: &str) -> bool {
    value.len() == 64
        && value
            .bytes()
            .all(|b| b.is_ascii_digit() || matches!(b, b'a'..=b'f'))
}

fn hex(bytes: &[u8]) -> String {
    bytes
        .iter()
        .flat_map(|byte| [byte >> 4, byte & 15])
        .map(|nibble| char::from_digit(u32::from(nibble), 16).unwrap_or_default())
        .collect()
}

struct Stage(PathBuf);

impl Stage {
    fn for_store(home: &Path) -> io::Result<Self> {
        fs::create_dir_all(home)?;
        let store = home.canonicalize()?.join("runtimes");
        let incoming = store.join(".incoming");
        for path in [&store, &incoming] {
            match fs::create_dir(path) {
                Ok(()) => (),
                Err(error)
                    if error.kind() == io::ErrorKind::AlreadyExists
                        && fs::symlink_metadata(path)?.is_dir()
                        && path.canonicalize()? == *path => {}
                Err(error) => return Err(error),
            }
        }
        Self::new(&incoming)
    }

    fn new(home: &Path) -> io::Result<Self> {
        fs::create_dir_all(home)?;
        let mut id = [0; 16];
        SystemRandom::new()
            .fill(&mut id)
            .map_err(|_| invalid("Cannot make a runtime staging name."))?;
        let path = home.join(format!(".runtime-install-{}", hex(&id)));
        let mut builder = fs::DirBuilder::new();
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

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}

fn target() -> io::Result<Target> {
    Target::host().ok_or_else(|| invalid("Unsupported runtime platform."))
}

fn approve(package: &Package, receipt: &Receipt, insecure: bool) -> io::Result<()> {
    let d = package.descriptor();
    let grants = d.cli.as_ref().and_then(|cli| cli.grants.as_ref());
    let note = if insecure {
        " (insecure HTTP)"
    } else if receipt.source_redacted {
        " (query omitted)"
    } else {
        ""
    };
    writeln!(
        io::stderr(),
        "Source: {:?}{note}\nRelease: {:?}\nRuntime: {}/{}\nTarget: {}\nArchive SHA-256: {}\nTree SHA-256: {}\nRequested CLI grants (not approved here): {}",
        receipt.source,
        receipt.release.as_deref().unwrap_or("not tagged"),
        d.id,
        d.version,
        receipt.target,
        receipt.archive_sha256,
        receipt.tree_sha256,
        serde_json::to_string(&grants)?
    )?;
    confirm("Trust and install these runtime bytes?")
}

fn confirm(question: &str) -> io::Result<()> {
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
        Err(invalid("Runtime store unchanged."))
    }
}

fn list(ctx: &Ctx, args: &[String]) -> io::Result<()> {
    let json = matches!(args, [flag] if flag == "--json");
    if !json && !args.is_empty() {
        return Err(invalid(LIST));
    }
    let exe = std::env::current_exe()?;
    let rows = runtime_store::list(&ctx.layout.home, exe.parent(), target()?)?;
    if json {
        ui::print_raw(&format!("{}\n", serde_json::to_string(&rows)?));
    } else {
        for row in rows {
            let (archive, tree) = row.approval.as_ref().map_or(("-", "-"), |approval| {
                (
                    approval.archive_sha256.as_str(),
                    approval.tree_sha256.as_str(),
                )
            });
            let protocol = row
                .protocol
                .map_or_else(|| "-".to_owned(), |v| v.to_string());
            ctx.print(&format!(
                "{}\t{}\t{}\tprotocol {protocol}\t{}{}\t{archive}\t{tree}\n",
                row.id,
                row.version,
                row.target,
                row.origin,
                if row.selected { " (selected)" } else { "" }
            ));
        }
    }
    Ok(())
}

fn remove(ctx: &Ctx, args: &[String]) -> io::Result<()> {
    let [id, version] = args else {
        return Err(invalid(REMOVE));
    };
    if !valid_id(id) || !runtime_store::valid_version(version) {
        return Err(invalid("Invalid runtime ID or version."));
    }
    confirm(&format!("Remove runtime {id}/{version}?"))?;
    let exe = std::env::current_exe()?;
    runtime_store::remove(&ctx.layout.home, exe.parent(), id, version)?;
    ctx.say(&format!("Removed {id}/{version}."));
    Ok(())
}
