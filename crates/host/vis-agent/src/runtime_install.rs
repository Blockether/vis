//! Manage user-approved releases in the local runtime store of the selected engine.
#[cfg(test)]
mod tests;

use crate::{
    archive,
    package_fetch::{
        Asset, Format, MANIFEST_BYTES, MAX_ARCHIVE, Protocol, Source, Stage, check_download,
        confirm, fetch, select_asset, valid_hash,
    },
    ui::{self, Ctx},
};
use serde::Deserialize;
use std::{
    fs,
    io::{self, IsTerminal, Write},
    path::Path,
};
use vis_gateway::{
    runtime_store::{self, Receipt},
    vis_cli::{self, Command, LocalCommand},
};
use vis_guest::{
    native::{Package, Target},
    runtime::{Descriptor, Role, package::valid_id},
};

const ASSET: &str = "vis-runtime-release.json";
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

impl Manifest {
    fn select(&self, target: Target, hash: Option<&str>) -> io::Result<&Asset> {
        if !valid_id(&self.id) || !runtime_store::valid_version(&self.version) {
            return Err(invalid("Invalid runtime release manifest."));
        }
        if !runtime_store::supports_protocol_range(self.protocol.min, self.protocol.max) {
            return Err(invalid(
                "This engine's runtime protocol is outside the release range.",
            ));
        }
        select_asset(&self.packages, target, hash)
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
    } = Source::resolve(word, options.allow_http, ASSET)?;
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
    archive::extract_package(&archive_path, &root, download.format == Some(Format::Zip))?;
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
    confirm(
        "Trust and install these runtime bytes?",
        "Runtime store unchanged.",
    )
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
    confirm(
        &format!("Remove runtime {id}/{version}?"),
        "Runtime store unchanged.",
    )?;
    let exe = std::env::current_exe()?;
    runtime_store::remove(&ctx.layout.home, exe.parent(), id, version)?;
    ctx.say(&format!("Removed {id}/{version}."));
    Ok(())
}
