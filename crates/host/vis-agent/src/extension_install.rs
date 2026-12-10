//! Resolve and approve a native extension release; never run it at install time.
mod review;
#[cfg(test)]
mod tests;

use crate::{
    archive,
    package_fetch::{self, Asset, Format, MANIFEST_BYTES, MAX_ARCHIVE, Source, Stage},
    ui::Ctx,
};
use serde::Deserialize;
use std::{
    fs,
    io::{self, IsTerminal},
    path::Path,
};
use vis_gateway::{
    native_extension::{self, ArchiveReview, ProtocolRange, Review},
    vis_cli::{self, Command, LocalCommand},
};
use vis_guest::native::Target;

const ASSET: &str = "vis-extension-release.json";

pub(crate) fn command(ctx: &Ctx, args: &[String]) -> Option<io::Result<()>> {
    let (globals, Command::Local(LocalCommand::Domain(&["extension", "install"]), args)) =
        vis_cli::parse(args.iter().cloned())
    else {
        return None;
    };
    let link = args.value("source")?;
    let plain = link.split(['?', '#']).next().unwrap_or(link);
    if !(args.flag("native")
        || plain.ends_with(ASSET)
        || link.starts_with("gitlab:")
        || link.starts_with("github:")
        || link.starts_with("s3://"))
    {
        return None;
    }
    let run = || -> io::Result<()> {
        if ["save", "subdirectory", "revision", "version"]
            .iter()
            .any(|key| args.flag(key) || args.value(key).is_some())
        {
            return Err(invalid(
                "Native install takes a release link or a pinned archive, without --save, --subdirectory, --revision or --version.",
            ));
        }
        if args.flag("project") && args.flag("global") {
            return Err(invalid("Choose --project or --global, not both."));
        }
        let options = Options {
            hash: args.value("sha256"),
            allow_http: args.flag("allow-http"),
        };
        let trust = args.flag("trust");
        if options
            .hash
            .is_some_and(|hash| !package_fetch::valid_hash(hash))
        {
            return Err(invalid("Use a lowercase SHA-256 digest."));
        }
        if (trust && options.hash.is_none())
            || (!trust && !(io::stdin().is_terminal() && io::stderr().is_terminal()))
        {
            return Err(invalid(
                "Unattended native installs need --trust --sha256 DIGEST.",
            ));
        }
        let target =
            Target::host().ok_or_else(|| invalid("Unsupported native extension platform."))?;
        let stage = Stage::new(&ctx.layout.home)?;
        let (package, insecure) = prepare(link, options, &stage.0, target)?;
        if !trust {
            review::confirm(&package, insecure)?;
        }
        ctx.say(&native_extension::publish(
            &globals,
            args.flag("project"),
            &package,
        )?);
        Ok(())
    };
    Some(run())
}

#[derive(Clone, Copy)]
struct Options<'a> {
    hash: Option<&'a str>,
    allow_http: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Manifest {
    id: String,
    version: String,
    protocol: ProtocolRange,
    packages: Vec<Asset>,
}

impl Manifest {
    fn select(&self, options: Options<'_>, target: Target) -> io::Result<&Asset> {
        if !native_extension::release_identity(&self.id, &self.version) {
            return Err(invalid("Invalid native extension ID or version."));
        }
        if !self.protocol.supported() {
            return Err(invalid(
                "The native extension worker protocol is outside the release range.",
            ));
        }
        package_fetch::select_asset(&self.packages, target, options.hash)
    }
}

fn prepare(
    link: &str,
    options: Options<'_>,
    stage: &Path,
    target: Target,
) -> io::Result<(Review, bool)> {
    let source = Source::resolve(link, options.allow_http, ASSET)?;
    let path = stage.join("source");
    let cap = if source.release.is_some() {
        MANIFEST_BYTES
    } else {
        MAX_ARCHIVE
    };
    let (location, initial) =
        package_fetch::fetch(source.location, &path, options.allow_http, cap, true)?;
    let mut insecure = location.insecure();
    let (archive, receipt, manifest) = if initial.format.is_some() {
        if source.release.is_some() {
            return Err(invalid(
                "The forge release asset must be vis-extension-release.json.",
            ));
        }
        package_fetch::check_download(
            &initial,
            options
                .hash
                .ok_or_else(|| invalid("A bare native archive needs --sha256 DIGEST."))?,
            None,
        )?;
        (path, initial, None)
    } else {
        if initial.size > MANIFEST_BYTES {
            return Err(invalid("The native release manifest is too large."));
        }
        let manifest: Manifest = serde_json::from_reader(fs::File::open(path)?)
            .map_err(|_| invalid("Invalid native release manifest; signature is not supported."))?;
        let selected = manifest.select(options, target)?;
        let url = location.relative(&selected.url, options.allow_http)?;
        insecure |= url.insecure();
        let path = stage.join("archive");
        let (final_url, archive) =
            package_fetch::fetch(url, &path, options.allow_http, selected.size, false)?;
        insecure |= final_url.insecure();
        package_fetch::check_download(
            &archive,
            &selected.sha256,
            Some((selected.size, selected.format)),
        )?;
        (path, archive, Some(manifest))
    };
    let root = stage.join("package");
    archive::extract_package(&archive, &root, receipt.format == Some(Format::Zip))?;
    let review = native_extension::inspect(
        &root,
        ArchiveReview {
            source: source.label,
            release: source.release,
            target: target.tag().into(),
            size: receipt.size,
            archive_sha256: receipt.hash,
        },
        manifest
            .as_ref()
            .map(|m| (m.id.as_str(), m.version.as_str(), m.protocol)),
    )?;
    Ok((review, insecure))
}

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}
