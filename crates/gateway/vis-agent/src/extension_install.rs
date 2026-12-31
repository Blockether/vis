//! Resolve and approve a native plugin release; never run it at install time.
mod review;
#[cfg(test)]
mod tests;

use crate::{
    archive,
    package_fetch::{self, Asset, Direct, Format, MANIFEST_BYTES, MAX_ARCHIVE, Source, Stage},
    paths::user_home,
    ui::Ctx,
};
use serde::{Deserialize, Deserializer, de::IgnoredAny};
use std::{
    fs,
    io::{self, IsTerminal, Read},
    path::Path,
};
use vis_contract::{extension::ProtocolRange, foreign, package::Target};
use vis_gateway_server::{
    native_extension::{self, ArchiveReview, Change, Review},
    vis_cli::{self, Command, LocalCommand, Name, Plugin},
};

const ASSET: &str = "vis-extension-release.json";
const DECLARATION: &str = "vis-extension.json";

enum Candidate {
    Directory(std::path::PathBuf),
    Release,
    Archive,
    Direct,
}

/// What tells a release index and a package declaration apart.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Kind {
    #[serde(deserialize_with = "is_there")]
    packages: bool,
    #[serde(deserialize_with = "is_there")]
    protocol: bool,
    #[serde(deserialize_with = "foreign::object")]
    implementations: Implementations,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Implementations {
    #[serde(deserialize_with = "is_there")]
    native: bool,
}

fn is_there<'de, D: Deserializer<'de>>(from: D) -> Result<bool, D::Error> {
    IgnoredAny::deserialize(from).map(|_| true)
}

impl Kind {
    fn is_release(bytes: &[u8]) -> bool {
        let kind = Self::read(bytes);
        kind.protocol && kind.packages
    }

    /// JSON of another shape is of no kind.
    fn read(json: &[u8]) -> Self {
        let json = std::str::from_utf8(json).unwrap_or_default();
        foreign::read(json).unwrap_or_default()
    }
}

fn declares_native(path: &Path) -> bool {
    if !path
        .metadata()
        .is_ok_and(|meta| meta.is_file() && meta.len() <= MANIFEST_BYTES)
    {
        return false;
    }
    let mut json = Vec::new();
    fs::File::open(path)
        .and_then(|file| file.take(MANIFEST_BYTES).read_to_end(&mut json))
        .is_ok_and(|_| Kind::read(&json).implementations.native)
}

fn candidate(link: &str, home: Option<&Path>) -> Option<Candidate> {
    if link.starts_with("github:") || link.starts_with("gitlab:") || link.starts_with("s3://") {
        return Some(Candidate::Release);
    }
    if !link.starts_with("http://")
        && !link.starts_with("file://")
        && native_extension::direct_source(link)
    {
        return Some(Candidate::Direct);
    }
    let plain = link.split(['?', '#']).next().unwrap_or(link);
    let filename = plain.rsplit(['/', '\\']).next().unwrap_or(plain);
    if filename == ASSET {
        return Some(Candidate::Release);
    }
    let local = if let Some(tail) = link.strip_prefix("~/") {
        home.map(|home| home.join(tail))
    } else {
        match package_fetch::Location::resolve(link).ok()? {
            package_fetch::Location::Local(path) => Some(path),
            package_fetch::Location::Web(_) => None,
        }
    };
    if let Some(path) = local.as_ref() {
        let root = if path.is_dir() {
            Some(path.as_path())
        } else if filename == DECLARATION {
            path.parent()
        } else {
            None
        };
        if let Some(root) = root {
            return declares_native(&root.join(DECLARATION))
                .then(|| Candidate::Directory(root.to_owned()));
        }
    }
    (filename.ends_with(".json")
        || filename.ends_with(".zip")
        || filename.ends_with(".tar.gz")
        || filename.ends_with(".tgz"))
    .then_some(Candidate::Archive)
}

pub(crate) fn command(ctx: &Ctx, args: &[String]) -> Option<io::Result<()>> {
    let (
        globals,
        Command::Local(LocalCommand::Plugin(op @ (Plugin::Install | Plugin::Update)), args),
    ) = vis_cli::parse(args.iter().cloned())
    else {
        return None;
    };
    let change = if op == Plugin::Update {
        Change::Update
    } else {
        Change::Install
    };
    // A Git commit always belongs to the runtime installer, even for a name ending in .zip.
    if args.flag(Name::Revision) {
        return None;
    }
    let link = args.value(Name::Source)?;
    let home = globals.user_home.as_ref().map(std::path::PathBuf::from);
    let home = home.or_else(|| user_home(&ctx.env));
    let expanded = link
        .strip_prefix("~/")
        .and_then(|tail| home.as_ref().map(|home| home.join(tail)));
    let link = expanded.as_deref().and_then(Path::to_str).unwrap_or(link);
    let candidate = candidate(link, home.as_deref())?;
    let run = || -> io::Result<Option<()>> {
        let options = Options {
            hash: args.value(Name::Sha256),
            allow_http: args.flag(Name::AllowHttp),
        };
        if !args.flag(Name::Trust) {
            return Err(invalid(
                "Review the plugin source and pass --trust to vis-agent plugin install or update.",
            ));
        }
        let target =
            Target::host().ok_or_else(|| invalid("Unsupported native plugin platform."))?;
        let stage = Stage::new(&ctx.layout.home)?;
        let package = stage_package(candidate, link, &args, options, &stage.0, target)?;
        let (package, insecure) = match package {
            Staged::Gateway(bytes) => {
                let output = native_extension::install_document(&globals, op, &args, &bytes)?;
                print_result(ctx, &output)?;
                return Ok(Some(()));
            }
            Staged::Native(package, insecure) => (*package, insecure),
            Staged::Runtime => return Ok(None),
        };
        if insecure || package.executables.iter().any(|row| !row.jail) {
            review::summary(io::stderr(), &package, insecure)?;
        }
        ctx.say(&native_extension::publish(
            &globals,
            args.flag(Name::Project),
            &package,
            change,
        )?);
        Ok(Some(()))
    };
    run().transpose()
}

fn print_result(ctx: &Ctx, output: &vis_cli::Output) -> io::Result<()> {
    if output.code != 0 {
        return Err(io::Error::other(
            output
                .stderr
                .trim_start_matches("vis-agent: ")
                .trim_end()
                .to_owned(),
        ));
    }
    ctx.print(&output.stdout);
    Ok(())
}

enum Staged {
    Gateway(Vec<u8>),
    Native(Box<Review>, bool),
    Runtime,
}

/// A panel and an index can have the same URL. Require native approval only
/// after identifying the index or archive, before fetching a selected asset.
fn stage_package(
    candidate: Candidate,
    link: &str,
    args: &vis_cli::Arguments,
    options: Options<'_>,
    stage: &Path,
    target: Target,
) -> io::Result<Staged> {
    if matches!(candidate, Candidate::Direct) {
        let initial = package_fetch::direct(link, args, &stage.join("source"))?;
        let initial = match initial {
            Direct::Document(bytes) => {
                if !Kind::is_release(&bytes) {
                    return Ok(Staged::Gateway(bytes));
                }
                Direct::Document(bytes)
            }
            archive @ Direct::Archive(_) => archive,
        };
        review_options(args, options)?;
        let source = Source::resolve(link, options.allow_http, ASSET)?;
        let (review, insecure) = inspect_candidate(source, initial, options, stage, target, true)?
            .ok_or_else(|| invalid("The archive does not declare a native plugin."))?;
        return Ok(Staged::Native(Box::new(review), insecure));
    }
    review_options(args, options)?;
    if let Candidate::Directory(root) = candidate {
        let package = native_extension::inspect_directory(&root, &stage.join("package"), target)?;
        if options.hash.is_some_and(|hash| hash != package.tree_sha256) {
            return Err(invalid("The native package tree SHA-256 does not match."));
        }
        return Ok(Staged::Native(Box::new(package), false));
    }
    let is_release = matches!(candidate, Candidate::Release);
    prepare_candidate(link, options, stage, target, is_release).map(|review| match review {
        Some((package, insecure)) => Staged::Native(Box::new(package), insecure),
        None => Staged::Runtime,
    })
}

fn review_options(args: &vis_cli::Arguments, options: Options<'_>) -> io::Result<()> {
    if !args.flag(Name::Trust) {
        return Err(invalid(
            "Review the plugin source and pass --trust to install or update it.",
        ));
    }
    if args.flag(Name::Save) || args.value(Name::Subdirectory).is_some() {
        return Err(invalid(
            "Use a native plugin directory, release link or pinned archive without --save or --subdirectory.",
        ));
    }
    if args.flag(Name::Project) && args.flag(Name::Global) {
        return Err(invalid("Choose --project or --global, not both."));
    }
    if options
        .hash
        .is_some_and(|hash| !package_fetch::valid_hash(hash))
    {
        return Err(invalid("Use a lowercase SHA-256 digest."));
    }
    if options.hash.is_none() && !(io::stdin().is_terminal() && io::stderr().is_terminal()) {
        return Err(invalid("Unattended native installs need --sha256 DIGEST."));
    }
    Ok(())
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
            return Err(invalid("Invalid native plugin ID or version."));
        }
        if !native_extension::is_supported(&self.protocol) {
            return Err(invalid(
                "The native plugin worker protocol is outside the release range.",
            ));
        }
        package_fetch::select_asset(&self.packages, target, options.hash)
    }
}

#[cfg(test)]
fn prepare(
    link: &str,
    options: Options<'_>,
    stage: &Path,
    target: Target,
) -> io::Result<(Review, bool)> {
    prepare_candidate(link, options, stage, target, true)?
        .ok_or_else(|| invalid("Not a native package."))
}

fn prepare_candidate(
    link: &str,
    options: Options<'_>,
    stage: &Path,
    target: Target,
    is_release: bool,
) -> io::Result<Option<(Review, bool)>> {
    let mut source = Source::resolve(link, options.allow_http, ASSET)?;
    let path = stage.join("source");
    let cap = if source.release.is_some() {
        MANIFEST_BYTES
    } else {
        MAX_ARCHIVE
    };
    let (location, initial) =
        package_fetch::fetch(source.location, &path, options.allow_http, cap, true)?;
    source.location = location;
    let initial = if initial.format.is_some() {
        Direct::Archive(initial)
    } else {
        Direct::Document(fs::read(path)?)
    };
    inspect_candidate(source, initial, options, stage, target, is_release)
}

fn inspect_candidate(
    source: Source,
    initial: Direct,
    options: Options<'_>,
    stage: &Path,
    target: Target,
    is_release: bool,
) -> io::Result<Option<(Review, bool)>> {
    let path = stage.join("source");
    let location = source.location;
    let mut insecure = location.insecure();
    let (archive, receipt, manifest) = match initial {
        Direct::Archive(initial) => {
            if !inspect_bare_archive(
                &path,
                stage,
                &initial,
                options.hash,
                source.release.is_some(),
            )? {
                return Ok(None);
            }
            (path, initial, None)
        }
        Direct::Document(bytes) => {
            if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > MANIFEST_BYTES {
                return Err(invalid("The native release manifest is too large."));
            }
            let Some(manifest) = read_index(&bytes, is_release)? else {
                return Ok(None);
            };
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
        }
    };
    let root = stage.join("package");
    if !root.exists() {
        archive::extract_package(&archive, &root, receipt.format == Some(Format::Zip))?;
    }
    let review = native_extension::inspect(
        &root,
        ArchiveReview {
            source: source.label,
            release: source.release,
            target: target.wire().into(),
            size: receipt.size,
            archive_sha256: receipt.hash,
        },
        manifest
            .as_ref()
            .map(|m| (m.id.as_str(), m.version.as_str(), &m.protocol)),
    )?;
    Ok(Some((review, insecure)))
}

fn inspect_bare_archive(
    path: &Path,
    stage: &Path,
    initial: &package_fetch::Download,
    hash: Option<&str>,
    is_forge: bool,
) -> io::Result<bool> {
    if is_forge {
        return Err(invalid(
            "The forge release asset must be vis-extension-release.json.",
        ));
    }
    let root = stage.join("package");
    archive::extract_package(path, &root, initial.format == Some(Format::Zip))?;
    if !declares_native(&root.join(DECLARATION)) {
        return Ok(false);
    }
    package_fetch::check_download(
        initial,
        hash.ok_or_else(|| invalid("A bare native archive needs --sha256 DIGEST."))?,
        None,
    )?;
    Ok(true)
}

fn read_index(json: &[u8], is_release: bool) -> io::Result<Option<Manifest>> {
    if !is_release {
        let kind = Kind::read(json);
        if !kind.packages || !kind.protocol {
            if kind.implementations.native {
                return Err(invalid(
                    "Use an archive or release index for a remote native declaration.",
                ));
            }
            return Ok(None);
        }
    }
    serde_json::from_slice(json)
        .map(Some)
        .map_err(|_| invalid("Invalid native release manifest; signature is not supported."))
}

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}
