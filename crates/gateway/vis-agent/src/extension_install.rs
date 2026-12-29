//! Resolve and approve a native extension release; never run it at install time.
mod review;
#[cfg(test)]
mod tests;

use crate::{
    archive,
    package_fetch::{self, Asset, Format, MANIFEST_BYTES, MAX_ARCHIVE, Source, Stage},
    paths::Var,
    ui::Ctx,
};
use serde::{Deserialize, Deserializer, de::IgnoredAny};
use std::{
    fs,
    io::{self, IsTerminal, Read},
    path::Path,
};
use vis_contract::foreign;
use vis_gateway_server::{
    native_extension::{self, ApprovedRelease, ArchiveReview, ProtocolRange, Review},
    vis_cli::{self, Command, Extension, LocalCommand, Name},
};
use vis_tools::worker::host::Target;

const ASSET: &str = "vis-extension-release.json";
const DECLARATION: &str = "vis-extension.json";

enum Candidate {
    Directory(std::path::PathBuf),
    Release,
    Archive,
    /// An Extension Center ID whose approved release ships native builds.
    Catalog(Box<ApprovedRelease>),
}

/// The approved release of a catalog ID, when its approved commit declares a native
/// package. Any failure leaves the install to the runtime path, which reports it.
fn catalog(args: &vis_cli::Arguments, link: &str, home: &Path) -> Option<ApprovedRelease> {
    if args.value(Name::Revision).is_some() {
        return None;
    }
    let approved = native_extension::approved_release(
        link,
        args.value(Name::Subdirectory),
        args.value(Name::Version),
    )
    .ok()??;
    let stage = Stage::new(home).ok()?;
    let path = stage.0.join(DECLARATION);
    let location = package_fetch::Location::resolve(&approved.declaration_url).ok()?;
    package_fetch::fetch(location, &path, false, MANIFEST_BYTES, false).ok()?;
    declares_native(&path).then_some(approved)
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
        Command::Local(
            LocalCommand::Extension(op @ (Extension::Install | Extension::Update)),
            args,
        ),
    ) = vis_cli::parse(args.iter().cloned())
    else {
        return None;
    };
    let update = op == Extension::Update;
    let link = args.value(Name::Source)?;
    let home = globals.user_home.as_ref().map(std::path::PathBuf::from);
    let home = home.or_else(|| ctx.env.get(Var::Home).map(std::path::PathBuf::from));
    let candidate = match candidate(link, home.as_deref()) {
        Some(_) if update => return None,
        Some(candidate) => candidate,
        None => Candidate::Catalog(Box::new(catalog(&args, link, &ctx.layout.home)?)),
    };
    if let Candidate::Catalog(approved) = &candidate
        && update
    {
        // A runtime package of the same source keeps the runtime update path.
        let installed =
            native_extension::installed_release(&globals, args.flag(Name::Project), &approved.name)
                .ok()??;
        if let Err(error) = update_guard(&args, &installed) {
            return Some(Err(error));
        }
    }
    let expanded = link
        .strip_prefix("~/")
        .and_then(|tail| home.as_ref().map(|home| home.join(tail)));
    let link = expanded.as_deref().and_then(Path::to_str).unwrap_or(link);
    let is_catalog = matches!(candidate, Candidate::Catalog(_));
    let run = || -> io::Result<Option<()>> {
        let options = Options {
            hash: args.value(Name::Sha256),
            allow_http: args.flag(Name::AllowHttp),
        };
        let target =
            Target::host().ok_or_else(|| invalid("Unsupported native extension platform."))?;
        let stage = Stage::new(&ctx.layout.home)?;
        let Some((package, insecure)) = stage_package(candidate, link, options, &stage.0, target)?
        else {
            return Ok(None);
        };
        review_options(&args, options, is_catalog)?;
        if !args.flag(Name::Trust) || package.executables.iter().any(|row| !row.jail) {
            review::summary(io::stderr(), &package, insecure)?;
        }
        ctx.say(&native_extension::publish(
            &globals,
            args.flag(Name::Project),
            &package,
        )?);
        Ok(Some(()))
    };
    run().transpose()
}

/// Stage the package of a candidate. A directory is read in place and checked against `--sha256`.
fn stage_package(
    candidate: Candidate,
    link: &str,
    options: Options<'_>,
    stage: &Path,
    target: Target,
) -> io::Result<Option<(Review, bool)>> {
    match candidate {
        Candidate::Directory(root) => {
            let package =
                native_extension::inspect_directory(&root, &stage.join("package"), target)?;
            if options.hash.is_some_and(|hash| hash != package.tree_sha256) {
                return Err(invalid("The native package tree SHA-256 does not match."));
            }
            Ok(Some((package, false)))
        }
        Candidate::Release => prepare_candidate(link, options, stage, target, true),
        Candidate::Archive => prepare_candidate(link, options, stage, target, false),
        Candidate::Catalog(approved) => prepare_approved(&approved, options, stage, target),
    }
}

/// Fetch the release that Extension Center approved and check that it is that release.
/// An update re-reviews the approved release, so it also approves a changed host program.
fn update_guard(args: &vis_cli::Arguments, installed: &str) -> io::Result<()> {
    if !args.flag(Name::Trust) {
        return Err(invalid(&format!(
            "Review the source and pass --trust to change the installation ({installed})."
        )));
    }
    Ok(())
}

fn prepare_approved(
    approved: &ApprovedRelease,
    options: Options<'_>,
    stage: &Path,
    target: Target,
) -> io::Result<Option<(Review, bool)>> {
    let source = Source {
        location: package_fetch::Location::resolve(&approved.index_url)?,
        label: approved.label.clone(),
        redacted: false,
        release: Some(approved.tag.clone()),
    };
    let prepared = prepare_source(source, options, stage, target, true)?;
    if prepared.as_ref().is_some_and(|(review, _)| {
        (review.name.as_str(), review.version.as_str())
            != (approved.name.as_str(), approved.version.as_str())
    }) {
        return Err(invalid(
            "The native release does not match the release Extension Center approved.",
        ));
    }
    Ok(prepared)
}

fn review_options(
    args: &vis_cli::Arguments,
    options: Options<'_>,
    catalog: bool,
) -> io::Result<()> {
    // A catalog ID selects its approved release with --subdirectory and --version.
    let refused: &[Name] = if catalog {
        &[Name::Save, Name::Revision]
    } else {
        &[
            Name::Save,
            Name::Subdirectory,
            Name::Revision,
            Name::Version,
        ]
    };
    if refused.iter().any(|name| args.flag(*name)) {
        return Err(invalid(
            "Native install takes a release link, a pinned archive or an Extension Center ID, without --save or --revision; --subdirectory and --version only select an Extension Center release.",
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
    let source = Source::resolve(link, options.allow_http, ASSET)?;
    prepare_source(source, options, stage, target, is_release)
}

fn prepare_source(
    source: Source,
    options: Options<'_>,
    stage: &Path,
    target: Target,
    is_release: bool,
) -> io::Result<Option<(Review, bool)>> {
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
    } else {
        if initial.size > MANIFEST_BYTES {
            return Err(invalid("The native release manifest is too large."));
        }
        let Some(manifest) = read_index(&path, is_release)? else {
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
            target: target.tag().into(),
            size: receipt.size,
            archive_sha256: receipt.hash,
        },
        manifest
            .as_ref()
            .map(|m| (m.id.as_str(), m.version.as_str(), m.protocol)),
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

fn read_index(path: &Path, is_release: bool) -> io::Result<Option<Manifest>> {
    let json = fs::read(path)?;
    if !is_release {
        let kind = Kind::read(&json);
        if !kind.packages || !kind.protocol {
            if kind.implementations.native {
                return Err(invalid(
                    "Use an archive or release index for a remote native declaration.",
                ));
            }
            return Ok(None);
        }
    }
    serde_json::from_slice(&json)
        .map(Some)
        .map_err(|_| invalid("Invalid native release manifest; signature is not supported."))
}

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}
