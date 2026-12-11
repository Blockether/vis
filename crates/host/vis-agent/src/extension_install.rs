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
const DECLARATION: &str = "vis-extension.json";

enum Candidate {
    Directory(std::path::PathBuf),
    Release,
    Archive,
}

fn declares_native(path: &Path) -> bool {
    use std::io::Read;
    if !path
        .metadata()
        .is_ok_and(|meta| meta.is_file() && meta.len() <= MANIFEST_BYTES)
    {
        return false;
    }
    fs::File::open(path)
        .ok()
        .and_then(|file| {
            serde_json::from_reader::<_, serde_json::Value>(file.take(MANIFEST_BYTES)).ok()
        })
        .is_some_and(|doc| doc.pointer("/implementations/native").is_some())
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
    let (globals, Command::Local(LocalCommand::Domain(&["extension", "install"]), args)) =
        vis_cli::parse(args.iter().cloned())
    else {
        return None;
    };
    let link = args.value("source")?;
    let home = globals
        .user_home
        .as_deref()
        .map(std::path::PathBuf::from)
        .or_else(|| ctx.env.get("HOME").map(std::path::PathBuf::from));
    let candidate = candidate(link, home.as_deref())?;
    let expanded = link
        .strip_prefix("~/")
        .and_then(|tail| home.as_ref().map(|home| home.join(tail)));
    let link = expanded.as_deref().and_then(Path::to_str).unwrap_or(link);
    let run = || -> io::Result<Option<()>> {
        let options = Options {
            hash: args.value("sha256"),
            allow_http: args.flag("allow-http"),
        };
        let target =
            Target::host().ok_or_else(|| invalid("Unsupported native extension platform."))?;
        let stage = Stage::new(&ctx.layout.home)?;
        let Some((package, insecure)) = (match candidate {
            Candidate::Directory(root) => {
                let package =
                    native_extension::inspect_directory(&root, &stage.0.join("package"), target)?;
                if options.hash.is_some_and(|hash| hash != package.tree_sha256) {
                    return Err(invalid("The native package tree SHA-256 does not match."));
                }
                Some((package, false))
            }
            Candidate::Release => prepare_candidate(link, options, &stage.0, target, true)?,
            Candidate::Archive => prepare_candidate(link, options, &stage.0, target, false)?,
        }) else {
            return Ok(None);
        };
        let trust = args.flag("trust");
        review_options(&args, options, trust)?;
        if !trust {
            review::confirm(&package, insecure)?;
        } else if !package.unjailed.is_empty() {
            review::summary(io::stderr(), &package, insecure)?;
        }
        ctx.say(&native_extension::publish(
            &globals,
            args.flag("project"),
            &package,
        )?);
        Ok(Some(()))
    };
    run().transpose()
}

fn review_options(args: &vis_cli::Arguments, options: Options<'_>, trust: bool) -> io::Result<()> {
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
    let doc = serde_json::from_reader::<_, serde_json::Value>(fs::File::open(path)?);
    if !is_release
        && !doc
            .as_ref()
            .is_ok_and(|doc| doc.get("packages").is_some() && doc.get("protocol").is_some())
    {
        if doc
            .as_ref()
            .is_ok_and(|doc| doc.pointer("/implementations/native").is_some())
        {
            return Err(invalid(
                "Use an archive or release index for a remote native declaration.",
            ));
        }
        return Ok(None);
    }
    doc.and_then(serde_json::from_value)
        .map(Some)
        .map_err(|_| invalid("Invalid native release manifest; signature is not supported."))
}

fn invalid(message: &str) -> io::Error {
    io::Error::other(message)
}
