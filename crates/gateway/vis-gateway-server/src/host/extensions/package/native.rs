//! Publish and read native packages without involving a language runtime.
use super::center;
use super::*;
pub use manifest::ProtocolRange;
use session::grants::Grant;
use vis_contract::worker::PROTOCOL_VERSION;
use vis_gateway_core::ports::Random;
use vis_tools::worker::host::Target;

pub(super) const KIND: &str = "native";
const DECLARATION: &str = "vis-extension.json";

impl ProtocolRange {
    pub fn supported(self) -> bool {
        self.min > 0 && (self.min..=self.max).contains(&PROTOCOL_VERSION)
    }
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ArchiveReview {
    pub source: String,
    pub release: Option<String>,
    pub target: String,
    pub size: u64,
    pub archive_sha256: String,
}

/// The exact tree and grant rows displayed before install.
#[derive(Debug)]
pub struct Review {
    root: PathBuf,
    pub name: String,
    pub version: String,
    pub tree_sha256: String,
    pub archive: ArchiveReview,
    pub grants: Vec<Grant>,
    pub executables: Vec<Program>,
    /// The environment names that the worker itself may read.
    pub env: Option<Vec<String>>,
}

/// The exact release and permissions that a person approved.
#[derive(Clone, Deserialize, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct NativeApproval {
    identity: Identity,
    archive: ArchiveReview,
    tree_sha256: String,
    pub grants: Vec<Grant>,
    pub executables: Vec<Program>,
    /// Always present: null is a declaration without names.
    #[serde(deserialize_with = "Deserialize::deserialize")]
    env: Option<Vec<String>>,
}

/// The package files and the platform that an approval is for.
#[derive(Clone, Deserialize, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
struct Identity {
    path: String,
    target: String,
    kind: String,
}

fn artifact(root: &Path) -> io::Result<(Declaration, String, ProtocolRange)> {
    let json: Value = document(&root.join(DECLARATION), 128 * 1024)?;
    let is_whole = session::services::contracts::broken_part(&json).is_none();
    let declaration = Declaration::read(json)?;
    if !is_whole || declaration.runtime.is_some() {
        return Err(bad(
            "Use a valid publication declaration in vis-extension.json.",
        ));
    }
    let native = |row: &Implementation| match row {
        Implementation::Native { entry, protocol } => Some((entry.clone(), *protocol)),
        Implementation::Entry(_) => None,
    };
    let Some((worker, protocol)) = declaration.implementations.values().find_map(native) else {
        return Err(bad(
            "Declare implementations.native with an entry and protocol range.",
        ));
    };
    if !protocol.supported() {
        return Err(bad(
            "The native extension worker protocol is outside the package range.",
        ));
    }
    entry(root, &worker)?;
    Ok((declaration, worker, protocol))
}

pub(super) fn entry(root: &Path, name: &str) -> io::Result<PathBuf> {
    if name.contains('#') || name.split('/').any(|part| matches!(part, "" | "." | "..")) {
        return Err(bad(
            "The native worker entry must be a relative executable path.",
        ));
    }
    let path = confined(root, name, SOURCE_PRIVATE)?;
    let metadata = path.metadata()?;
    #[cfg(unix)]
    let executable = {
        use std::os::unix::fs::PermissionsExt;
        metadata.permissions().mode() & 0o111 != 0
    };
    #[cfg(windows)]
    let executable = path
        .extension()
        .is_some_and(|ext| ext.eq_ignore_ascii_case("exe"));
    if !metadata.is_file() || !executable {
        return Err(bad("The native worker entry must be executable."));
    }
    Ok(path)
}

/// A release that Extension Center approved for a catalog ID.
#[derive(Debug, PartialEq, Eq)]
pub struct ApprovedRelease {
    pub name: String,
    pub version: String,
    /// Release tag, the receipt's release.
    pub tag: String,
    /// Receipt label, `github:owner/repository@tag`.
    pub label: String,
    /// `vis-extension.json` at the approved commit.
    pub declaration_url: String,
    /// `vis-extension-release.json` of the approved release.
    pub index_url: String,
}

/// Resolve a catalog ID (`owner/repository[/folder]` or a listing URL) to its approved
/// release. `None` when the source is not a catalog ID.
pub fn approved_release(
    source: &str,
    subdirectory: Option<&str>,
    version: Option<&str>,
) -> io::Result<Option<ApprovedRelease>> {
    let Some(repository) = center::Repository::from_source(source, subdirectory)? else {
        return Ok(None);
    };
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()?;
    let http = vis_llm::native::NativeHttp::from_env()?;
    let row = rt.block_on(repository.review(&http, version))?;
    approved(&repository, row).map(Some)
}

fn approved(repository: &center::Repository, row: center::Release) -> io::Result<ApprovedRelease> {
    let tag_ok = |tag: &str| {
        tag.len() <= 240
            && tag.split('/').all(|part| {
                !matches!(part, "" | "." | "..")
                    && part.bytes().all(|b| {
                        b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-' | b'+')
                    })
            })
    };
    let revision = row.revision;
    let tag = row
        .release_tag
        .filter(|tag| tag_ok(tag) && center::sha(&revision))
        .ok_or_else(|| bad("Extension Center returned invalid release data."))?;
    let slug = repository.slug();
    let folder = if repository.folder.is_empty() {
        String::new()
    } else {
        format!("{}/", repository.folder)
    };
    Ok(ApprovedRelease {
        name: row.name,
        version: row.version,
        label: format!("github:{slug}@{tag}"),
        declaration_url: format!(
            "https://raw.githubusercontent.com/{slug}/{revision}/{folder}{DECLARATION}"
        ),
        index_url: format!(
            "https://github.com/{slug}/releases/download/{}/vis-extension-release.json",
            tag.replace('/', "%2F")
        ),
        tag,
    })
}

pub fn release_identity(name: &str, version: &str) -> bool {
    name_ok(name) && version_ok(version)
}

pub fn inspect(
    root: &Path,
    archive: ArchiveReview,
    release: Option<(&str, &str, ProtocolRange)>,
) -> io::Result<Review> {
    let root = root.canonical()?;
    let (declaration, _, protocol) = artifact(&root)?;
    let name = &declaration.name;
    let version = declaration.version.as_deref().unwrap_or_default();
    if !release_identity(name, version)
        || release.is_some_and(|released| released != (name, version, protocol))
    {
        return Err(bad(
            "The native declaration name, version and protocol must match the release.",
        ));
    }
    let tree_sha256 = tree_digest(&root)?;
    let grants = session::grants::rows(&declaration)?.to_vec();
    let executables = approval::review_executables(&declaration)?;
    Ok(Review {
        root,
        name: name.into(),
        version: version.into(),
        tree_sha256,
        archive,
        grants,
        executables,
        env: declaration.permissions.env.clone(),
    })
}

/// Freeze a local native package before displaying its review.
pub fn inspect_directory(source: &Path, root: &Path, target: Target) -> io::Result<Review> {
    let source = source.canonical()?;
    if std::path::absolute(root)?.starts_with(&source) {
        return Err(bad(
            "The local native package must not contain the install staging directory.",
        ));
    }
    copy_path(&source, root, &mut CopyBudget::new(approval::SNAPSHOT))?;
    inspect(
        root,
        ArchiveReview {
            source: text(&source)?.into(),
            release: None,
            target: target.tag().into(),
            size: 0,
            archive_sha256: tree_digest(root)?,
        },
        None,
    )
}

pub(super) fn base(directory: &Path, target: Target) -> PathBuf {
    directory.join(".native").join(target.tag())
}

pub(super) fn installed(base: &Path) -> io::Result<Vec<(String, String)>> {
    if !base.exists() {
        return Ok(Vec::new());
    }
    real_dir(base)?;
    real_dir(
        base.parent()
            .ok_or_else(|| bad("Invalid native package store."))?,
    )?;
    let mut rows = Vec::new();
    for child in base.read_dir()? {
        let child = child?;
        let Ok(name) = child.file_name().into_string() else {
            continue;
        };
        if name_ok(&name)
            && real_dir(&child.path()).is_ok()
            && let Ok(Some(release)) = pointer(&child.path(), "current")
        {
            rows.push((name, release));
        }
    }
    rows.sort_unstable();
    Ok(rows)
}

fn identity(snapshot: &Path, target: Target) -> io::Result<Identity> {
    Ok(Identity {
        path: text(snapshot)?.to_owned(),
        target: target.tag().to_owned(),
        kind: KIND.to_owned(),
    })
}

fn catalog(home: &Path) -> PathBuf {
    home.join("extension-approvals").join(KIND)
}

/// Install after review. The pointer is changed last; a crash before that cannot
/// admit an unapproved release. Each version is immutable until removed.
pub fn publish(globals: &Globals, project: bool, reviewed: &Review) -> io::Result<String> {
    let (home, directory) = scope(globals, project)?;
    publish_in(&home, &directory, reviewed)
}

/// The installed release of the native package `name` in the scope `project` selects.
pub fn installed_release(
    globals: &Globals,
    project: bool,
    name: &str,
) -> io::Result<Option<String>> {
    let (_, directory) = scope(globals, project)?;
    let target = Target::host().ok_or_else(|| bad("Unsupported native extension platform."))?;
    Ok(installed(&base(&directory, target))?
        .into_iter()
        .find_map(|(installed, release)| (installed == name).then_some(release)))
}

/// The Vis home and the extension store of the global or project scope.
fn scope(globals: &Globals, project: bool) -> io::Result<(PathBuf, PathBuf)> {
    let user = globals
        .user_home
        .as_ref()
        .map(PathBuf::from)
        .or_else(|| env::var_os("HOME").map(PathBuf::from))
        .ok_or_else(|| bad("Set HOME or --user-home."))?
        .canonical()?;
    let home = env::var_os("VIS_HOME")
        .filter(|p| !p.is_empty())
        .map_or_else(
            || user.join(".vis"),
            |p| resolved(&expand(p.as_ref(), &user)),
        );
    let home = create_dir(&home)?;
    let root = env::current_dir()?.canonical()?;
    let scope = session::PackageLayer::of(project);
    let directory = session::layers(&home, &user, Some(&root))
        .find(|(layer, _)| *layer == scope)
        .map(|(_, directory)| directory)
        .ok_or_else(|| bad("There is no project extension store here."))?;
    Ok((home, directory))
}

pub(super) fn publish_in(home: &Path, directory: &Path, reviewed: &Review) -> io::Result<String> {
    if built_in::reserved(&reviewed.name) {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            format!("{} is built into Vis. Nothing to install.", reviewed.name),
        ));
    }
    prepare_directory(directory)?;
    let target = Target::host()
        .filter(|target| target.tag() == reviewed.archive.target)
        .ok_or_else(|| bad("The native archive is not for this platform."))?;
    create_dir(&directory.join(".native"))?;
    let base = create_dir(&base(directory, target))?;
    let _lock = claim(&base)?;
    let container = create_dir(&base.join(&reviewed.name))?;
    let snapshot = container.join(&reviewed.version);
    create_dir(&home.join("extension-approvals"))?;
    let catalog = create_dir(&catalog(home))?;
    let identity = identity(&snapshot, target)?;
    let path = approval::receipt_path(&catalog, &identity);
    let receipt = NativeApproval {
        identity,
        archive: reviewed.archive.clone(),
        tree_sha256: reviewed.tree_sha256.clone(),
        grants: reviewed.grants.clone(),
        executables: reviewed.executables.clone(),
        env: reviewed.env.clone(),
    };
    commit(&container, &snapshot, &path, &receipt, reviewed)?;
    Ok(format!(
        "Installed {}@{} (native, {}). Reload extensions to use it.",
        reviewed.name,
        reviewed.version,
        target.tag()
    ))
}

pub(super) fn remove(base: &Path, name: &str) -> io::Result<String> {
    let missing = || bad("No active installation matches this native extension.");
    real_dir(base).map_err(|_| missing())?;
    let _lock = claim(base)?;
    let container = base.join(name);
    real_dir(&container).map_err(|_| missing())?;
    let version = pointer(&container, "current")?.ok_or_else(missing)?;
    fs::remove_file(container.join("current"))?;
    Ok(format!(
        "Removed {name}@{version} (native). The reviewed bytes remain available to reinstall.\n"
    ))
}

fn commit(
    container: &Path,
    snapshot: &Path,
    path: &Path,
    receipt: &NativeApproval,
    reviewed: &Review,
) -> io::Result<()> {
    let id = crate::server::NativeRandom
        .uuid()
        .ok_or_else(|| bad("Cannot name a native package transaction."))?;
    let txn = container.join(format!(".incoming-{id}"));
    fs::DirBuilder::new().mode(0o700).create(&txn)?;
    let txn = Scratch(txn);
    let previous = pointer(container, "current")?;
    let exists = match fs::symlink_metadata(snapshot) {
        Ok(_) => true,
        Err(error) if error.kind() == ErrorKind::NotFound => false,
        Err(error) => return Err(error),
    };
    if exists {
        let is_same = match document::<NativeApproval>(path, approval::ROW_LIMIT) {
            Ok(mut previous) => {
                // A program on the host can change between installs; the new pins replace the old.
                previous.executables.clone_from(&receipt.executables);
                // The same bytes can come from another source, such as a release link and
                // then an Extension Center ID: only the provenance changes.
                previous.archive.source.clone_from(&receipt.archive.source);
                previous
                    .archive
                    .release
                    .clone_from(&receipt.archive.release);
                previous == *receipt
            }
            // The person reviews these bytes now, so the new row replaces an unreadable one.
            Err(error) if error.kind() == ErrorKind::InvalidData => true,
            Err(error) => return Err(error),
        };
        if !is_same || tree_digest(snapshot)? != reviewed.tree_sha256 {
            return Err(bad(
                "This native version already exists with different bytes or review facts.",
            ));
        }
        write(path, receipt)?;
    } else {
        let copy = txn.0.join("snapshot");
        copy_path(
            &reviewed.root,
            &copy,
            &mut CopyBudget::new(approval::SNAPSHOT),
        )?;
        if tree_digest(&copy)? != reviewed.tree_sha256 {
            return Err(bad("The native package changed after review."));
        }
        // Write the approval first; without the immutable snapshot it is inert.
        write(path, receipt)?;
        fs::rename(copy, snapshot)?;
    }
    if previous.as_deref() != Some(&reviewed.version) {
        point(container, &txn.0, "current", Some(&reviewed.version))?;
    }
    Ok(())
}

pub(super) fn read(
    home: &Path,
    snapshot: &Path,
    frozen: &Path,
    target: Target,
) -> io::Result<(Declaration, String, NativeApproval)> {
    let identity = identity(snapshot, target)?;
    let path = approval::receipt_path(&catalog(home), &identity);
    let receipt: NativeApproval = approval::read_row(&path)?;
    if receipt.identity != identity
        || receipt.archive.target != target.tag()
        || !archive::hex(&receipt.archive.archive_sha256)
        || receipt.tree_sha256 != tree_digest(frozen)?
    {
        return Err(bad("The native package does not match its approval."));
    }
    let (declaration, entry, _) = artifact(frozen)?;
    if receipt.grants != session::grants::rows(&declaration)?
        || receipt.env != declaration.permissions.env
    {
        return Err(bad("The native package grants do not match its approval."));
    }
    Ok((declaration, entry, receipt))
}

#[cfg(test)]
mod approval_tests {
    use super::*;

    #[test]
    fn a_catalog_release_names_its_forge_release() {
        let repository =
            center::Repository::from_source("Blockether/spel/extensions/vis-spel", None)
                .unwrap()
                .unwrap();
        let revision = "9e92b4cb92bbf9c2e24ec3c9051f77248b358f3f";
        let row = |tag: Option<&str>, revision: &str| center::Release {
            name: "vis-spel".into(),
            version: "0.5.2".into(),
            revision: revision.into(),
            repository_url: "https://github.com/blockether/spel".into(),
            subdirectory: Some("extensions/vis-spel".into()),
            prerelease: false,
            release_tag: tag.map(str::to_owned),
        };
        assert_eq!(
            approved(&repository, row(Some("vis-spel/v0.5.2"), revision)).unwrap(),
            ApprovedRelease {
                name: "vis-spel".into(),
                version: "0.5.2".into(),
                tag: "vis-spel/v0.5.2".into(),
                label: "github:blockether/spel@vis-spel/v0.5.2".into(),
                declaration_url: format!("https://raw.githubusercontent.com/blockether/spel/{revision}/extensions/vis-spel/vis-extension.json"),
                index_url: "https://github.com/blockether/spel/releases/download/vis-spel%2Fv0.5.2/vis-extension-release.json".into(),
            }
        );
        for bad_row in [
            row(None, revision),
            row(Some("../x"), revision),
            row(Some("v1"), "main"),
        ] {
            assert!(approved(&repository, bad_row).is_err());
        }
        assert!(
            approved_release("./not-a-catalog-id", None, None)
                .unwrap()
                .is_none()
        );
    }
}
