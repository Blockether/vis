//! Publish and read native packages without involving a language runtime.
use super::center;
use super::*;
use serde::{Deserialize, Serialize};
use vis_gateway_core::ports::Random;
use vis_guest::{native::Target, runtime::PROTOCOL_VERSION};

pub(super) const KIND: &str = "native";
const DECLARATION: &str = "vis-extension.json";

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ProtocolRange {
    pub min: u8,
    pub max: u8,
}

impl ProtocolRange {
    pub fn supported(self) -> bool {
        self.min > 0 && (self.min..=self.max).contains(&PROTOCOL_VERSION)
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Implementation {
    entry: String,
    protocol: ProtocolRange,
}

#[derive(Debug, Deserialize, Serialize)]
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
    pub grants: Vec<Value>,
    pub executables: Vec<Value>,
    pub env: Value,
}

fn artifact(root: &Path) -> io::Result<(Value, Implementation)> {
    let declaration = document(&root.join(DECLARATION), 128 * 1024)?;
    approval::check_moved(&declaration)?;
    if declaration.get("runtime").is_some() || !session::loose::rules::accepts(&declaration) {
        return Err(bad(
            "Use a valid publication declaration in vis-extension.json.",
        ));
    }
    let implementation: Implementation = serde_json::from_value(
        declaration
            .pointer("/implementations/native")
            .cloned()
            .unwrap_or_default(),
    )
    .map_err(|_| bad("Declare implementations.native with an entry and protocol range."))?;
    if !implementation.protocol.supported() {
        return Err(bad(
            "The native extension worker protocol is outside the package range.",
        ));
    }
    entry(root, &implementation.entry)?;
    Ok((declaration, implementation))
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
    approved(&repository, &row).map(Some)
}

fn approved(repository: &center::Repository, row: &Value) -> io::Result<ApprovedRelease> {
    let text = |key: &str| row[key].as_str().filter(|s| !s.is_empty());
    let tag_ok = |tag: &str| {
        tag.len() <= 240
            && tag.split('/').all(|part| {
                !matches!(part, "" | "." | "..")
                    && part.bytes().all(|b| {
                        b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-' | b'+')
                    })
            })
    };
    let (Some(name), Some(version), Some(tag), Some(revision)) = (
        text("name"),
        text("version"),
        text("release_tag").filter(|tag| tag_ok(tag)),
        text("revision").filter(|revision| center::sha(revision)),
    ) else {
        return Err(bad("Extension Center returned invalid release data."));
    };
    let slug = repository.slug();
    let folder = if repository.folder.is_empty() {
        String::new()
    } else {
        format!("{}/", repository.folder)
    };
    Ok(ApprovedRelease {
        name: name.into(),
        version: version.into(),
        tag: tag.into(),
        label: format!("github:{slug}@{tag}"),
        declaration_url: format!(
            "https://raw.githubusercontent.com/{slug}/{revision}/{folder}{DECLARATION}"
        ),
        index_url: format!(
            "https://github.com/{slug}/releases/download/{}/vis-extension-release.json",
            tag.replace('/', "%2F")
        ),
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
    let (declaration, implementation) = artifact(&root)?;
    let name = declaration
        .get("name")
        .and_then(Value::as_str)
        .unwrap_or_default();
    let version = declaration
        .get("version")
        .and_then(Value::as_str)
        .unwrap_or_default();
    if !release_identity(name, version)
        || release.is_some_and(|(id, tag, protocol)| {
            (id, tag, protocol) != (name, version, implementation.protocol)
        })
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
        env: declared_env(&declaration).clone(),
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

/// The install review of one host program row, with its warnings.
pub fn describe_program(row: &Value) -> String {
    approval::describe(row)
}

/// The environment names that the worker itself may read.
fn declared_env(declaration: &Value) -> &Value {
    declaration
        .pointer("/permissions/env")
        .unwrap_or(&Value::Null)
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

fn identity(snapshot: &Path, target: Target) -> io::Result<Value> {
    Ok(json!({"path":text(snapshot)?, "target":target.tag(), "kind":KIND}))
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
    let scope = if project { "project" } else { "global" };
    let directory = session::directories(&home, &user, Some(&root))
        .find(|(layer, _)| *layer == scope)
        .map(|(_, directory)| directory)
        .ok_or_else(|| bad("There is no project extension store here."))?;
    Ok((home, directory))
}

pub(super) fn publish_in(home: &Path, directory: &Path, reviewed: &Review) -> io::Result<String> {
    if super::built_in::reserved(&reviewed.name) {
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
    let key = identity(&snapshot, target)?;
    let path = approval::receipt_path(&catalog, &key);
    let receipt = json!({"identity":key,"archive":reviewed.archive,"tree_sha256":reviewed.tree_sha256,
                         "grants":reviewed.grants,"executables":reviewed.executables,"env":reviewed.env});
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
    receipt: &Value,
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
        let mut previous_receipt = document(path, 256 * 1024)?;
        // A program on the host can change between installs; the new pins replace the old.
        if let (Some(previous), Some(pins)) =
            (previous_receipt.as_object_mut(), receipt.get("executables"))
        {
            previous.insert("executables".to_owned(), pins.clone());
        }
        // The same bytes can come from another source, such as a release link and
        // then an Extension Center ID: only the provenance changes.
        for key in ["source", "release"] {
            if let (Some(archive), Some(value)) = (
                previous_receipt
                    .get_mut("archive")
                    .and_then(Value::as_object_mut),
                receipt["archive"].get(key),
            ) {
                archive.insert(key.to_owned(), value.clone());
            }
        }
        if previous_receipt != *receipt || tree_digest(snapshot)? != reviewed.tree_sha256 {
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
) -> io::Result<(Value, String, Value)> {
    let key = identity(snapshot, target)?;
    let receipt = document(&approval::receipt_path(&catalog(home), &key), 256 * 1024)?;
    if receipt.get("identity") != Some(&key)
        || receipt.pointer("/archive/target").and_then(Value::as_str) != Some(target.tag())
        || !receipt
            .pointer("/archive/archive_sha256")
            .and_then(Value::as_str)
            .is_some_and(archive::hex)
        || receipt.get("tree_sha256").and_then(Value::as_str) != Some(tree_digest(frozen)?.as_str())
    {
        return Err(bad("The native package does not match its approval."));
    }
    let (declaration, implementation) = artifact(frozen)?;
    let grants = session::grants::rows(&declaration)?;
    if receipt
        .get("grants")
        .and_then(Value::as_array)
        .is_none_or(|rows| rows.as_slice() != grants)
        || receipt.get("env") != Some(declared_env(&declaration))
    {
        return Err(bad("The native package grants do not match its approval."));
    }
    Ok((declaration, implementation.entry, receipt))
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
        let row = json!({"name":"vis-spel","version":"0.5.2","release_tag":"vis-spel/v0.5.2","revision":revision});
        assert_eq!(
            approved(&repository, &row).unwrap(),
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
            json!({"name":"vis-spel","version":"0.5.2","revision":revision}),
            json!({"name":"vis-spel","version":"0.5.2","release_tag":"../x","revision":revision}),
            json!({"name":"vis-spel","version":"0.5.2","release_tag":"v1","revision":"main"}),
        ] {
            assert!(approved(&repository, &bad_row).is_err(), "{bad_row}");
        }
        assert!(
            approved_release("./not-a-catalog-id", None, None)
                .unwrap()
                .is_none()
        );
    }
}
