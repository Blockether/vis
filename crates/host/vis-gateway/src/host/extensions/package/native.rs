//! Publish and read native packages without involving a language runtime.
use super::*;
use serde::{Deserialize, Serialize};
use vis_core::ports::Random;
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
    if !path.is_file() || !runnable(&path)? {
        return Err(bad("The native worker entry must be executable."));
    }
    Ok(path)
}

#[cfg(unix)]
fn runnable(path: &Path) -> io::Result<bool> {
    use std::os::unix::fs::PermissionsExt;
    Ok(path.metadata()?.permissions().mode() & 0o111 != 0)
}

#[cfg(windows)]
fn runnable(path: &Path) -> io::Result<bool> {
    Ok(path
        .extension()
        .and_then(|ext| ext.to_str())
        .is_some_and(|ext| ext.eq_ignore_ascii_case("exe")))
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
        env: declaration.get("env").cloned().unwrap_or_default(),
    })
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
    let user = globals
        .user_home
        .as_ref()
        .map(PathBuf::from)
        .or_else(|| env::var_os("HOME").map(PathBuf::from))
        .ok_or_else(|| bad("Set HOME or --user-home."))?
        .canonical()?;
    let home = env::var_os("VIS_HOME")
        .filter(|p| !p.is_empty())
        .map_or_else(|| user.join(".vis"), |p| expand(p.as_ref(), &user));
    let home = create_dir(&home)?;
    let root = env::current_dir()?.canonical()?;
    let scope = if project { "project" } else { "global" };
    let directory = session::directories(&home, &user, Some(&root))
        .find(|(layer, _)| *layer == scope)
        .map(|(_, directory)| directory)
        .ok_or_else(|| bad("There is no project extension store here."))?;
    publish_in(&home, &directory, reviewed)
}

pub(super) fn publish_in(home: &Path, directory: &Path, reviewed: &Review) -> io::Result<String> {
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

pub(super) fn manage(
    home: &Path,
    user: &Path,
    cwd: &Path,
    op: &str,
    args: &Arguments,
) -> io::Result<String> {
    use std::fmt::Write as _;
    let target = Target::host().ok_or_else(|| bad("Unsupported native extension platform."))?;
    let scopes = session::directories(home, user, Some(cwd));
    if op == "list" {
        let mut out = String::new();
        for (layer, directory) in scopes {
            let base = base(&directory, target);
            for (name, version) in installed(&base)? {
                let status = if disabled(&base.join(&name)) {
                    "  disabled"
                } else {
                    ""
                };
                writeln!(out, "{layer}  {name}  {version}  {}{status}", target.tag())
                    .map_err(io::Error::other)?;
            }
        }
        if out.is_empty() {
            out.push_str("No native packages installed.\n");
        }
        return Ok(out);
    }
    let name = args
        .value("name")
        .filter(|name| name_ok(name))
        .ok_or_else(|| bad("Use the installed extension name."))?;
    let scope = if args.flag("project") {
        "project"
    } else {
        "global"
    };
    let missing = || bad("No active installation matches this native extension.");
    let (_, directory) = scopes
        .into_iter()
        .find(|(layer, _)| *layer == scope)
        .ok_or_else(missing)?;
    let base = base(&directory, target);
    real_dir(&base).map_err(|_| missing())?;
    real_dir(&directory.join(".native"))?;
    let _lock = claim(&base)?;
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
        if document(path, 256 * 1024)? != *receipt || tree_digest(snapshot)? != reviewed.tree_sha256
        {
            return Err(bad(
                "This native version already exists with different bytes or review facts.",
            ));
        }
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
        || receipt.get("env") != Some(declaration.get("env").unwrap_or(&Value::Null))
    {
        return Err(bad("The native package grants do not match its approval."));
    }
    Ok((declaration, implementation.entry, receipt))
}
