//! Move packages from the store layout of old Vis releases to the runtime store.
//!
//! An old package is `<directory>/<name>/current`, a link to a version directory with a
//! `receipt.json`, or to a link to the local source. `.sync.json` records what the old sync
//! installed. The cutover installs the same files in the runtime store, writes a marker in the
//! extension approval catalog and keeps the old files.

#[cfg(windows)]
use crate::compat::fs::MetadataExt;
#[cfg(unix)]
use std::os::unix::fs::MetadataExt;

use super::*;
use std::collections::{BTreeMap, BTreeSet};
use vis_codec::{etag::sha256_hex, wire::ordered_json_str};

type Map = serde_json::Map<String, Value>;

const CONFLICT: &str =
    "A package install already uses this name or version. Remove the conflict before migration.";
const MISMATCH: &str = "The legacy receipt does not match the configured source or pin.";

/// One old active link and the exact source identity that it names.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct Link {
    pub version: String,
    /// The real version directory, or the real local source directory.
    pub snapshot: PathBuf,
    /// The stored target of a version link to a local source.
    pub target: Option<PathBuf>,
    /// The receipt of a copied version directory.
    pub receipt: Option<Value>,
}

fn object(path: &Path, limit: u64) -> Option<Map> {
    match document(path, limit) {
        Ok(Value::Object(map)) => Some(map),
        _ => None,
    }
}

fn is_link(path: &Path) -> bool {
    path.symlink_metadata()
        .is_ok_and(|meta| meta.file_type().is_symlink())
}

fn is_real_dir(path: &Path) -> bool {
    path.symlink_metadata().is_ok_and(|meta| meta.is_dir())
}

fn marker(catalog: &Path, directory: &Path, name: &str) -> io::Result<PathBuf> {
    let directory = directory
        .canonical()
        .unwrap_or_else(|_| directory.to_owned());
    let key = ordered_json_str(&json!([text(&directory)?, name]));
    Ok(catalog.join(format!("{}.migration", sha256_hex(key.as_bytes()))))
}

/// The host record of a completed cutover, also after the package is removed.
pub(super) fn migration(catalog: &Path, directory: &Path, name: &str) -> Option<Map> {
    real_dir(catalog).ok()?;
    object(&marker(catalog, directory, name).ok()?, 4096)
}

/// True when the cutover record names this runtime. A migrated receipt needs it.
pub(super) fn recorded(catalog: &Path, directory: &Path, name: &str, id: &str) -> bool {
    migration(catalog, directory, name)
        .is_some_and(|row| row.get("runtime_id").and_then(Value::as_str) == Some(id))
}

/// Refuse a migrated approval when its cutover record is missing or names another runtime.
pub(super) fn check_receipt(
    receipt: &Value,
    catalog: &Path,
    directory: &Path,
    name: &str,
    id: &str,
) -> io::Result<()> {
    if receipt.get("legacy_migration") == Some(&Value::Bool(true))
        && !recorded(catalog, directory, name, id)
    {
        return Err(bad("The package migration record is missing."));
    }
    Ok(())
}

fn mark(
    catalog: &Path,
    directory: &Path,
    name: &str,
    id: &str,
    project_path: Option<&str>,
) -> io::Result<()> {
    let catalog = create_dir(catalog)?;
    let target = marker(&catalog, directory, name)?;
    if target.symlink_metadata().is_ok() {
        return Err(bad(
            "A cutover record already exists. Review the extension approval store.",
        ));
    }
    let row = json!({"runtime_id": id, "project_path": project_path});
    discovery::write_atomic(&target, ordered_json_str(&row).as_bytes())
}

/// The old sync ownership. `None` means that the record exists and is not valid.
pub(super) fn records(directory: &Path) -> Option<Map> {
    let path = directory.join(".sync.json");
    match path.symlink_metadata() {
        Err(e) if e.kind() == ErrorKind::NotFound => Some(Map::new()),
        _ => object(&path, 1024 * 1024).filter(|map| map.len() <= 128),
    }
}

/// Names with an old active link. A link at the package container is not followed.
pub(super) fn linked_names(directory: &Path) -> BTreeSet<String> {
    fs::read_dir(directory)
        .into_iter()
        .flatten()
        .filter_map(Result::ok)
        .filter_map(|entry| {
            let name = entry
                .file_name()
                .into_string()
                .ok()
                .filter(|n| name_ok(n))?;
            let path = entry.path();
            (is_real_dir(&path) && is_link(&path.join("current"))).then_some(name)
        })
        .collect()
}

fn release_link(version: &str) -> bool {
    version.bytes().next().is_some_and(|b| b.is_ascii_digit())
        && version
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b".+!-".contains(&b))
}

/// Read one relative version link and its exact source identity.
pub(super) fn link(directory: &Path, name: &str) -> Option<Link> {
    if !name_ok(name) {
        return None;
    }
    let container = directory.join(name);
    let current = container.join("current");
    if !is_real_dir(&container) || !is_link(&current) {
        return None;
    }
    let version = current.read_link().ok()?;
    let version = version.to_str().filter(|v| release_link(v))?.to_owned();
    let target = container.join(&version);
    let snapshot = target.canonical().ok()?;
    if !is_real_dir(&snapshot) {
        return None;
    }
    if is_link(&target) {
        let stored = target.read_link().ok()?;
        return Some(Link {
            version,
            snapshot,
            target: Some(stored),
            receipt: None,
        });
    }
    if snapshot != target {
        return None;
    }
    let receipt = Value::Object(object(&snapshot.join("receipt.json"), 16384)?);
    (field(&receipt, "name") == name && field(&receipt, "version") == version.as_str()).then_some(
        Link {
            version,
            snapshot,
            target: None,
            receipt: Some(receipt),
        },
    )
}

/// The real source roots of migrated links. The loose scanner does not load them again.
pub(super) fn moved_roots(catalog: &Path, directory: &Path) -> BTreeSet<PathBuf> {
    linked_names(directory)
        .into_iter()
        .filter(|name| migration(catalog, directory, name).is_some())
        .filter_map(|name| {
            let root = directory.join(name).join("current").canonical().ok()?;
            root.is_dir().then_some(root)
        })
        .collect()
}

fn same_source(link: &Link, spec: Option<&Value>, user: &Path) -> io::Result<bool> {
    let Some(spec) = spec else {
        return Ok(true);
    };
    let text = |key| field(spec, key).as_str();
    let (declared, folder) = (text("source").unwrap_or_default(), text("subdirectory"));
    let (pin, release) = (text("revision"), text("version"));
    let Some(receipt) = &link.receipt else {
        return Ok(pin.is_none()
            && release.is_none()
            && local_source(declared, folder, user).is_ok_and(|root| root == link.snapshot));
    };
    let Some(repository) = center::Repository::from_source(declared, folder)? else {
        return Ok(false);
    };
    Ok(field(receipt, "repository_url") == repository.url.as_str()
        && field(receipt, "subdirectory") == repository.folder.as_str()
        && pin.is_none_or(|pin| field(receipt, "revision") == pin)
        && release.is_none_or(|release| release == "latest" || release == link.version))
}

/// True when the old sync owns the link. A record that disagrees stops the cutover.
fn managed(link: &Link, record: Option<&Value>, user: &Path) -> io::Result<bool> {
    let Some(record) = record else {
        return Ok(false);
    };
    let result = field(record, "result");
    let spec = field(record, "spec");
    let mode = field(result, "mode").as_str();
    let agrees = spec.is_object()
        && same_source(link, Some(spec), user)?
        && field(result, "version") == link.version.as_str()
        && match (field(record, "target").as_str(), &link.receipt) {
            (None, _) => false,
            (Some(target), Some(receipt)) => {
                let recorded = Path::new(target);
                let parent = recorded.parent().and_then(Path::file_name);
                mode == Some("github")
                    && recorded.is_absolute()
                    && recorded.file_name().and_then(|n| n.to_str()) == Some(&link.version)
                    && parent
                        .and_then(|n| n.to_str())
                        .is_some_and(|n| field(receipt, "name") == n)
                    && field(result, "revision") == field(receipt, "revision")
                    && field(result, "subdirectory") == field(receipt, "subdirectory")
                    && field(result, "repository").as_str().is_some_and(|r| {
                        field(receipt, "repository_url")
                            == format!("https://github.com/{r}").as_str()
                    })
            }
            (Some(target), None) => mode == Some("source") && Path::new(target) == link.snapshot,
        };
    if !agrees {
        return Err(bad("The legacy sync record and active link disagree."));
    }
    Ok(true)
}

fn repository(link: &Link) -> io::Result<Option<(center::Repository, String)>> {
    let Some(receipt) = &link.receipt else {
        return Ok(None);
    };
    let fail = || bad("The legacy receipt does not identify an exact Git commit.");
    let url = field(receipt, "repository_url").as_str().ok_or_else(fail)?;
    let folder = field(receipt, "subdirectory").as_str();
    let repository = center::Repository::from_source(url, folder)?.ok_or_else(fail)?;
    let revision = field(receipt, "revision")
        .as_str()
        .filter(|r| center::sha(r))
        .ok_or_else(fail)?;
    if repository.url != url || Some(repository.folder.as_str()) != folder {
        return Err(fail());
    }
    Ok(Some((repository, revision.to_owned())))
}

/// The project of one entry inside `root`: the nearest directory with a `.vis` directory.
fn project_path(entry: &Path, root: &Path) -> Option<String> {
    let root = root.canonical().ok()?;
    let entry = entry.canonical().ok()?;
    if !entry.starts_with(&root) || entry == root {
        return None;
    }
    let project = entry
        .parent()?
        .ancestors()
        .find(|dir| *dir == root || dir.join(".vis").is_dir());
    match project {
        Some(dir) if dir != root => dir.strip_prefix(&root).ok()?.to_str().map(str::to_owned),
        _ => Some(String::new()),
    }
}

const DIFFER: &str = "The installed files differ from the exact source. No legacy files changed.";

/// Compare the staged files with the old snapshot by size, executable flag and bytes.
pub(super) fn check_files(staged: &Path, old: &Path) -> io::Result<()> {
    check_tree(staged, staged, old)
}

fn check_tree(directory: &Path, staged: &Path, old: &Path) -> io::Result<()> {
    for item in fs::read_dir(directory)? {
        let path = item?.path();
        let meta = path.symlink_metadata()?;
        if meta.is_dir() {
            check_tree(&path, staged, old)?;
            continue;
        }
        let relative = path.strip_prefix(staged).map_err(io::Error::other)?;
        if !meta.is_file() || relative == Path::new("receipt.json") {
            continue;
        }
        if !same_file(&path, &meta, &old.join(relative))? {
            return Err(bad(DIFFER));
        }
    }
    Ok(())
}

fn executable(meta: &fs::Metadata) -> bool {
    meta.mode() & 0o111 != 0
}

fn same_file(file: &Path, meta: &fs::Metadata, source: &Path) -> io::Result<bool> {
    let Ok(other) = source.symlink_metadata() else {
        return Ok(false);
    };
    if !other.is_file()
        || source.canonical()? != source
        || other.len() != meta.len()
        || executable(&other) != executable(meta)
    {
        return Ok(false);
    }
    Ok(fs::read(file)? == fs::read(source)?)
}

/// Compare the staged files of a cutover with the old snapshot.
pub(super) fn check_stage(cutover: Option<&Cutover<'_>>, stage: &Path) -> io::Result<()> {
    cutover.map_or(Ok(()), |cutover| check_files(stage, cutover.snapshot()))
}

/// Mark the approval of a cutover. Only a cutover record makes it valid.
pub(super) fn flag_receipt(cutover: Option<&Cutover<'_>>, receipt: &mut Value) {
    if let (Some(_), Some(fields)) = (cutover, receipt.as_object_mut()) {
        fields.insert("legacy_migration".into(), json!(true));
    }
}

/// Publish the cutover record after the switch.
pub(super) fn commit(cutover: Option<&Cutover<'_>>, id: &str) -> io::Result<()> {
    cutover.map_or(Ok(()), |cutover| cutover.commit(id))
}

/// Add the migration flag to a new package transaction journal of a cutover.
pub(super) fn flag_journal(cutover: Option<&Cutover<'_>>, txn: &Path) -> io::Result<()> {
    if cutover.is_none() {
        return Ok(());
    }
    let path = txn.join("journal.json");
    let mut row = document(&path, 4096)?;
    if let Some(fields) = row.as_object_mut() {
        fields.insert("migration".into(), json!(true));
    }
    write(&path, &row)
}

/// True when a migration journal has lost its cutover: recovery then removes the install.
pub(super) fn abandoned(container: &Path, catalog: &Path, row: &Value) -> io::Result<bool> {
    if row.get("migration") != Some(&Value::Bool(true)) {
        return Ok(false);
    }
    if !field(row, "previous").is_null()
        || field(row, "created") != &Value::Bool(true)
        || field(row, "next").is_null()
    {
        return Err(bad("The package migration journal is invalid."));
    }
    let name = container
        .file_name()
        .and_then(|n| n.to_str())
        .ok_or_else(|| bad("The package migration journal is invalid."))?;
    let directory = container
        .ancestors()
        .nth(3)
        .ok_or_else(|| bad("The package migration journal is invalid."))?;
    Ok(migration(catalog, directory, name).is_none())
}

/// The state that the install transaction checks and records at the switch.
pub(super) struct Cutover<'a> {
    catalog: &'a Path,
    directory: &'a Path,
    name: &'a str,
    link: Link,
    project_path: Option<String>,
}

impl Cutover<'_> {
    pub(super) fn snapshot(&self) -> &Path {
        &self.link.snapshot
    }

    /// Check that the old link did not change, then publish the marker.
    pub(super) fn commit(&self, id: &str) -> io::Result<()> {
        if link(self.directory, self.name).as_ref() != Some(&self.link) {
            return Err(bad("The legacy link or receipt changed. Run sync again."));
        }
        mark(
            self.catalog,
            self.directory,
            self.name,
            id,
            self.project_path.as_deref(),
        )
    }
}

/// The host work of a cutover: fetch an exact Git commit and install with the cutover.
pub(super) trait Installer {
    fn checkout(
        &self,
        repository: &center::Repository,
        revision: &str,
    ) -> io::Result<(Scratch, PathBuf)>;

    fn install(
        &self,
        store: &Path,
        project: &Path,
        git: Option<(&center::Repository, &str)>,
        managed: bool,
        cutover: Cutover<'_>,
    ) -> io::Result<()>;
}

pub(super) struct Row {
    pub name: String,
    pub status: &'static str,
    pub version: Option<String>,
    pub error: Option<String>,
}

/// One package scope of `extension sync`.
pub(super) struct Scope<'a> {
    pub id: &'a str,
    /// The runtime directory entries. A runtime without them has no old layout to migrate.
    pub entries: &'a [String],
    pub catalog: &'a Path,
    pub directory: &'a Path,
    /// The project root of a project scope.
    pub root: Option<&'a Path>,
    pub user: &'a Path,
    pub dry: bool,
}

impl Scope<'_> {
    /// Names with an old link that is not migrated. Sync does not reconcile their declarations.
    pub(super) fn pending(&self) -> BTreeSet<String> {
        if self.entries.is_empty() {
            return BTreeSet::new();
        }
        linked_names(self.directory)
            .into_iter()
            .filter(|name| migration(self.catalog, self.directory, name).is_none())
            .collect()
    }

    /// Migrate each pending name. A failure keeps the old package and its files.
    pub(super) fn migrate_all(
        &self,
        specs: &BTreeMap<String, Value>,
        installer: &dyn Installer,
    ) -> Vec<Row> {
        let pending = self.pending();
        if pending.is_empty() {
            return Vec::new();
        }
        let records = records(self.directory);
        pending
            .into_iter()
            .map(
                |name| match self.migrate(&name, specs.get(&name), records.as_ref(), installer) {
                    Ok((status, version)) => Row {
                        name,
                        status,
                        version: Some(version),
                        error: None,
                    },
                    Err(error) => {
                        let reason = if matches!(
                            error.kind(),
                            ErrorKind::InvalidInput | ErrorKind::InvalidData | ErrorKind::Other
                        ) {
                            error.to_string()
                        } else {
                            format!(
                                "Could not verify the package ({error}). Review the source and receipt."
                            )
                        };
                        Row {
                            name,
                            status: "legacy",
                            version: None,
                            error: Some(format!("Kept the legacy extension. {reason}")),
                        }
                    }
                },
            )
            .collect()
    }

    fn migrate(
        &self,
        name: &str,
        spec: Option<&Value>,
        records: Option<&Map>,
        installer: &dyn Installer,
    ) -> io::Result<(&'static str, String)> {
        let link = link(self.directory, name)
            .ok_or_else(|| bad("The legacy active link or receipt is not valid."))?;
        let records = records.ok_or_else(|| bad(MISMATCH))?;
        if !same_source(&link, spec, self.user)? {
            return Err(bad(MISMATCH));
        }
        let managed = managed(&link, records.get(name), self.user)?;
        let version = link.version.clone();
        let status = if self.dry {
            self.preview(name, &link)?;
            "would-migrate"
        } else {
            self.cutover(name, link, managed, installer)?
        };
        Ok((status, version))
    }

    fn store(&self) -> PathBuf {
        self.directory.join(".runtimes").join(self.id)
    }

    /// Check the declaration of `project` against the old link. Return the entry path.
    fn check_source(&self, name: &str, link: &Link, project: &Path) -> io::Result<String> {
        let declaration = document(&project.join("vis-extension.json"), 128 * 1024)?;
        let (_, entry) = declared_entry(project, &declaration, self.id)?;
        let current = self.directory.join(name).join("current");
        let legacy = self
            .entries
            .iter()
            .map(|path| current.join(path))
            .find(|path| path.is_file())
            .and_then(|path| path.canonical().ok());
        if legacy.is_none_or(|path| path != link.snapshot.join(entry)) {
            return Err(bad(
                "The package implementation does not match the legacy entry.",
            ));
        }
        if !version_ok(&link.version)
            || field(&declaration, "name") != name
            || field(&declaration, "version") != link.version.as_str()
        {
            return Err(bad(
                "The legacy name or version does not match the declaration.",
            ));
        }
        if field(field(&declaration, "permissions"), "executables")
            .as_object()
            .is_some_and(|programs| !programs.is_empty())
        {
            return Err(bad(
                "Review executables with an explicit package install before switching.",
            ));
        }
        Ok(entry.to_owned())
    }

    fn preview(&self, name: &str, link: &Link) -> io::Result<()> {
        repository(link)?;
        self.check_source(name, link, &link.snapshot)?;
        let runtimes = self.directory.join(".runtimes");
        let store = self.store();
        let parent = store.join(name);
        if [&runtimes, &store, &parent]
            .iter()
            .any(|path| path.symlink_metadata().is_ok_and(|meta| !meta.is_dir()))
        {
            return Err(bad(
                "The package store has an invalid directory. Review it before migration.",
            ));
        }
        if ["current", ".sync-current", &link.version]
            .iter()
            .any(|file| parent.join(file).symlink_metadata().is_ok())
        {
            return Err(bad(CONFLICT));
        }
        Ok(())
    }

    fn cutover(
        &self,
        name: &str,
        link: Link,
        managed: bool,
        installer: &dyn Installer,
    ) -> io::Result<&'static str> {
        let git = repository(&link)?;
        let checkout = match &git {
            Some((repository, revision)) => Some(installer.checkout(repository, revision)?),
            None => None,
        };
        let project = checkout
            .as_ref()
            .map_or(link.snapshot.as_path(), |(_, path)| path.as_path())
            .to_owned();
        let entry = self.check_source(name, &link, &project)?;
        prepare_directory(self.directory)?;
        let _lock = claim(self.directory)?;
        if migration(self.catalog, self.directory, name).is_some() {
            return Ok("current");
        }
        let project_path = self
            .root
            .and_then(|root| project_path(&link.snapshot.join(&entry), root));
        installer.install(
            &self.store(),
            &project,
            git.as_ref()
                .map(|(repo, revision)| (repo, revision.as_str())),
            managed,
            Cutover {
                catalog: self.catalog,
                directory: self.directory,
                name,
                link,
                project_path,
            },
        )?;
        Ok("migrated")
    }
}

/// Move the old package folder `<directory>/<name>` to the hidden name
/// `.<name>.old-product`, so that a declared package can replace it. The files
/// stay. Loose discovery and migration do not read a hidden name.
pub(super) fn retire(directory: &Path, name: &str) -> io::Result<PathBuf> {
    if !name_ok(name) || link(directory, name).is_none() {
        return Err(bad("The legacy active link or receipt is not valid."));
    }
    let _lock = claim(directory)?;
    let source = directory.join(name);
    let target = (1..=100)
        .map(|index| {
            directory.join(if index == 1 {
                format!(".{name}.old-product")
            } else {
                format!(".{name}.old-product-{index}")
            })
        })
        .find(|path| path.symlink_metadata().is_err())
        .ok_or_else(|| bad("Remove old .old-product folders first."))?;
    fs::rename(&source, &target)?;
    Ok(target)
}

/// Put a retired old package folder back, when its replacement did not install.
pub(super) fn restore(directory: &Path, name: &str, retired: &Path) -> io::Result<()> {
    let _lock = claim(directory)?;
    let source = directory.join(name);
    if source.symlink_metadata().is_ok() {
        return Err(bad("A folder with the legacy name exists again."));
    }
    fs::rename(retired, source)
}

/// Refuse an install that would replace or reuse a package of the old name.
pub(super) fn check_conflict(
    cutover: Option<&Cutover<'_>>,
    container: &Path,
    version: &str,
    previous: Option<&str>,
    owner: Option<&str>,
) -> io::Result<()> {
    if cutover.is_some()
        && (previous.is_some()
            || owner.is_some()
            || container.join(version).symlink_metadata().is_ok())
    {
        return Err(bad(CONFLICT));
    }
    Ok(())
}

#[cfg(test)]
mod tests;
