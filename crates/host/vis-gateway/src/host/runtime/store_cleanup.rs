//! Retire runtime bytes without losing the exact pins they used to serve.

use super::{Package, Target, can_run, digest, migration, package, session_peer, stage_bundled};
use crate::discovery;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs::{self, File, OpenOptions, ReadDir},
    io,
    path::{Path, PathBuf},
};
use vis_core::ports::Random;
use vis_guest::{
    native::discover_installed_where,
    runtime::{Descriptor, Role, Sha256},
};

const CHOICE: &str = ".vis-agent-selection";
const PRUNED: &str = ".pruned-runtime-";

fn open_lock(path: &Path) -> io::Result<File> {
    OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path)
}

/// HTTP gateways and the runtime CLI share the store. HTTP gateways
/// from before this lock was added are covered by the daemon registry below.
pub(crate) fn hold(home: &Path) -> io::Result<File> {
    fs::create_dir_all(home)?;
    let file = open_lock(&home.join(".runtime-store.lock"))?;
    file.lock_shared()?;
    Ok(file)
}

fn try_exclusive(path: &Path) -> io::Result<Option<File>> {
    let file = open_lock(path)?;
    match file.try_lock() {
        Ok(()) => Ok(Some(file)),
        Err(fs::TryLockError::WouldBlock) => Ok(None),
        Err(fs::TryLockError::Error(error)) => Err(error),
    }
}

pub(super) fn entries(dir: &Path) -> io::Result<Option<ReadDir>> {
    match fs::symlink_metadata(dir) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Ok(meta) if meta.is_dir() && dir.canonicalize()? == dir => fs::read_dir(dir).map(Some),
        Ok(_) => Err(io::Error::other(format!(
            "Expected a regular directory: {}",
            dir.display()
        ))),
        Err(error) => Err(error),
    }
}

fn candidates(dir: &Path) -> io::Result<Vec<fs::DirEntry>> {
    let mut candidates = Vec::new();
    for entry in entries(dir)?.into_iter().flatten() {
        let entry = entry?;
        if !entry.file_type()?.is_dir() {
            continue;
        }
        if entry
            .file_name()
            .to_str()
            .and_then(|name| name.strip_prefix(PRUNED))
            .is_some_and(vis_codec::id::is_uuid)
        {
            fs::remove_dir_all(entry.path())?;
        } else {
            candidates.push(entry);
        }
    }
    Ok(candidates)
}

pub(super) fn exclusive(home: &Path) -> io::Result<File> {
    let lock = try_exclusive(&home.join(".runtime-store.lock"))?.ok_or_else(|| {
        io::Error::other(
            "Stop the gateway and runtime commands before changing installed runtimes.",
        )
    })?;
    if other_gateway(home)? {
        return Err(io::Error::other(
            "Stop the gateway before changing installed runtimes.",
        ));
    }
    Ok(lock)
}

pub(super) fn bundle_owns(
    home: &Path,
    bundle: Option<&Path>,
    id: &str,
    version: &str,
) -> io::Result<bool> {
    let has_release = |root: &Path| {
        root.join("runtimes")
            .join(id)
            .join(version)
            .join("vis-runtime.json")
            .is_file()
    };
    if bundle.is_some_and(has_release) {
        return Ok(true);
    }
    for bundle in entries(&home.join("install/bundles"))?
        .into_iter()
        .flatten()
    {
        if has_release(&bundle?.path()) {
            return Ok(true);
        }
    }
    Ok(false)
}

pub(super) fn retained(home: &Path, id: &str, version: &str) -> io::Result<bool> {
    let key = vis_codec::etag::sha256_hex(format!("{id}/{version}").as_bytes());
    let pin = home.join("runtimes").join(format!(".release-{key}.pin"));
    match fs::symlink_metadata(pin) {
        Ok(_) => return Ok(true),
        Err(error) if error.kind() == io::ErrorKind::NotFound => (),
        Err(error) => return Err(error),
    }
    let for_version = |pin: &str| pin.split_once('/').is_some_and(|(v, _)| v == version);
    Ok(receipts(home, id)?
        .iter()
        .any(|(pin, row)| for_version(pin) || for_version(&row.target)))
}

pub(super) fn tombstone(path: &Path) -> io::Result<Option<PathBuf>> {
    let id = crate::server::NativeRandom
        .uuid()
        .ok_or_else(|| io::Error::other("Cannot make a runtime removal name."))?;
    let trash = path.with_file_name(format!("{PRUNED}{id}"));
    match fs::rename(path, &trash) {
        Ok(()) => Ok(Some(trash)),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error),
    }
}

fn other_gateway(home: &Path) -> io::Result<bool> {
    for entry in entries(&home.join("gateway/registry"))?
        .into_iter()
        .flatten()
    {
        let path = entry?.path();
        if path.extension().is_some_and(|ext| ext == "json") {
            let pid = discovery::Registry::read(&path)
                .get("pid")
                .and_then(Value::as_i64);
            if pid
                .is_none_or(|pid| pid != i64::from(std::process::id()) && discovery::pid_alive(pid))
            {
                return Ok(true);
            }
        }
    }
    Ok(false)
}

fn bundle_field<'a>(line: &'a str, key: &str) -> Option<&'a str> {
    line.split_whitespace()
        .find_map(|word| word.strip_prefix(key))
        .filter(|name| {
            !name.is_empty()
                && !name.starts_with('.')
                && name.len() <= 120
                && name
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-'))
        })
}

fn wire_available(descriptor: &Descriptor) -> bool {
    !descriptor.roles.contains(&Role::Session) || session_peer::available(descriptor)
}

fn bundled(bundle: &Path) -> io::Result<Vec<Package>> {
    let selection = match fs::read_to_string(bundle.join(CHOICE)) {
        Ok(choice) => choice
            .split_whitespace()
            .nth(2)
            .unwrap_or("none")
            .to_owned(),
        Err(error) if error.kind() == io::ErrorKind::NotFound => "all".to_owned(),
        Err(error) => return Err(error),
    };
    if selection == "none" {
        return Ok(Vec::new());
    }
    let mut bundled = discover_installed_where(bundle, wire_available)?;
    bundled
        .retain(|p| selection == "all" || selection.split(',').any(|id| id == p.descriptor().id));
    Ok(bundled)
}

pub(super) fn selected_packages(home: &Path, bundle: Option<&Path>) -> io::Result<Vec<Package>> {
    let store = home.join("runtimes");
    let mut installed = discover_installed_where(home, wire_available)?;
    let Some(target) = Target::host() else {
        return Ok(installed);
    };
    if let Some(bundle) = bundle {
        // A broken bundle must not hide valid packages in the home store.
        let packages = bundled(bundle).unwrap_or_else(|error| {
            glog!(
                "Cannot read bundled runtimes in {}: {error}",
                bundle.display()
            );
            Vec::new()
        });
        for p in packages {
            let d = p.descriptor();
            if super::managed::overrides(&store, &d.id) {
                continue;
            }
            let Ok(selected) = Package::resolve_at(home, &d.id, &d.version, target) else {
                continue;
            };
            if !wire_available(selected.descriptor()) {
                continue;
            }
            installed.retain(|p| p.descriptor().id != d.id);
            installed.push(selected);
        }
    }
    installed.sort_by(|a, b| a.descriptor().id.cmp(&b.descriptor().id));
    Ok(installed
        .into_iter()
        .map(|p| p.with_sha256(digest::sha256))
        .collect())
}

pub(super) fn at_startup(home: &Path, bundle: &Path) {
    if let Err(error) = selected(home, bundle, false) {
        glog!("Cannot clean the runtime store: {error}");
    }
}

/// Run only for the selected bundle, and never during an installation. The same
/// entry point serves gateway startup and the installer after it publishes.
pub(crate) fn selected(home: &Path, bundle: &Path, report: bool) -> io::Result<()> {
    let install = home.join("install");
    if !bundle.join(CHOICE).is_file() || !install.is_dir() {
        return Ok(());
    }
    let Some(_installer) = try_exclusive(&install.join(".lock"))? else {
        return Ok(());
    };
    let record = fs::read_to_string(install.join("selected"))?;
    let line = record.lines().next().unwrap_or_default();
    let Some(name) = bundle_field(line, "bundle=") else {
        return Ok(());
    };
    let bundles = install.join("bundles");
    if bundle.canonicalize()? != bundles.join(name).canonicalize()? {
        return Ok(());
    }
    let home = home.canonicalize()?;
    let rollback = bundle_field(line, "rollback=").map(|name| bundles.join(name));
    if line
        .split_whitespace()
        .any(|word| word.starts_with("rollback="))
        && rollback.is_none()
    {
        return Err(io::Error::other("Invalid rollback bundle name."));
    }
    let packages = bundled(bundle)?;
    if packages.is_empty() {
        return Ok(());
    }
    let Some(_store) = try_exclusive(&home.join(".runtime-store.lock"))?
        .filter(|_| matches!(other_gateway(&home), Ok(false)))
    else {
        if report {
            glog!(
                "Kept old runtimes: a gateway or runtime command may still be using them. Cleanup will retry on gateway startup."
            );
        }
        return Ok(());
    };
    let notes = stage_and_prune(&home, bundle, rollback.as_deref(), &packages)?;
    if report && !notes.is_empty() {
        glog!(
            "Kept runtimes needed for saved sessions or rollback: {}.",
            notes.join(", ")
        );
    }
    Ok(())
}

fn stage_and_prune(
    home: &Path,
    bundle: &Path,
    rollback: Option<&Path>,
    packages: &[Package],
) -> io::Result<Vec<String>> {
    let mut notes = Vec::new();
    let Some(target) = Target::host() else {
        return Ok(notes);
    };
    for bundled in packages {
        let d = bundled.descriptor();
        let store = home.join("runtimes");
        let _ = entries(&store)?;
        let _ = entries(&store.join(&d.id))?;
        stage_bundled(bundle, home, &d.id)?;
        if super::managed::overrides(&store, &d.id) {
            continue;
        }
        let selected =
            Package::resolve_at(home, &d.id, &d.version, target)?.with_sha256(digest::sha256);
        let mut cleanup = Cleanup::new(home, &selected)?;
        cleanup.versions(rollback, target, &mut notes)?;
        cleanup.archives(&mut notes)?;
    }
    Ok(notes)
}

struct Receipt {
    target: String,
    state: Option<(String, u64)>,
}

type Receipts = BTreeMap<String, Receipt>;

fn receipts_file(home: &Path, id: &str) -> PathBuf {
    home.join("runtimes").join(format!(".retired-{id}.json"))
}

fn receipts(home: &Path, id: &str) -> io::Result<Receipts> {
    let path = receipts_file(home, id);
    match fs::symlink_metadata(&path) {
        Ok(meta) if meta.is_file() => read_receipts(&fs::read(path)?),
        Ok(_) => Err(io::Error::other("Expected a regular retirement record.")),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(BTreeMap::new()),
        Err(error) => Err(error),
    }
}

fn read_receipts(bytes: &[u8]) -> io::Result<Receipts> {
    let rows: BTreeMap<String, Value> = serde_json::from_slice(bytes)?;
    rows.into_iter()
        .map(|(pin, row)| {
            let invalid = || io::Error::other("Invalid runtime retirement record.");
            let target = row
                .get("target")
                .and_then(Value::as_str)
                .ok_or_else(invalid)?;
            let state = serde_json::from_value(row.get("state").cloned().ok_or_else(invalid)?)?;
            Ok((
                pin,
                Receipt {
                    target: target.to_owned(),
                    state,
                },
            ))
        })
        .collect()
}

pub(super) fn is_retired(home: &Path, id: &str, pin: &str) -> bool {
    retired_target(home, id, pin).is_some()
}

pub(super) fn retired_target(home: &Path, id: &str, pin: &str) -> Option<String> {
    if !package::valid_id(id) {
        return None;
    }
    let path = match pin.split_once('/') {
        Some((version, _)) if component(version) => home.join("runtimes").join(id).join(version),
        None if Sha256::try_from(pin.to_owned()).is_ok() => {
            home.join("runtime-artifacts").join(format!("{id}.{pin}"))
        }
        _ => return None,
    };
    // If retirement did not finish, do not bypass review of a package on disk.
    if !matches!(fs::symlink_metadata(path), Err(error) if error.kind() == io::ErrorKind::NotFound)
    {
        return None;
    }
    Some(receipts(home, id).ok()?.remove(pin)?.target)
}

fn component(value: &str) -> bool {
    !value.is_empty()
        && !value.starts_with('.')
        && value
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'-' | b'_' | b'+'))
}

struct Cleanup<'a> {
    home: &'a Path,
    selected: &'a Package,
    pin: Option<String>,
    receipts: Receipts,
}

impl<'a> Cleanup<'a> {
    fn new(home: &'a Path, selected: &'a Package) -> io::Result<Self> {
        let d = selected.descriptor();
        Ok(Self {
            home,
            selected,
            pin: None,
            receipts: receipts(home, &d.id)?,
        })
    }

    fn may_accept(&self, pin: &str, state: Option<&(String, u64)>) -> bool {
        let id = &self.selected.descriptor().id;
        let digest = pin.rsplit_once('/').map_or(pin, |(_, digest)| digest);
        can_run(self.selected)
            && migration::configured(id, pin).map_or_else(
                || {
                    migration::accepts(self.selected, digest)
                        || (state.is_some()
                            && state == migration::state_format(self.selected).as_ref())
                },
                |target| {
                    self.pin.as_ref().is_none_or(|pin| pin == &target)
                        && migration::state_format(self.selected).is_some()
                },
            )
    }

    fn retire(
        &mut self,
        path: &Path,
        old: String,
        state: Option<(String, u64)>,
    ) -> io::Result<bool> {
        if !self.may_accept(&old, state.as_ref()) {
            return Ok(false);
        }
        if self.pin.is_none() {
            let digest = self.selected.review(&self.home.join("runtimes"))?;
            self.pin = Some(format!("{}/{digest}", self.selected.descriptor().version));
        }
        let Some(target) = self.pin.as_ref() else {
            return Ok(false);
        };
        if !self.may_accept(&old, state.as_ref())
            || self.receipts.iter().any(|(pin, receipt)| {
                receipt.target == old && !self.may_accept(pin, receipt.state.as_ref())
            })
        {
            return Ok(false);
        }
        for receipt in self
            .receipts
            .values_mut()
            .filter(|receipt| receipt.target == old)
        {
            receipt.target.clone_from(target);
        }
        self.receipts.insert(
            old,
            Receipt {
                target: target.clone(),
                state,
            },
        );
        let path_to_receipts = receipts_file(self.home, &self.selected.descriptor().id);
        let rows: BTreeMap<_, _> = self
            .receipts
            .iter()
            .map(|(pin, r)| (pin, json!({"target": r.target, "state": r.state})))
            .collect();
        discovery::write_atomic(&path_to_receipts, &serde_json::to_vec(&rows)?)?;
        let id = crate::server::NativeRandom
            .uuid()
            .ok_or_else(|| io::Error::other("Cannot make a runtime retirement name."))?;
        let removed = path.with_file_name(format!("{PRUNED}{id}"));
        fs::rename(path, &removed)?;
        fs::remove_dir_all(removed)?;
        Ok(true)
    }

    fn versions(
        &mut self,
        rollback: Option<&Path>,
        target: Target,
        notes: &mut Vec<String>,
    ) -> io::Result<()> {
        let d = self.selected.descriptor();
        let store = self.home.join("runtimes");
        for entry in candidates(&store.join(&d.id))? {
            let name = entry.file_name();
            let Some(version) = name.to_str().filter(|v| component(v) && *v != d.version) else {
                continue;
            };
            let path = entry.path();
            let retired = if rollback
                .is_some_and(|bundle| bundle.join("runtimes").join(&d.id).join(version).exists())
            {
                false
            } else if let Ok(old) = Package::resolve_at(self.home, &d.id, version, target)
                .map(|p| p.with_sha256(digest::sha256))
                && let Ok(digest) = old.review(&store)
            {
                let state = migration::state_format(&old);
                self.retire(&path, format!("{version}/{digest}"), state)?
            } else {
                false
            };
            if !retired {
                notes.push(format!("{}/{version}", d.id));
            }
        }
        Ok(())
    }

    fn archives(&mut self, notes: &mut Vec<String>) -> io::Result<()> {
        let d = self.selected.descriptor();
        let prefix = format!("{}.", d.id);
        for entry in candidates(&self.home.join("runtime-artifacts"))? {
            let name = entry.file_name();
            let Some(pin) = name.to_str().and_then(|name| name.strip_prefix(&prefix)) else {
                continue;
            };
            if Sha256::try_from(pin.to_owned()).is_err() {
                continue;
            }
            let path = entry.path();
            if !self.may_accept(pin, None)
                || migration::archive(&path, pin).is_err()
                || !self.retire(&path, pin.to_owned(), None)?
            {
                notes.push(format!("{} archive {}", d.id, pin.get(..12).unwrap_or(pin)));
            }
        }
        Ok(())
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    struct Home(PathBuf);

    impl Home {
        fn new() -> Self {
            let (_, dir) = super::super::turn_scratch().unwrap();
            Self(dir.canonicalize().unwrap())
        }

        fn bundle(&self, name: &str) -> PathBuf {
            self.0.join("install/bundles").join(name)
        }

        fn select(&self, name: &str, rollback: &str) -> PathBuf {
            let bundle = self.bundle(name);
            fs::create_dir_all(&bundle).unwrap();
            fs::write(bundle.join(CHOICE), "vis none all\n").unwrap();
            fs::write(
                self.0.join("install/selected"),
                format!("1.0 abc release time {rollback} bundle={name}\n"),
            )
            .unwrap();
            bundle
        }
    }

    impl Drop for Home {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    fn write_package(home: &Path, version: &str, format: u64, accepts: &[&str]) -> Package {
        let fixtures: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/runtime-package.json"
        ))
        .unwrap();
        let mut d = fixtures["valid"]["Session role only"]["value"].clone();
        d["id"] = json!("toy");
        d["version"] = json!(version);
        d["session"]["state"] =
            json!({"format_id": "toy-state", "format_version": format, "migrates_from": accepts});
        let path = home.join("runtimes/toy").join(version);
        fs::create_dir_all(path.join("bin")).unwrap();
        fs::write(path.join("bin/toy"), b"").unwrap();
        fs::write(path.join("vis-runtime.json"), d.to_string()).unwrap();
        Package::read_at(&path, Target::host().unwrap()).unwrap()
    }

    #[tokio::test]
    async fn runtime_store_cleanup_stages_the_selected_version_and_retires_compatible_pins() {
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let old = write_package(&home.0, "1.0.0", 1, &[]);
        let old_pin = format!("1.0.0/{}", old.digest().unwrap());
        let explicit = write_package(&home.0, "2.0.0", 2, &[]);
        let explicit_digest = explicit.digest().unwrap();
        let first = write_package(&bundle, "3.0.0", 1, &[&explicit_digest]);
        at_startup(&home.0, &bundle);
        assert_eq!(
            fs::read_dir(home.0.join("runtimes/toy")).unwrap().count(),
            1
        );
        let kept = format!("3.0.0/{}", first.digest().unwrap());
        assert_eq!(
            retired_target(&home.0, "toy", &old_pin).as_deref(),
            Some(kept.as_str())
        );
        let explicit_pin = format!("2.0.0/{explicit_digest}");
        assert_eq!(
            retired_target(&home.0, "toy", &explicit_pin).as_deref(),
            Some(kept.as_str())
        );
        assert_eq!(retired_target(&home.0, "toy", "1.0.0/wrong"), None);

        // The next version can read 3.0.0, but not every pin that depends on it.
        let next = home.select("next", "");
        write_package(&next, "4.0.0", 1, &[]);
        at_startup(&home.0, &next);
        assert!(home.0.join("runtimes/toy/3.0.0").is_dir());
        let (store, opened, worker) =
            crate::store::NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let host =
            super::super::Installed::discover(home.0.clone(), Default::default(), store).await;
        let (package, pin) = host.select_pin("toy", &explicit_pin).await.unwrap();
        assert_eq!(package.descriptor().version, "3.0.0");
        assert_eq!(pin.unwrap().new, kept);
        drop(host);
        worker.join().unwrap();
    }

    #[tokio::test]
    async fn select_supported_session_peers_without_replacing_worker_pins() {
        let home = Home::new();
        let pinned = write_package(&home.0, "1.0.0", 2, &[]);
        write_package(&home.0, "1.9.0", 1, &[]);
        write_package(&home.0, "1.10.0", 1, &[]);
        let newest = write_package(&home.0, "99.0.0", 1, &[]);
        let manifest = newest.root().join("vis-runtime.json");
        let mut d: Value = serde_json::from_slice(&fs::read(&manifest).unwrap()).unwrap();
        d["descriptor_version"] = json!(3);
        d.as_object_mut().unwrap().remove("protocol_version");
        d["protocols"] = json!({"session": 2});
        fs::write(&manifest, d.to_string()).unwrap();
        let (store, opened, worker) =
            crate::store::NativeStore::start(":memory:".into(), home.0.clone()).unwrap();
        opened.await.unwrap().unwrap();
        let host =
            super::super::Installed::discover(home.0.clone(), Default::default(), store).await;
        let package = host.package("toy").unwrap();
        assert!(can_run(&package));
        let preferred = if cfg!(any(target_os = "macos", target_os = "linux")) {
            "99.0.0"
        } else {
            "1.10.0"
        };
        assert_eq!(package.descriptor().version, preferred);
        let pin = format!("1.0.0/{}", pinned.digest().unwrap());
        let (package, migration) = host.select_pin("toy", &pin).await.unwrap();
        assert_eq!(package.descriptor().version, "1.0.0");
        assert!(migration.is_none());
        drop(host);
        worker.join().unwrap();

        let bundle = home.select("peer-only", "");
        let staged = write_package(&bundle, "99.0.0", 1, &[]);
        fs::copy(&manifest, staged.root().join("vis-runtime.json")).unwrap();
        fs::remove_dir_all(newest.root()).unwrap();
        let selected = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(selected[0].descriptor().version, "1.10.0");
    }

    #[test]
    fn managed_pending_release_is_not_selected_and_lock_refuses_publication() {
        use super::super::managed::{self, Receipt};
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let bundled = write_package(&bundle, "1.0.0", 1, &[]);
        write_package(&home.0, "1.0.0", 1, &[]);
        let staged_home = Home::new();
        let package = write_package(&staged_home.0, "2.0.0", 1, &[]);
        let tree_sha256 = managed::tree_sha256(&package).unwrap();
        let approval = Receipt {
            source: "https://example.test/manifest".to_owned(),
            source_redacted: false,
            release: None,
            target: Target::host().unwrap().tag().to_owned(),
            size: 1,
            archive_sha256: "0".repeat(64),
            tree_sha256,
        };
        let port = hold(&home.0).unwrap();
        assert!(
            managed::publish(&home.0, Some(&bundle), &package, approval.clone(), None).is_err()
        );
        drop(port);
        let record = home.0.join("runtimes/.managed-toy.json");
        let state = json!({"pending":"2.0.0","selected":null,"releases":{"2.0.0":approval}});
        fs::write(&record, state.to_string()).unwrap();
        let published = home.0.join("runtimes/toy/2.0.0");
        fs::rename(package.root(), &published).unwrap();
        assert!(
            selected_packages(&home.0, Some(&bundle))
                .unwrap()
                .is_empty()
        );
        let package = Package::read_at(&published, Target::host().unwrap()).unwrap();
        assert!(managed::publish(&home.0, Some(&bundle), &package, approval, None).unwrap());
        let selected = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(selected[0].descriptor().version, "2.0.0");
        assert!(bundled.root().is_dir());
    }

    #[test]
    fn invalid_bundle_keeps_installed_runtimes_available() {
        let home = Home::new();
        write_package(&home.0, "1.0.0", 1, &[]);
        let bundle = home.select("invalid", "");
        fs::write(bundle.join("runtimes"), b"not a directory").unwrap();
        let packages = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(packages.len(), 1);
        assert_eq!(packages.first().unwrap().descriptor().id, "toy");
    }

    #[test]
    fn linked_bundle_keeps_installed_runtimes_available() {
        let home = Home::new();
        write_package(&home.0, "1.0.0", 1, &[]);
        let bundle = home.select("linked", "");
        std::os::unix::fs::symlink(home.0.join("runtimes"), bundle.join("runtimes")).unwrap();
        let packages = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(packages.len(), 1);
        assert_eq!(packages.first().unwrap().descriptor().id, "toy");
    }

    #[test]
    fn runtime_store_cleanup_keeps_incompatible_rollback_and_in_use_versions() {
        let home = Home::new();
        let bundle = home.select("chosen", "rollback=previous");
        write_package(&home.bundle("previous"), "1.0.0", 1, &[]);
        let rollback = write_package(&home.0, "1.0.0", 1, &[]);
        let compatible = write_package(&home.0, "2.0.0", 1, &[]);
        let incompatible = write_package(&home.0, "4.0.0", 2, &[]);
        write_package(&bundle, "3.0.0", 1, &[]);
        let active = hold(&home.0).unwrap();
        at_startup(&home.0, &bundle);
        assert!(compatible.root().is_dir());
        drop(active);
        at_startup(&home.0, &bundle);
        assert!(!compatible.root().exists());
        assert!(rollback.root().is_dir());
        assert!(incompatible.root().is_dir());
        let packages = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(packages.first().unwrap().descriptor().version, "3.0.0");
    }

    #[test]
    fn runtime_store_cleanup_prunes_only_verified_compatible_archives() {
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let cases = [b"good".as_slice(), b"unknown", b"tampered"];
        let pins = cases.map(vis_codec::etag::sha256_hex);
        let [good, unknown, tampered] = &pins;
        let trash = home
            .0
            .join("runtime-artifacts")
            .join(format!("{PRUNED}12345678-1234-1234-1234-123456789abc"));
        fs::create_dir_all(&trash).unwrap();
        let archive = |pin: &str| home.0.join("runtime-artifacts").join(format!("toy.{pin}"));
        for (contents, pin) in cases.into_iter().zip(&pins) {
            let path = archive(pin);
            fs::create_dir_all(&path).unwrap();
            fs::write(
                path.join("package.tar.gz"),
                if pin == tampered { b"wrong" } else { contents },
            )
            .unwrap();
        }
        write_package(&bundle, "2.0.0", 1, &[good, tampered]);
        at_startup(&home.0, &bundle);
        assert!(!trash.exists());
        assert!(!archive(good).exists());
        assert!(archive(unknown).exists());
        assert!(archive(tampered).exists());
        assert!(retired_target(&home.0, "toy", good).is_some());
    }
}
