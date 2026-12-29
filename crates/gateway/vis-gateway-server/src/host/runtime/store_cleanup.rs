//! Stage the selected runtime packages for the gateway.

use super::{Package, Target, digest, refresh_bundled, session_peer};
use std::{
    fs::{self, File, OpenOptions, ReadDir},
    io,
    path::{Path, PathBuf},
};
use vis_contract::package::{Descriptor, Role};
use vis_gateway_core::ports::Random;
use vis_tools::worker::host::discover_installed_where;

const PRUNED: &str = ".pruned-runtime-";
const CHOICE: &str = ".vis-agent-selection";

fn open_lock(path: &Path) -> io::Result<File> {
    OpenOptions::new()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(path)
}

/// Gateways and shell completion share the store. No file in it goes away meanwhile.
pub(crate) fn hold(home: &Path) -> io::Result<Locked> {
    fs::create_dir_all(home)?;
    let file = open_lock(&home.join(".runtime-store.lock"))?;
    file.lock_shared()?;
    Ok(Locked(file))
}

/// Wait for the other installers. A gateway holds this only while it starts, so a new
/// version can come beside the ones in use. Take it before an exclusive store lock.
pub(super) fn installing(home: &Path) -> io::Result<Locked> {
    let file = open_lock(&home.join(".runtime-install.lock"))?;
    file.lock()?;
    Ok(Locked(file))
}

/// A held lock. A close alone keeps it while a new process has a copy of the file.
#[derive(Debug)]
pub(crate) struct Locked(File);

impl Drop for Locked {
    fn drop(&mut self) {
        if let Err(error) = self.0.unlock() {
            glog!("Cannot release a runtime store lock: {error}");
        }
    }
}

fn try_exclusive(path: &Path) -> io::Result<Option<Locked>> {
    let file = open_lock(path)?;
    match file.try_lock() {
        Ok(()) => Ok(Some(Locked(file))),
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

/// For a removal: a running gateway can use the files.
pub(super) fn exclusive(home: &Path) -> io::Result<Locked> {
    let lock = try_exclusive(&home.join(".runtime-store.lock"))?
        .ok_or_else(|| io::Error::other("Stop the gateway before removing a runtime version."))?;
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
    let mut bundled = discover_installed_where(bundle, wire_available, |id, error| {
        glog!("Invalid bundled runtime {id}: {error}");
        Ok(())
    })?;
    bundled
        .retain(|p| selection == "all" || selection.split(',').any(|id| id == p.descriptor().id));
    Ok(bundled)
}

pub(crate) fn selected_packages(home: &Path, bundle: Option<&Path>) -> io::Result<Vec<Package>> {
    let store = home.join("runtimes");
    let mut blocked = std::collections::BTreeSet::new();
    let mut installed = discover_installed_where(home, wire_available, |id, error| {
        glog!("Invalid installed runtime {id}: {error}");
        blocked.insert(id.to_owned());
        Ok(())
    })?;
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
            if blocked.contains(&d.id) || super::managed::overrides(&store, &d.id) {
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
    // Standalone builds carry their runtimes beside the executable, without an installer.
    let result = if bundle.join(CHOICE).exists() {
        selected(home, bundle, false)
    } else {
        stage(home, bundle, false)
    };
    if let Err(error) = result {
        glog!("Cannot stage bundled runtimes: {error}");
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
    stage(home, bundle, report)
}

fn stage(home: &Path, bundle: &Path, report: bool) -> io::Result<()> {
    let packages = bundled(bundle)?;
    if packages.is_empty() {
        return Ok(());
    }
    fs::create_dir_all(home)?;
    let home = home.canonicalize()?;
    let _installer = installing(&home)?;
    let Some(_store) = try_exclusive(&home.join(".runtime-store.lock"))? else {
        if report {
            glog!(
                "The runtime store is in use. Vis will stage the selected packages on gateway startup."
            );
        }
        return Ok(());
    };
    for package in packages {
        refresh_bundled(bundle, &home, &package.descriptor().id)?;
    }
    Ok(())
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use serde_json::{Value, json};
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

    fn write_package(home: &Path, version: &str, format: u64) -> Package {
        let fixtures: Value = serde_json::from_str(include_str!(
            "../../../../../../contract/fixtures/runtime-package.json"
        ))
        .unwrap();
        let mut d = fixtures["valid"]["Session role only"]["value"].clone();
        d["id"] = json!("toy");
        d["version"] = json!(version);
        d["descriptor_version"] = json!(3);
        d.as_object_mut().unwrap().remove("protocol_version");
        d["protocols"] = json!({"session": 2});
        d["session"]["state"] = json!({"format_id": "toy-state", "format_version": format});
        let path = home.join("runtimes/toy").join(version);
        fs::create_dir_all(path.join("bin")).unwrap();
        fs::write(path.join("bin/toy"), b"").unwrap();
        fs::write(path.join("vis-runtime.json"), d.to_string()).unwrap();
        Package::read_at(&path, Target::host().unwrap()).unwrap()
    }

    #[test]
    fn a_release_installs_beside_a_gateway_and_a_pending_one_is_not_selected() {
        use super::super::managed;
        use vis_contract::package::{ApprovedRelease, Sha256};
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let bundled = write_package(&bundle, "1.0.0", 1);
        write_package(&home.0, "1.0.0", 1);
        let staged_home = Home::new();
        let package = write_package(&staged_home.0, "2.0.0", 1);
        let tree_sha256 = managed::tree_sha256(&package).unwrap();
        let approval = ApprovedRelease {
            source: "https://example.test/manifest".to_owned(),
            source_redacted: false,
            release: None,
            target: Target::host().unwrap(),
            size: 1,
            archive_sha256: Sha256([0; 32]),
            tree_sha256,
        };
        let gateway = hold(&home.0).unwrap();
        let publish = |package: &Package| {
            managed::publish(&home.0, Some(&bundle), package, approval.clone(), None).unwrap()
        };
        assert!(publish(&package));
        assert!(bundled.root().is_dir());
        // Its files can be in use, so a removal still waits for the gateway to stop.
        let remove = || managed::remove(&home.0, Some(&bundle), "toy", "2.0.0");
        assert!(remove().is_err());
        assert!(home.0.join("runtimes/toy/2.0.0/bin/toy").is_file());
        drop(gateway);
        remove().unwrap();
        let package = write_package(&staged_home.0, "2.0.0", 1);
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
        assert!(publish(&package));
        let selected = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(selected[0].descriptor().version, "2.0.0");
        assert!(bundled.root().is_dir());
    }

    #[test]
    fn startup_replaces_a_version_whose_files_changed() {
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let source = write_package(&bundle, "1.0.0", 1);
        fs::write(source.root().join("bin/toy"), b"new").unwrap();
        let old = write_package(&home.0, "1.0.0", 1).root().to_owned();
        fs::write(old.join("bin/toy"), b"old").unwrap();
        let toy = || fs::read(old.join("bin/toy")).unwrap();
        // An extension install runs beside a gateway, so it replaces nothing.
        assert!(!super::super::stage_bundled(&bundle, &home.0, "toy").unwrap());
        let port = hold(&home.0).unwrap();
        selected(&home.0, &bundle, false).unwrap();
        assert_eq!(toy(), b"old");
        drop(port);
        selected(&home.0, &bundle, false).unwrap();
        assert_eq!(toy(), b"new");
        assert_eq!(
            fs::read_dir(home.0.join("runtimes/toy")).unwrap().count(),
            1
        );
        // A runtime that a person installed keeps its bytes.
        fs::write(old.join("bin/toy"), b"own").unwrap();
        fs::write(home.0.join("runtimes/.managed-toy.json"), "{}").unwrap();
        selected(&home.0, &bundle, false).unwrap();
        assert_eq!(toy(), b"own");
    }

    /// User report: a script imported the SDK from the package of the live gateway. That
    /// left bytecode there, and no session could start a worker, also after a restart.
    #[test]
    fn a_package_with_new_files_works_again() {
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let source = write_package(&bundle, "1.0.0", 1);
        selected(&home.0, &bundle, false).unwrap();
        let store = home.0.join("runtimes");
        let review = || {
            let target = Target::host().unwrap();
            let package = Package::resolve_at(&home.0, "toy", "1.0.0", target).unwrap();
            package.review(&store)
        };
        review().unwrap();
        let bin = store.join("toy/1.0.0/bin");
        // The review itself removes bytecode and the files of Finder.
        fs::create_dir(bin.join("__pycache__")).unwrap();
        fs::write(bin.join("__pycache__/toy.pyc"), b"").unwrap();
        fs::write(bin.join(".DS_Store"), b"").unwrap();
        review().unwrap();
        assert_eq!(fs::read_dir(&bin).unwrap().count(), 1);
        // Any other file stops the session. A restart puts the package back.
        fs::write(bin.join("extra"), b"").unwrap();
        let failure = super::super::worker_start_failure(&review().unwrap_err());
        assert!(failure.fatal, "each later call would fail too");
        let text = failure.error.unwrap();
        assert!(text.contains("toy/1.0.0"), "{text}");
        assert!(text.contains("Restart the gateway"), "{text}");
        selected(&home.0, &bundle, false).unwrap();
        assert_eq!(fs::read_dir(&bin).unwrap().count(), 1);
        review().unwrap();
        // An update can carry other files for the same version.
        fs::write(source.root().join("bin/toy"), b"new").unwrap();
        selected(&home.0, &bundle, false).unwrap();
        review().unwrap();
    }

    #[test]
    fn invalid_newest_descriptor_isolates_its_id_even_with_an_older_bundle() {
        let home = Home::new();
        let bundle = home.select("chosen", "");
        write_package(&bundle, "1.0.0", 1);
        write_package(&home.0, "1.0.0", 1);
        let broken = write_package(&home.0, "2.0.0", 1);
        let manifest = broken.root().join("vis-runtime.json");
        let mut descriptor: Value = serde_json::from_slice(&fs::read(&manifest).unwrap()).unwrap();
        let sibling = home.0.join("runtimes/other/2.0.0");
        fs::create_dir_all(sibling.join("bin")).unwrap();
        fs::write(sibling.join("bin/toy"), b"").unwrap();
        descriptor["id"] = json!("other");
        fs::write(sibling.join("vis-runtime.json"), descriptor.to_string()).unwrap();
        descriptor["id"] = json!("toy");
        descriptor["interpreter"] = json!({"token":"toy","min_version":"1.0.0"});
        fs::write(manifest, descriptor.to_string()).unwrap();
        let packages = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(packages.len(), 1);
        assert_eq!(packages[0].descriptor().id, "other");
        assert!(Package::resolve_at(&home.0, "toy", "2.0.0", Target::host().unwrap()).is_err());
    }

    #[test]
    fn invalid_bundle_keeps_installed_runtimes_available() {
        let home = Home::new();
        write_package(&home.0, "1.0.0", 1);
        let bundle = home.select("invalid", "");
        fs::write(bundle.join("runtimes"), b"not a directory").unwrap();
        let packages = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(packages.len(), 1);
        assert_eq!(packages.first().unwrap().descriptor().id, "toy");
    }

    #[test]
    fn linked_bundle_keeps_installed_runtimes_available() {
        let home = Home::new();
        write_package(&home.0, "1.0.0", 1);
        let bundle = home.select("linked", "");
        std::os::unix::fs::symlink(home.0.join("runtimes"), bundle.join("runtimes")).unwrap();
        let packages = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(packages.len(), 1);
        assert_eq!(packages.first().unwrap().descriptor().id, "toy");
    }

    #[test]
    fn standalone_gateway_stages_its_runtime_over_an_older_default() {
        let home = Home::new();
        let bundle = Home::new();
        let old = write_package(&home.0, "1.0.0", 1);
        write_package(&bundle.0, "2.0.0", 1);
        at_startup(&home.0, &bundle.0);
        let selected = selected_packages(&home.0, Some(&bundle.0)).unwrap();
        assert_eq!(selected[0].descriptor().version, "2.0.0");
        assert!(old.root().is_dir());
    }

    #[test]
    fn staging_keeps_older_pins_runnable() {
        let home = Home::new();
        let bundle = home.select("chosen", "");
        let old = write_package(&home.0, "1.0.0", 1);
        write_package(&bundle, "2.0.0", 1);
        at_startup(&home.0, &bundle);
        assert!(old.root().is_dir());
        let selected = selected_packages(&home.0, Some(&bundle)).unwrap();
        assert_eq!(selected[0].descriptor().version, "2.0.0");
    }

    /// A process that another thread starts holds a copy of each open file until its exec.
    #[cfg(unix)]
    #[test]
    fn a_released_lock_is_free_while_a_copy_of_its_file_is_open() {
        let path = std::env::temp_dir().join(format!("vis-store-lock-{}", std::process::id()));
        let lock = try_exclusive(&path).unwrap().unwrap();
        let _copy = lock.0.try_clone().unwrap();
        assert!(try_exclusive(&path).unwrap().is_none());
        drop(lock);
        assert!(try_exclusive(&path).unwrap().is_some());
        fs::remove_file(path).unwrap();
    }
}
