mod unattended;
use super::super::{Item, WrappingKey};
use super::*;
use std::{
    cell::RefCell,
    collections::BTreeMap,
    fs,
    io::Write,
    os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt, symlink},
};
use zeroize::Zeroizing;

// Only the platform item store is simulated. The locks, grants, encrypted
// records, signing keys and durable installation pins are real.
#[derive(Default)]
struct Memory(RefCell<BTreeMap<[u8; 32], Zeroizing<Vec<u8>>>>);
impl Vault for &Memory {
    fn namespace(&self) -> &'static str {
        "test-platform"
    }
    fn require_absent(&self, slot: Slot) -> Result<(), StoreError> {
        if self.0.borrow().contains_key(&slot.id) {
            return Err(StoreError::Locked);
        }
        Ok(())
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError> {
        self.0
            .borrow()
            .get(&slot.id)
            .map(|key| {
                Ok(Item {
                    key: WrappingKey::import(key.to_vec())?,
                    reference: Zeroizing::new(slot.id.to_vec()),
                })
            })
            .transpose()
    }
    fn insert(&self, slot: Slot, bytes: &[u8]) -> Result<(), StoreError> {
        let mut items = self.0.borrow_mut();
        let entry = items.entry(slot.id);
        let std::collections::btree_map::Entry::Vacant(entry) = entry else {
            return Err(Conflict);
        };
        entry.insert(Zeroizing::new(bytes.to_vec()));
        Ok(())
    }
}

struct Host {
    dir: PathBuf,
    root: PathBuf,
    home: PathBuf,
    owner: PathBuf,
    vault: Memory,
}
impl Drop for Host {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.dir).unwrap();
    }
}
impl Host {
    fn new(name: &str) -> Self {
        let dir = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-host-{name}-{}", std::process::id()));
        fs::DirBuilder::new().mode(0o700).create(&dir).unwrap();
        let host = Self {
            root: dir.join("gateway"),
            home: dir.join("legacy"),
            owner: dir.join("human"),
            dir,
            vault: Memory::default(),
        };
        for path in [&host.root, &host.home, &host.owner] {
            fs::DirBuilder::new().mode(0o700).create(path).unwrap();
        }
        host
    }
    fn grant(&self, local: bool, first: bool) {
        let mut data = serde_json::json!({"home": self.home, "group": "A123456789.org.example.vis", "installation": "test", "allow_first_use": first, "mode": if local {"local"} else {"remote"}});
        if local {
            data["owner"] = serde_json::json!(self.owner);
        }
        let mut file = File::options()
            .create(true)
            .write(true)
            .truncate(true)
            .mode(0o600)
            .open(self.root.join("host.json"))
            .unwrap();
        file.write_all(&serde_json::to_vec(&data).unwrap()).unwrap();
    }
    fn provision(&self) {
        with_host(
            &self.root,
            &self.home,
            |_| Ok(&self.vault),
            |host| host.open(&self.home, KeyStore::Platform),
        )
        .unwrap();
    }
    fn start(&self, mode: IdentityMode) -> Result<Lease, StoreError> {
        launch(&self.root, &self.home, mode, KeyStore::Auto, |group| {
            Platform::private_group(group)?;
            Ok(&self.vault)
        })
    }
}

#[tokio::test]
async fn project_admin_reopens_only_an_existing_host() {
    use crate::store::{backend::Backend, project_admin::ProjectAdmin};
    let host = Host::new("projects");
    host.grant(true, true);
    let bind = || {
        with_host(
            &host.root,
            &host.home,
            |_| Ok(&host.vault),
            project_identity,
        )
    };
    assert!(bind().is_err());
    assert!(!host.root.join("installation.pins").exists());
    host.provision();
    let open = || ProjectAdmin::fixture(Backend::SqliteMemory, host.home.clone(), bind().unwrap());
    assert!(open().await.is_err());
    let private = host.home.join("council");
    symlink(&host.owner, &private).unwrap();
    assert!(open().await.is_err());
    fs::remove_file(&private).unwrap();
    fs::DirBuilder::new().mode(0o700).create(&private).unwrap();
    fs::set_permissions(&private, fs::Permissions::from_mode(0o755)).unwrap();
    assert!(open().await.is_err());
    assert!(!private.join("council-artifacts.sqlite").exists());
    fs::set_permissions(&private, fs::Permissions::from_mode(0o700)).unwrap();
    // The test installation is not the build's configured host. Runtime
    // arguments alone must not select it, even with valid pins and mode.
    assert!(
        ProjectAdmin::open(Backend::SqliteMemory, host.home.clone())
            .await
            .is_err()
    );
    assert!(!private.join("council-artifacts.sqlite").exists());
    let (store, admin, worker) = open().await.unwrap();
    assert!(private.join("council-artifacts.sqlite").is_file());
    drop((store, admin));
    worker.join().unwrap();
    fs::remove_file(host.root.join("installation.pins")).unwrap();
    assert!(bind().is_err());
}

#[test]
fn explicit_provisioning_creates_one_distinct_pair() {
    for upgrade in [false, true] {
        let host = Host::new(if upgrade { "upgrade" } else { "fresh" });
        let legacy = host.home.join("vis.mdb");
        if upgrade {
            fs::write(&legacy, b"legacy").unwrap();
        }
        host.grant(true, true);
        assert!(host.start(IdentityMode::Remote).is_err());
        host.provision();
        assert!(host.start(IdentityMode::Auto).unwrap().is_none());
        let snapshot = || {
            [
                host.root.join("installation.pins"),
                host.root.join("identity.sealed"),
                host.owner.join("identity.sealed"),
            ]
            .map(|p| fs::read(p).unwrap())
        };
        let before = snapshot();
        let [pins, gateway, owner] = &before;
        assert_ne!(gateway, owner);
        assert_eq!(pins.len(), 129);
        assert_ne!(&pins[65..97], &pins[97..]);
        assert!(host.start(IdentityMode::Local).unwrap().is_none());
        host.grant(true, false);
        assert!(host.start(IdentityMode::Auto).unwrap().is_none());
        assert!(host.start(IdentityMode::Disabled).is_err());
        assert_eq!(host.vault.0.borrow().len(), 2);
        assert_eq!(snapshot(), before);
        if upgrade {
            assert_eq!(fs::read(legacy).unwrap(), b"legacy");
        }
    }
}

#[test]
fn disabled_rejects_surviving_platform_items_after_disk_loss() {
    for local in [false, true] {
        let host = Host::new(if local { "lost-local" } else { "lost-remote" });
        host.grant(local, true);
        assert!(host.start(IdentityMode::Disabled).unwrap().is_some());
        host.provision();
        assert!(host.start(IdentityMode::Auto).unwrap().is_none());
        fs::remove_file(host.root.join("installation.pins")).unwrap();
        for path in [&host.root, &host.owner]
            .into_iter()
            .take(if local { 2 } else { 1 })
        {
            fs::remove_file(path.join("installation.intent")).unwrap();
            fs::remove_file(path.join("identity.sealed")).unwrap();
        }
        if local {
            let files = LocalFiles::open(&host.root, Custodian::Gateway).unwrap();
            let grant = Grant::read(&files).unwrap();
            let gateway = grant.slot(&host.root, Custodian::Gateway).unwrap();
            assert!(host.vault.0.borrow_mut().remove(&gateway.id).is_some());
        }
        assert!(host.start(IdentityMode::Disabled).is_err());
        assert!(host.start(IdentityMode::Auto).is_err());
        assert_eq!(host.vault.0.borrow().len(), 1);
    }
}

#[test]
fn remote_never_uses_an_owner_or_becomes_local() {
    let host = Host::new("remote");
    host.grant(false, true);
    assert!(host.start(IdentityMode::Local).is_err());
    host.provision();
    assert!(host.start(IdentityMode::Auto).unwrap().is_none());
    assert!(host.start(IdentityMode::Remote).unwrap().is_none());
    host.grant(true, true);
    assert!(host.start(IdentityMode::Auto).is_err());
    assert_eq!(host.vault.0.borrow().len(), 1);
    assert_eq!(fs::read_dir(&host.owner).unwrap().count(), 0);
}

#[test]
fn missing_malformed_or_misdirected_grant_never_authorizes_first_use() {
    let host = Host::new("reject");
    let file = host.root.join("host.json");
    let reject = || assert!(host.start(IdentityMode::Auto).is_err());
    reject();
    host.grant(true, false);
    reject();
    host.grant(true, true);
    assert!(
        launch(
            &host.root,
            &host.owner,
            IdentityMode::Auto,
            KeyStore::Auto,
            |_| Ok(&host.vault)
        )
        .is_err()
    );
    assert!(
        launch(
            &host.root,
            &host.home,
            IdentityMode::Auto,
            KeyStore::External,
            |_| Ok(&host.vault)
        )
        .is_err()
    );
    fs::set_permissions(&file, fs::Permissions::from_mode(0o644)).unwrap();
    reject();
    fs::set_permissions(&file, fs::Permissions::from_mode(0o600)).unwrap();
    fs::write(&file, b"{}").unwrap();
    reject();
    host.grant(true, true);
    let other = host.dir.join("other");
    fs::rename(&file, &other).unwrap();
    symlink(other, file).unwrap();
    reject();
    assert!(host.vault.0.borrow().is_empty());
    assert_eq!(fs::read_dir(&host.root).unwrap().count(), 1);
}
