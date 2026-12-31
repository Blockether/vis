pub(super) mod contract;
mod local;
pub(super) mod operator;
pub(super) use local::activation::{
    redirected_activation, terminal_activation, terminal_operator, terminal_recovery,
};
mod site;
mod unattended;
use super::super::{Item, WrappingKey};
use super::*;
use std::{
    collections::BTreeMap,
    fs::{self, File},
    io::Write,
    os::unix::fs::{DirBuilderExt, OpenOptionsExt, PermissionsExt, symlink},
};
use vis_codec::lock::Lock;
use zeroize::Zeroizing;

// Only the platform item store is simulated. The locks, grants, encrypted
// records, signing keys and durable installation pins are real.
#[derive(Default)]
struct Memory(Lock<BTreeMap<[u8; 32], Zeroizing<Vec<u8>>>>);
impl Vault for &Memory {
    fn namespace(&self) -> &'static str {
        "test-platform"
    }
    fn require_absent(&self, slot: Slot) -> Result<(), StoreError> {
        if self.0.lock().contains_key(&slot.id) {
            return Err(StoreError::Locked);
        }
        Ok(())
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError> {
        self.0
            .lock()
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
        let mut items = self.0.lock();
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
            home: dir.join(".vis"),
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

#[tokio::test(flavor = "current_thread")]
async fn remote_passphrase_requires_explicit_enrollment_and_reopens_the_same_owner_invitation() {
    let _turn = crate::server::identity::alone().await;
    use crate::client_proof::site::Installation;
    let host = Host::new("remote-passphrase");
    host.grant(false, true);
    let input = || zeroize::Zeroizing::new(b"test-only passphrase".to_vec());
    let invite = || password::invite(&host.root, &host.home, input());
    let unlock = |password| password::unlock(&host.root, &host.home, password);
    assert!(invite().is_err());
    let file = host.root.join("host.json");
    let grant = std::fs::read_to_string(&file).unwrap();
    std::fs::write(
        &file,
        grant.replace("A123456789.org.example.vis", "passphrase"),
    )
    .unwrap();
    assert!(unlock(input()).is_err());
    assert!(!host.root.join("identity.sealed").exists());
    let link = invite().unwrap();
    let secret = link.split_once('#').unwrap().1;
    let bytes = std::array::from_fn(|i| u8::from_str_radix(&secret[i * 2..i * 2 + 2], 16).unwrap());
    assert!(unlock(zeroize::Zeroizing::new(b"wrong".to_vec())).is_err());
    let installation = unlock(input()).unwrap();
    installation.invited(&bytes).unwrap();
    use crate::client_proof::enrollment::{ClientPurpose, Surface, Target};
    let gateway = installation.pinned_gateway(&host.home).unwrap();
    let target = Target {
        gateway,
        human: gateway,
        client: gateway,
        surface: Surface::Browser,
        client_purpose: ClientPurpose::Interactive,
    };
    let id = crate::client_proof::portal::hex(gateway.as_bytes());
    let approve = |group: &str, name: &str| {
        let data = serde_json::json!({"home":host.home,"group":group,"installation":name,
        "mode":"remote","allow_first_use":false,"folders":[{
            "gateway":id,"human":id,"client":id,"scope":"scoped",
            "root":host.dir,"device":1,"inode":1
        }]});
        fs::write(&file, serde_json::to_vec(&data).unwrap()).unwrap();
    };
    approve("passphrase", "test");
    assert!(installation.folders(target).is_ok());
    approve("passphrase", "different");
    assert!(installation.folders(target).is_err());
    approve("A123456789.org.example.vis", "test");
    assert!(installation.folders(target).is_err());
    approve("passphrase", "test");
    let site = crate::client_proof::site::Site::open(installation, &host.root).unwrap();
    assert!(!site.claimed());
    use crate::client_proof::portal::Portal;
    assert_eq!(site.pinned_gateway(&host.home).unwrap(), site.gateway());
    assert!(site.pinned_gateway(&host.root).is_err());
    // A runtime error after unlock must release the provider before CLI exit.
    use crate::server::identity;
    identity::install(Box::new(site));
    let failed = || {
        let _portal = identity::PortalGuard;
        assert!(identity::accepts("/v1/identity/session"));
        Err::<(), _>(std::io::Error::other("runtime unavailable"))
    };
    assert!(failed().is_err());
    assert!(!identity::accepts("/v1/identity/session"));
    assert!(host.start(IdentityMode::Remote).is_err());
    std::fs::write(file, grant).unwrap();
    assert!(unlock(input()).is_err());
}

#[test]
fn solo_owner_rechecks_both_slots_without_unlocking_or_enrolling() {
    use crate::client_proof::authority::picker::Membership;
    use vis_gateway_core::membership::Role;
    let host = Host::new("solo-owner");
    host.grant(true, true);
    let bind = || solo::SoloOwner::bind(&host.root, &host.home, |_| Ok(&host.vault));
    assert!(solo::open(&host.home).is_err());
    assert!(bind().is_err());
    assert!(!host.root.join("installation.pins").exists());
    host.provision();
    let pair = with_host(
        &host.root,
        &host.home,
        |_| Ok(&host.vault),
        |s| s.open(&host.home, KeyStore::Auto),
    )
    .unwrap();
    let owner = pair.owner.unwrap();
    let source = bind().unwrap();
    let check = || source.current(pair.gateway, owner, |role, _| Ok(role));
    assert_eq!(check().unwrap(), Role::Owner);
    assert!(source.current::<()>(owner, owner, |_, _| panic!()).is_err());
    assert!(
        source
            .current::<()>(pair.gateway, pair.gateway, |_, _| panic!())
            .is_err()
    );
    for path in [&host.root, &host.owner] {
        let lock = File::open(path).unwrap();
        lock.try_lock().unwrap();
        assert!(check().is_err());
        drop(lock);
        source
            .current(pair.gateway, owner, |_, _| {
                assert!(File::open(path).unwrap().try_lock().is_err());
                Ok(())
            })
            .unwrap();
    }
    // Identical records at the same path do not restore the original directory.
    for path in [&host.home, &host.root, &host.owner] {
        let saved = host.dir.join("saved");
        fs::rename(path, &saved).unwrap();
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
        for entry in fs::read_dir(&saved).unwrap() {
            let entry = entry.unwrap();
            fs::copy(entry.path(), path.join(entry.file_name())).unwrap();
        }
        assert!(check().is_err(), "replacement accepted: {path:?}");
        fs::remove_dir_all(path).unwrap();
        fs::rename(&saved, path).unwrap();
        assert_eq!(check().unwrap(), Role::Owner);
    }
    let slots: Vec<_> = host.vault.0.lock().keys().copied().collect();
    assert_eq!(slots.len(), 2);
    for id in slots {
        let saved = host.vault.0.lock().remove(&id).unwrap();
        assert!(check().is_err());
        let mut changed = saved.clone();
        *changed.last_mut().unwrap() ^= 1;
        host.vault.0.lock().insert(id, changed);
        assert!(check().is_err());
        host.vault.0.lock().insert(id, saved);
    }
    assert_eq!(check().unwrap(), Role::Owner);
    for path in [
        host.root.join("installation.pins"),
        host.owner.join("installation.intent"),
        host.root.join("identity.sealed"),
        host.owner.join("identity.sealed"),
    ] {
        let bytes = fs::read(&path).unwrap();
        let mut modified = bytes.clone();
        modified[0] ^= 1;
        fs::write(&path, modified).unwrap();
        assert!(check().is_err());
        fs::write(&path, bytes).unwrap();
    }
    fs::remove_file(host.root.join("installation.pins")).unwrap();
    assert!(check().is_err());
    assert!(!host.root.join("installation.pins").exists());
}

#[test]
fn solo_owner_rejects_retargeted_host_even_with_matching_intents() {
    use crate::client_proof::authority::picker::Membership;
    let host = Host::new("solo-retarget");
    host.grant(true, true);
    host.provision();
    let pair = with_host(
        &host.root,
        &host.home,
        |_| Ok(&host.vault),
        |s| s.open(&host.home, KeyStore::Auto),
    )
    .unwrap();
    let source = solo::SoloOwner::bind(&host.root, &host.home, |_| Ok(&host.vault)).unwrap();
    let path = host.root.join("host.json");
    let mut config: serde_json::Value = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
    config["installation"] = "different".into();
    fs::write(path, serde_json::to_vec(&config).unwrap()).unwrap();
    with_host(
        &host.root,
        &host.home,
        |_| Ok(&host.vault),
        |s| {
            for (root, slot) in [
                (&host.root, &s.gateway),
                (&host.owner, s.local.as_ref().unwrap()),
            ] {
                fs::write(
                    root.join("installation.intent"),
                    slot.secrets.pin(KeyStore::Auto)?,
                )
                .unwrap();
            }
            Ok(())
        },
    )
    .unwrap();
    assert!(
        source
            .current(pair.gateway, pair.owner.unwrap(), |_, _| Ok(()))
            .is_err()
    );
}

#[test]
fn solo_owner_never_treats_an_unclaimed_remote_as_owned() {
    let host = Host::new("solo-remote");
    host.grant(false, true);
    host.provision();
    let bind = || solo::SoloOwner::bind(&host.root, &host.home, |_| Ok(&host.vault));
    assert!(bind().is_err());
    let invitation = with_host(
        &host.root,
        &host.home,
        |_| Ok(&host.vault),
        |s| s.invite_owner(&host.home),
    )
    .unwrap();
    assert!(bind().is_err());
    use crate::client_proof::authority::picker::Membership;
    let (gateway, human) = with_host(
        &host.root,
        &host.home,
        |_| Ok(&host.vault),
        |s| {
            let gateway = s.open(&host.home, KeyStore::Auto)?.gateway;
            let human =
                crate::client_proof::tests::claim_test_owner(&s, gateway, invitation.expose());
            Ok((gateway, human))
        },
    )
    .unwrap();
    let source = bind().unwrap();
    let check = || source.current(gateway, human, |role, _| Ok(role));
    assert_eq!(check().unwrap(), vis_gateway_core::membership::Role::Owner);
    fs::rename(
        host.root.join("installation.owner"),
        host.root.join("installation.owner.next"),
    )
    .unwrap();
    assert!(check().is_err());
    assert!(bind().is_err());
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
        assert_eq!(host.vault.0.lock().len(), 2);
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
            assert!(host.vault.0.lock().remove(&gateway.id).is_some());
        }
        assert!(host.start(IdentityMode::Disabled).is_err());
        assert!(host.start(IdentityMode::Auto).is_err());
        assert_eq!(host.vault.0.lock().len(), 1);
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
    assert_eq!(host.vault.0.lock().len(), 1);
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
    assert!(host.vault.0.lock().is_empty());
    assert_eq!(fs::read_dir(&host.root).unwrap().count(), 1);
}
