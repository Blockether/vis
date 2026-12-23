use super::*;

#[test]
fn no_default_or_wildcard_group() {
    for group in [
        "",
        "*",
        "org.example.vis",
        "A123456789.*",
        "A123456789.",
        "A123456789.org..vis",
        "A123456789.org.vis\0",
    ] {
        assert_eq!(Platform::private_group(group).unwrap_err(), Locked);
    }
}

#[cfg(target_os = "macos")]
#[test]
fn lookup_and_creation_pin_the_same_group_without_calling_keychain() {
    use core_foundation::{base::TCFType, string::CFString};
    let name = "A123456789.org.example.vis";
    let platform = Platform::private_group(name).unwrap();
    // SAFETY: immutable CFString constant from Security.framework.
    let group =
        unsafe { CFString::wrap_under_get_rule(security_framework_sys::item::kSecAttrAccessGroup) };
    for request in [
        keychain::Request::Read,
        keychain::Request::Insert(&[42; 32]),
    ] {
        let query = keychain::query(&platform, SLOT, request);
        assert_eq!(
            query
                .get(&group)
                .downcast::<CFString>()
                .unwrap()
                .to_string(),
            name
        );
    }
}
use Protection::{Hardware, Software, Wrapped};
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicUsize, Ordering};
use vis_codec::lock::Lock;

const SLOT: Slot = Slot {
    owner: Custodian::Human,
    id: [7; 32],
};
const OS: Policy = Policy {
    ml_dsa65: Wrapped,
    ed25519: Wrapped,
};
#[derive(Default)]
struct Fake {
    reads: AtomicUsize,
    locked: AtomicBool,
    #[cfg(feature = "identity-bootstrap")]
    missing: AtomicBool,
    revision: AtomicU8,
    item: Lock<Option<Zeroizing<Vec<u8>>>>,
}
impl Vault for Fake {
    #[cfg(feature = "identity-bootstrap")]
    fn namespace(&self) -> &'static str {
        if self.missing.load(Ordering::SeqCst) {
            ""
        } else {
            "test-vault"
        }
    }
    fn find(&self, _: Slot) -> Result<Option<Item>, StoreError> {
        self.reads.fetch_add(1, Ordering::SeqCst);
        if self.locked.load(Ordering::SeqCst) {
            return Err(Locked);
        }
        self.item
            .lock()
            .as_ref()
            .map(|b| {
                Ok(Item {
                    key: WrappingKey::import(b.to_vec())?,
                    reference: Zeroizing::new(vec![self.revision.load(Ordering::SeqCst)]),
                })
            })
            .transpose()
    }
    fn insert(&self, _: Slot, bytes: &[u8]) -> Result<(), StoreError> {
        if self.locked.load(Ordering::SeqCst) {
            return Err(Locked);
        }
        let mut item = self.item.lock();
        if item.is_some() {
            return Err(StoreError::Conflict);
        }
        self.revision.fetch_add(1, Ordering::SeqCst);
        *item = Some(Zeroizing::new(bytes.to_vec()));
        Ok(())
    }
}

#[cfg(feature = "identity-bootstrap")]
#[test]
fn supervisor_restart_pins_generation_and_retires_access_outside_registry() {
    use crate::{
        KeyStore,
        identity_files::{
            LocalFiles,
            bootstrap::{ProtectionChange, ProtectionGrant, Slot as HostSlot, Startup},
        },
    };
    use Custodian::Gateway;
    use std::fs;
    use std::sync::atomic::Ordering;
    let scratch = || {
        crate::host::runtime::scratch::create("vis-protection-")
            .unwrap()
            .1
    };
    let home = scratch();
    let root = scratch();
    let files = LocalFiles::open(&home, Gateway).unwrap();
    let source = [1; 32];
    let before = {
        let key = WrappingKey::import(vec![7; 32]).unwrap();
        let secrets = Secrets::headless(Gateway, source, Policy::both(Software), &key).unwrap();
        Startup {
            home: &home,
            allow_first_use: true,
            gateway: HostSlot {
                files: &files,
                secrets: &secrets,
            },
            local: None,
        }
        .open(&home, KeyStore::External)
        .unwrap()
    };
    let backup = [
        "installation.intent",
        "identity.sealed",
        "installation.pins",
    ]
    .map(|name| (home.join(name), fs::read(home.join(name)).unwrap()));
    let vault = Fake::default();
    let bind = || {
        Secrets::bind(
            Slot {
                owner: Gateway,
                id: [2; 32],
            },
            OS,
            &vault,
        )
        .unwrap()
    };
    let launch = |secrets| Startup {
        home: &home,
        allow_first_use: false,
        gateway: HostSlot {
            files: &files,
            secrets,
        },
        local: None,
    };
    let plan = {
        let secrets = bind();
        secrets.provision().unwrap();
        let target = Startup {
            home: &home,
            allow_first_use: false,
            gateway: HostSlot {
                files: &files,
                secrets: &secrets,
            },
            local: None,
        };
        ProtectionChange {
            home: &home,
            previous: before,
            from: KeyStore::External,
            to: KeyStore::Platform,
            migration: None,
            target: target.protection_pins(KeyStore::Platform).unwrap(),
            generations: target.protection_generations(KeyStore::Platform).unwrap(),
        }
    };
    let supervisor = WrappingKey::import(vec![9; 32]).unwrap();
    let grant = || ProtectionGrant::open(&root).unwrap();
    let alias = ProtectionGrant::open(&home).unwrap();
    assert_eq!(
        alias.approve(&plan, &supervisor, vec![7; 32], &files),
        Err(StoreError::Conflict)
    );
    assert!(!home.join("protection.grant").exists());
    grant()
        .approve(&plan, &supervisor, vec![7; 32], &files)
        .unwrap();
    let secrets = bind();
    let target = launch(&secrets);
    assert_eq!(
        alias.migrate(&plan, &target, source, &supervisor),
        Err(StoreError::Conflict)
    );
    assert_eq!(alias.current(&plan, &target), Err(StoreError::Conflict));
    vault.revision.store(2, Ordering::SeqCst);
    assert_eq!(
        grant().migrate(&plan, &target, source, &supervisor),
        Err(StoreError::Conflict)
    );
    assert!(!home.join("identity.next").exists());
    vault.revision.store(1, Ordering::SeqCst);
    // Interrupt staging, cutover, then replacement of the supervisor credential.
    for index in [1, 3, 2] {
        let resumed = bind();
        let target = Startup {
            home: &home,
            allow_first_use: false,
            gateway: HostSlot {
                files: &files,
                secrets: &resumed,
            },
            local: None,
        };
        ProtectionGrant::interrupt_after(index);
        assert_eq!(
            grant().migrate(&plan, &target, source, &supervisor),
            Err(StoreError::Unreadable)
        );
        assert!(grant().current(&plan, &target).is_err());
    }
    let installed = grant()
        .migrate(&plan, &target, source, &supervisor)
        .unwrap();
    assert_eq!(installed.gateway, before.gateway);
    assert_eq!(
        grant().migrate(&plan, &target, source, &supervisor),
        Ok(installed)
    );
    assert_eq!(grant().current(&plan, &target), Ok(installed));
    // Consent to a provider change alone is not consent to weaker protection.
    {
        use crate::identity_files::bootstrap::{Permission, ProtectionHost};
        struct Ordinary;
        impl ProtectionHost for Ordinary {
            fn authorize(&mut self, _: &ProtectionChange<'_>) -> Result<Permission, StoreError> {
                Ok(Permission::Change)
            }
            fn retire(&mut self, _: &ProtectionChange<'_>) -> Result<(), StoreError> {
                panic!("a denied downgrade must not retire the platform item")
            }
        }
        let key = WrappingKey::import(vec![5; 32]).unwrap();
        let weaker = Secrets::headless(Gateway, [5; 32], Policy::both(Software), &key).unwrap();
        let weaker = Startup {
            home: &home,
            allow_first_use: false,
            gateway: HostSlot {
                files: &files,
                secrets: &weaker,
            },
            local: None,
        };
        let downgrade = ProtectionChange {
            home: &home,
            previous: installed,
            from: KeyStore::Platform,
            to: KeyStore::External,
            migration: None,
            target: weaker.protection_pins(KeyStore::External).unwrap(),
            generations: weaker.protection_generations(KeyStore::External).unwrap(),
        };
        assert_eq!(
            weaker.change_protection(&downgrade, Some(&target), &mut Ordinary),
            Err(StoreError::Conflict)
        );
        assert_eq!(grant().current(&plan, &target), Ok(installed));
    }
    assert_eq!(fs::read(root.join("protection.grant")).unwrap().len(), 32);
    for (path, data) in backup {
        fs::write(path, data).unwrap();
    }
    assert!(grant().current(&plan, &target).is_err());
    assert!(
        grant()
            .migrate(&plan, &target, source, &supervisor)
            .is_err()
    );
    assert!(
        grant()
            .approve(&plan, &supervisor, vec![7; 32], &files)
            .is_err()
    );
    for dir in [home, root] {
        fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
fn both_algorithms_must_match_the_selected_backend() {
    let platform = Platform::private_group("A123456789.org.example.vis").unwrap();
    let key = WrappingKey::import(vec![42; 32]).unwrap();
    for ml_dsa65 in [Hardware, Wrapped, Software] {
        for ed25519 in [Hardware, Wrapped, Software] {
            let policy = Policy { ml_dsa65, ed25519 };
            assert_eq!(
                Secrets::platform(&platform, SLOT.owner, SLOT.id, policy).is_ok(),
                policy == OS
            );
            let result = Secrets::headless(SLOT.owner, SLOT.id, policy, &key);
            assert_eq!(result.is_ok(), ml_dsa65 == Software && ed25519 == Software);
        }
    }
}

#[test]
fn headless_requires_the_explicit_key_and_exact_slot() {
    let key = WrappingKey::import(vec![42; 32]).unwrap();
    let policy = Policy {
        ml_dsa65: Software,
        ed25519: Software,
    };
    let s = Secrets::headless(SLOT.owner, SLOT.id, policy, &key).unwrap();
    assert_eq!(s.provision(), Err(Locked));
    let handle = s.lookup().unwrap().unwrap();
    let record = handle.wrap(vec![9; 64]).unwrap();
    s.validate(record.as_sealed(), &handle).unwrap();
    let other = WrappingKey::import(vec![43; 32]).unwrap();
    for wrong in [
        Secrets::headless(Custodian::Gateway, SLOT.id, policy, &key),
        Secrets::headless(SLOT.owner, [1; 32], policy, &key),
        Secrets::headless(SLOT.owner, SLOT.id, policy, &other),
    ] {
        let wrong = wrong.unwrap();
        assert_eq!(wrong.validate(record.as_sealed(), &handle), Err(Locked));
        assert!(
            wrong
                .lookup()
                .unwrap()
                .unwrap()
                .unlock(record.as_sealed())
                .is_err()
        );
    }
}

#[test]
fn locking_or_removing_the_item_invalidates_existing_handles() {
    let vault = Fake::default();
    let s = Secrets::bind(SLOT, OS, &vault).unwrap();
    assert!(s.lookup().unwrap().is_none());
    s.provision().unwrap();
    assert_eq!(s.provision(), Err(StoreError::Conflict));
    let handle = s.lookup().unwrap().unwrap();
    let record = handle.wrap(vec![17; 64]).unwrap();
    let sealed = record.as_sealed();
    s.validate(sealed, &handle).unwrap();
    vault.locked.store(true, Ordering::SeqCst);
    assert_eq!(s.lookup().unwrap_err(), Locked);
    assert_eq!(s.provision(), Err(Locked));
    assert_eq!(s.validate(sealed, &handle), Err(Locked));
    assert_eq!(handle.wrap(vec![1]).unwrap_err(), Locked);
    vault.locked.store(false, Ordering::SeqCst);
    assert_eq!(handle.unlock(sealed).unwrap().expose(), [17; 64]);
    let saved = vault.item.take().unwrap();
    vault.insert(SLOT, &saved).unwrap();
    assert_eq!(handle.protection(), Err(Locked));
    assert_eq!(handle.unlock(sealed).unwrap_err(), Locked);
    assert_eq!(handle.wrap(vec![9]).unwrap_err(), Locked);
    assert!(s.lookup().unwrap().unwrap().unlock(sealed).is_ok());
    vault.item.take();
    assert_eq!(handle.unlock(sealed).unwrap_err(), Locked);
    assert!(s.lookup().unwrap().is_none());
    s.provision().unwrap();
    assert_eq!(handle.wrap(vec![9]).unwrap_err(), Locked);
    assert!(s.lookup().unwrap().unwrap().wrap(vec![9]).is_ok());
}

#[cfg(feature = "identity-bootstrap")]
struct MutablePlatform<'a> {
    vault: &'a Fake,
    policy: Lock<Policy>,
}
#[cfg(feature = "identity-bootstrap")]
impl Provider for MutablePlatform<'_> {
    fn store(&self) -> (crate::KeyStore, &str) {
        self.vault.store()
    }
    fn policy(&self) -> Policy {
        self.policy.get()
    }
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError> {
        Ok(self.vault.find(slot)?.map(|item| -> Box<dyn Operation> {
            Box::new(Envelope(slot, item.key, self.policy(), item.reference))
        }))
    }
    fn provision(&self, slot: Slot) -> Result<(), StoreError> {
        self.vault.provision(slot)
    }
}

#[cfg(feature = "identity-bootstrap")]
#[test]
fn activation_denial_precedes_platform_access() {
    use crate::{
        KeyStore,
        identity_files::{
            LocalFiles,
            bootstrap::{
                Activation, ActivationHost, Installation, Slot as HostSlot, Startup, StoragePlan,
            },
        },
    };
    use std::{fs, os::unix::fs::DirBuilderExt, sync::atomic::Ordering};
    enum Consent {
        Cancel,
        Deny,
        Allow,
    }
    impl ActivationHost for Consent {
        fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
            assert!(plan.notice().contains("keychain"));
            match self {
                Self::Allow => Ok(()),
                Self::Deny => Err(StoreError::Conflict),
                // The host withdrew consent before returning approval.
                Self::Cancel => Err(Locked),
            }
        }
        fn stage(&mut self, _: Installation) -> Result<[u8; 32], StoreError> {
            Err(StoreError::Unreadable)
        }
        fn verify(&self, _: &Activation) -> Result<(), StoreError> {
            panic!("no migration")
        }
    }
    let home = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-consent-{}", std::process::id()));
    let human = home.join("human");
    for path in [&home, &human] {
        fs::DirBuilder::new().mode(0o700).create(path).unwrap();
    }
    let vault = Fake::default();
    let g = Secrets::bind(
        Slot {
            owner: Custodian::Gateway,
            ..SLOT
        },
        OS,
        &vault,
    )
    .unwrap();
    let second = Fake::default();
    let h = Secrets::bind(SLOT, OS, &second).unwrap();
    let host = Startup {
        home: &home,
        allow_first_use: true,
        gateway: HostSlot {
            files: &LocalFiles::open(&home, Custodian::Gateway).unwrap(),
            secrets: &g,
        },
        local: Some(HostSlot {
            files: &LocalFiles::open(&human, Custodian::Human).unwrap(),
            secrets: &h,
        }),
    };
    let activate = |mut answer| host.activate(&home, KeyStore::Platform, &mut answer);
    let clean = || {
        assert_eq!(fs::read_dir(&home).unwrap().count(), 1);
        assert_eq!(fs::read_dir(&human).unwrap().count(), 0);
        assert_eq!(
            (
                vault.revision.load(Ordering::SeqCst),
                second.revision.load(Ordering::SeqCst)
            ),
            (0, 0)
        );
        crate::unconfigured(crate::IdentityMode::Auto, KeyStore::Auto).unwrap();
    };
    assert_eq!(activate(Consent::Cancel), Err(Locked));
    clean();
    assert_eq!(activate(Consent::Deny), Err(StoreError::Conflict));
    clean();
    // Missing provider binding, not a missing item in a working vault.
    second.missing.store(true, Ordering::SeqCst);
    assert_eq!(activate(Consent::Allow), Err(Locked));
    clean();
    second.missing.store(false, Ordering::SeqCst);
    vault.locked.store(true, Ordering::SeqCst);
    assert_eq!(
        (
            vault.reads.load(Ordering::SeqCst),
            second.reads.load(Ordering::SeqCst)
        ),
        (0, 0)
    );
    assert_eq!(activate(Consent::Allow), Err(Locked));
    clean();
    assert_eq!(vault.reads.load(Ordering::SeqCst), 1);
    assert_eq!(fs::read_dir(&home).unwrap().count(), 1);
    vault.locked.store(false, Ordering::SeqCst);
    assert_eq!(activate(Consent::Allow), Err(StoreError::Unreadable));
    assert!(home.join("activation.pending").exists());
    assert!(!home.join("installation.pins").exists());
    let before = (
        vault.reads.load(Ordering::SeqCst),
        second.reads.load(Ordering::SeqCst),
    );
    crate::unconfigured(crate::IdentityMode::Auto, KeyStore::Auto).unwrap();
    assert_eq!(
        before,
        (
            vault.reads.load(Ordering::SeqCst),
            second.reads.load(Ordering::SeqCst)
        )
    );
    fs::remove_dir_all(home).unwrap();
}

#[cfg(feature = "identity-bootstrap")]
#[test]
fn platform_restart_never_replaces_or_adopts_an_item() {
    use crate::{
        KeyStore,
        identity_files::{
            LocalFiles,
            bootstrap::{Slot as HostSlot, Startup},
        },
    };
    use std::{fs, os::unix::fs::DirBuilderExt, sync::atomic::Ordering};
    let home = std::env::temp_dir()
        .canonicalize()
        .unwrap()
        .join(format!("vis-test-platform-{}", std::process::id()));
    fs::DirBuilder::new().mode(0o700).create(&home).unwrap();
    let slot = Slot {
        owner: Custodian::Gateway,
        ..SLOT
    };
    let vault = Fake::default();
    let files = LocalFiles::open(&home, slot.owner).unwrap();
    let open = |first, request, provider: &dyn Provider, policy| {
        let secrets = Secrets::bind(slot, policy, provider)?;
        Startup {
            home: &home,
            gateway: HostSlot {
                files: &files,
                secrets: &secrets,
            },
            local: None,
            allow_first_use: first,
        }
        .open(&home, request)
    };
    let backend = MutablePlatform {
        vault: &vault,
        policy: Lock::new(OS),
    };
    let platform = |first| open(first, KeyStore::Auto, &backend, backend.policy());
    assert!(platform(false).is_err());
    vault.locked.store(true, Ordering::SeqCst);
    assert_eq!(platform(true), Err(Locked));
    vault.locked.store(false, Ordering::SeqCst);
    vault.insert(slot, &[5; 32]).unwrap();
    assert_eq!(platform(true), Err(Locked));
    vault.item.take();
    assert_eq!(fs::read_dir(&home).unwrap().count(), 0);
    let first = open(true, KeyStore::Platform, &backend, OS).unwrap();
    let snapshot =
        || ["identity.sealed", "installation.pins"].map(|name| fs::read(home.join(name)).unwrap());
    let before = snapshot();
    // Fix the two policy bytes independently of provider selection.
    let encoded = [
        b"vis:identity:protection\0gate".as_slice(),
        &slot.id,
        &[2, 2],
        b"platform\0test-vault",
    ]
    .concat();
    assert_eq!(
        first.protection.gateway.as_slice(),
        ring::digest::digest(&ring::digest::SHA256, &encoded).as_ref()
    );
    for policy in [
        Policy::both(Software),
        Policy::both(Protection::HardwareWrapped),
    ] {
        backend.policy.set(policy);
        assert!(Secrets::bind(slot, policy, &backend).is_ok());
        assert_eq!(platform(true), Err(Locked));
        assert_eq!(vault.revision.load(Ordering::SeqCst), 2);
        assert_eq!(snapshot(), before);
    }
    backend.policy.set(OS);
    assert_eq!(platform(false), Ok(first));
    vault.locked.store(true, Ordering::SeqCst);
    assert_eq!(platform(true), Err(Locked));
    vault.locked.store(false, Ordering::SeqCst);
    let saved = vault.item.take().unwrap();
    assert_eq!(platform(true), Err(Locked));
    assert!(vault.item.lock().is_none());
    vault.item.replace(Some(Zeroizing::new(vec![1])));
    assert!(platform(false).is_err());
    vault.item.replace(Some(saved.clone()));
    assert_eq!(platform(false), Ok(first));
    let key = WrappingKey::import(saved.to_vec()).unwrap();
    assert_eq!(
        open(true, KeyStore::Auto, &key, Policy::both(Software)),
        Err(StoreError::Conflict)
    );
    vault.item.take();
    vault.insert(slot, &saved).unwrap();
    assert_eq!(platform(true), Err(StoreError::Conflict));
    assert_eq!(before, snapshot());
    fs::remove_dir_all(&home).unwrap();
}

// Model the operation boundary, not a hardware security guarantee.
struct Device {
    policy: Lock<Policy>,
    actual: Lock<Policy>,
    generation: AtomicU8,
    saved: Lock<Option<Sample>>,
}
struct Sample {
    id: Vec<u8>,
    plain: Zeroizing<Vec<u8>>,
    generation: u8,
}
struct Session<'a> {
    device: &'a Device,
    policy: Policy,
    generation: u8,
}
impl Operation for Session<'_> {
    fn identity(&self) -> Result<(Policy, [u8; 32]), StoreError> {
        Ok((self.policy, [self.generation; 32]))
    }
    fn seal(&self, plain: Zeroizing<Vec<u8>>) -> Result<Vec<u8>, StoreError> {
        let mut id = vec![0; 32];
        getrandom::fill(&mut id).map_err(|_| StoreError::EntropyUnavailable)?;
        self.device.saved.replace(Some(Sample {
            id: id.clone(),
            plain,
            generation: self.generation,
        }));
        Ok(id)
    }
    fn open(&self, record: &Sealed) -> Result<Zeroizing<Vec<u8>>, StoreError> {
        self.device
            .saved
            .lock()
            .as_ref()
            .filter(|s| s.generation == self.generation && s.id == record.ciphertext())
            .map(|s| s.plain.clone())
            .ok_or(Locked)
    }
}
impl Provider for Device {
    #[cfg(feature = "identity-bootstrap")]
    fn store(&self) -> (crate::KeyStore, &str) {
        (crate::KeyStore::Hardware, "device")
    }
    fn policy(&self) -> Policy {
        self.policy.get()
    }
    fn resolve(&self, slot: Slot) -> Result<Option<Box<dyn Operation + '_>>, StoreError> {
        if slot.owner.tag() != SLOT.owner.tag() || slot.id != SLOT.id {
            return Err(Locked);
        }
        Ok(Some(Box::new(Session {
            device: self,
            policy: self.actual.get(),
            generation: self.generation.load(Ordering::SeqCst),
        })))
    }
}

#[test]
fn device_wrapping_is_not_native_signing_and_cannot_downgrade() {
    let level = Policy::both(Protection::HardwareWrapped);
    let device = Device {
        policy: Lock::new(level),
        actual: Lock::new(level),
        generation: AtomicU8::new(11),
        saved: Lock::default(),
    };
    let store = Secrets::bind(SLOT, level, &device).unwrap();
    let handle = store.lookup().unwrap().unwrap();
    assert_eq!(handle.protection(), Ok(level));
    assert_eq!(handle.wrap(vec![]).unwrap_err(), StoreError::Corrupt);
    let record = handle.wrap(vec![9; 64]).unwrap();
    let sealed = record.as_sealed();
    store.validate(sealed, &handle).unwrap();
    assert_eq!(handle.unlock(sealed).unwrap().expose(), [9; 64]);
    for wrong in [
        Slot {
            owner: Custodian::Gateway,
            ..SLOT
        },
        Slot {
            id: [8; 32],
            ..SLOT
        },
    ] {
        assert_eq!(
            Secrets::bind(wrong, level, &device)
                .unwrap()
                .lookup()
                .unwrap_err(),
            Locked
        );
    }
    let other = Secrets::bind(SLOT, level, &device).unwrap();
    assert_eq!(other.validate(sealed, &handle), Err(Locked));
    for policy in [
        OS,
        Policy::both(Software),
        Policy::both(Hardware),
        Policy {
            ml_dsa65: Hardware,
            ed25519: Wrapped,
        },
        Policy {
            ml_dsa65: level.ml_dsa65,
            ed25519: Software,
        },
        Policy {
            ml_dsa65: Software,
            ed25519: level.ed25519,
        },
    ] {
        device.policy.set(level);
        device.actual.set(policy);
        assert_eq!(store.lookup().unwrap_err(), Locked);
        assert_eq!(handle.protection(), Err(Locked));
        assert_eq!(handle.wrap(vec![1]).unwrap_err(), Locked);
        assert_eq!(handle.unlock(sealed).unwrap_err(), Locked);
        device.actual.set(level);
        device.policy.set(policy);
        assert_eq!(handle.protection(), Err(Locked));
        assert_eq!(handle.wrap(vec![1]).unwrap_err(), Locked);
        assert_eq!(handle.unlock(sealed).unwrap_err(), Locked);
        assert_eq!(store.lookup().unwrap_err(), Locked);
        assert_eq!(Secrets::bind(SLOT, level, &device).unwrap_err(), Locked);
        if policy.ml_dsa65 == Hardware {
            assert_eq!(Secrets::bind(SLOT, policy, &device).unwrap_err(), Locked);
        }
    }
    device.policy.set(level);
    device.generation.store(12, Ordering::SeqCst);
    assert_eq!(handle.protection(), Err(Locked));
    assert_eq!(handle.wrap(vec![2]).unwrap_err(), Locked);
    assert_eq!(handle.unlock(sealed).unwrap_err(), Locked);
    let fresh = store.lookup().unwrap().unwrap();
    assert!(fresh.unlock(sealed).is_err());
    assert!(fresh.wrap(vec![2]).is_ok());
}
