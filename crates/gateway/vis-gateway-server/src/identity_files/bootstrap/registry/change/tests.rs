use super::*;
use crate::identity_files::{
    Custodian::Gateway,
    WrappingKey,
    protection::{Passphrase, Policy, Protection, Secrets},
};
use std::fs;
// Each test sets the failure of its own thread.
thread_local! { static STOP: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) }; }
pub(super) fn interrupt() -> Result<(), StoreError> {
    if let Some(n) = STOP.get() {
        STOP.set(n.checked_sub(1));
        if n == 0 {
            return Err(Unreadable);
        }
    }
    Ok(())
}

impl ProtectionGrant {
    pub(crate) fn interrupt_after(index: usize) {
        STOP.set(Some(index));
    }
}

const SOFTWARE: Policy = Policy {
    ml_dsa65: Protection::Software,
    ed25519: Protection::Software,
};
#[derive(Default)]
struct Host {
    deny: bool,
    fail_retire: bool,
    retired: bool,
}
impl ProtectionHost for Host {
    fn authorize(&mut self, _: &ProtectionChange<'_>) -> Result<Permission, StoreError> {
        if self.deny {
            Err(Conflict)
        } else {
            Ok(Permission::Change)
        }
    }
    fn activation(&self) -> Option<&dyn ActivationHost> {
        Some(self)
    }
    fn retire(&mut self, _: &ProtectionChange<'_>) -> Result<(), StoreError> {
        if self.fail_retire {
            return Err(Unreadable);
        }
        self.retired = true;
        Ok(())
    }
}

impl ActivationHost for Host {
    fn authorize(&mut self, _: &super::super::StoragePlan<'_>) -> Result<(), StoreError> {
        Ok(())
    }
    fn stage(&mut self, _: Installation) -> Result<[u8; 32], StoreError> {
        Ok([8; 32])
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        if activation.migration != [8; 32] {
            return Err(Corrupt);
        }
        Ok(())
    }
}

fn remote<'a>(home: &'a Path, files: &'a LocalFiles, secrets: &'a Secrets<'a>) -> Startup<'a> {
    Startup {
        home,
        gateway: Slot { files, secrets },
        local: None,
        allow_first_use: true,
    }
}

#[test]
fn denied_then_interrupted_retirement_never_restores_source() {
    let (_, root) = crate::host::runtime::scratch::create("vis-change-").unwrap();
    let files = LocalFiles::open(&root, Gateway).unwrap();
    let key = WrappingKey::import(vec![1; 32]).unwrap();
    let source = Secrets::headless(Gateway, [1; 32], SOFTWARE, &key).unwrap();
    let old = remote(&root, &files, &source);
    let before = old.open(&root, KeyStore::External).unwrap();
    old.invite_owner(&root).unwrap();
    let ownership = || fs::read(root.join("installation.owner")).unwrap();
    let saved = ownership();
    let password = || b"test unlock only".to_vec();
    let fresh = Passphrase::fresh(Gateway, [2; 32], &mut password()).unwrap();
    let secrets = fresh.secrets(SOFTWARE).unwrap();
    secrets.provision().unwrap();
    let target = remote(&root, &files, &secrets);
    let change = ProtectionChange {
        home: &root,
        previous: before,
        from: KeyStore::External,
        to: KeyStore::Passphrase,
        migration: None,
        generations: target.protection_generations(KeyStore::Passphrase).unwrap(),
        target: ProtectionPins::select(&target.gateway, None, KeyStore::Passphrase).unwrap(),
    };
    let mut host = Host {
        deny: true,
        ..Default::default()
    };
    assert_eq!(
        target.change_protection(&change, Some(&old), &mut host),
        Err(Conflict)
    );
    assert_eq!(old.open(&root, KeyStore::Auto), Ok(before));
    assert!(!root.join("identity.next").exists());
    host.deny = false;
    // Abandon an approved attempt before cutover, then approve another key
    // generation under the same provider and slot.
    let abandoned = Passphrase::fresh(Gateway, [2; 32], &mut password()).unwrap();
    let other = abandoned.secrets(SOFTWARE).unwrap();
    other.provision().unwrap();
    let stale = remote(&root, &files, &other);
    let prior = ProtectionChange {
        generations: stale.protection_generations(KeyStore::Passphrase).unwrap(),
        ..change
    };
    assert_ne!(prior.generations, change.generations);
    STOP.set(Some(1));
    assert_eq!(
        stale.change_protection(&prior, Some(&old), &mut host),
        Err(Unreadable)
    );
    assert!(root.join("identity.next").is_file());
    assert_eq!(old.open(&root, KeyStore::Auto), Ok(before));
    host.fail_retire = true;
    assert_eq!(
        target.change_protection(&change, Some(&old), &mut host),
        Err(Unreadable)
    );
    assert!(old.open(&root, KeyStore::Auto).is_err());
    assert!(target.open(&root, KeyStore::Auto).is_err());
    let reopened = LocalFiles::open(&root, Gateway).unwrap();
    let record = reopened.protection_target().unwrap();
    let unlocked = Passphrase::unlock(Gateway, [2; 32], &mut password(), &record).unwrap();
    let next = unlocked.secrets(SOFTWARE).unwrap();
    let restart = remote(&root, &reopened, &next);
    host.fail_retire = false;
    let after = restart.change_protection(&change, None, &mut host).unwrap();
    assert!(host.retired);
    assert_eq!(after.gateway, before.gateway);
    assert_eq!(after.protection, change.target);
    assert_eq!(restart.open(&root, KeyStore::Auto), Ok(after));
    assert!(old.open(&root, KeyStore::Auto).is_err());
    assert!(restart.invite_owner(&root).is_err());
    assert_eq!(ownership(), saved);
    fs::remove_dir_all(root).unwrap();
}

struct Resume {
    committed: bool,
    salts: [[u8; 16]; 2],
    generations: ProtectionPins,
}
fn pair<T>(
    root: &Path,
    recovery: Option<Resume>,
    run: impl FnOnce(&Startup<'_>, &Startup<'_>, Option<[[u8; 16]; 2]>) -> T,
) -> T {
    use crate::identity_files::Custodian::Human;
    let g = LocalFiles::open(root, Gateway).unwrap();
    let h = LocalFiles::open(&root.join("owner"), Human).unwrap();
    let a = WrappingKey::import(vec![1; 32]).unwrap();
    let b = WrappingKey::import(vec![2; 32]).unwrap();
    let old_g = Secrets::headless(Gateway, [1; 32], SOFTWARE, &a).unwrap();
    let old_h = Secrets::headless(Human, [2; 32], SOFTWARE, &b).unwrap();
    let derive = |files: &LocalFiles, owner, id: u8| {
        let mut password = [id; 24];
        if let Some(saved) = &recovery {
            if saved.committed || files.load_named(NEXT).unwrap().is_some() {
                Passphrase::unlock(
                    owner,
                    [id; 32],
                    &mut password,
                    &files.protection_target().unwrap(),
                )
            } else {
                let (salt, expected) = match owner {
                    Gateway => (saved.salts[0], saved.generations.gateway),
                    Human => (saved.salts[1], saved.generations.owner.unwrap()),
                };
                Passphrase::resume_change(owner, [id; 32], &mut password, salt, &expected)
            }
        } else {
            Passphrase::fresh(owner, [id; 32], &mut password)
        }
        .unwrap()
    };
    let new_g = derive(&g, Gateway, 3);
    let new_h = derive(&h, Human, 4);
    let gs = new_g.secrets(SOFTWARE).unwrap();
    let hs = new_h.secrets(SOFTWARE).unwrap();
    let salts = recovery.is_none().then(|| {
        gs.provision().unwrap();
        hs.provision().unwrap();
        [new_g.change_salt().unwrap(), new_h.change_salt().unwrap()]
    });
    let old = Startup {
        local: Some(Slot {
            files: &h,
            secrets: &old_h,
        }),
        ..remote(root, &g, &old_g)
    };
    let new = Startup {
        local: Some(Slot {
            files: &h,
            secrets: &hs,
        }),
        ..remote(root, &g, &gs)
    };
    run(&old, &new, salts)
}

#[test]
fn activated_pair_restarts_at_each_publication_boundary() {
    use std::os::unix::fs::DirBuilderExt;
    // Provision, stage each record, verify, commit, two file and two intent
    // replacements, activation binding, retirement, and final acknowledgement.
    for cut in 0..12 {
        let (_, root) = crate::host::runtime::scratch::create("vis-change-pair-").unwrap();
        fs::DirBuilder::new()
            .mode(0o700)
            .create(root.join("owner"))
            .unwrap();
        let mut host = Host::default();
        let (original, plan, salts) = pair(&root, None, |old, new, salts| {
            let active = old.activate(&root, KeyStore::External, &mut host).unwrap();
            let target = new.protection_pins(KeyStore::Passphrase).unwrap();
            let plan = ProtectionChange {
                home: &root,
                previous: active.installation,
                from: KeyStore::External,
                to: KeyStore::Passphrase,
                target,
                generations: new.protection_generations(KeyStore::Passphrase).unwrap(),
                migration: Some(active.migration),
            };
            STOP.set(Some(cut));
            assert_eq!(
                new.change_protection(&plan, Some(old), &mut host),
                Err(Unreadable),
                "cut {cut}"
            );
            assert_eq!(STOP.get(), None);
            assert_eq!(host.retired, cut >= 10);
            (active, plan, salts.unwrap())
        });
        let resume = Resume {
            committed: cut >= 4,
            salts,
            generations: plan.generations,
        };
        pair(&root, Some(resume), |old, new, _| {
            assert_eq!(
                new.protection_generations(KeyStore::Passphrase).unwrap(),
                plan.generations
            );
            assert_eq!(old.activated(&root, &host).is_ok(), cut < 4);
            assert_eq!(new.activated(&root, &host).is_ok(), cut == 11);
            assert_eq!(
                new.change_protection(&plan, (cut < 4).then_some(old), &mut host),
                Ok(plan.installation())
            );
            assert!(host.retired);
            assert_eq!(
                new.activated(&root, &host),
                Ok(Activation {
                    installation: plan.installation(),
                    migration: original.migration
                })
            );
            assert!(old.activated(&root, &host).is_err());
            assert!(new.open(&root, KeyStore::Auto).is_err());
        });
        fs::remove_dir_all(root).unwrap();
    }
}

#[test]
fn two_authorized_changes_publish_only_one_target() {
    let (_, root) = crate::host::runtime::scratch::create("vis-change-race-").unwrap();
    let files = LocalFiles::open(&root, Gateway).unwrap();
    let mut password = [1; 32];
    let fresh = Passphrase::fresh(Gateway, [1; 32], &mut password).unwrap();
    let secret = fresh.secrets(SOFTWARE).unwrap();
    let before = remote(&root, &files, &secret)
        .open(&root, KeyStore::Passphrase)
        .unwrap();
    let barrier = std::sync::Barrier::new(2);
    let compete = |id: u8| {
        let files = LocalFiles::open(&root, Gateway).unwrap();
        let unlocked = Passphrase::unlock(
            Gateway,
            [1; 32],
            &mut [1; 32],
            &files.load().unwrap().unwrap(),
        )
        .unwrap();
        let source = unlocked.secrets(SOFTWARE).unwrap();
        let old = remote(&root, &files, &source);
        let key = WrappingKey::import(vec![id; 32]).unwrap();
        let secret = Secrets::headless(Gateway, [id; 32], SOFTWARE, &key).unwrap();
        let new = remote(&root, &files, &secret);
        let plan = ProtectionChange {
            home: &root,
            previous: before,
            from: KeyStore::Passphrase,
            to: KeyStore::External,
            target: new.protection_pins(KeyStore::External).unwrap(),
            generations: new.protection_generations(KeyStore::External).unwrap(),
            migration: None,
        };
        barrier.wait();
        let mut host = Host::default();
        let won = new.change_protection(&plan, Some(&old), &mut host).is_ok();
        assert_eq!(won, host.retired);
        assert_eq!(new.open(&root, KeyStore::External).is_ok(), won);
        assert!(old.open(&root, KeyStore::Passphrase).is_err());
        won
    };
    std::thread::scope(|s| {
        let other = s.spawn(|| compete(3));
        assert_ne!(compete(2), other.join().unwrap());
    });
    fs::remove_dir_all(root).unwrap();
}
