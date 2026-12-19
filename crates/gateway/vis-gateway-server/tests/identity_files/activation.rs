use super::*;
use StoreError::{Corrupt, Locked};
use std::{path::Path, sync::Barrier};
use vis_gateway_server::IdentityMode;
use vis_gateway_server::identity_files::bootstrap::{Activation, ActivationHost, StoragePlan};

// Only the trusted migration port is simulated. Real encrypted slots, locks,
// owner verification and the publication record survive reopening the host.
struct Host<'a> {
    root: &'a Path,
    deny: bool,
    interrupt: bool,
    corrupt: bool,
    stages: usize,
}

impl<'a> Host<'a> {
    fn new(g: &'a Home) -> Self {
        Self {
            root: &g.0,
            deny: false,
            interrupt: false,
            corrupt: false,
            stages: 0,
        }
    }
}

fn snapshot(pair: Installation) -> Vec<u8> {
    let mut bytes = pair.gateway.as_bytes().to_vec();
    bytes.extend_from_slice(pair.owner.unwrap().as_bytes());
    bytes
}

impl ActivationHost for Host<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.home, self.root);
        assert_eq!(plan.store, KeyStore::External);
        assert!(plan.notice().contains("external"));
        assert_ne!(plan.slots.owner.unwrap(), plan.slots.gateway);
        if self.deny {
            return Err(Locked);
        }
        Ok(())
    }
    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        self.stages += 1;
        assert!(!self.root.join("installation.pins").exists());
        let file = self.root.join("staged");
        if !file.exists() {
            fs::write(&file, snapshot(pair)).unwrap();
        }
        if self.interrupt {
            return Err(Locked);
        }
        if self.corrupt {
            fs::write(self.root.join("identity.sealed"), b"corrupt").unwrap();
        }
        Ok([42; 32])
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        if activation.migration != [42; 32]
            || fs::read(self.root.join("staged")).unwrap() != snapshot(activation.installation)
        {
            return Err(Corrupt);
        }
        Ok(())
    }
}

fn activate(g: &Home, h: &Home, host: &mut Host<'_>) -> Result<Activation, StoreError> {
    with_host(g, Some(h), true, |s| {
        s.activate(&g.0, KeyStore::External, host)
    })
}

#[test]
fn reject_shared_external_key_before_creating_slots() {
    let g = Home::new("shared-g");
    let h = Home::new("shared-h");
    let mut host = Host::new(&g);
    let shared = key(1);
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let human = Secrets::headless(Human, [2; 32], policy, &shared).unwrap();
    let result = with_host(&g, Some(&h), true, |s| {
        let local = Some(Slot {
            files: s.local.unwrap().files,
            secrets: &human,
        });
        Startup { local, ..s }.activate(&g.0, KeyStore::External, &mut host)
    });
    assert!(result.is_err());
    for slot in [&g, &h] {
        assert_eq!(fs::read_dir(&slot.0).unwrap().count(), 0);
    }
}

#[test]
fn no_implicit_consent_or_remote_owner() {
    let g = Home::new("no-consent-g");
    let h = Home::new("no-consent-h");
    let mut host = Host::new(&g);
    for (local, first, store) in [
        (true, true, KeyStore::Auto),
        (false, true, KeyStore::External),
        (true, false, KeyStore::External),
        (true, true, KeyStore::Platform),
    ] {
        assert!(
            with_host(&g, local.then_some(&h), first, |s| s
                .activate(&g.0, store, &mut host))
            .is_err()
        );
    }
    host.deny = true;
    assert_eq!(activate(&g, &h, &mut host), Err(Locked));
    assert_eq!(host.stages, 0);
    for slot in [&g, &h] {
        assert_eq!(fs::read_dir(&slot.0).unwrap().count(), 0);
    }
}

#[test]
fn explicit_retry_reuses_both_slots_without_granting_pending_authority() {
    let g = Home::new("activation-g");
    let h = Home::new("activation-h");
    let legacy = g.0.join("legacy");
    fs::write(&legacy, b"untouched").unwrap();
    let mut host = Host::new(&g);
    host.interrupt = true;
    assert_eq!(activate(&g, &h, &mut host), Err(Locked));
    let pins = g.0.join("installation.pins");
    assert!(!pins.exists());
    let records = || [&g, &h].map(|s| fs::read(s.0.join("identity.sealed")).unwrap());
    let before = records();
    with_host(&g, Some(&h), true, |s| {
        assert!(s.activated(&g.0, &host).is_err());
        assert!(s.installation_owner(&g.0).is_err());
        for mode in [IdentityMode::Disabled, IdentityMode::Auto] {
            assert!(s.start(&g.0, mode, KeyStore::Auto).is_err());
        }
        Ok(())
    })
    .unwrap();
    let mut retry = Host::new(&g);
    let committed = activate(&g, &h, &mut retry).unwrap();
    let saved = fs::read(&pins).unwrap();
    let reopen = || with_host(&g, Some(&h), false, |s| s.activated(&g.0, &host));
    assert_eq!(reopen(), Ok(committed));
    assert_eq!(activate(&g, &h, &mut retry), Ok(committed));
    assert_eq!(retry.stages, 1);
    assert_eq!(before, records());
    assert_eq!(fs::read(&legacy).unwrap(), b"untouched");
    assert!(disk(&g, Some(&h), true).is_err());
    fs::write(g.0.join("staged"), b"different owner").unwrap();
    assert_eq!(reopen(), Err(Corrupt));
    assert!(activate(&g, &h, &mut retry).is_err());
    assert_eq!(fs::read(&pins).unwrap(), saved);
    fs::write(&pins, b"broken").unwrap();
    assert!(reopen().is_err());
    assert!(activate(&g, &h, &mut retry).is_err());
    assert_eq!(retry.stages, 1);
}

#[test]
fn change_during_staging_prevents_publication() {
    let g = Home::new("changed-g");
    let h = Home::new("changed-h");
    let mut host = Host::new(&g);
    host.corrupt = true;
    assert!(activate(&g, &h, &mut host).is_err());
    assert!(!g.0.join("installation.pins").exists());
    assert!(activate(&g, &h, &mut host).is_err());
    assert_eq!(host.stages, 1);
}

#[test]
fn simultaneous_activation_publishes_once() {
    let g = Home::new("concurrent-g");
    let h = Home::new("concurrent-h");
    let barrier = Barrier::new(2);
    let run = || {
        let mut host = Host::new(&g);
        barrier.wait();
        (activate(&g, &h, &mut host).unwrap(), host.stages)
    };
    std::thread::scope(|s| {
        let other = s.spawn(run);
        let a = run();
        let b = other.join().unwrap();
        assert_eq!(a.0, b.0);
        assert_eq!(a.1 + b.1, 1);
    });
}
