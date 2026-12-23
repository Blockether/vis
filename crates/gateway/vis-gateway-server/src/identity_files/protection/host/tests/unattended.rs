use super::*;
use IdentityMode::{Auto, Disabled, Local, Remote};
use std::sync::atomic::{AtomicUsize, Ordering};
use vis_codec::lock::Lock;

// The platform boundary reports Locked for a locked vault, missing
// entitlement or required interaction. None of these means item not found.
struct Denied {
    reads: AtomicUsize,
    owner_only: bool,
}

impl Vault for &Denied {
    fn namespace(&self) -> &'static str {
        "test-platform"
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError> {
        self.reads.fetch_add(1, Ordering::SeqCst);
        if self.owner_only && matches!(slot.owner, Custodian::Gateway) {
            return Ok(None);
        }
        Err(StoreError::Locked)
    }
    fn insert(&self, _: Slot, _: &[u8]) -> Result<(), StoreError> {
        panic!("a failed preflight must not provision either slot")
    }
}

fn snapshot(host: &Host) -> BTreeMap<PathBuf, Vec<u8>> {
    [&host.root, &host.owner, &host.home]
        .into_iter()
        .flat_map(|dir| fs::read_dir(dir).unwrap())
        .map(|entry| {
            let path = entry.unwrap().path();
            let bytes = fs::read(&path).unwrap();
            (path, bytes)
        })
        .collect()
}

fn denied(host: &Host, mode: Option<IdentityMode>, owner_only: bool, expected_reads: usize) {
    let vault = Denied {
        reads: AtomicUsize::new(0),
        owner_only,
    };
    let before = snapshot(host);
    let result = match mode {
        Some(mode) => {
            launch(&host.root, &host.home, mode, KeyStore::Auto, |_| Ok(&vault)).map(drop)
        }
        None => with_host(
            &host.root,
            &host.home,
            |_| Ok(&vault),
            |startup| startup.open(&host.home, KeyStore::Platform).map(drop),
        ),
    };
    assert_eq!(vault.reads.load(Ordering::SeqCst), expected_reads);
    if expected_reads == 0 {
        assert!(matches!(result, Err(Conflict)));
    } else {
        assert!(matches!(result, Err(StoreError::Locked)));
    }
    assert_eq!(snapshot(host), before);
}

struct PresenceOnly {
    calls: Lock<Vec<Custodian>>,
    uncertain: bool,
}

impl Vault for &PresenceOnly {
    fn namespace(&self) -> &'static str {
        "test-platform"
    }
    fn require_absent(&self, slot: Slot) -> Result<(), StoreError> {
        self.calls.lock().push(slot.owner);
        if self.uncertain {
            return Err(StoreError::Locked);
        }
        Ok(())
    }
    fn find(&self, _: Slot) -> Result<Option<Item>, StoreError> {
        panic!("disabled must not fetch key material")
    }
    fn insert(&self, _: Slot, _: &[u8]) -> Result<(), StoreError> {
        panic!("disabled must not create keys")
    }
}

#[test]
fn disabled_only_checks_presence_before_enrollment() {
    for local in [false, true] {
        let host = Host::new("presence-only");
        host.grant(local, true);
        for upgrade in [false, true] {
            if upgrade {
                fs::write(host.home.join("vis.mdb"), b"legacy").unwrap();
            }
            for uncertain in [false, true] {
                let before = snapshot(&host);
                let vault = PresenceOnly {
                    calls: Lock::default(),
                    uncertain,
                };
                let result = launch(&host.root, &host.home, Disabled, KeyStore::Auto, |_| {
                    Ok(&vault)
                });
                if vault.uncertain {
                    assert!(matches!(result, Err(StoreError::Locked)));
                } else {
                    assert!(result.unwrap().is_some());
                }
                let calls = vault.calls.lock();
                if local && !uncertain {
                    assert!(matches!(
                        calls.as_slice(),
                        [Custodian::Gateway, Custodian::Human]
                    ));
                } else {
                    assert!(matches!(calls.as_slice(), [Custodian::Gateway]));
                }
                assert_eq!(snapshot(&host), before);
            }
        }
    }
}

#[test]
fn startup_cannot_provision_from_a_first_use_grant() {
    for (local, mode) in [(true, Local), (false, Remote)] {
        let host = Host::new("no-auto-enrollment");
        host.grant(local, true);
        for upgrade in [false, true] {
            if upgrade {
                fs::write(host.home.join("vis.mdb"), b"existing installation").unwrap();
            }
            for selected in [Auto, mode] {
                for store in [KeyStore::Auto, KeyStore::Platform] {
                    let before = snapshot(&host);
                    let vault = Denied {
                        reads: AtomicUsize::new(0),
                        owner_only: false,
                    };
                    let result = launch(&host.root, &host.home, selected, store, |_| Ok(&vault));
                    assert_eq!(vault.reads.load(Ordering::SeqCst), 0);
                    assert!(result.is_err());
                    assert_eq!(snapshot(&host), before);
                }
            }
        }
    }
}

#[test]
fn unattended_first_use_upgrade_and_restart() {
    for (local, mode, wrong) in [(true, Local, Remote), (false, Remote, Local)] {
        for upgrade in [false, true] {
            for selected in [Auto, mode] {
                let host = Host::new("unattended");
                let legacy = host.home.join("vis.mdb");
                if upgrade {
                    fs::write(&legacy, b"existing installation").unwrap();
                }
                host.grant(local, true);
                denied(&host, Some(wrong), false, 0);
                denied(&host, None, false, 1);
                if local {
                    denied(&host, None, true, 2);
                }
                host.provision();
                assert!(host.start(selected).unwrap().is_none());
                denied(&host, Some(Disabled), false, 0);
                host.grant(local, false);
                let enrolled = snapshot(&host);
                denied(&host, Some(selected), false, 1);
                denied(&host, Some(Disabled), false, 0);
                assert!(host.start(selected).unwrap().is_none());
                assert_eq!(snapshot(&host), enrolled);
                assert_eq!(host.vault.0.lock().len(), if local { 2 } else { 1 });
                if upgrade {
                    assert_eq!(fs::read(legacy).unwrap(), b"existing installation");
                }
            }
        }
    }
}
