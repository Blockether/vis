use super::*;
use IdentityMode::{Auto, Disabled, Local, Remote};
use std::cell::Cell;

// The platform boundary reports Locked for a locked vault, missing
// entitlement or required interaction. None of these means item not found.
struct Denied {
    reads: Cell<usize>,
    owner_only: bool,
}

impl Vault for &Denied {
    fn namespace(&self) -> &'static str {
        "test-platform"
    }
    fn find(&self, slot: Slot) -> Result<Option<Item>, StoreError> {
        self.reads.set(self.reads.get().checked_add(1).unwrap());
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

fn denied(host: &Host, mode: IdentityMode, owner_only: bool, expected_reads: usize) {
    let vault = Denied {
        reads: Cell::new(0),
        owner_only,
    };
    let before = snapshot(host);
    let result = launch(&host.root, &host.home, mode, KeyStore::Auto, |_| Ok(&vault));
    assert_eq!(vault.reads.get(), expected_reads);
    if expected_reads == 0 {
        assert!(matches!(result, Err(Conflict)));
    } else {
        assert!(matches!(result, Err(StoreError::Locked)));
    }
    assert_eq!(snapshot(host), before);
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
                denied(&host, wrong, false, 0);
                denied(&host, selected, false, 1);
                if local {
                    denied(&host, selected, true, 2);
                }
                assert!(host.start(selected).unwrap().is_none());
                denied(&host, Disabled, false, 0);
                host.grant(local, false);
                let enrolled = snapshot(&host);
                denied(&host, selected, false, 1);
                denied(&host, Disabled, false, 0);
                assert!(host.start(selected).unwrap().is_none());
                assert_eq!(snapshot(&host), enrolled);
                assert_eq!(host.vault.0.borrow().len(), if local { 2 } else { 1 });
                if upgrade {
                    assert_eq!(fs::read(legacy).unwrap(), b"existing installation");
                }
            }
        }
    }
}
