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
    for material in [None, Some([42u8; 32].as_slice())] {
        let query = keychain::query(&platform, SLOT, material);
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
use std::cell::{Cell, RefCell};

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
    locked: Cell<bool>,
    item: RefCell<Option<Zeroizing<Vec<u8>>>>,
}
impl Vault for Fake {
    fn find(&self, _: Slot) -> Result<Option<WrappingKey>, StoreError> {
        if self.locked.get() {
            return Err(Locked);
        }
        self.item
            .borrow()
            .as_ref()
            .map(|b| WrappingKey::import(b.to_vec()))
            .transpose()
    }
    fn insert(&self, _: Slot, bytes: &[u8]) -> Result<(), StoreError> {
        if self.locked.get() {
            return Err(Locked);
        }
        let mut item = self.item.borrow_mut();
        if item.is_some() {
            return Err(StoreError::Conflict);
        }
        *item = Some(Zeroizing::new(bytes.to_vec()));
        Ok(())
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
    let s = Secrets::bind(SLOT, OS, Source::Platform(&vault)).unwrap();
    assert!(s.lookup().unwrap().is_none());
    s.provision().unwrap();
    assert_eq!(s.provision(), Err(StoreError::Conflict));
    let handle = s.lookup().unwrap().unwrap();
    let record = handle.wrap(vec![17; 64]).unwrap();
    let sealed = record.as_sealed();
    s.validate(sealed, &handle).unwrap();
    vault.locked.set(true);
    assert_eq!(s.lookup().unwrap_err(), Locked);
    assert_eq!(s.provision(), Err(Locked));
    assert_eq!(s.validate(sealed, &handle), Err(Locked));
    assert_eq!(handle.wrap(vec![1]).unwrap_err(), Locked);
    vault.locked.set(false);
    assert_eq!(handle.unlock(sealed).unwrap().expose(), [17; 64]);
    vault.item.take();
    assert_eq!(handle.unlock(sealed).unwrap_err(), Locked);
    assert!(s.lookup().unwrap().is_none());
    s.provision().unwrap();
    assert_eq!(handle.wrap(vec![9]).unwrap_err(), Locked);
    assert!(s.lookup().unwrap().unwrap().wrap(vec![9]).is_ok());
}
