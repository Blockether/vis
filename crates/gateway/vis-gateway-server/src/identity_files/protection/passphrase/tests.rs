use super::*;
use crate::{KeyStore, identity_files::LocalFiles};
use vis_gateway_core::ports::identity::{IdentityFiles, IdentitySecrets};

const ID: [u8; 32] = [42; 32];
const OWNER: Custodian = Custodian::Human;
const PASSWORD: &[u8] = b"isolated test passphrase";
const PAYLOAD: &[u8] = b"private hybrid test material";

#[test]
fn local_passphrase_distinct_keys_and_salts_clear_one_input() {
    let gateway = Slot {
        owner: Custodian::Gateway,
        id: [1; 32],
    };
    let human = Slot {
        owner: Custodian::Human,
        id: ID,
    };
    let mut bytes = PASSWORD.to_vec();
    let pair = LocalKeys::derive(gateway, human, &mut bytes, None).unwrap();
    assert!(bytes.iter().all(|b| *b == 0));
    assert_ne!(pair.gateway.salt, pair.human.salt);
    assert_ne!(
        pair.gateway.key.fingerprint(b"test").as_ref(),
        pair.human.key.fingerprint(b"test").as_ref()
    );
    for slot in [
        gateway,
        Slot {
            id: gateway.id,
            ..human
        },
    ] {
        let mut bytes = PASSWORD.to_vec();
        assert!(LocalKeys::derive(gateway, slot, &mut bytes, None).is_err());
        assert!(bytes.iter().all(|b| *b == 0));
    }
}

fn create() -> super::super::Prepared {
    let mut password = PASSWORD.to_vec();
    let provider = Passphrase::fresh(OWNER, ID, &mut password).unwrap();
    assert_eq!(password, vec![0; PASSWORD.len()]);
    assert_eq!(format!("{provider:?}"), "Passphrase(..)");
    assert!(provider.secrets(Policy::both(Protection::Wrapped)).is_err());
    let secrets = provider
        .secrets(Policy::both(Protection::Software))
        .unwrap();
    assert!(secrets.pin(KeyStore::Passphrase).is_ok());
    assert_eq!(secrets.pin(KeyStore::External), Err(Locked));
    assert!(secrets.lookup().unwrap().is_none());
    assert_eq!(secrets.probe(true), Err(Locked));
    secrets.probe(false).unwrap();
    secrets.create_key().unwrap();
    assert_eq!(secrets.provision(), Err(StoreError::Conflict));
    let handle = secrets.lookup().unwrap().unwrap();
    let record = handle.wrap(PAYLOAD.to_vec()).unwrap();
    let second = secrets.lookup().unwrap().unwrap();
    assert!(matches!(second.wrap(PAYLOAD.to_vec()), Err(Locked)));
    secrets.validate(record.as_sealed(), &handle).unwrap();
    record
}

#[test]
fn reopen_requires_explicit_password_and_original_slot() {
    let (_, root) = crate::host::runtime::scratch::create("vis-passphrase-").unwrap();
    let files = || LocalFiles::open(&root, OWNER).unwrap();
    files().create(&create()).unwrap();
    let saved = files().load().unwrap().unwrap();
    for value in [PASSWORD, PAYLOAD] {
        assert!(!saved.ciphertext().windows(value.len()).any(|w| w == value));
    }
    for (owner, id, input) in [
        (OWNER, ID, b"wrong passphrase".as_slice()),
        (Custodian::Gateway, ID, PASSWORD),
        (OWNER, [43; 32], PASSWORD),
    ] {
        let mut password = input.to_vec();
        assert!(matches!(
            Passphrase::unlock(owner, id, &mut password, &saved),
            Err(Locked)
        ));
        assert_eq!(password, vec![0; input.len()]);
    }
    let mut password = PASSWORD.to_vec();
    let provider = Passphrase::unlock(OWNER, ID, &mut password, &saved).unwrap();
    assert_eq!(password, vec![0; PASSWORD.len()]);
    let secrets = provider
        .secrets(Policy::both(Protection::Software))
        .unwrap();
    let handle = secrets.lookup().unwrap().unwrap();
    assert_eq!(handle.unlock(&saved).unwrap().expose(), PAYLOAD);
    assert!(matches!(handle.wrap(PAYLOAD.to_vec()), Err(Locked)));
    assert_eq!(
        files().load().unwrap().unwrap().ciphertext(),
        saved.ciphertext()
    );
    std::fs::remove_dir_all(root).unwrap();
}

#[test]
fn salts_are_independent_and_tampering_fails_closed() {
    let first = create();
    let second = create();
    assert_ne!(
        split(first.as_sealed()).unwrap().0,
        split(second.as_sealed()).unwrap().0
    );
    let original = first.as_sealed().ciphertext();
    for index in 0..SUITE.len() {
        let mut data = original.to_vec();
        data[index] ^= 1;
        let mut password = PASSWORD.to_vec();
        let record = Sealed::from_ciphertext(data).unwrap();
        assert!(matches!(
            Passphrase::unlock(OWNER, ID, &mut password, &record),
            Err(StoreError::Corrupt)
        ));
        assert_eq!(password, vec![0; PASSWORD.len()]);
    }
    for index in [SUITE.len(), HEADER, original.len() - 1] {
        let mut data = original.to_vec();
        data[index] ^= 1;
        let record = Sealed::from_ciphertext(data).unwrap();
        assert!(matches!(
            Passphrase::unlock(OWNER, ID, &mut PASSWORD.to_vec(), &record),
            Err(Locked)
        ));
    }
}

#[test]
fn reject_short_records_and_invalid_input_lengths() {
    for len in [0, 1025] {
        let mut password = vec![1; len];
        assert!(matches!(
            Passphrase::fresh(OWNER, ID, &mut password),
            Err(Locked)
        ));
        assert_eq!(password, vec![0; len]);
    }
    for len in [SUITE.len(), HEADER, HEADER + 28] {
        let mut bytes = SUITE.to_vec();
        bytes.resize(len, 0);
        let record = Sealed::from_ciphertext(bytes).unwrap();
        assert!(matches!(
            Passphrase::unlock(OWNER, ID, &mut PASSWORD.to_vec(), &record),
            Err(StoreError::Corrupt)
        ));
    }
}
