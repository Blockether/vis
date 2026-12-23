use super::*;
use crate::{
    KeyStore,
    identity_files::{
        LocalFiles,
        bootstrap::{Slot as HostSlot, Startup},
        protection::Protection,
    },
};
use std::sync::atomic::{AtomicUsize, Ordering};
use vis_gateway_core::ports::identity::IdentitySecrets;

const SLOT: Slot = Slot {
    owner: Custodian::Gateway,
    id: [27; 32],
};
const OS: Policy = Policy {
    ml_dsa65: Protection::Wrapped,
    ed25519: Protection::Wrapped,
};

#[test]
fn no_discovery_or_fallback_for_unapproved_or_locked_providers() {
    let seal = WrappingKey::import(vec![7; 32]).unwrap();
    let calls = AtomicUsize::new(0);
    let missing = || {
        calls.fetch_add(1, Ordering::SeqCst);
        Err(Locked)
    };
    for provider in [Collection::KWallet, Collection::Unverified] {
        assert_eq!(
            SecretService::new(provider, &seal, &missing).unwrap_err(),
            Locked
        );
    }
    let service = SecretService::new(Collection::EncryptedGnomeLogin, &seal, &missing).unwrap();
    for level in [
        Protection::Software,
        Protection::HardwareWrapped,
        Protection::Hardware,
    ] {
        assert_eq!(
            service
                .secrets(SLOT.owner, SLOT.id, Policy::both(level))
                .unwrap_err(),
            Locked
        );
    }
    let secrets = service.secrets(SLOT.owner, SLOT.id, OS).unwrap();
    assert!(secrets.pin(KeyStore::Platform).is_ok());
    assert_eq!(secrets.pin(KeyStore::Passphrase), Err(Locked));
    assert_eq!(secrets.check_disabled(), Err(Locked));
    assert_eq!(calls.load(Ordering::SeqCst), 0);
    assert_eq!(secrets.lookup().unwrap_err(), Locked);
    assert_eq!(secrets.provision(), Err(Locked));
    assert_eq!(calls.load(Ordering::SeqCst), 2);
}

#[test]
fn bus_never_sees_the_key_and_cannot_substitute_another_slot() {
    let seal = WrappingKey::import(vec![7; 32]).unwrap();
    let (mut peer, stream) = UnixStream::pair().unwrap();
    let server = std::thread::spawn(move || {
        let mut request = [0; 93];
        peer.read_exact(&mut request).unwrap();
        assert_eq!(request[0], 1);
        assert!(!request.windows(32).any(|w| w == [9; 32]));
        peer.write_all(&[1]).unwrap();
        peer.write_all(&request[33..]).unwrap();
        request[33..].to_vec()
    });
    let once = || stream.try_clone().map_err(|_| Locked);
    let service = SecretService::new(Collection::EncryptedGnomeLogin, &seal, &once).unwrap();
    service.insert(SLOT, &[9; 32]).unwrap();
    let record = server.join().unwrap();
    let exchange = |slot, status, data: &[u8]| {
        let connect = || {
            let (mut writer, reader) = UnixStream::pair().unwrap();
            let data = data.to_vec();
            std::thread::spawn(move || {
                let mut req = [0; 33];
                writer.read_exact(&mut req).unwrap();
                writer.write_all(&[status]).unwrap();
                writer.write_all(&data).unwrap();
            });
            Ok(reader)
        };
        SecretService::new(Collection::EncryptedGnomeLogin, &seal, &connect)
            .unwrap()
            .find(slot)
    };
    assert!(exchange(SLOT, 1, &record).unwrap().is_some());
    assert!(
        exchange(
            Slot {
                owner: Custodian::Human,
                ..SLOT
            },
            1,
            &record
        )
        .is_err()
    );
    assert!(
        exchange(
            Slot {
                id: [11; 32],
                ..SLOT
            },
            1,
            &record
        )
        .is_err()
    );
    assert!(exchange(SLOT, 1, &record[..59]).is_err());
    assert!(exchange(SLOT, 2, &[]).is_err());
    assert!(exchange(SLOT, 0, &[1]).is_err());
    assert!(exchange(SLOT, 1, &[0; SIZE + 1]).is_err());
    let mut bad = record;
    bad[0] ^= 1;
    assert!(exchange(SLOT, 1, &bad).is_err());
}

#[test]
#[ignore = "isolated child of linux-secret-service.py"]
fn isolated_login() {
    let root = std::env::current_dir().unwrap();
    assert!(
        root.file_name()
            .unwrap()
            .to_string_lossy()
            .starts_with("vis-store09-")
    );
    let home = root.join("slot");
    let phase = std::env::var("VIS_TEST_LOGIN").unwrap();
    let files = LocalFiles::open(&home, SLOT.owner).unwrap();
    let seal = WrappingKey::import(vec![17; 32]).unwrap();
    let connect = || UnixStream::connect(root.join("bus")).map_err(|_| Locked);
    let service = SecretService::new(Collection::EncryptedGnomeLogin, &seal, &connect).unwrap();
    let secrets = service.secrets(SLOT.owner, SLOT.id, OS).unwrap();
    let startup = Startup {
        home: &home,
        allow_first_use: phase == "create",
        gateway: HostSlot {
            files: &files,
            secrets: &secrets,
        },
        local: None,
    };
    if matches!(phase.as_str(), "locked" | "absent") {
        assert_eq!(secrets.lookup().unwrap_err(), Locked);
        assert!(startup.open(&home, KeyStore::Platform).is_err());
    } else {
        let installation = startup.open(&home, KeyStore::Platform).unwrap();
        let id = root.join("expected");
        if phase == "create" {
            std::fs::write(id, installation.gateway.as_bytes()).unwrap();
        } else {
            assert_eq!(phase, "reopen");
            assert_eq!(
                std::fs::read(id).unwrap(),
                installation.gateway.as_bytes().as_slice()
            );
        }
    }
}
