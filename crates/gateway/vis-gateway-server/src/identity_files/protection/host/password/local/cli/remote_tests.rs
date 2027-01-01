use super::*;
use crate::endpoint::RemoteEndpoint;
use crate::identity_files::{bootstrap::ProtectionPins, write_failures};
use std::{fs, path::PathBuf};
use vis_crypto::IdentityId;

struct Scratch(PathBuf);
impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn fixture() -> (Scratch, LocalFiles, Installation) {
    let (_, root) = crate::host::runtime::scratch::create("vis-cli-remote-").unwrap();
    let files = LocalFiles::open(&root, Gateway).unwrap();
    let pair = Installation {
        gateway: IdentityId::from_digest([11; 32]),
        owner: Some(IdentityId::from_digest([12; 32])),
        protection: ProtectionPins {
            gateway: [0; 32],
            owner: None,
        },
    };
    (Scratch(root), files, pair)
}

impl RemoteVault {
    pub(crate) fn for_test() -> (impl Drop, Self) {
        let (scratch, files, pair) = fixture();
        (scratch, Self::bind(&files, pair, &[31; 32]).unwrap())
    }
}

#[test]
fn remote_vault_retains_the_pending_target_and_independent_device_across_unlocks() {
    let (scratch, files, pair) = fixture();
    let unlock = || RemoteVault::bind(&files, pair, &[31; 32]).unwrap();
    fn require_thread_safe<T: Send + Sync>(_: &T) {}
    let vault = unlock();
    require_thread_safe(&vault);
    let address: RemoteEndpoint = "127.0.0.1:6789".parse().unwrap();
    assert!(matches!(vault.load("office"), Err(Conflict)));
    for alias in [
        "",
        "local",
        "Office",
        "a/b",
        "example.com",
        "é",
        "127.0.0.1:6789",
    ] {
        assert_eq!(
            vault.create(alias, &address, [1; 32], [2; 32]),
            Err(Conflict)
        );
    }
    let create = |vault: &RemoteVault, alias| vault.create(alias, &address, [1; 32], [2; 32]);
    create(&vault, "office").unwrap();
    create(&vault, "other-2").unwrap();
    let (_, expected, _, evidence) = vault.load("office").unwrap();
    let proof = crate::identity_files::bootstrap::verify_genesis(
        vis_crypto::genesis::Kind::Client,
        &evidence,
    )
    .unwrap();
    assert_eq!(proof.id(), expected.client);
    assert_ne!(expected.client, vault.load("other-2").unwrap().1.client);
    assert_eq!(expected.gateway.as_bytes(), &[1; 32]);
    assert_eq!(expected.human.as_bytes(), &[2; 32]);
    let file = scratch.0.join("remote.cli.office");
    let saved = fs::read(&file).unwrap();
    assert!(!saved.windows(32).any(|bytes| bytes == [1; 32]));
    assert!(!saved.windows(evidence.len()).any(|bytes| bytes == evidence));
    drop(vault);
    let vault = unlock();
    create(&vault, "office").unwrap();
    assert_eq!(
        vault.create("office", &address, [3; 32], [2; 32]),
        Err(Conflict)
    );
    let new_address = "[::1]:6790".parse().unwrap();
    assert_eq!(
        vault.create("office", &new_address, [1; 32], [2; 32]),
        Err(Conflict)
    );
    let (saved_address, saved_target, _, _) = vault.load("office").unwrap();
    assert_eq!(saved_address, address);
    assert_eq!(saved_target, expected);
    assert_eq!(fs::read(&file).unwrap(), saved);
    let other = Installation {
        gateway: pair.owner.unwrap(),
        ..pair
    };
    let other = RemoteVault::bind(&files, other, &[31; 32]).unwrap();
    assert!(matches!(other.load("office"), Err(StoreError::Locked)));
    fs::rename(file, scratch.0.join("remote.cli.renamed")).unwrap();
    assert!(vault.load("renamed").is_err());
}

#[test]
fn remote_vault_competing_creates_only_allow_one_pin() {
    let (_scratch, files, pair) = fixture();
    let vault = RemoteVault::bind(&files, pair, &[31; 32]).unwrap();
    let address = RemoteEndpoint::Loopback(
        std::net::SocketAddrV6::new(std::net::Ipv6Addr::LOCALHOST, 6789, 3, 5).into(),
    );
    let go = std::sync::Barrier::new(2);
    let attempt = |gateway| {
        go.wait();
        vault.create("office", &address, [gateway; 32], [2; 32])
    };
    std::thread::scope(|s| {
        let one = s.spawn(|| attempt(1));
        let two = s.spawn(|| attempt(3));
        let results = [one.join().unwrap(), two.join().unwrap()];
        let (saved, target, _, _) = vault.load("office").unwrap();
        assert_eq!(saved, address);
        let winner = if results[0].is_ok() { 0 } else { 1 };
        assert_eq!(results[winner], Ok(()));
        assert_eq!(results[1 - winner], Err(Conflict));
        assert_eq!(target.gateway.as_bytes(), &[[1; 32], [3; 32]][winner]);
    });
}

#[test]
fn remote_vault_forget_retries_durability_and_only_removes_that_alias() {
    let (scratch, files, pair) = fixture();
    let vault = RemoteVault::bind(&files, pair, &[31; 32]).unwrap();
    let address = "127.0.0.1:6789".parse().unwrap();
    vault.create("office", &address, [1; 32], [2; 32]).unwrap();
    vault.create("home", &address, [3; 32], [4; 32]).unwrap();
    let old = vault.load("office").unwrap().1;
    let other = vault.load("home").unwrap().1;
    assert_eq!(vault.forget("../home"), Err(Conflict));

    write_failures::fail_next(write_failures::Point::Sync);
    assert_eq!(vault.forget("office"), Err(StoreError::Unreadable));
    assert!(!scratch.0.join("remote.cli.office").try_exists().unwrap());

    write_failures::fail_next(write_failures::Point::Sync);
    assert_eq!(vault.forget("office"), Err(StoreError::Unreadable));
    vault.forget("office").unwrap();
    assert!(matches!(vault.load("office"), Err(Conflict)));
    assert_eq!(vault.load("home").unwrap().1, other);

    vault.create("office", &address, [1; 32], [2; 32]).unwrap();
    assert_ne!(vault.load("office").unwrap().1.client, old.client);
}

#[test]
fn remote_vault_rechecks_durability_after_ambiguous_publication() {
    let (_scratch, files, pair) = fixture();
    let vault = RemoteVault::bind(&files, pair, &[31; 32]).unwrap();
    let create = || {
        vault.create(
            "office",
            &"127.0.0.1:6789".parse().unwrap(),
            [1; 32],
            [2; 32],
        )
    };
    write_failures::fail_next(write_failures::Point::Sync);
    assert_eq!(create(), Err(StoreError::Unreadable));
    write_failures::fail_next(write_failures::Point::Sync);
    assert!(matches!(vault.load("office"), Err(StoreError::Unreadable)));
    let target = vault.load("office").unwrap().1;
    create().unwrap();
    assert_eq!(vault.load("office").unwrap().1, target);
}

#[test]
fn remote_vault_pins_https_origin_and_identity_across_unlock() {
    let (scratch, files, pair) = fixture();
    let unlock = || RemoteVault::bind(&files, pair, &[31; 32]).unwrap();
    let address = "https://Office.Example:443/".parse().unwrap();
    unlock()
        .create("office", &address, [1; 32], [2; 32])
        .unwrap();
    let vault = unlock();
    let (saved, target, _, _) = vault.load("office").unwrap();
    assert_eq!(saved, "https://office.example".parse().unwrap());
    let bytes = fs::read(scratch.0.join("remote.cli.office")).unwrap();
    assert!(
        !bytes
            .windows(b"office.example".len())
            .any(|s| s == b"office.example")
    );
    for changed in [
        "https://other.example",
        "https://office.example:8443",
        "127.0.0.1:7891",
    ] {
        assert_eq!(
            vault.create("office", &changed.parse().unwrap(), [1; 32], [2; 32]),
            Err(Conflict)
        );
    }
    assert_eq!(
        vault.create("office", &saved, [3; 32], [2; 32]),
        Err(Conflict)
    );
    assert_eq!(vault.load("office").unwrap().1, target);
}
