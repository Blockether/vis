#![cfg(any(target_os = "linux", target_os = "macos"))]
#[cfg(feature = "identity-bootstrap")]
#[path = "identity_files/bootstrap.rs"]
mod bootstrap;
use std::{
    fs,
    os::unix::fs::{DirBuilderExt, PermissionsExt, symlink},
    path::{Path, PathBuf},
};
use vis_gateway_core::ports::identity::{
    IdentityFiles,
    StoreError::{Conflict, Corrupt, Unreadable},
};
use vis_gateway_server::identity_files::{
    Custodian,
    Custodian::{Gateway, Human},
    LocalFiles, Prepared, WrappingKey,
};

struct Home(PathBuf);
impl Home {
    fn new(name: &str) -> Self {
        let path = std::env::temp_dir()
            .canonicalize()
            .unwrap()
            .join(format!("vis-slot-{name}-{}", std::process::id()));
        mkdir(&path);
        Self(path)
    }
}
impl Drop for Home {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}
fn mkdir(path: &Path) {
    fs::DirBuilder::new().mode(0o700).create(path).unwrap();
}
fn sealed(owner: Custodian) -> Prepared {
    key(1)
        .wrap(owner, &[2; 32], b"test ciphertext".to_vec())
        .unwrap()
}
fn key(byte: u8) -> WrappingKey {
    WrappingKey::import(vec![byte; 32]).unwrap()
}
fn mode(path: &Path, bits: u32) {
    fs::set_permissions(path, fs::Permissions::from_mode(bits)).unwrap();
}

#[test]
fn no_replacement_or_implicit_human_owner() {
    let home = &Home::new("owners").0;
    let store = LocalFiles::open(home, Gateway).unwrap();
    assert!(store.load().unwrap().is_none());
    assert_eq!(store.create(&sealed(Human)), Err(Corrupt));
    let first = sealed(Gateway);
    store.create(&first).unwrap();
    assert_eq!(store.create(&sealed(Gateway)), Err(Conflict));
    assert_eq!(fs::read_dir(home).unwrap().count(), 1);
    assert_eq!(
        LocalFiles::open(home, Human).unwrap().load().unwrap_err(),
        Corrupt
    );
    let fresh = LocalFiles::open(home, Gateway).unwrap();
    let record = fresh.load().unwrap().unwrap();
    assert_eq!(record.ciphertext(), first.as_sealed().ciphertext());
    assert!(!format!("{record:?}").contains("ciphertext"));
}

#[test]
fn reject_aliases_and_pin_directory_during_replacement() {
    let home = &Home::new("links").0;
    let slot = home.join("slot");
    let old = home.join("old");
    let foreign = home.join("foreign");
    mkdir(&slot);
    mkdir(&foreign);
    let pinned = LocalFiles::open(&slot, Human).unwrap();
    fs::rename(&slot, &old).unwrap();
    symlink(&foreign, &slot).unwrap();
    pinned.create(&sealed(Human)).unwrap();
    assert!(old.join("identity.sealed").is_file());
    assert_eq!(fs::read_dir(&foreign).unwrap().count(), 0);
    mkdir(&foreign.join("nested"));
    for path in [
        slot.clone(),
        slot.join("nested"),
        old.join("../foreign"),
        PathBuf::from("relative"),
    ] {
        assert_eq!(LocalFiles::open(&path, Human).unwrap_err(), Unreadable);
    }
    let store = LocalFiles::open(&foreign, Human).unwrap();
    let file = foreign.join("identity.sealed");
    symlink(old.join("identity.sealed"), &file).unwrap();
    assert_eq!(store.load().unwrap_err(), Unreadable);
    assert!(store.create(&sealed(Human)).is_err());
    fs::remove_file(&file).unwrap();
    fs::hard_link(old.join("identity.sealed"), &file).unwrap();
    assert_eq!(store.load().unwrap_err(), Unreadable);
    assert_eq!(pinned.load().unwrap_err(), Unreadable);
}

#[cfg(target_os = "macos")]
#[test]
fn reject_ancestor_acl_grants_but_allow_home_delete_protection() {
    let home = &Home::new("acl").0;
    let slot = home.join("private");
    mkdir(&slot);
    let add = |entry| {
        assert!(
            std::process::Command::new("/bin/chmod")
                .args(["+a", entry])
                .arg(home)
                .status()
                .unwrap()
                .success()
        )
    };
    add("everyone deny delete");
    let permitted = LocalFiles::open(&slot, Human);
    add("everyone allow add_subdirectory,delete_child");
    let denied = LocalFiles::open(&slot, Human);
    assert!(
        std::process::Command::new("/bin/chmod")
            .arg("-N")
            .arg(home)
            .status()
            .unwrap()
            .success()
    );
    permitted.unwrap();
    assert_eq!(denied.unwrap_err(), Unreadable);
}

#[test]
fn authenticated_after_reopen_and_never_treated_as_plaintext() {
    let home = &Home::new("wrapped").0;
    let secret = b"synthetic-private-material-never-stored-as-is";
    let k = key(1);
    let slot = [2; 32];
    let wrap = || k.wrap(Human, &slot, secret.to_vec()).unwrap();
    let first = wrap();
    assert_ne!(
        first.as_sealed().ciphertext(),
        wrap().as_sealed().ciphertext()
    );
    LocalFiles::open(home, Human)
        .unwrap()
        .create(&first)
        .unwrap();
    let path = home.join("identity.sealed");
    let bytes = fs::read(&path).unwrap();
    assert!(!bytes.windows(secret.len()).any(|s| s == secret));
    let store = LocalFiles::open(home, Human).unwrap();
    let record = store.load().unwrap().unwrap();
    assert_eq!(k.unlock(Human, &slot, &record).unwrap().expose(), secret);
    assert!(key(9).unlock(Human, &slot, &record).is_err());
    assert!(k.unlock(Human, &[3; 32], &record).is_err());
    assert!(k.unlock(Gateway, &slot, &record).is_err());
    for i in 0..bytes.len() {
        let mut changed = bytes.clone();
        changed[i] ^= 1;
        fs::write(&path, changed).unwrap();
        match store.load() {
            Err(Corrupt) => (),
            Ok(Some(bad)) => assert!(k.unlock(Human, &slot, &bad).is_err()),
            _ => panic!("modified file misclassified"),
        }
    }
    // Even correctly framed plaintext must fail authentication.
    let len = u32::try_from(secret.len()).unwrap().to_be_bytes();
    fs::write(&path, [b"user".as_slice(), &len, secret].concat()).unwrap();
    let raw = store.load().unwrap().unwrap();
    assert!(k.unlock(Human, &slot, &raw).is_err());
}

#[test]
fn permissions_and_truncation_are_not_absence() {
    let home = &Home::new("mode").0;
    let slot = home.join("private");
    mkdir(&slot);
    let store = LocalFiles::open(&slot, Gateway).unwrap();
    mode(home, 0o777);
    assert_eq!(LocalFiles::open(&slot, Gateway).unwrap_err(), Unreadable);
    mode(home, 0o700);
    mode(&slot, 0o750);
    assert_eq!(store.create(&sealed(Gateway)), Err(Unreadable));
    assert_eq!(store.load().unwrap_err(), Unreadable);
    mode(&slot, 0o700);
    store.create(&sealed(Gateway)).unwrap();
    let file = slot.join("identity.sealed");
    mode(&file, 0o644);
    assert_eq!(store.load().unwrap_err(), Unreadable);
    mode(&file, 0o600);
    for len in [2_000_000, 9, 0] {
        fs::File::options()
            .write(true)
            .open(&file)
            .unwrap()
            .set_len(len)
            .unwrap();
        assert_eq!(store.load().unwrap_err(), Corrupt);
        assert_eq!(store.create(&sealed(Gateway)), Err(Conflict));
    }
}
