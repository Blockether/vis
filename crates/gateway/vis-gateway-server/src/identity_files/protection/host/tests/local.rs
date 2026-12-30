pub(super) mod activation;

use super::*;
use crate::identity_files::bootstrap::Installation;
use password::{
    local::{LocalPassphrase, with_reader},
    terminal::Input,
};
use std::cell::Cell;

const PASSWORD: &[u8] = b"isolated local fixture";

fn fixture(name: &str, first: bool) -> Host {
    #[derive(serde::Serialize)]
    struct LocalGrant<'a> {
        home: &'a Path,
        owner: &'a Path,
        group: &'a str,
        installation: &'a str,
        allow_first_use: bool,
        mode: &'a str,
    }
    let host = Host::new(name);
    let grant = LocalGrant {
        home: &host.home,
        owner: &host.owner,
        group: password::GROUP,
        installation: "test",
        allow_first_use: first,
        mode: "local",
    };
    let file = File::options()
        .create_new(true)
        .write(true)
        .mode(0o600)
        .open(host.root.join("host.json"))
        .unwrap();
    serde_json::to_writer(file, &grant).unwrap();
    host
}

// Exercise the real record path in isolated slots, without activating live routing.
fn open(host: &Host, secret: &[u8], expect: Option<Input>) -> Result<Installation, StoreError> {
    let count = Cell::new(0);
    let read = |mode: Input| {
        assert_eq!(count.replace(1), 0);
        assert_eq!(
            std::mem::discriminant(&mode),
            std::mem::discriminant(&expect.unwrap())
        );
        Ok(Zeroizing::new(secret.to_vec()))
    };
    let result = with_reader(&host.root, &host.home, &read, |startup, _| {
        startup.open(&host.home, KeyStore::Passphrase)
    });
    assert_eq!(count.get(), usize::from(expect.is_some()));
    result
}

#[test]
fn local_passphrase_reopens_both_or_neither() {
    let host = fixture("local-pair", true);
    let installed = open(&host, PASSWORD, Some(Input::Setup)).unwrap();
    assert_ne!(Some(installed.gateway), installed.owner);
    assert!(installed.owner.is_some());
    let gateway = host.root.join("identity.sealed");
    let human = host.owner.join("identity.sealed");
    let first = fs::read(&gateway).unwrap();
    let second = fs::read(&human).unwrap();
    assert!(open(&host, b"incorrect", Some(Input::Unlock)).is_err());
    assert_eq!(open(&host, PASSWORD, Some(Input::Unlock)), Ok(installed));
    fs::write(&gateway, &second).unwrap();
    fs::write(&human, &first).unwrap();
    // The custodian tag rejects a swapped envelope before asking for input.
    assert!(open(&host, PASSWORD, None).is_err());
    fs::write(&gateway, &first).unwrap();
    let mut broken = second.clone();
    *broken.last_mut().unwrap() ^= 1;
    fs::write(&human, &broken).unwrap();
    assert!(open(&host, PASSWORD, Some(Input::Unlock)).is_err());
    assert_eq!(fs::read(&human).unwrap(), broken);
    fs::remove_file(&human).unwrap();
    assert!(open(&host, PASSWORD, None).is_err());
    assert!(!human.exists());
    assert_eq!(fs::read(gateway).unwrap(), first);
}

#[test]
fn local_passphrase_no_prompt_without_authority() {
    let host = fixture("local-deny", false);
    assert!(open(&host, PASSWORD, None).is_err());
    // Pin selection alone must not read the terminal or provision a key.
    with_reader(
        &host.root,
        &host.home,
        &password::terminal::input,
        |startup, _| {
            assert!(startup.gateway.secrets.pin(KeyStore::Passphrase).is_ok());
            assert!(startup.gateway.secrets.pin(KeyStore::Platform).is_err());
            Ok(())
        },
    )
    .unwrap();
    for local in [false, true] {
        host.grant(local, true);
        assert!(open(&host, PASSWORD, None).is_err());
    }
}
