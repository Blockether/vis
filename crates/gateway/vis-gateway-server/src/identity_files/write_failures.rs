//! Exercise both clean write failures and ambiguous publication errors.
use super::{
    Custodian::{Gateway, Human},
    LocalFiles, StoreError, WrappingKey,
    bootstrap::{
        Activation, ActivationHost, Installation, SessionPins, Slot, Startup, StoragePlan,
    },
    protection::{Policy, Protection, Secrets},
};
use crate::client_proof::session::Members;
use crate::{IdentityMode, KeyStore};
use std::{collections::BTreeMap, fs, os::unix::fs::DirBuilderExt, path::Path};
use vis_store_sqlite::SqliteStore;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Point {
    Write,
    Sync,
    Exit,
}

thread_local! {
    // Each test sets the failure of its own thread.
    static FAIL: std::cell::Cell<Option<(Point, usize)>> = const { std::cell::Cell::new(None) };
}

/// The next step of this kind fails once, on this thread.
pub(super) fn fail_next(point: Point) {
    FAIL.set(Some((point, 0)));
}

thread_local! {
    static PUBLICATION: std::cell::Cell<Option<Point>> = const { std::cell::Cell::new(None) };
}

pub(super) fn fail_after_sync() {
    FAIL.set(Some((Point::Sync, 1)));
}

pub(super) fn fail_publication(point: Point) {
    PUBLICATION.set(Some(point));
}

pub(super) fn publication() {
    if let Some(point) = PUBLICATION.take() {
        fail_next(point);
    }
}

pub(super) fn check(point: Point) -> Result<(), StoreError> {
    if let Some((at, remaining)) = FAIL.get()
        && (point == at || (at == Point::Exit && point == Point::Sync))
    {
        FAIL.set(remaining.checked_sub(1).map(|n| (at, n)));
        if remaining == 0 {
            if at == Point::Exit {
                std::process::exit(74);
            }
            return Err(StoreError::Unreadable);
        }
    }
    Ok(())
}

struct Host<'a>(&'a Path);
impl ActivationHost for Host<'_> {
    fn authorize(&mut self, plan: &StoragePlan<'_>) -> Result<(), StoreError> {
        assert_eq!(plan.home, self.0);
        assert_eq!(plan.store, KeyStore::External);
        Ok(())
    }
    fn stage(&mut self, pair: Installation) -> Result<[u8; 32], StoreError> {
        let owner = pair.owner.unwrap();
        let pins = SessionPins::open(self.0, pair.gateway, |id| id == owner).unwrap();
        if pins.owner(pair.gateway, owner).is_err() {
            let store = SqliteStore::open(self.0.join("vis.mdb")).unwrap();
            pins.provision(&store, owner)
                .map_err(|_| StoreError::Unreadable)?;
        }
        let row = pins.owner(pair.gateway, owner).unwrap();
        Ok(vis_codec::etag::sha256(row.as_bytes()))
    }
    fn verify(&self, activation: &Activation) -> Result<(), StoreError> {
        let pair = activation.installation;
        let owner = pair.owner.unwrap();
        let pins = SessionPins::open(self.0, pair.gateway, |id| id == owner).unwrap();
        let row = pins
            .owner(pair.gateway, owner)
            .map_err(|_| StoreError::Unreadable)?;
        assert_eq!(
            activation.migration,
            vis_codec::etag::sha256(row.as_bytes())
        );
        Ok(())
    }
}

fn records(home: &Path, owner: &Path) -> BTreeMap<String, Vec<u8>> {
    let mut files = BTreeMap::new();
    for (slot, dir) in [("gateway", home), ("owner", owner)] {
        for entry in fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            let name = path.file_name().unwrap().to_str().unwrap();
            if slot == "gateway" && name == "vis.mdb" {
                continue;
            }
            let key = if name.starts_with("session-owner-") {
                "owner-pin"
            } else {
                name
            };
            assert!(
                files
                    .insert(format!("{slot}/{key}"), fs::read(&path).unwrap())
                    .is_none()
            );
        }
    }
    files
}

const ORDER: [&str; 7] = [
    "gateway/installation.intent",
    "owner/installation.intent",
    "gateway/identity.sealed",
    "owner/identity.sealed",
    "gateway/activation.pending",
    "gateway/owner-pin",
    "gateway/installation.pins",
];

#[test]
fn activation_write_failures_preserve_authority() {
    for point in [Point::Write, Point::Sync] {
        for index in 0..ORDER.len() {
            exercise(point, index);
        }
    }
}

#[test]
fn death_after_each_intent_and_sealed_key() {
    for index in 0..4 {
        exercise(Point::Exit, index);
    }
}

#[test]
#[ignore = "child of death_after_each_intent_and_sealed_key"]
fn worker() {
    let root = std::env::current_dir().unwrap();
    assert!(
        root.file_name()
            .unwrap()
            .to_string_lossy()
            .starts_with("vis-write-")
    );
    assert_eq!(std::env::var_os("HOME").unwrap(), root);
    let index: usize = std::env::var("VIS_TEST_PUBLICATION")
        .unwrap()
        .parse()
        .unwrap();
    assert!(index < 4);
    run(
        Point::Exit,
        index,
        root.join("home"),
        root.join("owner"),
        true,
    );
}

fn exercise(point: Point, index: usize) {
    let (_, root) = crate::host::runtime::scratch::create("vis-write-").unwrap();
    let [home, owner] = ["home", "owner"].map(|name| {
        let path = root.canonicalize().unwrap().join(name);
        fs::DirBuilder::new().mode(0o700).create(&path).unwrap();
        path
    });
    drop(SqliteStore::open(home.join("vis.mdb")).unwrap());
    run(point, index, home, owner, false);
    fs::remove_dir_all(root).unwrap();
}

fn run(
    point: Point,
    index: usize,
    home: std::path::PathBuf,
    owner: std::path::PathBuf,
    child: bool,
) {
    let db = home.join("vis.mdb");
    let history = || {
        let wal = db.join("store.db-wal");
        let log = if wal.try_exists().unwrap() {
            fs::read(wal).unwrap()
        } else {
            Vec::new()
        };
        [fs::read(db.join("store.db")).unwrap(), log].map(|bytes| vis_codec::etag::sha256(&bytes))
    };
    let original = history();
    if point == Point::Exit && !child {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "identity_files::write_failures::worker",
                "--ignored",
            ])
            .env_clear()
            .current_dir(home.parent().unwrap())
            .env("HOME", home.parent().unwrap())
            .env("VIS_TEST_PUBLICATION", index.to_string())
            .stdin(std::process::Stdio::null())
            .status()
            .unwrap();
        assert_eq!(status.code(), Some(74), "{}", ORDER[index]);
    }
    let policy = Policy {
        ml_dsa65: Protection::Software,
        ed25519: Protection::Software,
    };
    let keys = [1, 2].map(|n| WrappingKey::import(vec![n; 32]).unwrap());
    let startup = Startup {
        home: &home,
        allow_first_use: true,
        gateway: Slot {
            files: &LocalFiles::open(&home, Gateway).unwrap(),
            secrets: &Secrets::headless(Gateway, [1; 32], policy, &keys[0]).unwrap(),
        },
        local: Some(Slot {
            files: &LocalFiles::open(&owner, Human).unwrap(),
            secrets: &Secrets::headless(Human, [2; 32], policy, &keys[1]).unwrap(),
        }),
    };
    let mut host = Host(&home);
    let activate = |host: &mut Host<'_>| startup.activate(&home, KeyStore::External, host);
    if point != Point::Exit || child {
        FAIL.set(Some((point, index)));
        assert_eq!(
            activate(&mut host),
            Err(StoreError::Unreadable),
            "{point:?} at {}",
            ORDER[index]
        );
        assert_eq!(FAIL.get(), None);
    }
    let saved = records(&home, &owner);
    let published = index + usize::from(point != Point::Write);
    assert_eq!(saved.len(), published);
    for name in &ORDER[..published] {
        assert!(saved.contains_key(*name), "missing {name}");
    }
    let reopened = startup.activated(&home, &host);
    assert_eq!(reopened.is_ok(), published == ORDER.len());
    if published > 0 {
        assert!(
            startup
                .start(&home, IdentityMode::Disabled, KeyStore::Auto)
                .is_err()
        );
    }
    if index < 5 {
        assert_eq!(history(), original);
    }
    if !saved.is_empty() && !saved.contains_key("gateway/activation.pending") {
        // Partial slots without a receipt must not be adopted or replaced.
        assert!(activate(&mut host).is_err());
        assert_eq!(records(&home, &owner), saved);
    } else {
        let committed = activate(&mut host).unwrap();
        if let Ok(prior) = reopened {
            assert_eq!(committed, prior);
        }
        assert_eq!(startup.activated(&home, &host), Ok(committed));
        let complete = records(&home, &owner);
        assert_eq!(complete.len(), ORDER.len());
        for (name, data) in saved {
            assert_eq!(complete[&name], data);
        }
        assert_eq!(activate(&mut host), Ok(committed));
        assert_eq!(records(&home, &owner), complete);
    }
}
