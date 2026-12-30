use super::*;
use crate::client_proof::session::Members;
use crate::identity_files::bootstrap::SessionPins;
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::SqliteStore;

fn setup(host: &Host, db: &Path) -> Result<Activation, StoreError> {
    attempt(host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.initialize_store(db, |plan, path| {
            assert_eq!(plan.home, host.home);
            assert_eq!(path, db);
            Ok(())
        })
    })
}

fn refused(host: &Host, db: &Path) {
    assert!(
        attempt(host, None, None, |launcher| {
            launcher.initialize_store(db, |_, _| panic!("unexpected consent"))
        })
        .is_err()
    );
}

#[test]
fn fresh_installation_never_adopts_an_existing_home_or_store() {
    let host = fixture("fresh-only", true);
    let db = host.home.join("new.mdb");
    refused(&host, &host.dir.join("outside"));
    refused(&host, &host.home.join("../elsewhere"));
    symlink(host.dir.join("absent"), &db).unwrap();
    refused(&host, &db);
    fs::remove_file(&db).unwrap();
    fs::create_dir(&db).unwrap();
    refused(&host, &db);
    drop(SqliteStore::open(&db).unwrap());
    let original = fs::read(db.join("store.db")).unwrap();
    refused(&host, &db);
    refused(&host, &host.home.join("other.mdb"));
    assert_eq!(fs::read(db.join("store.db")).unwrap(), original);
    assert!(!host.root.join("installation.intent").exists());
    assert!(!host.owner.join("installation.intent").exists());
}

#[test]
fn consent_cannot_adopt_a_store_created_during_approval() {
    let host = fixture("consent-store", true);
    let db = host.home.join("new.mdb");
    assert!(
        attempt(&host, None, None, |launcher| {
            launcher.initialize_store(&db, |_, _| Err(Conflict))
        })
        .is_err()
    );
    assert!(!db.exists());
    assert!(
        attempt(&host, None, None, |launcher| {
            launcher.initialize_store(&db, |_, path| {
                fs::create_dir(path).unwrap();
                Ok(())
            })
        })
        .is_err()
    );
    assert!(!db.join("store.db").exists());
    assert!(!host.root.join("installation.intent").exists());
}

#[test]
fn interrupted_publication_never_adopts_or_overwrites_a_partial_store() {
    use crate::identity_files::write_failures::{Point, fail_publication};
    let host = fixture("fresh-interrupted", true);
    let db = host.home.join("new.mdb");
    fail_publication(Point::Write);
    assert_eq!(setup(&host, &db), Err(StoreError::Unreadable));
    let file = db.join("store.db");
    let original = fs::read(&file).unwrap();
    assert!(!host.root.join("installation.pins").exists());
    assert!(host.root.join("activation.pending").exists());
    assert!(attempt(&host, None, None, |launcher| launcher.reopen_store(&db)).is_err());
    assert!(
        attempt(&host, None, None, |launcher| {
            launcher.with_site(&db, |_| -> Result<(), StoreError> {
                panic!("partial activation reached HTTP")
            })
        })
        .is_err()
    );
    refused(&host, &db);
    assert_eq!(fs::read(file).unwrap(), original);
    assert!(!host.root.join("installation.pins").exists());
}

#[test]
fn lost_publication_acknowledgement_reopens_only_the_committed_store() {
    use crate::identity_files::write_failures::{Point, fail_publication};
    let host = fixture("fresh-ack", true);
    let db = host.home.join("new.mdb");
    fail_publication(Point::Sync);
    assert_eq!(setup(&host, &db), Err(StoreError::Unreadable));
    let pin = host.root.join("installation.pins");
    let original = fs::read(&pin).unwrap();
    refused(&host, &db);
    attempt(&host, Some(Input::Unlock), Some(PASSWORD), |launcher| {
        launcher.reopen_store(&db)
    })
    .unwrap();
    assert_eq!(fs::read(pin).unwrap(), original);
}

#[test]
fn reject_foreign_wal_store_before_sqlite_opens_it() {
    let host = fixture("foreign-wal", true);
    let db = host.home.join("new.mdb");
    setup(&host, &db).unwrap();
    let other = host.dir.join("other");
    let store = SqliteStore::open(&other).unwrap();
    store
        .project_create(&NewProject {
            name: "Foreign".into(),
            ..Default::default()
        })
        .unwrap();
    // Capture an uncheckpointed store without SHM, as after an interrupted process.
    fs::rename(&db, host.dir.join("original")).unwrap();
    fs::create_dir(&db).unwrap();
    let main = db.join("store.db");
    let wal = db.join("store.db-wal");
    fs::copy(other.join("store.db"), &main).unwrap();
    assert!(fs::copy(other.join("store.db-wal"), &wal).unwrap() > 32);
    let before = [&main, &wal].map(|p| fs::read(p).unwrap());
    assert!(
        attempt(&host, Some(Input::Unlock), Some(PASSWORD), |launcher| {
            launcher.reopen_store(&db)
        })
        .is_err()
    );
    assert!(!db.join("store.db-shm").exists());
    assert_eq!([&main, &wal].map(|p| fs::read(p).unwrap()), before);
}

#[test]
fn recovery_requires_committed_ownership_and_preserves_identity_on_failure() {
    use crate::identity_files::protection::RecoveryError;
    use crate::identity_files::write_failures::fail_after_sync;
    use crate::identity_files::write_failures::{Point, fail_next};
    use std::cell::OnceCell;
    let host = fixture("recovery-failure", true);
    let db = host.home.join("new.mdb");
    let saved = OnceCell::new();
    let capture = |text: &[u8]| {
        saved
            .set(Zeroizing::new(text.to_vec()))
            .map_err(|_| Conflict)
    };
    let launcher = LocalPassphrase::new(&host.root, &host.home)
        .reading(&|_| Ok(Zeroizing::new(PASSWORD.to_vec())))
        .displaying(&capture);
    let active = launcher.initialize_store(&db, |_, _| Ok(())).unwrap();
    let key = saved.get().unwrap();
    assert_eq!(key.len(), 64);
    let sealed = [
        host.root.join("identity.sealed"),
        host.owner.join("identity.sealed"),
        host.root.join("installation.pins"),
        host.root.join("local.recovery"),
        host.root.join("local.cli"),
    ];
    let state = || sealed.each_ref().map(|p| fs::read(p).unwrap());
    let original = state();
    let daily = host.root.join("local.password");
    let before = fs::read(&daily).unwrap();
    let recover = |text: &[u8], allow: bool| {
        let read = |mode| match mode {
            Input::Recovery => Ok(Zeroizing::new(text.to_vec())),
            Input::Setup if allow => {
                // The old password cannot race a reset, even through generic startup.
                assert!(
                    with_reader(
                        &host.root,
                        &host.home,
                        &|_| panic!("concurrent read"),
                        |_, _| Ok(())
                    )
                    .is_err()
                );
                Ok(Zeroizing::new(b"replacement".to_vec()))
            }
            _ => panic!("unexpected prompt before validating ownership"),
        };
        LocalPassphrase::new(&host.root, &host.home)
            .reading(&read)
            .recover_store(&db)
    };
    assert!(recover(b"invalid", false).is_err());
    let mut wrong = key.clone();
    wrong[0] = if wrong[0] == b'a' { b'b' } else { b'a' };
    assert!(recover(&wrong, false).is_err());
    let moved = host.home.join("moved");
    fs::rename(&db, &moved).unwrap();
    assert!(recover(key, false).is_err());
    fs::rename(&moved, &db).unwrap();
    for point in [Point::Write, Point::Sync] {
        fail_next(point);
        assert_eq!(
            recover(key, true),
            Err(RecoveryError::Unchanged(StoreError::Unreadable))
        );
        assert_eq!(fs::read(&daily).unwrap(), before);
        assert_eq!(launcher.reopen_store(&db), Ok(active));
    }
    fail_after_sync();
    assert_eq!(
        recover(key, true),
        Err(RecoveryError::PublicationUnconfirmed)
    );
    assert_ne!(fs::read(&daily).unwrap(), before);
    assert_eq!(state(), original);
    assert!(launcher.reopen_store(&db).is_err());
    assert_eq!(
        attempt(&host, Some(Input::Unlock), Some(b"replacement"), |l| l
            .reopen_store(&db)),
        Ok(active)
    );
    let output = attempt(&host, Some(Input::Unlock), Some(b"replacement"), |l| {
        l.cli_status(&db)
    })
    .unwrap();
    assert_eq!(output.code, 0);
    // A repeat recovery is forward-only and preserves the same pair.
    assert_eq!(recover(key, true), Ok(active));
    fs::remove_file(host.root.join("installation.pins")).unwrap();
    assert!(recover(key, false).is_err());
    assert!(!host.root.join("installation.pins").exists());
}

#[test]
fn direct_commands_cannot_open_a_local_installation() {
    use crate::store::backend::Backend;
    let host = fixture("direct-refusal", true);
    let db = host.home.join("new.mdb");
    let path = db.to_str().unwrap();
    setup(&host, &db).unwrap();
    let open = || Backend::parse(path.into()).open();
    assert!(open().is_err());
    // The home marker alone refuses: activation writes it before the database directory.
    fs::remove_file(db.join(crate::store::backend::LOCAL_ONLY)).unwrap();
    assert!(open().is_err());
}

#[test]
fn an_ordinary_start_that_reserved_the_store_stops_activation() {
    use crate::store::backend::Backend;
    let host = fixture("reserved-store", true);
    let db = host.home.join("new.mdb");
    Backend::parse(db.to_str().unwrap().into())
        .reserve()
        .unwrap();
    refused(&host, &db);
    assert!(!host.root.join("installation.pins").exists());
}

#[test]
fn a_linked_store_file_does_not_open_a_local_installation() {
    use crate::store::backend::Backend;
    let host = fixture("linked-store", true);
    let db = host.home.join("new.mdb");
    let other = host.dir.join("other.mdb");
    fs::create_dir(&other).unwrap();
    symlink(db.join("store.db"), other.join("store.db")).unwrap();
    // The link is refused before its target exists, and after.
    assert!(
        Backend::parse(other.to_str().unwrap().into())
            .reserve()
            .is_err()
    );
    setup(&host, &db).unwrap();
    assert!(
        Backend::parse(other.to_str().unwrap().into())
            .open()
            .is_err()
    );
}

#[test]
fn a_home_belongs_to_an_ordinary_start_or_to_an_activation() {
    use crate::store::backend::reserve_home;
    let host = fixture("reserved-home", true);
    let db = host.home.join("new.mdb");
    // The ordinary start takes the home after the consent of the operator.
    let result = attempt(&host, None, None, |launcher| {
        launcher.initialize_store(&db, |_, _| {
            reserve_home(&host.home).unwrap();
            Ok(())
        })
    });
    assert!(result.is_err());
    assert!(!db.exists());
    let host = fixture("marked-home", true);
    setup(&host, &host.home.join("new.mdb")).unwrap();
    assert!(reserve_home(&host.home).is_err());
}

#[test]
fn ordinary_backend_cannot_serve_a_local_installation() {
    use crate::store::backend::Backend;
    let host = fixture("ordinary-refusal", true);
    let db = host.home.join("new.mdb");
    let path = db.to_str().unwrap();
    assert!(Backend::configured(None, path, false).is_ok());
    setup(&host, &db).unwrap();
    assert!(Backend::configured(None, path, false).is_err());
    assert!(!host.home.join("gateway.token").exists());
}

#[test]
fn fresh_owner_survives_writes_but_not_store_substitution() {
    let host = fixture("fresh-reopen", true);
    let db = host.home.join("new.mdb");
    let active = setup(&host, &db).unwrap();
    let pair = active.installation;
    let human = pair.owner.unwrap();
    let pins = SessionPins::open(&host.home, pair.gateway, |id| id == human).unwrap();
    let row = pins.owner(pair.gateway, human).unwrap();
    assert!(vis_codec::id::is_uuid(&row));
    let store = SqliteStore::open(&db).unwrap();
    let project = store
        .project_create(&NewProject {
            owner_id: Some(row.clone()),
            name: "Private".into(),
            ..Default::default()
        })
        .unwrap();
    assert_eq!(project.owner_id, row);
    drop(store);
    refused(&host, &db);
    let reopen = |password: &[u8]| {
        attempt(&host, Some(Input::Unlock), Some(password), |launcher| {
            launcher.reopen_store(&db)
        })
    };
    assert!(reopen(b"wrong").is_err());
    assert_eq!(reopen(PASSWORD), Ok(active));
    let file = db.join("store.db");
    let moved = db.join("old.db");
    fs::rename(&file, &moved).unwrap();
    assert!(reopen(PASSWORD).is_err());
    assert!(!file.exists());
    fs::copy(&moved, &file).unwrap();
    assert!(reopen(PASSWORD).is_err());
    fs::rename(&moved, &file).unwrap();
    assert_eq!(reopen(PASSWORD), Ok(active));
    assert_eq!(pins.owner(pair.gateway, human).unwrap(), row);
}
