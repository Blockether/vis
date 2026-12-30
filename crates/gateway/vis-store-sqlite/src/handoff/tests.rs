use super::*;
use crate::private::tests::Directory;
use std::{sync::mpsc, time::Duration};
use vis_store::{NavigationStore, NewProject, NewSession, SessionStore};

fn assert_current(
    db: &crate::SqliteStore,
    gate: &SessionGate,
    epoch: &SessionEpoch,
    current: bool,
) {
    assert_eq!(gate.current(&gate.pin(db).unwrap(), epoch), current);
}

#[test]
fn changing_root_and_project_never_revives_the_previous_assignment() {
    let db = crate::SqliteStore::memory().unwrap();
    let id = db
        .session_create(&NewSession {
            root: "/before".into(),
            ..Default::default()
        })
        .unwrap();
    let project = db
        .project_create(&NewProject {
            name: "Project".into(),
            ..Default::default()
        })
        .unwrap();
    let gate = SessionGate::open(&db, &id).unwrap();
    let start = gate.capture(&gate.pin(&db).unwrap());
    let assignment = db.steering_assignment(&id).unwrap();
    assert_current(&db, &gate, &start, true);

    db.session_change_root(&id, "/after").unwrap();
    db.session_change_root(&id, "/before").unwrap();
    assert_current(&db, &gate, &start, false);
    let after_root = gate.capture(&gate.pin(&db).unwrap());
    let rooted = db.steering_assignment(&id).unwrap();
    assert_ne!(rooted, assignment);

    db.session_set_project(&id, Some(&project.id)).unwrap();
    db.session_set_project(&id, None).unwrap();
    assert_current(&db, &gate, &after_root, false);
    let after_project = db.steering_assignment(&id).unwrap();
    assert_ne!(after_project, rooted);
    assert_ne!(after_project, assignment);
}

#[test]
fn session_lifecycle_and_attachment_invalidate_a_live_handoff() {
    let db = crate::SqliteStore::memory().unwrap();
    let id = db
        .session_create(&NewSession {
            root: "/test".into(),
            ..Default::default()
        })
        .unwrap();
    let space = db.space_create(None, "Room", None).unwrap().id;
    let gate = SessionGate::open(&db, &id).unwrap();

    let before_attach = gate.capture(&gate.pin(&db).unwrap());
    assert!(db.space_add_session(&space, &id).unwrap());
    assert_current(&db, &gate, &before_attach, false);
    let before_detach = gate.capture(&gate.pin(&db).unwrap());
    assert!(db.space_remove_session(&space, &id).unwrap());
    assert_current(&db, &gate, &before_detach, false);

    let before_archive = gate.capture(&gate.pin(&db).unwrap());
    assert!(db.session_set_archived(&id, true).unwrap().is_some());
    db.session_set_archived(&id, false).unwrap();
    assert_current(&db, &gate, &before_archive, false);
}

#[test]
fn deleting_a_session_tree_drains_and_retires_descendant_handoffs() {
    let dir = Directory::new();
    let db = crate::SqliteStore::open(&dir.0).unwrap();
    let other = crate::SqliteStore::open(&dir.0).unwrap();
    let input = |parent_session_id| NewSession {
        root: "/test".into(),
        parent_session_id,
        ..Default::default()
    };
    let root = db.session_create(&input(None)).unwrap();
    let child = db.session_create(&input(Some(root.clone()))).unwrap();
    let assignment = db.steering_assignment(&child).unwrap();
    let gate = SessionGate::open(&db, &child).unwrap();
    let pin = gate.pin(&db).unwrap();
    let epoch = gate.capture(&pin);
    let (tx, rx) = mpsc::channel();
    let worker = std::thread::spawn(move || {
        tx.send(false).unwrap();
        let deleted = other.session_delete_tree(&root).unwrap();
        tx.send(deleted.deleted_session_ids.len() == 2).unwrap();
    });
    assert!(!rx.recv().unwrap());
    assert_eq!(
        rx.recv_timeout(Duration::from_millis(50)),
        Err(mpsc::RecvTimeoutError::Timeout)
    );
    drop(pin);
    assert!(rx.recv_timeout(Duration::from_secs(5)).unwrap());
    worker.join().unwrap();
    assert_current(&db, &gate, &epoch, false);
    assert_ne!(db.steering_assignment(&child).unwrap(), assignment);
}

#[test]
fn council_handoff_drains_anchor_archives_until_delivery_finishes() {
    let main = crate::SqliteStore::memory().unwrap();
    let personal = crate::SqliteStore::memory().unwrap();
    let session = |store: &crate::SqliteStore| {
        store
            .session_create(&NewSession {
                root: "/test".into(),
                ..Default::default()
            })
            .unwrap()
    };
    let target = session(&main);
    let anchor = session(&main);
    let member = session(&personal);
    let gate = SessionGate::open(&main, &target).unwrap();
    let saved = gate.capture(&gate.pin(&main).unwrap());
    let mut workers = Vec::new();
    let mut receivers = Vec::new();
    with_session_pins(
        &[
            (&main, &target),
            (&main, &anchor),
            (&personal, &member),
            (&main, &target),
        ],
        |pins| {
            assert!(pins.current(&saved));
            for (store, id) in [(&main, &anchor), (&personal, &member)] {
                let (started, ready) = mpsc::channel();
                let (archived, done) = mpsc::channel();
                let (store, id) = (store.share(), id.clone());
                workers.push(std::thread::spawn(move || {
                    started.send(()).unwrap();
                    let result = store.session_set_archived(&id, true);
                    archived.send(result).unwrap();
                }));
                ready.recv_timeout(Duration::from_secs(5)).unwrap();
                assert!(matches!(
                    done.recv_timeout(Duration::from_millis(50)),
                    Err(mpsc::RecvTimeoutError::Timeout)
                ));
                // Keep receivers alive while the sessions remain pinned.
                receivers.push(done);
            }
        },
    )
    .unwrap();
    for (done, worker) in receivers.into_iter().zip(workers) {
        assert!(
            done.recv_timeout(Duration::from_secs(5))
                .unwrap()
                .unwrap()
                .is_some()
        );
        worker.join().unwrap();
    }
}

#[test]
fn space_delete_drains_only_its_own_handoffs() {
    let dir = Directory::new();
    let db = crate::SqliteStore::open(&dir.0).unwrap();
    let other = crate::SqliteStore::open(&dir.0).unwrap();
    let id = db.space_create(None, "Selected", None).unwrap().id;
    let separate = db.space_create(None, "Other", None).unwrap().id;
    let lease = SpaceLease::capture(&db, &id).unwrap();
    let pin = lease.pin().unwrap();
    assert!(other.space_delete(&separate).unwrap());
    let (tx, rx) = std::sync::mpsc::channel();
    let worker = std::thread::spawn(move || {
        tx.send(false).unwrap();
        assert!(other.space_delete(&id).unwrap());
        tx.send(true).unwrap();
    });
    assert!(!rx.recv().unwrap());
    assert_eq!(
        rx.recv_timeout(Duration::from_millis(50)),
        Err(std::sync::mpsc::RecvTimeoutError::Timeout)
    );
    drop(pin);
    assert!(rx.recv_timeout(Duration::from_secs(5)).unwrap());
    worker.join().unwrap();
    assert!(lease.retired());
    assert!(lease.pin().is_err());
}
