use super::*;
use crate::identity_files::bootstrap::Migration;
use crate::store::backend::Backend;
use vis_store::{NavigationStore, NewProject};
use vis_store_sqlite::SqliteStore;

fn seed(dir: &Path, name: &str) -> Vec<u8> {
    let store = SqliteStore::open(dir).unwrap();
    store
        .project_create(&NewProject {
            name: name.into(),
            ..Default::default()
        })
        .unwrap();
    drop(store);
    fs::read(dir.join("store.db")).unwrap()
}

#[test]
fn local_activation_uses_selected_store_on_restart() {
    let host = fixture("activate-selected", true);
    let default = host.home.join("vis.mdb");
    let selected = host.home.join("vis-rust.mdb");
    let original = seed(&default, "Default");
    let expected = seed(&selected, "Selected");
    let (globals, command) =
        vis_cli::parse(["gateway", "start", "--db", selected.to_str().unwrap()].map(str::to_owned));
    let vis_cli::Command::Local(vis_cli::LocalCommand::Start, args) = command else {
        panic!("expected a gateway start");
    };
    let options = crate::Options::for_start(&globals, &args).unwrap();
    let backend = Backend::configured(None, &options.db, options.db_default).unwrap();
    assert_eq!(Path::new(backend.path()), selected);
    let source = || Migration::new(&host.home, &host.owner, &[], backend.path());
    let trial = source().unwrap();
    let (active, _) = attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.migrate(&trial, |plan, file| {
            assert_eq!(plan.home, host.home);
            assert_eq!(file, selected.join("store.db"));
            Ok(())
        })
    })
    .unwrap();
    let reopen = |password: &[u8]| {
        let fresh = source()?;
        attempt(&host, Some(Input::Unlock), Some(password), |launcher| {
            launcher
                .reopen_migration(&fresh)
                .map(|(activation, _)| activation)
        })
    };
    assert!(reopen(b"wrong").is_err());
    assert_eq!(fs::read(default.join("store.db")).unwrap(), original);
    assert_eq!(fs::read(selected.join("store.db")).unwrap(), expected);
    let moved = host.home.join("unselected");
    fs::rename(&default, &moved).unwrap();
    assert_eq!(reopen(PASSWORD), Ok(active));
    assert!(!default.exists());
    fs::rename(&selected, &default).unwrap();
    assert!(reopen(PASSWORD).is_err());
    assert!(!selected.exists());
    fs::rename(&moved, &selected).unwrap();
    assert!(reopen(PASSWORD).is_err());
    assert_eq!(trial.stage(active.installation), Err(Conflict));
    assert_eq!(fs::read(selected.join("store.db")).unwrap(), original);
}

#[test]
fn local_migration_preserves_ownership_and_history() {
    use vis_store::{NewSession, NewTurn, SessionStore, TurnStore};
    use vis_store_sqlite::ownership::{Owner, session};
    let host = fixture("ownership", true);
    let db = host.home.join("vis-rust.mdb");
    let work = host.dir.join("work");
    fs::create_dir(&work).unwrap();
    let root = work.to_str().unwrap();
    let store = SqliteStore::open(&db).unwrap();
    let external = session::provision(&store, "existing").unwrap();
    let private = store
        .project_create(&NewProject {
            name: "Explicit".into(),
            owner_id: Some(external.clone()),
            ..Default::default()
        })
        .unwrap();
    let project = store
        .project_create(&NewProject {
            name: "Legacy".into(),
            root: Some(root.into()),
            ..Default::default()
        })
        .unwrap();
    let sid = store
        .session_create(&NewSession {
            root: root.into(),
            title: Some("Kept".into()),
            ..Default::default()
        })
        .unwrap();
    store
        .project_reorder_sessions(&project.id, std::slice::from_ref(&sid), true)
        .unwrap();
    let space = store.space_create(None, "Legacy", None).unwrap();
    assert!(store.space_add_session(&space.id, &sid).unwrap());
    store
        .turn_create(&NewTurn {
            session_id: sid.clone(),
            user_request: Some("history".into()),
            ..Default::default()
        })
        .unwrap();
    let history = store.session_turns(&sid).unwrap();
    assert_eq!(history.len(), 1);
    drop(store);
    let before = fs::read(db.join("store.db")).unwrap();
    let handle = File::open(&work).unwrap();
    let approved = [(work.as_path(), &handle)];
    let source =
        || Migration::new(&host.home, &host.owner, &approved, db.to_str().unwrap()).unwrap();
    let denied = attempt(&host, None, None, |launcher| {
        launcher.migrate(&source(), |_, _| Err(Conflict))
    });
    assert!(denied.is_err());
    for slot in [&host.root, &host.owner] {
        assert!(!slot.join("installation.intent").exists());
        assert!(!slot.join("identity.sealed").exists());
    }
    assert_eq!(fs::read(db.join("store.db")).unwrap(), before);
    let (active, _) = attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.migrate(&source(), |_, _| Ok(()))
    })
    .unwrap();
    let (again, snapshot) = attempt(&host, Some(Input::Unlock), Some(PASSWORD), |launcher| {
        launcher.reopen_migration(&source())
    })
    .unwrap();
    assert_eq!(active, again);
    let local = Owner::Installation(*active.installation.owner.unwrap().as_bytes());
    let graph = snapshot.inventory;
    assert_eq!(graph.projects.len(), 2);
    let owner = |id: &str| {
        &graph
            .projects
            .iter()
            .find(|row| row.id == id)
            .unwrap()
            .owner
    };
    assert_eq!(owner(&project.id), &local);
    assert_eq!(owner(&private.id), &Owner::Explicit(external));
    let [session] = graph.sessions.as_slice() else {
        panic!("expected one session")
    };
    assert_eq!(session.id, sid);
    assert_eq!(session.owner, local);
    assert_eq!(session.project.as_ref(), Some(&project.id));
    let [group] = graph.spaces.as_slice() else {
        panic!("expected one space")
    };
    assert_eq!(group.id, space.id);
    assert_eq!(group.owner, local);
    assert_eq!(group.sessions, std::slice::from_ref(&sid));
    let [state] = graph.states.as_slice() else {
        panic!("expected one state")
    };
    assert_eq!(state.session, sid);
    assert_eq!(state.root, root);
    assert_eq!(state.id, history[0].session_state_id.as_str());
    assert_eq!(fs::read(db.join("store.db")).unwrap(), before);
    let store = SqliteStore::open(&db).unwrap();
    assert_eq!(store.session_turns(&sid).unwrap(), history);
    assert_eq!(store.space_session_ids(&space.id).unwrap(), [sid]);
}

#[test]
fn relocated_gateway_keys_cannot_reopen_committed_ownership() {
    let host = fixture("moved-keys", true);
    let db = host.home.join("vis.mdb");
    seed(&db, "Project");
    let source = || Migration::new(&host.home, &host.owner, &[], db.to_str().unwrap()).unwrap();
    attempt(&host, Some(Input::Setup), Some(PASSWORD), |launcher| {
        launcher.migrate(&source(), |_, _| Ok(()))
    })
    .unwrap();
    let old = host.dir.join("original");
    fs::rename(&host.root, &old).unwrap();
    fs::DirBuilder::new()
        .mode(0o700)
        .create(&host.root)
        .unwrap();
    for entry in fs::read_dir(old).unwrap() {
        let entry = entry.unwrap();
        fs::rename(entry.path(), host.root.join(entry.file_name())).unwrap();
    }
    let result = attempt(&host, Some(Input::Unlock), Some(PASSWORD), |launcher| {
        launcher.reopen_migration(&source())
    });
    assert!(result.is_err());
}

#[test]
fn reject_mounts_inside_separate_gateway_slot() {
    let host = fixture("slot-mount", true);
    let db = host.home.join("vis.mdb");
    seed(&db, "Project");
    let source = Migration::new(&host.home, &host.owner, &[], db.to_str().unwrap()).unwrap();
    with_reader(
        &host.root,
        &host.home,
        &|_| panic!("no unlock"),
        |startup| {
            let bound = source.bind_local(&host.root, &startup)?;
            let base = "1 0 8:1 / / rw - ext4 /dev/root rw\n";
            assert!(bound.check_store_mounts(base).is_ok());
            let table = format!(
                "{base}2 1 8:1 /other {}/nested rw - ext4 /dev/root rw",
                host.root.display()
            );
            assert!(bound.check_store_mounts(&table).is_err());
            Ok(())
        },
    )
    .unwrap();
}

#[test]
fn local_migration_rejects_gateway_keys_as_project_root() {
    let host = fixture("protected-gateway", true);
    let db = host.home.join("vis.mdb");
    let store = SqliteStore::open(&db).unwrap();
    store
        .project_create(&NewProject {
            name: "Invalid".into(),
            root: Some(host.root.to_str().unwrap().into()),
            ..Default::default()
        })
        .unwrap();
    drop(store);
    let handle = File::open(&host.root).unwrap();
    let approved = [(host.root.as_path(), &handle)];
    let source = Migration::new(&host.home, &host.owner, &approved, db.to_str().unwrap()).unwrap();
    let result = attempt(&host, None, None, |launcher| {
        launcher.migrate(&source, |_, _| panic!("invalid root reached consent"))
    });
    assert!(result.is_err());
    assert!(!host.root.join("installation.pins").exists());
}
